#!/usr/bin/env python3
"""Assemble bacterial isolates from raw sequencing reads.

Started by app/logic/assembly.R. Takes a JSON job, runs its isolates - several at
a time where the machine allows - and leaves, per isolate, in the output folder:

    <isolate>.fasta           the assembly, ready to be typed
    <isolate>.assembly.json   how it was made: SHA-256 of every read file and of
                              the FASTA, tool versions, commands, settings, QC

Both are written under a temporary name and renamed when complete, so a killed
run never leaves half a genome behind. An isolate whose reads, settings and
tool versions match an existing manifest is reused, not assembled again.

    assemble.py job.json

    {"out": "<dir>", "genome_size": 5000000, "limits": {"size_min": ..., ...},
     "isolates": [{"isolate": "A", "r1": [...], "r2": [...], "long": [...]}]}

"limits" is the species' row of app/logic/data/assembly_qc.csv, if it has one.

Progress goes to stdout as "@assembly {json}" lines between the tools' own
output. Standard library only; the tools are looked up on PATH.
"""

import contextlib
import hashlib
import json
import os
import random
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
from concurrent.futures import ThreadPoolExecutor

# Raise when a change of this file changes the assemblies it makes: it is part
# of what decides whether an earlier assembly may be reused.
PIPELINE_VERSION = "1"

# Fixed on purpose and recorded in every manifest. None depends on the species:
# that only sets the expected genome size, which decides how many reads are
# kept, and the limits an assembly is compared with afterwards.
SETTINGS = {
    "max_depth_short": 100,
    "max_depth_long": 100,
    "min_length_long": 1000,
    "min_quality_long": 10,
    "min_contig_length": 200,
    "min_contig_depth_short": 2.0,
    "min_mixed_share": 0.1,
    "seed": 1,
    # Not taken from the machine: SPAdes promises the same contigs only for the
    # same number of threads. Fewer cores just take longer.
    "threads": 8,
}

# Read depth an assembly is refused below, and warned about below.
MIN_DEPTH = 20
GOOD_DEPTH = 50

# What one isolate gets of the machine; see side_by_side().
CORES_EACH = 4
MEMORY_EACH = 6

# How far an isolate is when each step starts, as a share of its whole time.
# Only the app's progress bar uses it, so a rough measure will do.
STARTS = {
    "illumina": {"read": 0, "trim": 0.02, "assemble": 0.05, "check": 0.92},
    "ont": {"read": 0, "filter": 0.02, "assemble": 0.08, "orient": 0.88, "check": 0.91},
    "hybrid": {
        "read": 0, "filter": 0.02, "assemble": 0.07, "orient": 0.70, "trim": 0.72, "polish": 0.74, "check": 0.93,
    },
}

# The same within Flye, by the stages its log names.
FLYE_STARTS = {"assembly": 0, "consensus": 0.6, "repeat": 0.72, "contigger": 0.76, "polishing": 0.78, "finalize": 0.99}

# Sites with a second base per 10 kb above which a sample is reported as mixed.
MAX_MIXED = 1.0

# Percent of the sequence without a place in the assembly above which it is
# reported. Clean isolates had up to 3.7.
MAX_UNEXPLAINED = 5

DEFAULT_GENOME_SIZE = 5_000_000

# Dorado / MinKNOW name the basecalling model in FASTQ headers and BAM headers.
MODEL_RE = re.compile(rb"dna_r[0-9.]+_e[0-9.]+(?:_[0-9]+bps)?_(?:fast|hac|sup)(?:@v[0-9.]+)?")

TOOLS = {
    "illumina": ["fastp", "spades", "minimap2", "samtools"],
    "ont": ["fastplong", "flye", "dnaapler", "minimap2", "samtools"],
    "hybrid": [
        "fastplong", "flye", "fastp", "bwa", "polypolish", "pypolca", "dnaapler", "minimap2", "samtools",
    ],
}

VERSION_COMMANDS = {
    "fastp": ["fastp", "--version"],
    "fastplong": ["fastplong", "--version"],
    "spades": ["spades.py", "--version"],
    "flye": ["flye", "--version"],
    "dnaapler": ["dnaapler", "--version"],
    "polypolish": ["polypolish", "--version"],
    "pypolca": ["pypolca", "--version"],
    "samtools": ["samtools", "--version"],
    "minimap2": ["minimap2", "--version"],
    "bwa": ["bwa"],
}


class AssemblyError(Exception):
    """One isolate cannot be assembled; the message is shown to the user."""


class Stopped(Exception):
    """The run was told to stop."""


def emit(isolate, event, **fields):
    # One write with a line feed before it: tools running at the same time write
    # to the same log, and may have left a line unfinished.
    sys.stdout.write("\n@assembly " + json.dumps({"isolate": isolate, "event": event, **fields}) + "\n")
    sys.stdout.flush()


# --- Processes ---------------------------------------------------------------

_running = set()
_stopped = threading.Event()


def _stop(signum, _frame):
    """Take the running tools, and whatever they started, down; main() then ends."""
    _stopped.set()
    for process in list(_running):
        _signal_group(process, signal.SIGKILL if hasattr(signal, "SIGKILL") else signal.SIGTERM)


def _signal_group(process, sig):
    try:
        if hasattr(os, "killpg"):
            os.killpg(process.pid, sig)
        else:
            process.kill()
    except (ProcessLookupError, PermissionError):
        pass


def start(command, **kwargs):
    """Start one tool in a process group of its own."""
    if _stopped.is_set():
        raise Stopped
    try:
        process = subprocess.Popen(command, stderr=sys.stdout, start_new_session=True, **kwargs)
    except FileNotFoundError:
        raise AssemblyError(f"{command[0]} is not installed.") from None
    _running.add(process)
    if _stopped.is_set():  # between the check above and now
        _signal_group(process, signal.SIGTERM)
    return process


def finish(process):
    """Wait for a tool; returns its exit status."""
    code = process.wait()
    _running.discard(process)
    if _stopped.is_set():
        raise Stopped
    return code


def run(command, what, stdout=None, cwd=None, watch=None):
    """Run one tool; its output goes to the log. Raises when it fails.

    `watch` is called every few seconds while the tool runs.
    """
    print("$ " + " ".join(command), flush=True)
    process = start(command, stdin=subprocess.DEVNULL, stdout=stdout or sys.stdout, cwd=cwd)
    while watch:
        try:
            process.wait(3)
            break
        except subprocess.TimeoutExpired:
            # Reporting must not cost an assembly, as with a full disk.
            with contextlib.suppress(OSError):
                watch()
    code = finish(process)
    if code != 0:
        why = " (out of memory?)" if code in (-9, 137) else ""
        raise AssemblyError(f"{what} failed with status {code}{why}. See the log.")


def tool_version(tool):
    try:
        r = subprocess.run(
            VERSION_COMMANDS[tool], stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=120
        )
    except (FileNotFoundError, subprocess.TimeoutExpired):
        return None
    # A program name may hold digits (bwa-mem2), so the version needs a dot.
    found = re.search(r"\d+\.\d+[\w.+-]*", r.stdout + r.stderr)
    return found.group(0) if found else None


def read_log(path):
    try:
        with open(path, encoding="utf-8", errors="replace") as handle:
            return handle.read()
    except OSError:
        return ""


def spades_share(folder):
    """How much of its work SPAdes has done: it takes one K-mer length after the other."""
    begun = len(re.findall(r"^===== K\d+ started", read_log(os.path.join(folder, "spades.log")), re.M))
    planned = len(set(re.findall(r"/K(\d+)/", read_log(os.path.join(folder, "run_spades.sh")))))
    return max(0, begun - 1) / max(begun, planned, 1)


def flye_share(folder):
    """How much of its work Flye has done."""
    stages = re.findall(r">>>STAGE: (\w+)", read_log(os.path.join(folder, "flye.log")))
    return max((FLYE_STARTS.get(stage, 0) for stage in stages), default=0)


# --- Reads -------------------------------------------------------------------


WORK_PREFIX = "phylotrace-asm-"


def is_running(pid):
    """Whether another run of this script has this process id.

    WSL hands out the same few ids after every start, so the id alone may belong
    to any program by now - or to this very run.
    """
    try:
        with open(f"/proc/{pid}/cmdline", "rb") as handle:
            return pid != os.getpid() and os.path.basename(__file__).encode() in handle.read()
    except OSError:
        return False


def clear_leftovers():
    """Remove the working files, often several GB, of runs that were killed."""
    if not os.path.isdir("/proc/self"):
        return
    for name in os.listdir(tempfile.gettempdir()):
        found = re.fullmatch(re.escape(WORK_PREFIX) + r"(\d+)-.*", name)
        if found and not is_running(int(found.group(1))):
            shutil.rmtree(os.path.join(tempfile.gettempdir(), name), ignore_errors=True)


def memory():
    """GB the tools may use together: four fifths of what this machine - or WSL - has."""
    try:
        with open("/proc/meminfo", encoding="ascii") as handle:
            total = int(re.search(r"MemTotal:\s+(\d+)", handle.read()).group(1)) / 1024**2
    except OSError:
        total = 10
    return max(4, int(total * 0.8))


def side_by_side(isolates):
    """How many isolates to assemble at a time.

    A large part of Flye's and SPAdes's work runs on one core whatever they are
    given, so on most machines a batch is done much sooner this way.
    """
    cores = len(os.sched_getaffinity(0)) if hasattr(os, "sched_getaffinity") else os.cpu_count() or 1
    return max(1, min(isolates, cores // CORES_EACH, memory() // MEMORY_EACH))


def sha256_file(path):
    with open(path, "rb") as handle:
        return hashlib.file_digest(handle, "sha256").hexdigest()


def gather(paths, dest):
    """Decompress and join `paths` into `dest`; returns their SHA-256 sums.

    Reads every file once, as it may sit on a slow mount. A truncated or damaged
    gzip file makes pigz fail here, before any tool can quietly use half of it.
    """
    sums = []
    with open(dest, "wb") as out:
        for path in paths:
            digest = hashlib.sha256()
            with open(path, "rb") as source:
                magic = source.read(2)
                source.seek(0)
                if path.lower().endswith(".bam"):
                    command = ["samtools", "fastq", "-T", "*", "-"]
                elif magic == b"\x1f\x8b":
                    command = ["pigz", "-dc"]
                else:
                    command = None
                if command is None:
                    while chunk := source.read(1 << 20):
                        digest.update(chunk)
                        out.write(chunk)
                    sums.append(digest.hexdigest())
                    continue
                out.flush()
                process = start(command, stdin=subprocess.PIPE, stdout=out)
                try:
                    while chunk := source.read(1 << 20):
                        digest.update(chunk)
                        process.stdin.write(chunk)
                    process.stdin.close()
                except BrokenPipeError:
                    pass
                if finish(process) != 0:
                    raise AssemblyError(
                        f"{os.path.basename(path)} cannot be unpacked: it is damaged or incomplete, "
                        "or the disk is full. See the log."
                    )
            sums.append(digest.hexdigest())
    return sums


def fastq_stats(path):
    """Reads, bases and N50 of an uncompressed FASTQ file."""
    lengths = {}
    reads = 0
    with open(path, "rb") as handle:
        while True:
            header = handle.readline()
            if not header:
                break
            sequence = handle.readline().rstrip(b"\r\n")
            plus = handle.readline()
            quality = handle.readline().rstrip(b"\r\n")
            if header[:1] != b"@" or plus[:1] != b"+" or len(sequence) != len(quality):
                raise AssemblyError(f"The reads are not valid FASTQ (record {reads + 1}).")
            reads += 1
            lengths[len(sequence)] = lengths.get(len(sequence), 0) + 1
    bases = sum(length * n for length, n in lengths.items())
    return {"reads": reads, "bases": bases, "n50": n50(lengths)}


def fastq_records(handle):
    while header := handle.readline():
        yield header, handle.readline(), handle.readline(), handle.readline()


def keep_best(path, dest, bases):
    """Copy the reads of best mean quality to `dest`, until they hold `bases`.

    Quality alone decides: preferring long reads would thin out small plasmids,
    and a random choice leaves several times the errors in the assembly.
    """
    # Mean error probability, as quality scores are logarithms; 0 for the line feed.
    error = [0.0 if c < 33 else 10 ** (-(c - 33) / 10) for c in range(256)].__getitem__
    ranked = []
    with open(path, "rb") as handle:
        for i, (_, sequence, _, quality) in enumerate(fastq_records(handle)):
            length = len(sequence.rstrip())
            ranked.append((sum(map(error, quality)) / max(length, 1), i, length))
    ranked.sort()
    keep, have = set(), 0
    for _, i, length in ranked:
        if have >= bases:
            break
        keep.add(i)
        have += length
    with open(path, "rb") as handle, open(dest, "wb") as out:
        for i, record in enumerate(fastq_records(handle)):
            if i in keep:
                out.writelines(record)


def keep_random(paths, dests, share):
    """Copy a random `share` of the read pairs, the same one every time."""
    draw = random.Random(SETTINGS["seed"]).random
    with open(paths[0], "rb") as a, open(paths[1], "rb") as b, \
            open(dests[0], "wb") as out_a, open(dests[1], "wb") as out_b:
        for first, second in zip(fastq_records(a), fastq_records(b)):
            if draw() < share:
                out_a.writelines(first)
                out_b.writelines(second)


def n50(lengths):
    """N50 of a {length: count} table."""
    half, seen = sum(length * n for length, n in lengths.items()) / 2, 0
    for length in sorted(lengths, reverse=True):
        seen += length * lengths[length]
        if seen >= half:
            return length
    return 0


def basecall_models(path, records=2000):
    """Basecalling models named in the first reads' headers."""
    found = set()
    with open(path, "rb") as handle:
        for i, line in enumerate(handle):
            if i >= records * 4:
                break
            if i % 4 == 0:
                found.update(m.decode() for m in MODEL_RE.findall(line))
    return sorted(found)


# --- FASTA -------------------------------------------------------------------


def read_fasta(path):
    records, name, parts = [], None, []
    with open(path, encoding="ascii") as handle:
        for line in handle:
            line = line.strip()
            if line.startswith(">"):
                if name is not None:
                    records.append((name, "".join(parts).upper()))
                name, parts = line[1:], []
            elif line:
                parts.append(line)
    if name is not None:
        records.append((name, "".join(parts).upper()))
    return records


def write_fasta(path, records):
    with open(path, "w", encoding="ascii", newline="\n") as handle:
        for name, sequence in records:
            handle.write(f">{name}\n")
            for i in range(0, len(sequence), 80):
                handle.write(sequence[i : i + 80] + "\n")
        handle.flush()
        os.fsync(handle.fileno())


def assembly_stats(contigs):
    lengths = {}
    for c in contigs:
        lengths[len(c["sequence"])] = lengths.get(len(c["sequence"]), 0) + 1
    total = sum(len(c["sequence"]) for c in contigs)
    gc = sum(c["sequence"].count("G") + c["sequence"].count("C") for c in contigs)
    acgt = gc + sum(c["sequence"].count("A") + c["sequence"].count("T") for c in contigs)
    return {
        "contigs": len(contigs),
        "circular": sum(1 for c in contigs if c.get("circular")),
        "total_length": total,
        "largest_contig": max(lengths, default=0),
        "n50": n50(lengths),
        "gc": round(100 * gc / acgt, 2) if acgt else None,
        "ambiguous_bases": total - acgt,
    }


# --- Reads against the assembly ----------------------------------------------

# Read starts (with a mapping quality), read ends, and the length of an indel.
PILEUP_MARKS = re.compile(rb"\^.|\$|[+-](\d+)", re.DOTALL)
# The assembly's own base, then the others, on the forward and reverse strand.
CALLS = ((b".", b","), (b"A", b"a"), (b"C", b"c"), (b"G", b"g"), (b"T", b"t"))


def pileup_bases(column):
    """The base calls of one `samtools mpileup` column, without its markup."""
    out, at = [], 0
    while found := PILEUP_MARKS.search(column, at):
        out.append(column[at : found.start()])
        at = found.end() + int(found.group(1) or 0)
    out.append(column[at:])
    return b"".join(out)


def is_mixed(column):
    """Whether the reads show a second base beside the assembly's own.

    Both have to appear on both strands: a wrong assembly shows one base only,
    and bases modified by the cell are misread by Nanopore on one strand only.
    """
    # Nearly every column ends here; the markup can only make these too high.
    if not any(column.count(f) >= 2 and column.count(r) >= 2 for f, r in CALLS[1:]):
        return False
    bases = pileup_bases(column)
    forward, reverse = ([bases.count(call[strand]) for call in CALLS] for strand in (0, 1))
    least = [max(2, SETTINGS["min_mixed_share"] * sum(counts)) for counts in (forward, reverse)]
    seen = [f >= least[0] and r >= least[1] for f, r in zip(forward, reverse)]
    return seen[0] and any(seen[1:])


# --- Assembly ----------------------------------------------------------------


class Isolate:
    def __init__(self, job, spec, versions):
        self.name = spec["isolate"]
        self.reads = {k: list(spec.get(k) or []) for k in ("r1", "r2", "long")}
        self.out = job["out"]
        self.threads = str(SETTINGS["threads"])
        self.genome_size = int(job.get("genome_size") or DEFAULT_GENOME_SIZE)
        self.limits = job.get("limits") or {}
        self.memory = memory() // side_by_side(len(job["isolates"]))
        self.versions = versions
        self.commands = []
        self.work = None

    @property
    def kind(self):
        short, long = bool(self.reads["r1"]), bool(self.reads["long"])
        return "hybrid" if short and long else "ont" if long else "illumina"

    @property
    def fasta(self):
        return os.path.join(self.out, self.name + ".fasta")

    @property
    def manifest(self):
        return os.path.join(self.out, self.name + ".assembly.json")

    def path(self, name):
        return os.path.join(self.work, name)

    def step(self, name):
        print(f"--- {self.name}: {name}", flush=True)
        self.at = STARTS[self.kind][name]
        emit(self.name, "step", step=name, at=self.at)

    def assembling(self, share):
        """Report how far the assembler itself is."""
        starts = STARTS[self.kind]
        begin = starts["assemble"]
        end = min(at for at in starts.values() if at > begin)
        at = round(begin + (end - begin) * share, 3)
        if at > self.at:
            self.at = at
            emit(self.name, "progress", at=at)

    def tool(self, command, what, stdout=None, watch=None):
        self.commands.append(" ".join(command).replace(self.work, "$WORK"))
        run(command, what, stdout=stdout, cwd=self.work, watch=watch)

    def check(self):
        if not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9._ +-]*", self.name):
            raise AssemblyError("The isolate name holds characters that file names cannot carry safely.")
        if not self.reads["r1"] and not self.reads["long"]:
            raise AssemblyError("No reads were given.")
        if len(self.reads["r1"]) != len(self.reads["r2"]):
            raise AssemblyError("Illumina reads need both files of every pair (R1 and R2).")
        for path in sum(self.reads.values(), []):
            if not os.path.isfile(path):
                raise AssemblyError(f"Read file not found: {path}")
        missing = [t for t in TOOLS[self.kind] if not self.versions.get(t)]
        if missing:
            raise AssemblyError("Not installed: " + ", ".join(missing) + ".")

    def key(self, sums):
        """Everything the assembly depends on, as one digest."""
        content = {
            "pipeline": PIPELINE_VERSION,
            "settings": SETTINGS,
            "genome_size": self.genome_size,
            "limits": self.limits,
            "reads": sums,
            "tools": {t: self.versions[t] for t in TOOLS[self.kind]},
        }
        return hashlib.sha256(json.dumps(content, sort_keys=True).encode()).hexdigest()

    def earlier(self):
        """The manifest of an identical, intact earlier assembly, or None."""
        if not os.path.exists(self.fasta):
            return None
        try:
            with open(self.manifest, encoding="utf-8") as handle:
                old = json.load(handle)
            ours = old["fasta"]["sha256"] == sha256_file(self.fasta)
        except (OSError, ValueError, KeyError, TypeError):
            ours = False
        if not ours:
            raise AssemblyError(
                f"{os.path.basename(self.fasta)} already exists and was not made by this pipeline, "
                "or was changed since. Rename or move it."
            )
        sums = {k: [sha256_file(p) for p in v] for k, v in self.reads.items()}
        if old.get("key") == self.key(sums):
            return old
        # Made again with other settings or more reads, but never replaced by
        # another isolate that happens to share its name (barcode01).
        if {r["sha256"] for r in old["reads"]}.isdisjoint(sum(sums.values(), [])):
            raise AssemblyError(
                f"{os.path.basename(self.fasta)} already exists and was made from other reads. "
                "Rename the isolate or move the file."
            )
        return None

    def trim_short(self):
        self.step("trim")
        a, b = self.path("r1.trim.fastq"), self.path("r2.trim.fastq")
        report = self.path("fastp.json")
        self.tool(
            ["fastp", "-i", self.path("r1.fastq"), "-I", self.path("r2.fastq"), "-o", a, "-O", b,
             # No --detect_adapter_for_pe: pairs are trimmed by their overlap anyway,
             # and on small genomes that search can run for minutes.
             # Poly-G is named because fastp knows a NextSeq / NovaSeq only by read
             # names, which public archives replace.
             "--trim_poly_g", "--length_required", "50",
             "--thread", self.threads, "--json", report, "--html", os.devnull],
            "Read trimming",
        )
        with open(report, encoding="utf-8") as handle:
            after = json.load(handle)["summary"]["after_filtering"]
        self.qc["short_bases_trimmed"] = after["total_bases"]
        self.qc["short_q30"] = round(100 * after["q30_rate"], 1)
        # fastp does not notice when the disk is full.
        if sum(fastq_stats(path)["bases"] for path in (a, b)) != after["total_bases"]:
            raise AssemblyError("Read trimming left incomplete files. Is the disk full?")
        depth = self.depth(after["total_bases"], "Illumina")
        if depth <= SETTINGS["max_depth_short"]:
            return [a, b], depth
        kept = [self.path("r1.sub.fastq"), self.path("r2.sub.fastq")]
        keep_random([a, b], kept, SETTINGS["max_depth_short"] / depth)
        return kept, depth

    def assemble_short(self):
        reads, depth = self.trim_short()
        self.require(depth, "Illumina")
        self.step("assemble")
        self.tool(
            ["spades.py", "--isolate", "-1", reads[0], "-2", reads[1], "-o", self.path("spades"),
             "-t", self.threads, "-m", str(self.memory)],
            "SPAdes",
            watch=lambda: self.assembling(spades_share(self.path("spades"))),
        )
        contigs = []
        for name, sequence in read_fasta(self.path("spades/contigs.fasta")):
            depth = float(re.search(r"_cov_([0-9.]+)", name).group(1))
            if len(sequence) >= SETTINGS["min_contig_length"] and depth >= SETTINGS["min_contig_depth_short"]:
                contigs.append({"sequence": sequence, "depth": depth})
        if contigs:
            self.compare_with_reads([(f"c{i}", c["sequence"]) for i, c in enumerate(contigs, 1)], reads)
        return contigs

    def assemble_long(self):
        self.step("filter")
        report = self.path("fastplong.json")
        self.tool(
            ["fastplong", "-i", self.path("long.fastq"), "-o", self.path("long.trim.fastq"),
             "--length_required", str(SETTINGS["min_length_long"]),
             "--mean_qual", str(SETTINGS["min_quality_long"]),
             # Off, or reads with 40% of their bases below Q15 went as well.
             "--unqualified_percent_limit", "100",
             "--thread", self.threads, "--json", report, "--html", os.devnull],
            "Read filtering",
        )
        stats = fastq_stats(self.path("long.trim.fastq"))
        self.qc["long_bases_trimmed"] = stats["bases"]
        self.qc["long_n50"] = stats["n50"]
        depth = self.depth(stats["bases"], "Nanopore")
        self.require(depth, "Nanopore")
        reads = self.path("long.trim.fastq")
        if depth > SETTINGS["max_depth_long"]:
            reads = self.path("long.sub.fastq")
            keep_best(self.path("long.trim.fastq"), reads, SETTINGS["max_depth_long"] * self.genome_size)
        self.step("assemble")
        self.tool(
            ["flye", "--nano-hq", reads, "--out-dir", self.path("flye"), "--threads", self.threads, "--deterministic"],
            "Flye",
            watch=lambda: self.assembling(flye_share(self.path("flye"))),
        )
        info = {}
        with open(self.path("flye/assembly_info.txt"), encoding="ascii") as handle:
            for line in handle:
                if not line.startswith("#"):
                    f = line.split("\t")
                    info[f[0]] = {"depth": float(f[2]), "circular": f[3] == "Y"}
        records = read_fasta(self.path("flye/assembly.fasta"))
        # Turned first, so the Illumina reads also correct where the circle was closed.
        records = self.reorient(records, info)
        if self.reads["r1"]:
            records = self.polish_short(records)
        self.compare_with_reads(records, [reads])
        return [
            {"sequence": s, **info[n]} for n, s in records if len(s) >= SETTINGS["min_contig_length"]
        ]

    def compare_with_reads(self, records, reads):
        """Map the reads back: how many fit nowhere, and where they show two bases.

        Flye can drop small plasmids, resistance genes included, and a foreign
        species leaves its own sequence behind: both show as reads without a
        place. Another strain of the same species shows as mixed sites.
        """
        self.step("check")
        final, sam, bam = self.path("final.fasta"), self.path("back.sam"), self.path("back.bam")
        write_fasta(final, records)
        nanopore = len(reads) == 1
        with open(sam, "wb") as out:
            self.tool(["minimap2", "-a", "-x", "map-ont" if nanopore else "sr", "--secondary=no",
                       "-t", self.threads, final, *reads], "Read mapping", stdout=out)
        self.tool(["samtools", "sort", "-@", self.threads, "-o", bam, sam], "Read mapping")
        os.remove(sam)
        with open(self.path("lost.fastq"), "wb") as out:
            self.tool(["samtools", "fastq", "-f", "4", bam], "Read mapping", stdout=out)
        lost = fastq_stats(self.path("lost.fastq"))["bases"]
        self.qc["unexplained_reads_percent"] = round(100 * lost / sum(fastq_stats(p)["bases"] for p in reads), 2)
        mixed = self.mixed_sites(final, bam, "0" if nanopore else "20")
        length = sum(len(sequence) for _, sequence in records)
        self.qc["mixed_sites_per_10kb"] = round(10_000 * mixed / length, 2)

    def mixed_sites(self, fasta, bam, min_quality):
        # -q 1: reads that fit several places equally well say nothing about one.
        command = ["samtools", "mpileup", "-B", "-Q", min_quality, "-q", "1", "-f", fasta, bam]
        self.commands.append(" ".join(command).replace(self.work, "$WORK"))
        mixed = 0
        process = start(command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE)
        for line in process.stdout:
            mixed += is_mixed(line.split(b"\t", 5)[4])
        code = finish(process)
        if code != 0:
            raise AssemblyError(f"Comparing the reads with the assembly failed with status {code}. See the log.")
        return mixed

    def polish_short(self, records):
        reads, depth = self.trim_short()
        self.step("polish")
        draft = self.path("draft.fasta")
        write_fasta(draft, records)
        self.tool(["bwa", "index", draft], "Read mapping")
        sams = []
        for i, path in enumerate(reads, 1):
            sams.append(self.path(f"aln{i}.sam"))
            with open(sams[-1], "wb") as out:
                self.tool(["bwa", "mem", "-a", "-t", self.threads, draft, path], "Read mapping", stdout=out)
        kept = [self.path("aln1.kept.sam"), self.path("aln2.kept.sam")]
        self.tool(["polypolish", "filter", "--in1", sams[0], "--in2", sams[1], "--out1", kept[0], "--out2", kept[1]],
                  "Polypolish")
        polished = self.path("polypolish.fasta")
        with open(polished, "wb") as out:
            # Thin coverage cannot outvote a repeat's other copies: be careful then
            # (Bouras et al. 2024, doi:10.1099/mgen.0.001254).
            careful = ["--careful"] if depth < 25 else []
            self.tool(["polypolish", "polish", *careful, draft, *kept], "Polypolish", stdout=out)
        if depth < 5:
            self.warnings.append(f"Only {depth:.0f}x Illumina reads: too few to correct the Nanopore assembly fully.")
            return [(n.split()[0], s) for n, s in read_fasta(polished)]
        self.tool(
            ["pypolca", "run", "--careful", "-a", polished, "-1", reads[0], "-2", reads[1],
             "-t", self.threads, "-o", self.path("pypolca"), "-p", "pypolca"],
            "Pypolca",
        )
        # Polypolish appends " polypolish" to the names; the contig id comes first.
        return [(n.split()[0], s) for n, s in read_fasta(self.path("pypolca/pypolca_corrected.fasta"))]

    def reorient(self, records, info):
        """Start circular contigs at dnaA / repA, so no gene is cut by the ends.

        Only contigs the assembler closed: turning a linear one would join its
        two ends, which are not neighbours.
        """
        circular = [(n, s) for n, s in records if info[n]["circular"]]
        if not circular:
            return records
        self.step("orient")
        write_fasta(self.path("circular.fasta"), circular)
        try:
            self.tool(["dnaapler", "all", "-i", self.path("circular.fasta"), "-o", self.path("dnaapler"),
                       "-p", "x", "-t", self.threads], "Dnaapler")
            turned = {n.split()[0]: s for n, s in read_fasta(self.path("dnaapler/x_reoriented.fasta"))}
        except (AssemblyError, OSError) as error:
            # It only moves the start point; the assembly is as good without.
            self.warnings.append(f"Circular contigs keep the assembler's start point ({error})")
            return records
        out = []
        for name, sequence in records:
            new = turned.get(name)
            out.append((name, new if new is not None and len(new) == len(sequence) else sequence))
        return out

    def depth(self, bases, what):
        depth = bases / self.genome_size
        self.qc[what.lower() + "_depth"] = round(depth, 1)
        return depth

    def require(self, depth, what):
        if depth < MIN_DEPTH:
            raise AssemblyError(
                f"Too few {what} reads: about {depth:.0f}x of the genome, at least {MIN_DEPTH}x is needed."
            )
        if depth < GOOD_DEPTH:
            self.warnings.append(f"Only {depth:.0f}x {what} reads, {GOOD_DEPTH}x is recommended: expect missing genes.")

    def assemble(self):
        self.check()
        os.makedirs(self.out, exist_ok=True)
        old = self.earlier()
        if old is not None:
            emit(self.name, "reused", fasta=self.fasta, qc=old["qc"], warnings=old["warnings"])
            return
        started = time.time()
        self.qc, self.warnings = {}, []
        with tempfile.TemporaryDirectory(prefix=f"{WORK_PREFIX}{os.getpid()}-", ignore_cleanup_errors=True) as self.work:
            self.step("read")
            sums = {}
            for kind, paths in self.reads.items():
                sums[kind] = gather(paths, self.path(kind + ".fastq")) if paths else []
            models = []
            if self.reads["r1"]:
                pair = [fastq_stats(self.path(k + ".fastq")) for k in ("r1", "r2")]
                if pair[0]["reads"] != pair[1]["reads"]:
                    raise AssemblyError(
                        f"R1 and R2 do not belong together: {pair[0]['reads']} and {pair[1]['reads']} reads."
                    )
                self.qc["short_reads"] = pair[0]["reads"] * 2
                self.qc["short_bases"] = pair[0]["bases"] + pair[1]["bases"]
            if self.reads["long"]:
                stats = fastq_stats(self.path("long.fastq"))
                self.qc["long_reads"], self.qc["long_bases"] = stats["reads"], stats["bases"]
                models = basecall_models(self.path("long.fastq"))
            contigs = self.assemble_long() if self.reads["long"] else self.assemble_short()
            if not contigs:
                raise AssemblyError("No contigs were assembled from these reads.")
            self.finish(contigs, sums, models, started)

    def finish(self, contigs, sums, models, started):
        contigs.sort(key=lambda c: (-len(c["sequence"]), c["sequence"]))
        self.qc.update(assembly_stats(contigs))
        self.review(models)
        records = []
        for i, c in enumerate(contigs, 1):
            name = f"contig_{i} length={len(c['sequence'])} depth={c['depth']:.1f}"
            records.append((name + (" circular=true" if c.get("circular") else ""), c["sequence"]))
        # Renamed on the same disk, FASTA last: without it the next run starts
        # afresh, while one without its manifest would count as somebody else's.
        staged = self.fasta + ".part"
        write_fasta(staged, records)
        manifest = {
            "isolate": self.name,
            "pipeline": "PhyloTrace assembly",
            "pipeline_version": PIPELINE_VERSION,
            "key": self.key(sums),
            "read_type": self.kind,
            "reads": [
                {"file": os.path.basename(p), "role": k, "bytes": os.path.getsize(p), "sha256": s}
                for k, paths in self.reads.items()
                for p, s in zip(paths, sums[k])
            ],
            "basecall_models": models,
            "expected_genome_size": self.genome_size,
            "species_limits": self.limits,
            "settings": SETTINGS,
            "tools": {t: self.versions[t] for t in TOOLS[self.kind]},
            "commands": self.commands,
            "qc": self.qc,
            "warnings": self.warnings,
            "fasta": {"file": os.path.basename(self.fasta), "sha256": sha256_file(staged)},
            "started_at": time.strftime("%Y-%m-%dT%H:%M:%S%z", time.localtime(started)),
            "elapsed_seconds": round(time.time() - started),
        }
        with open(self.manifest + ".part", "w", encoding="utf-8", newline="\n") as handle:
            json.dump(manifest, handle, indent=2)
            handle.write("\n")
            handle.flush()
            os.fsync(handle.fileno())
        if os.path.exists(self.fasta):
            os.remove(self.fasta)
        os.replace(self.manifest + ".part", self.manifest)
        os.replace(staged, self.fasta)
        emit(self.name, "done", fasta=self.fasta, qc=self.qc, warnings=self.warnings,
             elapsed=manifest["elapsed_seconds"])

    def review(self, models):
        """Findings that do not stop an assembly but belong next to its results."""
        size, limits = self.qc["total_length"], self.limits
        low = limits.get("size_min") or 0.8 * self.genome_size
        high = limits.get("size_max") or 1.2 * self.genome_size
        if not low <= size <= high:
            self.warnings.append(
                f"{size / 1e6:.2f} Mb long where {low / 1e6:.1f} to {high / 1e6:.1f} Mb is expected: "
                "another species, a mixed sample or missing sequence."
            )
        if limits.get("gc_min") and not limits["gc_min"] - 0.5 <= self.qc["gc"] <= limits["gc_max"] + 0.5:
            self.warnings.append(f"GC content of {self.qc['gc']}% is unusual for the species.")
        if self.qc.get("mixed_sites_per_10kb", 0) > MAX_MIXED:
            self.warnings.append(
                f"Mixed sample: {self.qc['mixed_sites_per_10kb']:g} sites per 10 kb show two different bases. "
                "Do not use it for outbreak decisions."
            )
        if self.qc.get("unexplained_reads_percent", 0) > MAX_UNEXPLAINED:
            self.warnings.append(
                f"{self.qc['unexplained_reads_percent']:g}% of the sequence fits nowhere in the assembly: "
                "a plasmid may be missing, or the sample holds foreign DNA."
            )
        # Limits taken from Illumina assemblies; a Nanopore one is far above them.
        if self.kind == "illumina" and (
            self.qc["contigs"] > limits.get("contigs_max", 1000) or self.qc["n50"] < limits.get("n50_min", 10000)
        ):
            self.warnings.append(
                f"In many pieces ({self.qc['contigs']} contigs, N50 {self.qc['n50'] / 1000:.0f} kb): "
                "expect missing genes; a mixed sample can look like this."
            )
        # Enough Illumina reads (polish_short()) make up for the basecalling.
        if not self.reads["long"] or self.qc.get("illumina_depth", 0) >= 5:
            return
        if any("_r9" in m for m in models):
            self.warnings.append("R9 flow cell: too many base errors for cgMLST without Illumina reads.")
        elif not models:
            self.warnings.append("The reads do not say how they were basecalled. SUP models of v5 or later are needed for cgMLST.")
        elif not all(re.search(r"_sup@v([5-9]|\d\d)", m) for m in models):
            self.warnings.append("Not basecalled with a SUP model of v5 or later: expect more false or missing alleles.")


# --- Run ---------------------------------------------------------------------


def main(argv):
    if len(argv) != 2:
        print(__doc__, file=sys.stderr)
        return 2
    for name in ("SIGTERM", "SIGINT", "SIGHUP"):
        if hasattr(signal, name):
            signal.signal(getattr(signal, name), _stop)
    if hasattr(os, "nice"):
        os.nice(10)  # the app, and whatever else is open, goes first
    with open(argv[1], encoding="utf-8") as handle:
        job = json.load(handle)
    os.environ.setdefault("TMPDIR", "/var/tmp")  # /tmp is often a small disk in memory
    clear_leftovers()
    needed = {t for spec in job["isolates"] for t in TOOLS[Isolate(job, spec, {}).kind]}
    versions = {t: tool_version(t) for t in sorted(needed)}
    for tool, version in versions.items():
        print(f"{tool} version: {version or 'not found'}", flush=True)
    def one(spec):
        isolate = Isolate(job, spec, versions)
        emit(isolate.name, "start", kind=isolate.kind)
        try:
            isolate.assemble()
        except Stopped:
            raise
        except AssemblyError as error:
            emit(isolate.name, "failed", reason=str(error))
        except Exception as error:  # one isolate must never cost the rest
            emit(isolate.name, "failed", reason=f"{type(error).__name__}: {error}")

    with ThreadPoolExecutor(side_by_side(len(job["isolates"]))) as pool:
        results = [pool.submit(one, spec) for spec in job["isolates"]]
        for result in results:
            try:
                result.result()
            except Stopped:
                pool.shutdown(wait=False, cancel_futures=True)
                break
    if _stopped.is_set():
        return 128 + signal.SIGTERM
    print("Assembly finished", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
