"""Tests of app/logic/assemble.py without the assembly tools.

    python -m unittest tests/test_assemble.py

The tools are replaced by small scripts that copy a known genome, so what is
tested is everything around them: input checks, manifests, reuse, failures,
cancelling. Those need a POSIX system; the rest runs anywhere. That the real
tools make correct genomes is checked by dev/assembly_benchmark.py.
"""

import contextlib
import gzip
import hashlib
import json
import os
import random
import signal
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

RUNNER = Path(__file__).resolve().parent.parent / "app" / "logic" / "assemble.py"
sys.path.insert(0, str(RUNNER.parent))

import assemble as asm  # noqa: E402

GENOME = "".join(random.Random(7).choices("ACGT", k=30_000))

# One script plays every tool, told apart by the name it is called by.
FAKE_TOOL = r'''#!%s -I
import json, os, shutil, sys, time
tool, args = os.path.basename(sys.argv[0]), sys.argv[1:]
genome = open(os.environ["FAKE_GENOME"]).read()
def after(flag): return args[args.index(flag) + 1]
if "--version" in args or not args:
    print(tool, "1.2.3"); sys.exit(0)
if os.environ.get("FAKE_FAIL") == tool: sys.exit(9)
if os.environ.get("FAKE_HANG") == tool:
    open(os.environ["FAKE_GENOME"] + ".pid", "w").write(str(os.getpid())); time.sleep(60)
if tool == "pigz":
    import gzip
    try: sys.stdout.buffer.write(gzip.decompress(sys.stdin.buffer.read()))
    except Exception: sys.exit(1)
elif tool == "fastp":
    bases = 0
    for a, b in (("-i", "-o"), ("-I", "-O")):
        shutil.copy(after(a), after(b))
        bases += sum(len(l) - 1 for i, l in enumerate(open(after(a))) if i %% 4 == 1)
        if os.environ.get("FAKE_CUT"):
            lines = open(after(a)).readlines(); open(after(b), "w").writelines(lines[:400])
    json.dump({"summary": {"after_filtering": {"total_bases": bases, "q30_rate": 0.9}}}, open(after("--json"), "w"))
elif tool == "fastplong": shutil.copy(after("-i"), after("-o"))
elif tool == "spades.py":
    os.makedirs(after("-o"))
    open(after("-o") + "/contigs.fasta", "w").write(
        ">NODE_1_length_1_cov_30.5\n" + genome + "\n>NODE_2_length_1_cov_30.0\nACGT\n>NODE_3_length_1_cov_0.5\n" + genome[:900] + "\n")
elif tool == "flye":
    os.makedirs(after("--out-dir"))
    open(after("--out-dir") + "/assembly.fasta", "w").write(">contig_1\n" + genome + "\n")
    open(after("--out-dir") + "/assembly_info.txt", "w").write("#seq_name\tlength\tcov.\tcirc.\trepeat\ncontig_1\t30000\t60\tY\tN\n")
elif tool == "dnaapler":
    os.makedirs(after("-o"))
    open(after("-o") + "/x_reoriented.fasta", "w").write(">contig_1 rotated\n" + genome[100:] + genome[:100] + "\n")
elif tool == "samtools" and args[0] == "sort": open(after("-o"), "w").close()
elif tool == "samtools" and args[0] == "mpileup":
    print("contig_1\t5\tA\t12\t......,,,,,,\t~")
    print("contig_1\t9\tA\t12\t......gggggg\t~")
    if os.environ.get("FAKE_MIXED"):
        for i in range(20, 24): print(f"c1\t{i}\tA\t12\t...GGG,,,ggg\t~")
''' % sys.executable


def fastq(path, reads, length, quality="I", header="@r{}", opener=gzip.open):
    with opener(path, "wt") as out:
        for i in range(reads):
            at = i * 37 % (len(GENOME) - length)
            out.write(f"{header.format(i)}\n{GENOME[at:at + length]}\n+\n{quality * length}\n")
    return str(path)


class Parts(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.dir = Path(folder.name)

    def test_n50(self):
        self.assertEqual(asm.n50({2: 1, 3: 1, 5: 1}), 5)
        self.assertEqual(asm.n50({1: 10}), 1)
        self.assertEqual(asm.n50({}), 0)

    def test_fastq_stats_reject_what_is_not_fastq(self):
        good = fastq(self.dir / "a.fastq", 10, 100, opener=open)
        self.assertEqual(asm.fastq_stats(good), {"reads": 10, "bases": 1000, "n50": 100})
        (self.dir / "b.fastq").write_text("@a\nACGT\n+\nII\n")
        with self.assertRaises(asm.AssemblyError):
            asm.fastq_stats(self.dir / "b.fastq")

    def test_the_best_reads_are_kept_in_their_order(self):
        path = self.dir / "a.fastq"
        path.write_text("".join(f"@{n}\n{'A' * 10}\n+\n{q * 10}\n" for n, q in (("a", "5"), ("b", "!"), ("c", "I"), ("d", "+"))))
        asm.keep_best(path, self.dir / "o.fastq", 20)
        self.assertEqual([l for l in (self.dir / "o.fastq").read_text().split() if l[0] == "@"], ["@a", "@c"])

    def test_one_bad_base_does_not_hide_behind_a_good_average_score(self):
        # Mean score 30 either way, but half of the bases of "mixed" are wrong.
        path = self.dir / "a.fastq"
        path.write_text(f"@mixed\n{'A' * 10}\n+\n{'!]' * 5}\n@even\n{'A' * 10}\n+\n{'?' * 10}\n")
        asm.keep_best(path, self.dir / "o.fastq", 10)
        self.assertTrue((self.dir / "o.fastq").read_text().startswith("@even"))

    def test_random_pairs_stay_pairs_and_repeat(self):
        paths = [fastq(self.dir / f"{m}.fastq", 1000, 50, header="@r{}/" + m, opener=open) for m in "12"]
        for run in "ab":
            asm.keep_random(paths, [self.dir / f"{run}1", self.dir / f"{run}2"], 0.3)
        names = [[l.split("/")[0] for l in (self.dir / f).read_text().splitlines() if l[0] == "@" and "/" in l] for f in ("a1", "a2", "b1")]
        self.assertEqual(names[0], names[1])
        self.assertEqual(names[0], names[2])
        self.assertTrue(250 < len(names[0]) < 350)

    def test_pileup_markup_is_removed(self):
        self.assertEqual(asm.pileup_bases(b"^].,$+2AC.-1g,^+A*"), b".,.,A*")
        self.assertEqual(asm.pileup_bases(b".+12ACGTACGTACGT,"), b".,")

    def test_a_second_base_has_to_be_on_both_strands(self):
        for column, verdict in {
            b"......,,,,,,": False,
            b"........GGG,,,,,,,ggg": True,
            b"...GGGG,,,gggg": True,  # an even mixture, the other strain ahead
            b"......gggggg": False,  # a modified base
            b"TTTTTTtttttt": False,  # an error of the assembly
            b"........GGG,,,,,,,,,,": False,  # one strand only
            b"........GGG,,,,,,,aaa": False,  # different bases
            b".+3GGG.+3GGG..,+3ggg,+3ggg,,": False,  # inserted bases are no calls
            b"." * 50 + b"GGG" + b"," * 50 + b"ggg": False,  # 6 %
            b"": False,
        }.items():
            self.assertEqual(asm.is_mixed(column), verdict, column)

    def test_basecalling_models_are_read_from_headers(self):
        path = fastq(self.dir / "a.fastq", 3, 50, opener=open,
                     header="@r{} basecall_model_version_id=dna_r10.4.1_e8.2_400bps_sup@v5.0.0")
        self.assertEqual(asm.basecall_models(path), ["dna_r10.4.1_e8.2_400bps_sup@v5.0.0"])

    def review(self, kind, qc, models=(), limits=None):
        reads = {"illumina": {"r1": ["a"], "r2": ["b"]}, "ont": {"long": ["c"]}}[kind]
        isolate = asm.Isolate({"out": "x", "genome_size": 5e6, "limits": limits, "isolates": [1]},
                              {"isolate": "a", **reads}, {})
        isolate.warnings = []
        isolate.qc = {"total_length": 5e6, "gc": 50.5, "contigs": 80, "n50": 100_000, **qc}
        isolate.review(list(models))
        return isolate.warnings

    def test_a_batch_shares_the_machine(self):
        self.assertEqual(asm.side_by_side(1), 1)
        self.assertGreaterEqual(asm.side_by_side(1000), 1)
        self.assertLessEqual(asm.side_by_side(1000) * asm.MEMORY_EACH, max(asm.memory(), asm.MEMORY_EACH))

    def test_review_uses_the_species_limits(self):
        limits = {"size_min": 4.1e6, "size_max": 6.3e6, "gc_min": 50.09, "gc_max": 51.13, "n50_min": 20000, "contigs_max": 670}
        self.assertEqual(self.review("illumina", {}, limits=limits), [])
        self.assertEqual(self.review("illumina", {"total_length": 6.2e6}, limits=limits), [])
        self.assertEqual(len(self.review("illumina", {"total_length": 6.2e6})), 1)
        self.assertEqual(len(self.review("illumina", {"total_length": 2.8e6, "gc": 32.8, "contigs": 900}, limits=limits)), 3)
        self.assertEqual(self.review("illumina", {}, limits={"size_min": 4e6, "size_max": 6e6}), [], "size only")
        self.assertEqual(self.review("illumina", {"unexplained_reads_percent": 3.7}), [])
        self.assertIn("plasmid", self.review("illumina", {"unexplained_reads_percent": 5.1})[0])

    def test_review_judges_the_basecalling_model(self):
        name = "dna_r10.4.1_e8.2_400bps_"
        self.assertEqual(self.review("ont", {}, [name + "sup@v5.0.0"]), [])
        self.assertEqual(self.review("ont", {}, [name + "sup@v10.1.0"]), [])
        self.assertEqual(self.review("ont", {"illumina_depth": 60}), [], "settled by Illumina reads")
        self.assertEqual(len(self.review("ont", {"illumina_depth": 2})), 1)
        for models in ([], [name + "hac@v5.0.0"], [name + "sup@v4.3.0"], [name + "sup"], ["dna_r9.4.1_e8_sup@v3.3"]):
            self.assertEqual(len(self.review("ont", {}, models)), 1, models)

    def test_progress_of_the_assemblers(self):
        with tempfile.TemporaryDirectory() as folder:
            self.assertEqual((asm.spades_share(folder), asm.flye_share(folder)), (0, 0), "nothing written yet")
            Path(folder, "run_spades.sh").write_text("".join(f"core /w/spades/K{k}/configs\n" for k in (21, 33, 55, 77)))
            log = Path(folder, "spades.log")
            log.write_text("===== K21 started. \n")
            self.assertEqual(asm.spades_share(folder), 0)
            log.write_text("===== K21 started. \n===== K21 finished. \n===== K33 started. \n")
            self.assertEqual(asm.spades_share(folder), 0.25)
            Path(folder, "flye.log").write_text("[x] INFO: >>>STAGE: configure\n[x] INFO: >>>STAGE: consensus\n")
            self.assertEqual(asm.flye_share(folder), asm.FLYE_STARTS["consensus"])
        for kind, starts in asm.STARTS.items():
            self.assertEqual(list(starts.values()), sorted(starts.values()), kind)


@unittest.skipUnless(os.name == "posix", "the stand-in tools are POSIX scripts")
class Runs(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.dir = Path(folder.name)
        (self.dir / "bin").mkdir()
        (self.dir / "tmp").mkdir()
        (self.dir / "genome").write_text(GENOME)
        script = self.dir / "bin" / "tool"
        script.write_text(FAKE_TOOL)
        script.chmod(script.stat().st_mode | stat.S_IXUSR)
        for tool in ("fastp", "fastplong", "spades.py", "flye", "dnaapler", "minimap2", "samtools", "pigz"):
            (self.dir / "bin" / tool).symlink_to(script)
        self.r1 = fastq(self.dir / "a_R1.fastq.gz", 6000, 150)
        self.r2 = fastq(self.dir / "a_R2.fastq.gz", 6000, 150)
        self.long = fastq(self.dir / "a_long.fastq.gz", 900, 2000)
        self.out = self.dir / "out"

    def start(self, *isolates, genome_size=30_000, **env):
        job = self.dir / "job.json"
        job.write_text(json.dumps({"out": str(self.out), "genome_size": genome_size, "isolates": isolates}))
        return subprocess.Popen(
            [sys.executable, "-I", str(RUNNER), str(job)], stdout=subprocess.PIPE, text=True,
            env={**os.environ, "PATH": str(self.dir / "bin"), "TMPDIR": str(self.dir / "tmp"),
                 "FAKE_GENOME": str(self.dir / "genome"), **env},
        )

    def run_job(self, *isolates, **kwargs):
        process = self.start(*isolates, **kwargs)
        text = process.communicate(timeout=60)[0]
        self.assertEqual(process.returncode, 0, text)
        self.assertEqual(os.listdir(self.dir / "tmp"), [], "working files are left behind")
        marked = [json.loads(line[10:]) for line in text.splitlines() if line.startswith("@assembly ")]
        return {e["isolate"]: e for e in marked if e["event"] in ("done", "reused", "failed")}

    def illumina(self, name="A"):
        return {"isolate": name, "r1": [self.r1], "r2": [self.r2]}

    def test_illumina(self):
        end = self.run_job(self.illumina())["A"]
        self.assertEqual(end["event"], "done")
        records = asm.read_fasta(end["fasta"])
        self.assertEqual([s for _, s in records], [GENOME], "short and thin contigs are left out")
        self.assertEqual(records[0][0], "contig_1 length=30000 depth=30.5")
        manifest = json.loads((self.out / "A.assembly.json").read_text())
        self.assertEqual(manifest["fasta"]["sha256"], hashlib.sha256(Path(end["fasta"]).read_bytes()).hexdigest())
        self.assertEqual([r["sha256"] for r in manifest["reads"]],
                         [hashlib.sha256(Path(p).read_bytes()).hexdigest() for p in (self.r1, self.r2)])
        self.assertEqual(set(manifest["tools"].items()), {(t, "1.2.3") for t in ("fastp", "spades", "minimap2", "samtools")})
        self.assertEqual((end["qc"]["mixed_sites_per_10kb"], end["warnings"]), (0, []))
        self.assertNotIn(str(self.dir), json.dumps(manifest), "no paths of this computer")
        self.assertEqual(sorted(os.listdir(self.out)), ["A.assembly.json", "A.fasta"])

    def test_nanopore_is_turned(self):
        end = self.run_job({"isolate": "A", "long": [self.long]})["A"]
        self.assertEqual(end["event"], "done", end)
        self.assertEqual(asm.read_fasta(end["fasta"])[0][1], GENOME[100:] + GENOME[:100])
        self.assertEqual(end["qc"]["mixed_sites_per_10kb"], 0, "misread on one strand only")

    def test_a_mixed_sample_is_reported(self):
        end = self.run_job(self.illumina(), FAKE_MIXED="1")["A"]
        self.assertEqual(end["qc"]["mixed_sites_per_10kb"], 1.33)
        self.assertIn("Mixed sample", end["warnings"][0])

    def test_a_failed_turn_keeps_the_genome(self):
        end = self.run_job({"isolate": "A", "long": [self.long]}, FAKE_FAIL="dnaapler")["A"]
        self.assertEqual(end["event"], "done")
        self.assertTrue(any("start point" in w for w in end["warnings"]))

    def test_the_same_reads_are_not_assembled_twice(self):
        self.run_job(self.illumina())
        before = (self.out / "A.fasta").stat().st_mtime_ns
        # Same content under another name and time: still the same reads.
        moved = self.dir / "copy_R1.fastq.gz"
        moved.write_bytes(Path(self.r1).read_bytes())
        self.r1 = str(moved)
        self.assertEqual(self.run_job(self.illumina())["A"]["event"], "reused")
        self.assertEqual((self.out / "A.fasta").stat().st_mtime_ns, before)
        # Another setting or other reads: made again.
        self.assertEqual(self.run_job(self.illumina(), genome_size=31_000)["A"]["event"], "done")
        self.r1 = fastq(self.dir / "new_R1.fastq.gz", 6000, 150, quality="H")
        self.assertEqual(self.run_job(self.illumina(), genome_size=31_000)["A"]["event"], "done")
        # Another isolate of the same name.
        before = (self.out / "A.fasta").read_bytes()
        self.r1 = fastq(self.dir / "b_R1.fastq.gz", 6000, 150, quality="G")
        self.r2 = fastq(self.dir / "b_R2.fastq.gz", 6000, 150, quality="G")
        self.assertIn("other reads", self.run_job(self.illumina())["A"]["reason"])
        self.assertEqual((self.out / "A.fasta").read_bytes(), before)

    def test_a_full_disk_during_trimming_is_noticed(self):
        self.assertIn("disk full", self.run_job(self.illumina(), FAKE_CUT="1")["A"]["reason"])

    def test_foreign_and_edited_genomes_are_never_overwritten(self):
        self.out.mkdir()
        (self.out / "A.fasta").write_text(">mine\nACGT\n")
        end = self.run_job(self.illumina())["A"]
        self.assertEqual(end["event"], "failed")
        self.assertEqual((self.out / "A.fasta").read_text(), ">mine\nACGT\n")
        self.run_job(self.illumina("B"))
        with open(self.out / "B.fasta", "a") as handle:
            handle.write("A\n")
        self.assertIn("changed", self.run_job(self.illumina("B"))["B"]["reason"])

    def test_one_failure_does_not_cost_the_others(self):
        cut = self.dir / "cut_R1.fastq.gz"
        cut.write_bytes(Path(self.r1).read_bytes()[:-2000])
        fewer = fastq(self.dir / "fewer_R2.fastq.gz", 5999, 150)
        ends = self.run_job(
            {"isolate": "cut", "r1": [str(cut)], "r2": [self.r2]},
            {"isolate": "unpaired", "r1": [self.r1], "r2": [fewer]},
            {"isolate": "half", "r1": [self.r1], "r2": []},
            {"isolate": "gone", "long": [str(self.dir / "nothing.fastq")]},
            {"isolate": "../out", "long": [self.long]},
            {"isolate": "none"},
            self.illumina("good"),
        )
        for name, reason in {"cut": "damaged", "unpaired": "do not belong", "half": "both files", "gone": "not found",
                             "../out": "characters", "none": "No reads"}.items():
            self.assertEqual(ends[name]["event"], "failed")
            self.assertIn(reason, ends[name]["reason"])
        self.assertEqual(ends["good"]["event"], "done")

    def test_working_files_of_a_killed_run_are_cleared(self):
        process = self.start(self.illumina(), FAKE_HANG="spades.py")
        pid_file = self.dir / "genome.pid"
        for _ in range(200):
            if pid_file.exists() and pid_file.read_text():
                break
            time.sleep(0.1)
        process.kill()
        process.communicate()
        os.kill(int(pid_file.read_text()), signal.SIGKILL)
        self.assertEqual(len(os.listdir(self.dir / "tmp")), 1)
        # The id of a killed run may belong to another program by now.
        (self.dir / "tmp" / "phylotrace-asm-1-x").mkdir()
        going = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(60)", "assemble.py"])
        self.addCleanup(going.wait)
        self.addCleanup(going.kill)
        (self.dir / "tmp" / f"phylotrace-asm-{going.pid}-x").mkdir()
        process = self.start(self.illumina())
        process.communicate(timeout=60)
        self.assertEqual(os.listdir(self.dir / "tmp"), [f"phylotrace-asm-{going.pid}-x"])

    def test_depth_is_refused_warned_about_or_reduced(self):
        self.assertIn("Too few", self.run_job(self.illumina(), genome_size=100_000)["A"]["reason"])
        self.assertIn("recommended", self.run_job(self.illumina(), genome_size=50_000)["A"]["warnings"][0])
        end = self.run_job(self.illumina(), genome_size=15_000)["A"]
        self.assertEqual(end["qc"]["illumina_depth"], 120)

    def test_a_failing_tool_leaves_nothing(self):
        end = self.run_job(self.illumina(), FAKE_FAIL="spades.py")["A"]
        self.assertIn("SPAdes failed with status 9", end["reason"])
        self.assertEqual(os.listdir(self.out), [])

    def test_a_missing_tool_is_named(self):
        (self.dir / "bin" / "spades.py").unlink()
        self.assertEqual(self.run_job(self.illumina())["A"]["reason"], "Not installed: spades.")

    def test_stopping_ends_the_running_tools_and_starts_no_more(self):
        process = self.start(*(self.illumina(f"A{i}") for i in range(12)), FAKE_HANG="spades.py")
        pid_file = self.dir / "genome.pid"
        for _ in range(200):
            if pid_file.exists() and pid_file.read_text():
                break
            time.sleep(0.1)
        pid = int(pid_file.read_text())
        process.send_signal(signal.SIGTERM)
        text = process.communicate(timeout=30)[0]
        self.assertEqual(process.returncode, 128 + signal.SIGTERM)
        self.assertNotIn('"failed"', text)
        self.assertLess(text.count('"start"'), 12)
        # Gone, or at most waiting to be collected by init.
        state = Path(f"/proc/{pid}/stat")
        with contextlib.suppress(FileNotFoundError):
            self.assertIn(state.read_text().split(")")[1].split()[0], "ZX")
        self.assertEqual(os.listdir(self.out), [])
        self.assertEqual(os.listdir(self.dir / "tmp"), [])


if __name__ == "__main__":
    unittest.main()
