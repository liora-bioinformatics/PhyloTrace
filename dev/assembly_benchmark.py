#!/usr/bin/env python3
"""Check app/logic/assemble.py on real isolates whose finished genome is known.

    python dev/assembly_benchmark.py <folder> [isolate ...]

Run it in the app's conda environment, on Linux or in WSL, whenever a tool
version in environment.yml or a setting of the pipeline changes. It downloads
public reads into <folder> (5 GB for all; checksums are verified), assembles
each isolate from its Illumina reads, its Nanopore reads and both, types the
results and the finished genome with pyMLST as the app does, and prints how many
loci differ. Expect some hours for all isolates.

The cgMLST schemes are not downloaded, as their providers' terms apply: put a
PhyloTrace database without isolates at <folder>/schemes/<isolate>.db.

Reads and genomes: Hall et al. 2024, doi:10.7554/eLife.98300 (PRJNA1087001,
PRJNA1042815; the Illumina reads of S. aureus are from PRJEB29881), genomes
finished with Trycycler and both kinds of reads.
"""

import hashlib
import json
import os
import shutil
import sqlite3
import subprocess
import sys
import urllib.request
import zipfile
from pathlib import Path

RUNNER = Path(__file__).resolve().parent.parent / "app" / "logic" / "assemble.py"
ENA = "https://ftp.sra.ebi.ac.uk/vol1/fastq/"
NCBI = "https://api.ncbi.nlm.nih.gov/datasets/v2/genome/accession/{}/download?include_annotation_type=GENOME_FASTA"

# name: genome size, finished genome, {file: (path at ENA, MD5)}
ISOLATES = {
    "saureus": (2_950_000, "GCA_045345275.1", {
        "long": ("SRR283/094/SRR28370694/SRR28370694_1", "39c2a8e94a084a86a81c49cdc1c557db"),
        "R1": ("ERR292/005/ERR2929425/ERR2929425_1", "3ee40980cc62220b68e250d245ae9750"),
        "R2": ("ERR292/005/ERR2929425/ERR2929425_2", "cf3b25a85739edcdd3c85df1e77a18fd")}),
    "kpneu": (5_500_000, "GCA_045345375.1", {
        "long": ("SRR283/082/SRR28370682/SRR28370682_1", "240f32ddfe55bc5f45fdf24c25d45d79"),
        "R1": ("SRR283/001/SRR28370701/SRR28370701_1", "e6c9416fdc13da1e7e695f0666d56ce1"),
        "R2": ("SRR283/001/SRR28370701/SRR28370701_2", "b291221a4080680e85d5260866bae129")}),
    "ecoli": (5_200_000, "GCA_045288035.1", {
        "long": ("SRR268/029/SRR26899129/SRR26899129_1", "5b319401d95a32f74a4e21db3cc63692"),
        "R1": ("SRR268/028/SRR26899128/SRR26899128_1", "2e5a356de8b00a84212d2d30d52ca3d2"),
        "R2": ("SRR268/028/SRR26899128/SRR26899128_2", "caeb2d16eb38bde334f20c9a7823735d")}),
    "lmono": (3_050_000, "GCA_045288145.1", {
        "long": ("SRR268/003/SRR26899103/SRR26899103_1", "846b7a6a236ee183caed1b8b4b35dda3"),
        "R1": ("SRR268/001/SRR26899101/SRR26899101_1", "41422350e9318ea5c5cb338530c3c3ea"),
        "R2": ("SRR268/001/SRR26899101/SRR26899101_2", "c72d248ab99979cd5dd8348febda3bdc")}),
    "mtb": (4_400_000, "GCA_045345655.1", {
        "long": ("SRR283/049/SRR28370649/SRR28370649_1", "99287c64fc51b46c5f3f1f1ea557c347"),
        "R1": ("SRR283/098/SRR28370698/SRR28370698_1", "38363f864eaad23da38550016d3b83f0"),
        "R2": ("SRR283/098/SRR28370698/SRR28370698_2", "2fac9a6d1c3d9d94b21bd2bde8255fee")}),
}
MODES = {"illumina": ("R1", "R2"), "nanopore": ("long",), "hybrid": ("R1", "R2", "long")}


def download(url, path, md5=None):
    if path.exists():
        return
    print("downloading", path.name, flush=True)
    for _ in range(5):  # ENA drops connections now and then
        try:
            with urllib.request.urlopen(url, timeout=120) as source, open(f"{path}.part", "wb") as out:
                shutil.copyfileobj(source, out)
            with open(f"{path}.part", "rb") as handle:
                if md5 in (None, hashlib.file_digest(handle, "md5").hexdigest()):
                    os.replace(f"{path}.part", path)
                    return
        except OSError as error:
            print(" ", error)
    sys.exit(f"{url} could not be downloaded intact.")


def finished_genome(folder, name, accession):
    path = folder / "genomes" / f"{name}.fna"
    if not path.exists():
        archive = folder / "genomes" / f"{name}.zip"
        download(NCBI.format(accession), archive)
        with zipfile.ZipFile(archive) as z:
            path.write_bytes(z.read(next(n for n in z.namelist() if n.endswith(".fna"))))
    return path


def alleles(database, isolate):
    found = {}
    with sqlite3.connect(database) as con:
        for gene, sequence in con.execute("SELECT gene, seqid FROM mlst WHERE souche = ?", (isolate,)):
            found.setdefault(gene, set()).add(sequence)
    return found


def compare(folder, name, genomes):
    scheme = folder / "schemes" / f"{name}.db"
    if not scheme.exists():
        print(f"{name}: no {scheme}, so nothing is typed")
        return
    database = folder / f"typed_{name}.db"
    shutil.copy(scheme, database)
    for isolate, fasta in genomes.items():
        # Thresholds: CG_IDENTITY_DEFAULT and CG_COVERAGE_DEFAULT of app/logic/pymlst.R.
        subprocess.run(["wgMLST", "add", database, fasta, "--strain", isolate, "--identity", "0.95",
                        "--coverage", "0.9"], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    truth = alleles(database, "finished")
    for isolate in list(genomes)[1:]:
        ours = alleles(database, isolate)
        different = sum(ours[g] != truth[g] for g in truth if g in ours)
        print(f"{isolate}: {len(truth)} loci in the finished genome, {different} different, "
              f"{len(truth.keys() - ours.keys())} missing, {len(ours.keys() - truth.keys())} extra", flush=True)


def main(folder, *names):
    folder = Path(folder).resolve()
    for sub in ("reads", "genomes", "schemes", "assemblies"):
        (folder / sub).mkdir(parents=True, exist_ok=True)
    for name in names or ISOLATES:
        size, accession, files = ISOLATES[name]
        paths = {k: folder / "reads" / f"{name}_{k}.fastq.gz" for k in files}
        for kind, (path, md5) in files.items():
            download(f"{ENA}{path}.fastq.gz", paths[kind], md5)
        job = folder / f"job_{name}.json"
        job.write_text(json.dumps({
            "out": str(folder / "assemblies"), "genome_size": size,
            "isolates": [{"isolate": f"{name}_{mode}", **{
                key: [str(paths[kind])] for key, kind in (("r1", "R1"), ("r2", "R2"), ("long", "long")) if kind in kinds
            }} for mode, kinds in MODES.items()],
        }))
        with open(folder / f"job_{name}.log", "w") as log:
            subprocess.run([sys.executable, "-I", RUNNER, job], stdout=log, check=True)
        genomes = {"finished": finished_genome(folder, name, accession)}
        for mode in MODES:
            fasta = folder / "assemblies" / f"{name}_{mode}.fasta"
            if not fasta.exists():
                print(f"{name}_{mode}: not assembled, see job_{name}.log")
                continue
            made = json.loads(fasta.with_suffix(".assembly.json").read_text())
            print(f"{name}_{mode}: {made['elapsed_seconds']} s, {json.dumps(made['qc'])} {made['warnings']}")
            genomes[f"{name}_{mode}"] = fasta
        compare(folder, name, genomes)


if __name__ == "__main__":
    if len(sys.argv) < 2 or not set(sys.argv[2:]) <= ISOLATES.keys():
        sys.exit(__doc__)
    main(*sys.argv[1:])
