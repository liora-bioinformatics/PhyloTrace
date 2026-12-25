#!/usr/bin/env python3
"""Build app/logic/data/assembly_qc.csv: what an assembly of each species in the
scheme catalogue should look like.

    python dev/build_assembly_qc.py <thresholds.csv> <species_genome_size.txt.gz>

Sources (both compatible with GPL-3, download them before running):
  QualiBact thresholds, GPL-3.0-or-later, https://gitlab.com/cgps/tools/qualibact
      thresholds.csv, commit 4d1a80a5 (2026-10-30). Limits are the 0.5th / 99.5th
      percentiles of the AllTheBacteria assemblies of a species.
  NCBI species_genome_size.txt.gz, public domain,
      https://ftp.ncbi.nlm.nih.gov/genomes/ASSEMBLY_REPORTS/
      Genome size only; used where QualiBact has no such species.

Only the FINAL limits are used: the WARN ones also flag assemblies for being
*better* than usual, which every closed Nanopore genome is.
"""

import csv
import gzip
import json
import sys
import time
import urllib.parse
import urllib.request

INDEX = "app/logic/data/scheme_index.csv"
SPECIES = "app/logic/data/species_metadata.json"
OUT = "app/logic/data/assembly_qc.csv"
FIELDS = ["species", "size_min", "size_max", "gc_min", "gc_max", "n50_min", "contigs_max", "source"]

# QualiBact follows GTDB, which keeps or moved these names.
ALIASES = {
    "Clostridioides difficile": "Clostridium difficile",
    "Lactobacillus salivarius": "Ligilactobacillus salivarius",
    "Mycobacterium chimaera": "Mycobacterium intracellulare",
    "Mycobacteroides abscessus": "Mycobacterium abscessus",
    "Mycoplasma pneumoniae": "Mycoplasmoides pneumoniae",
    "Mycoplasma genitalium": "Mycoplasmoides genitalium",
    "Mycoplasma bovis": "Mycoplasmopsis bovis",
    "Streptococcus zooepidemicus": "Streptococcus equi",
}
RANK = {"qualibact-v1.1": 0, "qualibact-v1.0": 1}  # the REFSEQ sets hold complete genomes only


def qualibact(path):
    best = {}
    with open(path, encoding="utf-8") as handle:
        for r in csv.DictReader(handle):
            if r["scheme"] in RANK:
                key = (r["species"], r["metric"])
                if key not in best or RANK[r["scheme"]] < RANK[best[key]["scheme"]]:
                    best[key] = r
    number = lambda x: float(x) if x not in ("", "NA", None) else None
    out = {}
    for (species, metric), r in best.items():
        out.setdefault(species, {})[metric] = (number(r["FINAL_lower"]), number(r["FINAL_upper"]))
    return out


def widest(rows):
    """The range that no member of a complex or genus falls out of."""
    def end(metric, side, pick):
        values = [r[metric][side] if metric in r else None for r in rows]
        return None if None in values else pick(values)
    return {
        "size_min": end("Genome_Size", 0, min), "size_max": end("Genome_Size", 1, max),
        "gc_min": end("GC_Content", 0, min), "gc_max": end("GC_Content", 1, max),
        "n50_min": end("N50", 0, min), "contigs_max": end("no_of_contigs", 1, max),
    }


def taxid(name):
    url = "https://api.ncbi.nlm.nih.gov/datasets/v2/taxonomy/taxon/" + urllib.parse.quote(name)
    with urllib.request.urlopen(url, timeout=30) as response:
        nodes = json.load(response).get("taxonomy_nodes", [])
    time.sleep(0.4)
    return nodes[0].get("taxonomy", {}).get("tax_id") if nodes else None


def species_taxids(genus):
    """Taxonomy ids of the named species of a genus."""
    url = "https://api.ncbi.nlm.nih.gov/datasets/v2/taxonomy/taxon/" + {"Proteus": "583"}.get(genus, genus)  # name used twice
    ids, page = [], ""
    while page is not None:
        query = "/dataset_report?children=true&ranks=SPECIES&page_size=1000" + (f"&page_token={urllib.parse.quote(page)}" if page else "")
        with urllib.request.urlopen(url + query, timeout=60) as response:
            reply = json.load(response)
        for t in (r["taxonomy"] for r in reply.get("reports", [])):
            name = t["current_scientific_name"]["name"]
            if t.get("rank") == "SPECIES" and name.startswith(genus + " ") and " sp. " not in name:
                ids.append(t["tax_id"])
        page = reply.get("next_page_token")
        time.sleep(0.4)
    return ids


def main(thresholds, sizes):
    limits = qualibact(thresholds)
    with gzip.open(sizes, "rt") as handle:
        ncbi = {int(f[0]): (float(f[1]), float(f[2])) for f in (line.split("\t") for line in handle if line[0] != "#")}
    with open(SPECIES, encoding="utf-8") as handle:
        taxids = {r["query_name"]: r["ncbi_taxid"] for r in json.load(handle) if r.get("ncbi_taxid")}
    with open(INDEX, encoding="utf-8") as handle:
        names = sorted({r["species"] for r in csv.DictReader(handle) if r["species"]})

    rows, missing = [], []
    for name in names:
        genus, _, rest = name.partition(" ")
        if rest in ("", "spp"):
            members = [s for s in limits if s.split()[0] == genus]
        else:
            members = [ALIASES.get(m, m) for m in (f"{genus} {part}" for part in rest.split("/"))]
            members = [m for m in members if m in limits]
        # One species does not speak for its genus: Bordetella is not B. pertussis.
        # (NCBI files Ochrobactrum under Brucella, so that one stays.)
        if rest in ("", "spp") and len(members) == 1 and genus != "Brucella":
            range_ = [ncbi[t] for t in species_taxids(genus) if t in ncbi]
            if range_:
                rows.append({"species": name, "size_min": min(a for a, _ in range_),
                             "size_max": max(b for _, b in range_), "source": "NCBI"})
                continue
        if members:
            rows.append({"species": name, **widest([limits[m] for m in members]), "source": "QualiBact"})
            continue
        if rest in ("", "spp"):
            missing.append(name)
            continue
        size = ncbi.get(taxids.get(name) or taxid(f"{genus} {rest.split('/')[0]}"))
        if size:
            rows.append({"species": name, "size_min": size[0], "size_max": size[1], "source": "NCBI"})
        else:
            missing.append(name)

    with open(OUT, "w", encoding="utf-8", newline="") as handle:
        writer = csv.DictWriter(handle, FIELDS, lineterminator="\n")
        writer.writeheader()
        for r in rows:
            writer.writerow({k: (f"{v:g}" if isinstance(v, float) and v < 1000 else int(v) if isinstance(v, float) else v)
                             for k, v in r.items()})
    print(len(rows), "species written; without limits:", ", ".join(missing))


if __name__ == "__main__":
    main(*sys.argv[1:3])
