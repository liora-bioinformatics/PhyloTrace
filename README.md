<img src="app/static/images/PhyloTrace_bw.png#gh-light-mode-only" width="70%"/>
<img src="app/static/images/PhyloTrace.png#gh-dark-mode-only" width="70%"/>

[![Status](https://img.shields.io/badge/Status-Beta-659DA3)](https://github.com/liora-bioinformatics/PhyloTrace/releases)
[![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.10996423-659DA3)](https://doi.org/10.5281/zenodo.10996423)
[![License: GPLv3](https://img.shields.io/badge/License-GPLv3-659DA3)](https://www.gnu.org/licenses/gpl-3.0)
[![Release](https://img.shields.io/github/v/release/liora-bioinformatics/PhyloTrace?label=Release&color=659DA3)](https://github.com/liora-bioinformatics/PhyloTrace/releases)
![Linux](https://img.shields.io/badge/Linux-FCC624?style=flat&logo=linux&logoColor=black)
![Windows](https://img.shields.io/badge/Windows-0078D4?style=flat&logo=windows&logoColor=white)

PhyloTrace is the next-generation platform for decentralized bacterial pathogen monitoring and
epidemiological surveillance. It is an open-source desktop application with a graphical interface
and team collaboration features, built around core-genome multilocus sequence typing (cgMLST) and
antimicrobial-resistance screening — all from one local, portable database under your full control.

*For research use only. PhyloTrace is not a medical device and is not intended for use in
diagnostic procedures, for guiding treatment decisions, or for the management of individual
patients.*

[liora-bioinformatics.com/phylotrace](https://liora-bioinformatics.com/phylotrace) \|
[info@liora-bioinformatics.com](mailto:info@liora-bioinformatics.com?subject=%5BGitHub%5D%20PhyloTrace)

<br>

<img src="app/static/images/partners_logo_round.svg" width="100%"/>

<sup><sup>Developed in collaboration with Hochschule Furtwangen University (HFU) and Medical
University of Graz (MUG). Featured on ShinyConf 2024 and R/Medicine 2024.</sup></sup>

<br>

## Features

### From Raw Reads to Genomes

No assemblies yet? Pick the folder with your sequencer's FASTQ files: Illumina pairs, Oxford Nanopore
reads (R10.4.1), or both for the same isolate. PhyloTrace finds the isolates, trims and assembles
their reads, warns about thin, mixed or unusual samples, and types the genomes right away. Every
genome comes with a record of its reads' checksums, the tools and their versions, and the same reads
always give the same genome.

| Reads | Assembly |
|---|---|
| Illumina | fastp, SPAdes |
| Nanopore | fastplong, Flye, Dnaapler |
| Both | as Nanopore, then corrected with Polypolish and Pypolca |

Nanopore reads need basecalling with a super-accuracy (SUP) model of version 5 or later for cgMLST.
Plan for at least 50x depth. PhyloTrace assembles several isolates at a time where the computer allows,
one for every 4 processor cores and 7.5 GB of memory (on Windows, of the memory WSL may use). Each needs
up to 15 GB of free disk space while it runs.

### Core-Genome Multilocus Sequence Typing (cgMLST and MLST)

High-resolution strain typing using standardized cgMLST and classical MLST schemes. PhyloTrace's
built-in index lists over 300 published schemes for about 200 species and species groups from five
providers (cgMLST.org, PubMLST, Institut Pasteur BIGSdb, EnteroBase and Chewie-NS), each with a
link to the provider and a download guide. Bring the scheme files you downloaded from your provider,
or your own scheme: PhyloTrace validates them and stores the scheme inside the database. It never
downloads schemes itself, so each provider's terms of use apply to the files you import.

<img src="docs/readme/typing-run.png" width="100%"/>

### Resistance, Virulence and Point Mutation Screening

Screen genomic assemblies against curated resistance gene databases, virulence factor registries,
and point mutation panels to detect antimicrobial resistance mechanisms immediately.

<img src="docs/readme/amr-heatmap.png" width="100%"/>

### Integrated Database Management

A local database for scalable isolate storage, indexing and curation — a simple interface for
browsing, editing and managing entries without reliance on external utilities.

<img src="docs/readme/database-browser.png" width="100%"/>

### Collaborative Data Import and Export

Exchange data seamlessly between partner labs. Choose exactly which data to share — including
privacy-sensitive details. PhyloTrace runs locally; your data leaves your computer only when you
share it or use optional online features such as the map's place lookup.

<img src="docs/readme/import.png" width="100%"/>

### Network and Phylogenetic Tree Graphs

Track transmission patterns and population dynamics with interactive minimum spanning trees (MST)
and hierarchical trees (Neighbour-Joining, UPGMA) — fully customizable layouts, clustering and
variable mapping.

<p>
<img src="docs/readme/mst.png" width="49%"/>
<img src="docs/readme/tree.png" width="49%"/>
</p>

### Spatial and Temporal Mapping

Track transmission events in geographic and temporal context. Interactive, time-resolved map
overlays and epidemic curves help uncover patterns that might otherwise remain hidden in
spreadsheets.

<p>
<img src="docs/readme/map.png" width="49%"/>
<img src="docs/readme/epi-curve.png" width="49%"/>
</p>

### Support for Custom Data Annotation

Declare custom metadata of any kind — clinical, environmental, numerical or otherwise — to
dynamically group and enrich analyses with important context. Custom variables can be added to
every visualization.

<img src="docs/readme/custom-variables.png" width="100%"/>

### Dashboard for Reproducible Analyses

Manage and group routine surveillance or retrospective analyses. Every saved plot records the
state of the data it was drawn from and shows when that data has changed. Finalize an analysis to
lock it, or export it together with the data of its isolates to archive or share it.

<img src="docs/readme/analysis-dashboard.png" width="100%"/>

<br>

## Installation

PhyloTrace runs on Linux and Windows.

**Windows:** download the Windows binaries from
[liora-bioinformatics.com/phylotrace](https://liora-bioinformatics.com/phylotrace) and install them.

**Linux:** clone the repository and run the installer:

```bash
git clone https://github.com/liora-bioinformatics/PhyloTrace
cd PhyloTrace
bash install_phylotrace.sh
```

If conda isn't already installed, the script installs Miniconda for you and will prompt you
to accept the license and confirm a few setup choices — answer those yes/no prompts to
continue.

Once installation finishes, launch PhyloTrace from your applications menu, or from the
terminal with:

```bash
bash run_phylotrace.sh
```

## Support & Services

PhyloTrace stays free and open source. Alongside it we offer an optional open-source
service-and-support model for labs and institutions that want more — installation and deployment
help, staff training, priority bug fixing, custom scheme integration, and commissioned feature work.
Get in touch at
[info@liora-bioinformatics.com](mailto:info@liora-bioinformatics.com?subject=PhyloTrace%20support%20enquiry).

## Citation

If you use PhyloTrace for your paper or publication, cite us with

*Freisleben, M. & Paskali, F. (2024). PhyloTrace. Zenodo. DOI: 10.5281/zenodo.10996423.*

```
@software{Freisleben_Paskali_2024,
  author       = {Freisleben, Marian and Paskali, Filip},
  title        = {PhyloTrace},
  year         = {2024},
  publisher    = {Zenodo},
  doi          = {10.5281/zenodo.10996423},
  url          = {https://doi.org/10.5281/zenodo.10996423}
}
```

## License

PhyloTrace is licensed under the
[GNU General Public License v3.0](https://www.gnu.org/licenses/gpl-3.0) — see [LICENSE](LICENSE).
