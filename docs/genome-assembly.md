# From raw reads to typed genomes

Why PhyloTrace assembles bacterial genomes the way it does: what the evidence says, what was chosen, what was measured, and what it cannot do. How to use it is in the [README](../README.md#from-raw-reads-to-genomes). Literature and tool versions as of December 2026.

## In short

- **FASTQ files are the start, a FASTA file the result.** A sequencer writes FASTQ: millions of short or long pieces (reads) in random order. Assembly joins them into the genome, a FASTA file, and that is what cgMLST, MLST and AMR typing need.
- **No assembly setting depends on the species.** Only two things do: the expected genome size, and the limits the finished assembly is compared with. PhyloTrace takes both from the chosen scheme.
- **Illumina reads are the safe choice for outbreak decisions.** Nanopore reads alone come close with current chemistry and basecalling, but individual strains can carry false alleles. Both together give the best genome.
- **No workflow engine.** One script does what Nextflow would be needed for here, and checks file contents where Nextflow by default checks path, date and size.
- **Medaka and Dorado are not included.** Their licence allows research use only and cannot be combined with the GPL.

## The pipeline

| Step | Illumina | Nanopore | Both |
|---|---|---|---|
| Clean reads | fastp | fastplong: at least 1 kb and Q10 | both |
| Limit depth | random pairs to 100× | best reads to 100× | both |
| Assemble | SPAdes `--isolate` | Flye `--nano-hq` | Flye |
| Correct | – | – | Polypolish, then Pypolca |
| Set start of circles | – | Dnaapler | Dnaapler |
| Check against the reads | minimap2, samtools | the same, and doubtful bases become N | minimap2, samtools |

Next to every `<isolate>.fasta` a `<isolate>.assembly.json` records the SHA-256 of every read file and of the assembly, tool versions, commands, settings, quality figures and warnings. PhyloTrace stores it with the isolate in the database, without file names.

## Are there species-specific settings?

No. The source code of six established pipelines was read for this: Shovill, Bactopia, TheiaProk, CDC PHoeNIx, BfR AQUAMIS and nf-core/bacass. None changes an assembler option by species. Bactopia's *S. aureus* variant differs from the general one in its genome size of 2.8 Mb, a label, a path and an unrelated typing switch.

What the settings do depend on is the kind of read, its length and its depth.

Two things around the assembly are species-specific:

- **Expected genome size.** It turns the amount of sequence into depth, and so decides how many reads are kept and whether there are enough.
- **Quality limits.** 5 Mb is normal for *E. coli* and impossible for *C. jejuni*. PhyloTrace ships limits for 191 species: 135 from [QualiBact](https://www.qc.watch) (GPL-3.0-or-later), 56 from NCBI's genome size table (public domain, size only). QualiBact's limits on contig count and N50 come from Illumina assemblies and are applied to those only.

Nanopore errors look species-specific but are not. They follow the DNA modifications of the individual strain and the basecalling model [5, 6, 7]. A species switch would not fix them.

## Illumina

**Assembler.** The choice matters little for typing. In a ring trial with 130 to 143 data sets per species, SPAdes and SKESA gave equivalent cgMLST results for *E. coli*, *L. monocytogenes* and *S. enterica* [1]. SPAdes was chosen because it is maintained, and because repeated runs gave identical profiles where repeated Shovill runs did not [2]. `--isolate` is what its authors recommend for isolates. Shovill needs an outdated SPAdes and two Java tools.

**Depth.** This matters most. In simulated data for 11 species about 30 % of the loci were found at 25×, more than 90 % from 50×, and no more at 500× [3]. Too little depth can also give a wrong sequence type, not just a missing one. Another study recommends 75× [2]. PhyloTrace refuses below 20×, warns below 50× and uses at most 100×.

**Contamination.** 5 to 10 % of foreign reads were enough to change an outbreak cluster [3], and the usual assembly statistics often do not show it. This is why the reads are mapped back.

## Nanopore

**Assembler.** Figures from the raw tables of the [Autocycler benchmark, November 2026](https://github.com/rrwick/Autocycler-paper) (5 genomes, 30 runs, 50×, unpolished, 32 threads):

| Tool | Wrong bases, median (maximum) | Runs missing a replicon | Minutes, median | Peak memory |
|---|---|---|---|---|
| Autocycler-fast 0.8.1 | 3.5 (10) | 0 of 30 | 23 | 15.4 GB |
| **Flye 2.9.7** | 4 (64) | 17 of 30 | 2.4 | 2.2 GB |
| metaMDBG 1.4 | 20 (826) | 7 of 30 | 1.4 | 1.3 GB |
| hifiasm 0.25 | 20.5 (41,411) | 0 of 30 | 0.7 | 3.2 GB |
| Raven 1.8.3 | 953.5 (36,671) | 18 of 30 | 0.5 | 2.7 GB |

Flye makes the fewest wrong bases of the single assemblers, which is what typing depends on. Its weakness is small plasmids, which it can lose together with the resistance genes on them. PhyloTrace therefore reports the share of reads that fit nowhere in the assembly. Autocycler solves this by comparing many assemblies, at about ten times the time and several times the memory: a sensible later option, not a default for a laptop.

**Which reads to keep.** The best 100× by mean quality. In [one test](https://rrwick.github.io/2026/02/05/read_qc_testing.html) this left a median of 19 errors against 143.5 for a random choice. Preferring long reads would thin out small plasmids.

**Is Nanopore alone good enough for cgMLST?** Mostly. Compared with a hybrid reference, 80 multidrug-resistant isolates gave [4]:

| Reads and processing | Isolates with any false allele | Most in one isolate |
|---|---|---|
| SUP v5.0, Flye only | 20 of 80 | 10 |
| SUP v5.0, Flye, Medaka (bacterial model) | 3 of 80 | 1 |
| SUP v5.0, Flye, strand conflicts masked | 4 of 80 | 1 |
| SUP v4.3, Flye only | 37 of 80 | 98 |

Masking works because modified bases are misread on one strand only. Where the two strands disagree about a base, writing N makes the gene count as missing instead of as a new allele that does not exist. The study used the commercial masker of SeqSphere+. PhyloTrace has its own implementation of the published principle, so **the study's figures do not carry over to it**; see the measurements below.

Some strains stay difficult whatever is done: single *N. meningitidis* and *P. aeruginosa* isolates kept more than 30 and 27 false alleles [5, 6]. PhyloTrace warns about R9 flow cells and about basecalling models other than SUP v5 or later.

## Both kinds of reads

Assembling the long reads and correcting with the short ones is clearly better than the reverse: a median of 1 small error against 57.5 over 30 samples [8]. The correction follows the published advice by depth [9]: Polypolish in its careful mode below 25×, then Pypolca in its careful mode from 5×. Pilon is avoided, as it added up to 946 errors to a single genome [9].

## Why not Nextflow?

Nextflow is the standard for running many samples on clusters and in the cloud. PhyloTrace runs on one computer, with one installed set of tools and a chain without branches, so its main benefits would not be used.

| | Nextflow | PhyloTrace's script |
|---|---|---|
| Added size | about 205 MB, 44 packages, with Java | one Python file, standard library only |
| Recognises unchanged work by | path, date and size of files (contents are optional) | SHA-256 of the contents, tool versions, settings |
| Record of what was done | reports; data lineage still experimental | one manifest per isolate, stored with it |
| Several isolates at once | yes | yes, by cores and memory |
| One failed isolate stops the rest | configurable | no |
| Clusters and cloud | **yes** | no |

Snakemake is smaller (68 packages, about 15 MB) but brings the same mismatch, and by default judges files over 1 MB by date. The decision should be revisited when PhyloTrace is to send work to a cluster. The pipeline's steps would move over unchanged.

## Licences

PhyloTrace is GPL-3.0. The tools are separate programs that it starts and exchanges files with; they are installed alongside it and keep their own licences.

| Tool | Licence |
|---|---|
| fastp, fastplong, minimap2, samtools, Pypolca, Dnaapler | MIT |
| Flye | BSD-3-Clause |
| SPAdes | GPL-2.0-only |
| bwa, Polypolish | GPL-3.0 |
| **Medaka, Dorado and their models** | **Oxford Nanopore Public License 2.0: not included** |

- **SPAdes** may be used by and shipped next to PhyloTrace as a separate program. Its code may not be copied into PhyloTrace. Whoever hands out a bundle containing it must also offer its source code.
- **Medaka and Dorado** may be used for "Research Purposes" with Nanopore data only, and explicitly not combined with GPL software. Routine surveillance, and any paid service, is not clearly covered. A lab with permission from Oxford Nanopore can polish its assemblies itself and load the FASTA files into PhyloTrace.
- **rMLST** data, which some contamination checks need, is restricted to non-commercial use and is not used.

This is a reading of the licence texts, not legal advice.

## Measurements

MEASUREMENTS_PLACEHOLDER

## What a lab still needs other tools for

- **Basecalling** of raw Nanopore signal. MinKNOW does it on the sequencer, and its licence keeps it out of PhyloTrace. The SUP model should be selected.
- **Serotype and capsule typing**, such as for *Salmonella*, *E. coli*, *Klebsiella* or pneumococci.
- **SNP comparison** within a cluster, where cgMLST does not resolve far enough.
- **Species identification without a scheme.** Size and GC content reveal a wrong species in most cases, but do not name it.
- **Complete small plasmids** from Nanopore reads alone, see above.

## References

Bibliographic details according to PubMed, except 7 (preprint server and GitHub).

1. Ring trial of assembly and cgMLST, 2023. [doi:10.3389/fmicb.2023.1253362](https://doi.org/10.3389/fmicb.2023.1253362)
2. Merda et al., 2024. [doi:10.1186/s12864-024-10982-z](https://doi.org/10.1186/s12864-024-10982-z)
3. BacWORK, 2026. [doi:10.1093/bioadv/vbag130](https://doi.org/10.1093/bioadv/vbag130)
4. cgMLST from Nanopore reads, 80 multidrug-resistant isolates. [doi:10.1128/jcm.00369-25](https://doi.org/10.1128/jcm.00369-25)
5. *N. meningitidis* from Nanopore reads. [doi:10.1128/jcm.00410-25](https://doi.org/10.1128/jcm.00410-25)
6. *P. aeruginosa* from Nanopore reads. [doi:10.1128/jcm.00664-25](https://doi.org/10.1128/jcm.00664-25)
7. Strains with phosphorothioate DNA: [doi:10.64898/2026.03.20.713089](https://doi.org/10.64898/2026.03.20.713089) (preprint) and [Dorado issue 1599](https://github.com/nanoporetech/dorado/issues/1599)
8. Hybracter, 2024. [doi:10.1099/mgen.0.001244](https://doi.org/10.1099/mgen.0.001244)
9. Bouras et al., 2024. [doi:10.1099/mgen.0.001254](https://doi.org/10.1099/mgen.0.001254)
