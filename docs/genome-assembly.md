# From raw reads to typed genomes

Why PhyloTrace assembles bacterial genomes the way it does: what the evidence says, what was chosen, what was measured, and what it cannot do. How to use it is in the [README](../README.md#from-raw-reads-to-genomes). Literature and tool versions as of December 2026.

## In short

- **FASTQ files are the start, a FASTA file the result.** A sequencer writes FASTQ: millions of short or long pieces (reads) in random order. Assembly joins them into the genome, a FASTA file, and that is what cgMLST, MLST and AMR typing need.
- **No assembly setting depends on the species.** Only two things do: the expected genome size, and the limits the finished assembly is compared with. PhyloTrace takes both from the chosen scheme.
- **Illumina reads are the safe choice for outbreak decisions in most species.** *M. tuberculosis* was the exception in our test. Nanopore reads alone come close with current chemistry and basecalling, but individual strains can carry false alleles. Both together give the best genome.
- **No workflow engine.** One script does what Nextflow would be needed for here, and checks file contents where Nextflow by default checks path, date and size.
- **Medaka and Dorado are not included.** Their licence allows research use only and cannot be combined with the GPL.

## The pipeline

| Step | Illumina | Nanopore | Both |
|---|---|---|---|
| Clean reads | fastp | fastplong: at least 1 kb and Q10 | both |
| Limit depth | random pairs to 100× | best reads to 100× | both |
| Assemble | SPAdes `--isolate` | Flye `--nano-hq` | Flye |
| Set start of circles | – | Dnaapler | Dnaapler |
| Correct | – | – | Polypolish, then Pypolca |
| Check against the reads | minimap2, samtools | minimap2, samtools | minimap2, samtools |

Next to every `<isolate>.fasta` a `<isolate>.assembly.json` records the SHA-256 of every read file and of the assembly, tool versions, commands, settings, quality figures and warnings. PhyloTrace stores it with the isolate in the database, without file names.

## Are there species-specific settings?

No. The source code of six established pipelines was read for this: Shovill, Bactopia, TheiaProk, CDC PHoeNIx, BfR AQUAMIS and nf-core/bacass. None changes an assembler option by species. Bactopia's *S. aureus* variant differs from the general one in its genome size of 2.8 Mb, a label, a path and an unrelated typing switch.

What the settings do depend on is the kind of read, its length and its depth.

Two things around the assembly are species-specific:

- **Expected genome size.** It turns the amount of sequence into depth, and so decides how many reads are kept and whether there are enough.
- **Quality limits.** 5 Mb is normal for *E. coli* and impossible for *C. jejuni*. PhyloTrace ships limits for 192 species and genera of its scheme list: 126 from [QualiBact](https://www.qc.watch) (GPL-3.0-or-later), 66 from NCBI's genome size table (public domain, size only). QualiBact's limits on contig count and N50 come from Illumina assemblies and are applied to those only.

Nanopore errors look species-specific but are not. They follow the DNA modifications of the individual strain and the basecalling model [5, 6, 7]. A species switch would not fix them.

## Illumina

**Assembler.** In a ring trial with 130 to 143 data sets per species, SPAdes and SKESA gave equivalent cgMLST results for *E. coli*, *L. monocytogenes* and *S. enterica* [1]. Another study found that profiles can vary with the assembler, and that SPAdes with default settings left genomes in more pieces than Shovill and Unicycler [2]. SPAdes was still chosen because it is maintained, and because repeated runs gave identical profiles where repeated Shovill runs did not [2]. The [measurements](#typing) below show how it does in PhyloTrace. `--isolate` is what its authors recommend for isolates. Shovill needs an outdated SPAdes and two Java tools.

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

Flye makes the fewest wrong bases of the single assemblers, which is what typing depends on. Its weakness is small plasmids, which it can lose together with the resistance genes on them. PhyloTrace therefore records how much of the sequence fits nowhere in the assembly, and warns above 5 %. A single small plasmid can stay below that. Autocycler solves this by comparing many assemblies, at about ten times the time and several times the memory: a sensible later option, not a default for a laptop.

**Which reads to keep.** The best 100× by mean quality. In [one test](https://rrwick.github.io/2026/02/05/read_qc_testing.html) this left a median of 19 errors against 143.5 for a random choice. Preferring long reads would thin out small plasmids.

**Is Nanopore alone good enough for cgMLST?** Mostly. Compared with a hybrid reference, 80 multidrug-resistant isolates gave [4]:

| Reads and processing | Isolates with any false allele | Most in one isolate |
|---|---|---|
| SUP v5.0, Flye only | 20 of 80 | 10 |
| SUP v5.0, Flye, Medaka (bacterial model) | 3 of 80 | 1 |
| SUP v5.0, Flye, strand conflicts masked | 4 of 80 | 1 |
| SUP v4.3, Flye only | 37 of 80 | 98 |

Medaka cannot be included (see [Licences](#licences)). Masking replaces bases with N where the two strands disagree, as modified bases are misread on one strand only. The study used the commercial masker of SeqSphere+. PhyloTrace had its own version of this principle and dropped it again, because it did more harm than good; see the [measurements](#why-doubtful-bases-are-not-masked).

Some strains stay difficult even with SUP v5: five *N. meningitidis* isolates had more than 30 false alleles [5], and one *P. aeruginosa* isolate kept 27 in every Nanopore-only pipeline tested [6]. For *N. meningitidis* a library kit with PCR, which removes the DNA modifications, brought this down to at most one [5]. PhyloTrace warns about R9 flow cells and about basecalling models other than SUP v5 or later.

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
| fastp, fastplong, minimap2, samtools, Dnaapler, Pypolca and its freebayes | MIT |
| pigz | Zlib |
| Flye | BSD-3-Clause |
| SPAdes | GPL-2.0-only |
| bwa, Polypolish | GPL-3.0 |
| **Medaka, Dorado and their models** | **Oxford Nanopore Public License 2.0: not included** |

- **SPAdes** may be used by and shipped next to PhyloTrace as a separate program. Its code may not be copied into PhyloTrace. Whoever hands out a bundle containing it must also offer its source code.
- **Medaka and Dorado** may be used for "Research Purposes" with Nanopore data only, and explicitly not combined with GPL software. Routine surveillance, and any paid service, is not clearly covered. A lab with permission from Oxford Nanopore can polish its assemblies itself and load the FASTA files into PhyloTrace.
- **rMLST** data, which some contamination checks need, is restricted to non-commercial use and is not used.

This is a reading of the licence texts, not legal advice.

## Measurements

Five public isolates with known finished genomes [10] were assembled and typed as PhyloTrace does it, and compared locus by locus with the finished genome. `dev/assembly_benchmark.py` repeats this.

### Typing

Loci that differ from the finished genome or are missing (different / missing):

| Isolate | Loci | Illumina | Nanopore | Both |
|---|---|---|---|---|
| *S. aureus* | 1829 | 0 / 0 | 0 / 0 | 0 / 0 |
| *L. monocytogenes* | 1700 | 0 / 0 | 0 / 0 | 0 / 0 |
| *K. pneumoniae* | 2342 | 0 / 3 | 0 / 0 | 0 / 0 |
| *E. coli* | 2398 | 0 / 0 | **18 / 19** | 0 / 0 |
| *M. tuberculosis* | 2889 | **6 / 18** | 0 / 2 | 0 / 0 |

Bases of the chromosome that differ from the finished one:

| | Length | Nanopore | Both |
|---|---|---|---|
| *S. aureus* | 3,049,603 | 3 | 0 |
| *L. monocytogenes* | 2,944,530 | 7 | 0 |
| *K. pneumoniae* | 5,399,985 | 4 | 0 |
| *E. coli* | 5,132,220 | 205 | 2 |
| *M. tuberculosis* | 4,405,449 | 8 | 3 |

- ***E. coli* from Nanopore reads alone is not usable for outbreak decisions here.** Most of its errors sit at one sequence motif (GGTTTC), and the reads were basecalled with an old model (SUP v3.5.1). *L. monocytogenes* came from the same model without any false allele, so the model alone does not decide it.
- ***M. tuberculosis* from Illumina reads alone** had 6 false and 18 missing alleles, more than from Nanopore reads. It stays in 223 pieces, as short reads cannot bridge its many repeats.
- **How far this carries:** five isolates show that the pipeline works, not how often it fails. The finished genomes come from the same strains and partly from the same reads, so an error shared by all methods might not show. None of the Nanopore data was basecalled with SUP v5, the model recommended today.

### Resistance and virulence genes

AMRFinderPlus 3.12.8 (database 2024-07-22.1) finds 149 genes in the five finished genomes, 51 of them resistance genes. In the assemblies:

| Reads | Genes missed | What was missed |
|---|---|---|
| Illumina | 2 | *K. pneumoniae*: *blaSHV-11* and *blaSHV-12* are nearly the same and were merged into one unspecified *blaSHV* |
| Nanopore | 1 | *E. coli*: the virulence gene *papC* |
| Both | 0 | |

Copy numbers are less certain: Illumina assemblies show repeated genes once, and a plasmid assembled at double length shows its genes twice.

### Repeatability

Repeated runs gave files identical to the last byte: all five isolates from Illumina reads, *E. coli* and *L. monocytogenes* from Nanopore reads, *L. monocytogenes* from both. *S. aureus*, the only isolate tested this way, also gave the same result with 4 and 8 threads; PhyloTrace always uses 8.

Flye does not do this by default. Two default runs on the same *K. pneumoniae* reads gave two different genomes, one with a plasmid of 13.8 kb and one with the same plasmid at double length. PhyloTrace therefore uses `--deterministic`, which makes one step of Flye run on a single core and take longer.

### Time, memory and disk

Two isolates side by side on a computer with 12 processor cores, 15 GB of memory for the tools:

| | Minutes per isolate |
|---|---|
| Illumina | 6 to 18 |
| Nanopore | 11 to 27 |
| Both | 15 to 34 |

All tools together used at most 9.6 GB of memory. One isolate needed up to 12.3 GB of disk space while it ran.

### Mixed samples

PhyloTrace counts the places where a second base is supported by at least 10 % of the reads on both strands, and warns above 1 per 10,000 bases. To test the limit, simulated reads of a second *S. aureus* strain were added to real Illumina reads:

| Share of the second strain | Distant strain (ST8) | Close strain (ST239) |
|---|---|---|
| none | 0.5 | 0.5 |
| 5 % | 2.9 | **0.8, missed** |
| 10 % | 10.4 | 1.5 |
| 20 % | 25.3 | 3.2 |
| 35 % | 29.8 | 4.3 |
| 50 % | 31.1 | 4.7 |

The five clean isolates had 0.2 to 0.96 with Illumina and 0 to 0.7 with Nanopore reads. *M. tuberculosis* is the 0.96: its repeats bring it close to the limit, so a warning barely above 1 for this species does not prove a mixture.

**No warning is no proof of a pure sample.** Even the close strain differs at more than 1,000 places and was missed at 5 %. Two strains that differ at fewer than about 150 places, such as those of one outbreak, are not found at any share.

### Why doubtful bases are not masked

A first version replaced a base with N where the two strands of the Nanopore reads disagreed. Loci that differ from the finished genome:

| Isolate | With masking | Without |
|---|---|---|
| *S. aureus* | 11 | 0 |
| *L. monocytogenes* | 0 | 0 |
| *K. pneumoniae* | 57 | 0 |
| *E. coli* | 94 | 18 |
| *M. tuberculosis* | 6 | 0 |

In *K. pneumoniae* and *E. coli*, Flye was right in 451 of the 478 disputed places that could be judged, and no rule on the strand counts told the rest apart. pyMLST in addition stores a gene containing N as a new allele, so every typed gene with a masked base became a false difference. (Typing has since been changed to leave such genes out, whatever the genome's origin. Masking would now cost genes instead of adding false differences.)

### Small plasmids

Chromosomes came out complete and circular in all five isolates. Plasmids did not always, and adding Illumina reads does not change that:

- Two small plasmids were assembled at double length (*K. pneumoniae*, 13.8 kb; *S. aureus*, 3.0 kb).
- *E. coli*'s plasmids of 3.2 and 1.9 kb were merged into one false piece, and only part of the smaller one is in it.
- Two large plasmids came out 2 to 4 % short (*E. coli*, 48 kb; *K. pneumoniae*, 207 kb).
- Three assemblies hold small extra pieces that are no separate sequence in the finished genome (*L. monocytogenes* 5.8 kb, *K. pneumoniae* 14.3 kb, *E. coli* 3.4 and 3.1 kb).

No gene was lost through this here, but only one of the genes lies on a plasmid below 20 kb. The size and number of plasmids should not be read from the assembly.

## What a lab still needs other tools for

- **Basecalling** of raw Nanopore signal. MinKNOW does it on the sequencer, and its licence keeps it out of PhyloTrace. The SUP model should be selected.
- **Serotype and capsule typing**, such as for *Salmonella*, *E. coli*, *Klebsiella* or pneumococci.
- **SNP comparison** within a cluster, where cgMLST does not resolve far enough.
- **Species identification without a scheme.** Size and GC content reveal a wrong species in most cases, but do not name it.
- **Complete plasmids**, see [above](#small-plasmids).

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
10. Hall et al., 2024. [doi:10.7554/eLife.98300](https://doi.org/10.7554/eLife.98300)
