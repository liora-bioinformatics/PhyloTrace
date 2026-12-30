# AMR fixtures

From NCBI AMRFinderPlus (public domain, https://github.com/ncbi/amr):

- `amrfinder-4.2.7-test_dna.tsv`: `amrfinder -n test_dna.fa -O Escherichia
  --plus --print_node` over upstream's nucleotide test genome, with
  AMRFinderPlus 4.2.7 and database 2026-10-29.1. Identical to upstream's
  `test_dna.expected` for that release.

It is here because 4.x renamed several of the columns 3.x wrote, and a
hand-written header cannot show that the renaming was caught: the parse has to
be read against output the tool really produced.
