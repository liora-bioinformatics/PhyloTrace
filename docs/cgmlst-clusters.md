# cgMLST clusters and their names

Why PhyloTrace names clusters the way it does, what the name promises, and what
it cannot promise. Written for PHYL-142 (cluster as a variable) and PHYL-163
(standardised nomenclature).

## The short version

A cluster is the set of isolates joined by single linkage at an allelic
distance. **Membership is already portable**: single linkage at threshold *t* is
exactly the connected components of the graph of pairs at distance ≤ *t*, so it
is a pure function of (isolate set, distance, threshold). There is no merge
order, no tie-breaking, no dendrogram. Two laboratories holding the same
isolates, typed with the same scheme, get the same grouping.

**Names are the hard part**, and there is an impossibility at the centre of it:

> A name that is a function of the member set alone cannot be both
> laboratory-independent and unchanged when the cluster grows.

If the name depends only on who is in the cluster, then adding a member may
change it; if it must never change as members arrive, it cannot be derived from
the members, and something outside the data has to issue it. Every published
system resolves this by picking a side, and so does PhyloTrace: it stores
**two** values per cluster.

| | What it is | Stable when the cluster grows | Reproducible in another lab |
|---|---|---|---|
| **Label** (`PT-0007`) | issued once per database *and distance*, inherited on growth and merge | yes | no |
| **Anchor** (`3f9a2b71c4d8e057`) | the smallest allele-profile hash among the members | no | yes |

The label is what you call the cluster in your own line lists over the months
an investigation runs. The anchor is what you put in an email to another
laboratory, because they can compute it from their own copy of the same
genomes without asking anyone's permission.

## Why not a real CT, HC or LIN code

Because none of them can be minted offline, and PhyloTrace never contacts a
provider at runtime.

- **BIGSdb-Pasteur LIN codes.** "Codes are only attributed in the source
  database, BIGSdb-Pasteur, which is the sole authority for definitions."
  Assignment is sequential and input-order dependent: a new profile takes the
  prefix of the nearest already-encoded profile up to the pivot bin, then
  `max + 1` in that bin. Pasteur orders each batch along a minimum spanning
  tree to make one batch deterministic; two laboratories encoding the same
  genomes in a different order still get different codes.
- **EnteroBase HierCC.** A cluster is named by the smallest cgST id among its
  members — but cgST ids are issued by EnteroBase in arrival order, so the name
  only means something inside EnteroBase's id space. Production mode never
  merges two existing clusters, so the stored codes drift away from a fresh
  single-linkage run on the same data.
- **Ridom cgMLST complex types.** A static founder per CT and "lowest CT number
  wins" on ties, both server-side; Ridom's own documentation shows submission
  order deciding whether three samples become one CT or two. Public sample
  submission to cgmlst.org was withdrawn in September 2023.

A note on the inheritance rule PhyloTrace borrows: EnteroBase's and Ridom's
"lowest number wins" is stable *because* their keys are arrival-ordered, so a
new member's key can never be lower than the current minimum. A content hash is
exchangeable and inverts that property — which is exactly why the anchor moves
and the label does not.

## What the label promises

A label is minted the first time a cluster appears and then follows these
rules, which are ReporTree's with one simplification single linkage allows:

- a cluster that is unchanged, or has only gained isolates, **keeps its label**;
- a cluster that absorbs others keeps the **oldest** label among them; the
  absorbed labels are retired and the merge is written to the history table, so
  a label cited in an old report still resolves;
- adding isolates can never split a cluster under single linkage. **Removing**
  them can: then the largest surviving part keeps the label and the rest are
  minted fresh, again recorded.

A label is local. Another laboratory recomputing the same isolates gets the
same grouping, the same anchor and a different label, and the app says so
wherever a label is shown.

## What the anchor promises

The anchor is the first 16 hex characters of the smallest
`isolate_profile_hashes()` value among the members — a sha256 over the
isolate's sorted `locus <TAB> sha256(allele sequence)` lines. It depends on the
allele *sequences*, never on pyMLST's local `seqid` numbering, so it is the
same in every installation. The width is fixed and never widened on collision:
widening would depend on the local isolate set and would destroy the very
property the anchor exists for.

Read it as a sentence: *"the cluster containing profile `3f9a2b71c4d8e057` at
≤ 10 alleles, under this scheme and version."* A colleague can answer "do I
hold that profile, and is it in a cluster at ≤ 10?" without your database.

Two laboratories reporting the same anchor have shown that their member sets
are identical. That is all it shows — not that they ran the same pipeline, and
not that the isolates share a source.

## The guardrails, and why each one is not optional

**Completeness gate, fixed at 95 % of called loci.** Under the `ignore_na`
policy a pair's distance counts only loci called in both, so an isolate missing
many loci is systematically *closer* to everything; in the degenerate case of
two isolates sharing no called locus the distance is 0 and they collapse into
one node. The gate is what makes that unreachable. It is deliberately not
configurable: the gate is part of the cluster definition, so a configurable
gate is one more thing two laboratories can silently disagree about. The field
does the same — cgMLST.org and SeqSphere require 90 % good targets,
BIGSdb-Pasteur requires ≥ 599/629 loci for Klebsiella, ReporTree uses 95 %.
An isolate below the gate is reported as *not clustered (incomplete)*, which is
a different answer from *in no cluster*, and the two never collapse into a
blank cell.

**The distance policy is pinned to `ignore_na`.** `omit` drops every locus
missing in *any* isolate of the set, so adding one isolate changes every
distance — `dist_cache.R` already refuses to treat it as a pairwise policy.
`category` scores missing-vs-missing as a match, which turns a shared
sequencing failure into apparent relatedness, and no published threshold was
ever derived under those semantics. Neither can back a stored name.

**The run covers the whole database, never a plot's selection.** A name derived
from an ad-hoc selection is the set-dependence of PHYL-163 with a hash on it.

**Residual bias is stated, not hidden.** The gate bounds the bias but does not
remove it: two isolates each at 95 % can still share only 90 % of the scheme,
so an observed distance runs about 10 % low — a true 8 reads 7.2 and crosses a
7-allele trigger. Every run records the lowest completeness among the isolates
it clustered, and the caption spells out the worst-case shared fraction the
gate allows (2 × gate − 100 %), so the number is never shown without the
licence it was computed under.

## What a threshold means

The default is the scheme's own published *Complex Type Distance*, read from
the database's `scheme_overview` table, not a round number: cgMLST.org's values
range from 1 for *F. tularensis* to 24 for *S. aureus* (6 *C. difficile*,
7 *S. enterica*, 9 *A. baumannii*, 10 *L. monocytogenes* and *E. coli*,
12 *P. aeruginosa* and MTBC, 15 *K. pneumoniae*). The number lives in the
database because it belongs to the scheme, which travels with it; nothing is
shipped in the app and nothing is fetched at runtime.

Two things the UI says once, so a bare number does not imply them:

- A single-linkage threshold bounds the distance to the **nearest** member, not
  the width of the cluster. A chain of near-identical isolates can span far
  more than the threshold end to end.
- A threshold is a triage trigger, not evidence of transmission. The 7-allele
  *Listeria* threshold validates at > 95 % sensitivity but only 58–68 % PPV.

And one ceiling worth knowing when comparing with a colleague: across eleven
institutes running comparable schemes, only about 79–88 % of outbreak-level
clusters had identical composition between allele-based pipelines
(doi:10.1038/s41467-025-59246-8). The scheme version, the caller and the
threshold belong next to every name.

## Where it lives

- `app/logic/clusters.R` — the whole feature: components, anchors, label
  inheritance, the four tables, the appender and the caption.
- Database > cgMLST Overview > **Clusters** writes an assignment; it is the
  only place that does.
- The result is an ordinary variable, `cluster_t10` and friends, grouped under
  *Clustering*: it colours a tree, a map or an epi curve, groups a dashboard,
  shows read-only in Browse Entries and reaches a report, through the same
  derived-column path as the `mlst_` and `amr_` columns. The Clusters panel
  itself exports the stored table as CSV.
- The MST tab keeps its own live clustering, now labelled **Cluster (this
  plot)**. It follows the slider over whatever the plot shows and is numbered
  by size. It is not stored and is not a name.
- Exporting a database does not carry the cluster tables. The receiving
  laboratory recomputes and gets the same grouping and the same anchors with
  labels of its own, which is the honest outcome — a label is local by
  definition.

## Sources

- Single linkage / cut equivalence; PulseNet International on why hierarchical
  nomenclature is inherently unstable — doi:10.2807/1560-7917.ES.2017.22.23.30544
- LIN codes — doi:10.1093/molbev/msac135, doi:10.1371/journal.pbio.3003781
- HierCC / pHierCC — doi:10.1093/bioinformatics/btab234, doi:10.1101/gr.251678.119
- chewieSnake, hashed alleles without a nomenclature server —
  doi:10.3389/fmicb.2021.649517
- ReporTree, nomenclature carried across runs — doi:10.1186/s13073-023-01196-1
- PHAC Genomic Address Service — github.com/phac-nml/genomic_address_service
- Cross-pipeline cluster agreement (BeONE) — doi:10.1038/s41467-025-59246-8
