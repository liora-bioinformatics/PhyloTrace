# app/logic/phylo.R
#
# Phylogenetic tree and Minimum Spanning Tree (MST) computation from cgMLST allele profiles.
#
# Pipeline:
# 1. Read per-isolate allele profiles from the `mlst` table (and optional staged imports).
# 2. Compute pairwise Hamming distance matrices using specified NA-handling policies.
# 3. Construct Neighbor-Joining (NJ) / UPGMA trees, or the MST graph that
#    app/logic/mst_plot.R draws.

box::use(
  DBI[
    dbDisconnect,
    dbGetQuery,
  ],
  Matrix[sparseMatrix, tcrossprod],
  ape[as.phylo, nj],
  igraph[
    ecount,
    vcount,
    edge_attr,
    graph_from_adjacency_matrix,
    mst,
    set_edge_attr,
    set_vertex_attr,
  ],
  jsonlite[toJSON],
  rlang[`%||%`],
  stats[as.dist, hclust],
)

box::use(
  app / logic / db_connect[connect],
  app / logic / db_staging[imported_profile_long, local_allele_map],
  app / logic / logging[log_event],
)

# --- 1. Allele Profile Extraction --------------------------------------------

#' Load Isolate Allele Profiles
#'
#' Queries the SQLite database for allele profiles (excluding synthetic reference entries)
#' and reshapes them into a matrix (isolates x loci). Staged imported peer profiles can
#' optionally be folded in and mapped into the local integer seqid code space.
#'
#' `isolates = NULL` means "every isolate in the database", resolved from
#' `mlst` at call time. That is a fine default for a library function, but it
#' makes the result only as current as the file: an isolate another process
#' wrote a moment ago is in it. A caller that has already shown the user a set
#' of isolates must therefore pass that set explicitly rather than rely on
#' NULL, or the two will disagree - which is exactly what happened when a tree
#' generated during a typing run came back with tips for half-written isolates
#' that the sidebar, the selection modal and the tip labels knew nothing
#' about. See `engine_isolates` in app/view/visualization_plot.R.
#'
#' @param db_path File path to SQLite database.
#' @param isolates Vector of isolate IDs to filter, or NULL for every isolate
#'   the database holds at call time (see above).
#' @param imported_sets Optional list of staged imported peer profile datasets.
#' @return Integer matrix of allele profiles with isolate names as row names. A
#'   locus none of the isolates has a call for is left out: it adds nothing to a
#'   distance under any missing-value policy.
#' @export
load_allele_profile <- function(
  db_path,
  isolates = NULL,
  imported_sets = NULL
) {
  con <- connect(db_path, synchronous = NULL)
  on.exit(dbDisconnect(con))

  # By rowid, the order of a full scan: an index would sort the isolates.
  long <- if (is.null(isolates)) {
    dbGetQuery(
      con,
      "SELECT souche AS isolate, gene, seqid FROM mlst WHERE souche != 'ref'"
    )
  } else {
    dbGetQuery(
      con,
      "SELECT souche AS isolate, gene, seqid FROM mlst
        WHERE souche != 'ref' AND souche IN (SELECT value FROM json_each(?))
        ORDER BY rowid",
      params = list(as.character(toJSON(as.character(isolates))))
    )
  }

  if (length(imported_sets)) {
    # Of all isolates: a code given to an imported allele must be free.
    max_seqid <- dbGetQuery(con, "SELECT MAX(seqid) AS id FROM mlst")$id
    imported <- .imported_long(db_path, imported_sets, max_seqid)
    if (!is.null(isolates)) {
      imported <- imported[imported$isolate %in% isolates, ]
    }
    long <- rbind(long, imported)
  }

  if (nrow(long) == 0) {
    return(matrix(integer(0), nrow = 0, ncol = 0))
  }

  # Filled by index rather than pivoted: rows and columns keep their order of
  # first appearance, as pivot_wider() gave them, at a fraction of the cost on a
  # whole-genome scheme.
  isolate_ids <- unique(long$isolate)
  genes <- unique(long$gene)
  row_i <- match(long$isolate, isolate_ids)
  col_i <- match(long$gene, genes)
  keep <- !.ambiguous_cells(long, row_i, col_i, length(genes))

  mat <- matrix(
    NA_integer_,
    length(isolate_ids),
    length(genes),
    dimnames = list(isolate_ids, genes)
  )
  mat[cbind(row_i[keep], col_i[keep])] <- as.integer(long$seqid[keep])
  mat
}

# Helper: Flag the rows of a locus that carries more than one allele for the same
# isolate, so that cell is scored missing. pyMLST's `mlst` table has no unique key
# on (souche, gene), so a genome with a duplicated or paralogous locus
# legitimately contributes two allele rows for it. Two alleles at one locus is an
# ambiguous call, not a profile value, and NA is what every na_handling policy
# downstream is built to absorb. Letting either row win would silently pick one.
.ambiguous_cells <- function(long, row_i, col_i, n_genes) {
  cell <- (row_i - 1) * n_genes + col_i
  dup <- duplicated(cell)
  if (!any(dup)) {
    return(logical(length(cell)))
  }

  ambiguous <- cell %in% cell[dup]
  first <- which(ambiguous & !dup)
  log_event(
    "PHYLO",
    "Ambiguous loci scored missing",
    sprintf(
      "%d locus/isolate pair(s) across %d isolate(s)",
      length(first),
      length(unique(long$isolate[first]))
    )
  )

  ambiguous
}

# Helper: Format staged imported profiles into long format within local seqid code space
.imported_long <- function(db_path, imported_sets, max_seqid) {
  imp <- imported_profile_long(db_path, imported_sets)
  if (!nrow(imp)) {
    return(NULL)
  }

  map <- local_allele_map(db_path)
  imp$seqid <- map$seqid[match(
    paste(imp$gene, imp$hash),
    paste(map$gene, map$hash)
  )]

  # Assign novel integer seqids above local max for imported alleles unseen in local database
  novel <- is.na(imp$seqid)
  if (any(novel)) {
    base <- max(c(max_seqid, map$seqid), na.rm = TRUE)
    imp$seqid[novel] <- base +
      as.integer(factor(paste(imp$gene, imp$hash)[novel]))
  }

  data.frame(
    isolate = imp$isolate,
    gene = imp$gene,
    seqid = as.integer(imp$seqid),
    stringsAsFactors = FALSE
  )
}

# --- 2. Pairwise Distance Kernels --------------------------------------------

# These per-pair kernels are the reference definitions of each missing-value
# policy. `compute_dist_matrix()` computes the same counts for all pairs at once.

#' Standard Hamming Distance Kernel
#' @param x Vector of allele values.
#' @param y Vector of allele values.
#' @return Integer count of differing positions.
#' @export
hamming_dist <- function(x, y) {
  sum(x != y)
}

#' Missing-Value Pairwise Ignore Hamming Distance Kernel
#' @param x Vector of allele values.
#' @param y Vector of allele values.
#' @return Integer count of mismatches excluding positions where either value is NA.
#' @export
hamming_dist_ignore <- function(x, y) {
  sum((x != y) & !is.na(x) & !is.na(y))
}

#' NA-as-Category Hamming Distance Kernel
#' @param x Vector of allele values.
#' @param y Vector of allele values.
#' @return Integer count where NA vs value is a mismatch, but NA vs NA is a match.
#' @export
hamming_dist_category <- function(x, y) {
  sum((x != y | xor(is.na(x), is.na(y))) & !(is.na(x) & is.na(y)))
}

# --- 3. Distance Matrix Construction ----------------------------------------

#' Compute Distance Matrix Across Profiles
#'
#' Counts, for every pair of isolates, the loci at which their allele calls
#' differ under a missing-value policy - exactly what the matching reference
#' kernel above gives per pair, computed for all pairs at once with sparse
#' linear algebra instead of one R call per pair. The pair count still grows with
#' the square of the isolate count; the cost per pair no longer involves R.
#'
#' From the loci at which two isolates carry the same allele, and those called or
#' missing in both (`.pair_counts()`):
#' - `ignore_na`: loci called in both, minus shared alleles
#'   (`hamming_dist_ignore`);
#' - `category`: all loci, minus shared alleles, minus loci missing in both
#'   (`hamming_dist_category`);
#' - `omit`: `ignore_na` over the loci called in every row of `profile`
#'   (`hamming_dist` on those loci), so the result depends on which isolates
#'   the profile holds.
#' Any other value is treated as `ignore_na`.
#'
#' @param profile Integer matrix of allele profiles, isolates in rows.
#' @param na_handling Missing-value policy ("ignore_na", "category" or "omit").
#' @return Integer matrix of pairwise distances, labelled by isolate on both axes.
#' @export
compute_dist_matrix <- function(profile, na_handling = "ignore_na") {
  full <- as.matrix(profile)
  n <- nrow(full)
  labels <- rownames(full)
  mat <- if (identical(na_handling, "omit")) {
    full[, colSums(is.na(full)) == 0, drop = FALSE]
  } else {
    full
  }

  counts <- .pair_counts(mat)
  dist_mat <- if (identical(na_handling, "category")) {
    counts$differing
  } else {
    counts$co_called - counts$shared
  }
  storage.mode(dist_mat) <- "integer"
  dimnames(dist_mat) <- list(labels, labels)

  # Two things every reader of a distance needs, and which the distance alone
  # cannot say (PB-105):
  #
  # `shared_loci`, the loci a pair was actually compared at. Under "ignore_na"
  # a distance of 0 between isolates with missing calls means "no difference
  # was seen", not "identical", and between isolates sharing no locus at all it
  # means nothing was looked at.
  #
  # `identical_profile`, whether the two carry the same allele at the same loci
  # and are missing the same loci. That is what justifies drawing two isolates
  # as one node, and it is the same question whichever policy is chosen - so it
  # is answered over the whole profile, including the loci "omit" drops.
  co_called <- counts$co_called
  storage.mode(co_called) <- "integer"
  dimnames(co_called) <- list(labels, labels)
  attr(dist_mat, "shared_loci") <- co_called
  if (ncol(mat) < ncol(full)) {
    counts <- .pair_counts(full)
  }
  # Two isolates with no call in common are not identical, whatever the
  # arithmetic says: a pair of empty profiles has nothing to be identical about.
  same <- counts$differing == 0 & counts$co_called > 0
  dimnames(same) <- list(labels, labels)
  attr(dist_mat, "identical_profile") <- same
  dist_mat
}

# Helper: for every pair of isolates, the number of loci both have a call for
# (`co_called`), at which both carry the same allele (`shared`), and at which
# they differ when a missing locus counts as a value of its own (`differing`).
#
# Counted from the exceptions. In one species most calls are the commonest
# allele of their locus and few are missing, so instead of multiplying the full
# matrix, only the cells that are missing or carry another allele are, as sparse
# indicators, and the rest follows by inclusion and exclusion:
#   both called    = loci - missing_i - missing_j + both missing
#   both commonest = loci - other_i - other_j + both other
# where "other" is every cell that is not the commonest allele. Counts of loci,
# so every step is exact.
.pair_counts <- function(mat) {
  n <- nrow(mat)
  missing <- is.na(mat)
  # Codes per locus from 1, in order of first appearance; NA for a missing call.
  codes <- vapply(
    seq_len(ncol(mat)),
    function(j) match(mat[, j], unique(mat[!missing[, j], j])),
    integer(n)
  )
  dim(codes) <- dim(mat)
  commonest <- vapply(
    seq_len(ncol(mat)),
    function(j) which.max(tabulate(codes[, j], max(1L, codes[, j], na.rm = TRUE))),
    integer(1)
  )
  other <- missing | codes != rep(commonest, each = n)

  # Pairs of cells in one column that are both in `idx` and, with `code`, carry
  # the same one.
  pairs_in <- function(idx, code = 0L) {
    if (!length(idx)) {
      return(matrix(0, n, n))
    }
    column <- ((idx - 1) %/% n) * (max(code) + 1) + code
    as.matrix(tcrossprod(sparseMatrix(
      i = (idx - 1) %% n + 1,
      j = match(column, unique(column)),
      x = 1,
      dims = c(n, length(unique(column)))
    )))
  }
  both <- function(cells) {
    per_row <- rowSums(cells)
    ncol(mat) - outer(per_row, per_row, `+`) + pairs_in(which(cells))
  }

  both_missing <- pairs_in(which(missing))
  per_row <- rowSums(missing)
  co_called <- ncol(mat) - outer(per_row, per_row, `+`) + both_missing
  rare <- which(other & !missing)
  shared <- both(other) + pairs_in(rare, codes[rare])
  list(
    co_called = co_called,
    shared = shared,
    differing = ncol(mat) - shared - both_missing
  )
}

# --- 4. Phylogenetic Tree Construction --------------------------------------

#' Construct Phylogenetic Tree Object
#'
#' Builds an ape `phylo` object using Neighbor-Joining (NJ) or UPGMA.
#' Branch lengths are left in the units of `dist_mat` (raw allelic distance),
#' the same units the MST draws its edge weights in — a plot that shows one
#' isolate as "3272 alleles apart" and another view of the same pair a
#' different number for the same data is a bug, not a rendering choice.
#'
#' NJ's least-squares estimate can come out slightly negative for a very short
#' branch, which has no biological reading (a negative number of allele
#' differences), so those are clamped to zero — the same fix other NJ viewers
#' apply — rather than compressed. A branch that is genuinely far longer than
#' its neighbours (an outgroup, a divergent reference) stays exactly as long
#' as the data says. Whether it is drawn broken, and which branches are legible
#' enough to carry a printed number, are rendering decisions made downstream in
#' `tree_plot.R` (`tree_shorten_branches`, `tree_branch_keep`) and marked on the
#' figure, rather than a silent rescaling of what a branch means.
#'
#' @param dist_mat Distance matrix.
#' @param labels Tip label vector matching distance matrix ordering.
#' @param algo Clustering algorithm ("Neighbour-Joining" or "UPGMA").
#' @return An ape `phylo` object.
#' @export
build_tree <- function(dist_mat, labels, algo) {
  d <- as.dist(dist_mat)

  tree <- if (identical(algo, "UPGMA")) {
    as.phylo(hclust(d, method = "average"))
  } else {
    nj_tree <- nj(d)
    nj_tree[["edge.length"]] <- pmax(nj_tree[["edge.length"]], 0)
    nj_tree
  }

  tree$tip.label <- labels
  tree
}

# --- 5. Distance Computation ------------------------------------------------

#' Compute the Distance Matrix for a Set of Isolates
#'
#' Loads the allele profiles and applies [compute_dist_matrix()]. The Tree and
#' MST engines reach this through the session cache in app/logic/dist_cache.R.
#'
#' @param db_path Database path.
#' @param na_handling Strategy for missing values ("ignore_na", "omit", or
#'   "category"); NULL means "ignore_na".
#' @param isolates Optional vector of isolate IDs (see [load_allele_profile()]).
#' @param imported_sets Optional staged imported peer profile sets.
#' @return Labelled integer distance matrix, or NULL when no profile matches.
#' @export
compute_distance <- function(
  db_path,
  na_handling,
  isolates = NULL,
  imported_sets = NULL
) {
  profile <- load_allele_profile(db_path, isolates, imported_sets)
  if (nrow(profile) < 1) {
    return(NULL)
  }
  compute_dist_matrix(profile, na_handling %||% "ignore_na")
}

#' Summarise a Distance Matrix for an Engine's Status Line
#'
#' What the Tree and MST status panels say about the matrix they were drawn
#' from: how many isolates it holds, which of the isolates asked for it has no
#' row (a selected isolate without an allele profile is left out of the plot
#' without any other sign), the mean pairwise distance, and whether every
#' distance is 0 - the case a plot cannot show, and what the "Omit" policy
#' produces when no locus is called in every isolate.
#'
#' @param dist_mat Labelled distance matrix, as from [compute_distance()]; NULL
#'   is passed through.
#' @param expected Isolate ids the selection asked for, or NULL.
#' @return A list of `n`, `missing` (ids in `expected` without a row), `mean`
#'   (NA below two isolates), `all_identical` and `uncompared` (isolates in a
#'   pair that shares no called locus, so their distance of 0 says nothing);
#'   NULL when `dist_mat` is NULL.
#' @export
distance_summary <- function(dist_mat, expected = NULL) {
  if (is.null(dist_mat)) {
    return(NULL)
  }
  pairs <- dist_mat[upper.tri(dist_mat)]
  shared <- attr(dist_mat, "shared_loci")
  uncompared <- if (is.null(shared)) {
    character(0)
  } else {
    blind <- shared == 0
    diag(blind) <- FALSE
    rownames(dist_mat)[rowSums(blind) > 0]
  }
  list(
    n = nrow(dist_mat),
    missing = setdiff(expected, rownames(dist_mat)),
    mean = if (length(pairs)) mean(pairs) else NA_real_,
    all_identical = length(pairs) > 0L && all(pairs == 0),
    uncompared = uncompared
  )
}

# --- 6. Tree Orchestration --------------------------------------------------

#' Build a Phylogenetic Tree From a Distance Matrix
#'
#' @param dist_mat Labelled distance matrix, as from [compute_distance()].
#' @param algo Clustering algorithm ("Neighbour-Joining" or "UPGMA"); NULL
#'   means Neighbour-Joining.
#' @return A `phylo` object, or NULL for fewer than 3 isolates.
#' @export
tree_from_distance <- function(dist_mat, algo = NULL) {
  if (is.null(dist_mat) || nrow(dist_mat) < 3) {
    return(NULL)
  }
  build_tree(dist_mat, rownames(dist_mat), algo %||% "Neighbour-Joining")
}

#' Compute Phylogenetic Tree
#'
#' High-level wrapper to calculate distances and return a phylogenetic tree.
#'
#' @param db_path Database path.
#' @param na_handling Strategy for missing values ("ignore_na", "omit", or "category").
#' @param algo Clustering algorithm ("Neighbour-Joining" or "UPGMA").
#' @param isolates Optional list of isolate IDs.
#' @param imported_sets Optional list of staged imported peer profiles.
#' @return A `phylo` object, or NULL if insufficient isolates are provided.
#' @export
compute_phylo_tree <- function(
  db_path,
  na_handling,
  algo,
  isolates = NULL,
  imported_sets = NULL
) {
  tree_from_distance(
    compute_distance(db_path, na_handling, isolates, imported_sets),
    algo
  )
}

# --- 7. Minimum Spanning Tree (MST) Orchestration ----------------------------

#' Compute Minimum Spanning Tree Graph
#'
#' High-level wrapper to calculate distances and return the MST graph.
#'
#' @param db_path Database path.
#' @param na_handling Strategy for handling missing values.
#' @param isolates Optional list of isolate IDs.
#' @param imported_sets Optional list of staged imported peer profiles.
#' @return An `igraph` object, or NULL if insufficient isolates exist.
#' @export
compute_mst <- function(
  db_path,
  na_handling,
  isolates = NULL,
  imported_sets = NULL
) {
  mst_from_distance(
    compute_distance(db_path, na_handling, isolates, imported_sets)
  )
}

#' Build a Minimum Spanning Tree Graph From a Distance Matrix
#'
#' Isolates carrying the same allele profile are merged into single
#' representative nodes.
#'
#' Merging used to follow the connected components of the zero-distance edges.
#' That reads a distance of 0 as "identical", which only the "NA as category"
#' policy makes it: with the default "ignore for pairwise comparison" an
#' isolate missing exactly the loci at which two others differ is at distance 0
#' from both, and all three were drawn as a single node reading "identical"
#' (PB-105). "Omit" has the same gap, since the loci it drops are never
#' compared at all.
#'
#' So identity is asked of the profiles rather than of the distances, over
#' every locus and whatever the policy: a node groups isolates with the same
#' allele at the same loci and the same loci missing. Two isolates a policy
#' puts at distance 0 without that are drawn as separate nodes joined by a
#' zero-length edge - which is what the data supports, and for outbreak work
#' the difference that matters. Isolates with no call in common are never
#' merged, having nothing to be identical about.
#'
#' @param dist_mat Labelled distance matrix, as from [compute_distance()].
#' @return An `igraph` object, or NULL for fewer than 2 isolates.
#' @export
mst_from_distance <- function(dist_mat) {
  if (is.null(dist_mat) || nrow(dist_mat) < 2) {
    return(NULL)
  }

  labels <- rownames(dist_mat)
  membership <- .identical_groups(dist_mat)

  groups <- split(seq_along(labels), membership)
  rep_idx <- vapply(groups, `[`, integer(1), 1L)
  group_names <- vapply(
    groups,
    function(idx) {
      paste(labels[idx], collapse = "\n")
    },
    character(1)
  )
  group_sizes <- lengths(groups)

  # The representatives' distances to each other are already in the matrix;
  # slicing it gives exactly what recomputing them from their profiles would.
  rep_dist <- dist_mat[rep_idx, rep_idx, drop = FALSE]

  # Shifted by one while the graph is built, because a weighted graph reads a
  # weight of 0 as "no edge": two nodes a policy puts at distance 0 without
  # their profiles being identical would otherwise be left unconnected, and an
  # MST over a graph with no edges at all has no weights to read (PB-105). Every
  # spanning tree has the same edge count, so a constant added to all of them
  # shifts each total equally and leaves the minimum the same tree.
  graph <- graph_from_adjacency_matrix(
    rep_dist + 1,
    mode = "undirected",
    weighted = TRUE,
    diag = FALSE
  )
  # Every isolate identical leaves one node, and igraph's MST has no weights to
  # read on a graph with no edges.
  tree <- if (vcount(graph) < 2) graph else mst(graph)
  if (ecount(tree)) {
    tree <- set_edge_attr(tree, "weight", value = edge_attr(tree, "weight") - 1)
  }
  tree <- set_vertex_attr(tree, "name", value = group_names)
  tree <- set_vertex_attr(tree, "n", value = group_sizes)
  tree
}

# Helper: group ids of the isolates each node is drawn for. Members are added
# greedily in the matrix's own row order, and only to a group every one of
# whose members they are identical to, so a group holds what it claims however
# the relation behind it behaves. (Profile identity is an equivalence, so this
# yields its classes; a distance matrix handed in without the attributes falls
# back to zero distance, which is not transitive - that is the case this guards
# against, and the one PB-105 was about.)
.identical_groups <- function(dist_mat) {
  n <- nrow(dist_mat)
  identical_to <- attr(dist_mat, "identical_profile") %||% (dist_mat == 0)
  membership <- integer(n)
  group <- 0L
  for (i in seq_len(n)) {
    if (membership[[i]] != 0L) {
      next
    }
    group <- group + 1L
    membership[[i]] <- group
    members <- i
    for (j in seq_len(n)) {
      if (j <= i || membership[[j]] != 0L) {
        next
      }
      if (all(identical_to[j, members])) {
        membership[[j]] <- group
        members <- c(members, j)
      }
    }
  }
  membership
}

# Everything about *drawing* an MST — layout, colour, clustering, legend — is
# app/logic/mst_plot.R. This module stops at the graph: it is the expensive half
# (a Generate away) and the half that has nothing to do with how the result
# looks, and keeping the two apart is what lets a control change redraw without
# recomputing a distance matrix.
