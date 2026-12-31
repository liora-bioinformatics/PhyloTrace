# app/logic/clusters.R
#
# Stored cgMLST clusters: single linkage at an allelic distance, saved once per
# threshold, with a name that does not reshuffle and an anchor another
# laboratory can reproduce. See docs/cgmlst-clusters.md for the reasoning; the
# short version is that membership is already portable (single linkage at a
# threshold is exactly the connected components of the graph of pairs within
# it, so it depends on nothing but the isolates, the distance and the number)
# while a name cannot be both laboratory-independent and unchanged as the
# cluster grows. So each cluster carries two values:
#
#   label   PT-0007            issued once here, inherited on growth and merge
#   anchor  3f9a2b71c4d8e057   smallest member profile hash, the same anywhere
#
# Everything below exists to keep those two honest. The clustering itself is
# three lines; the rest is the gate, the provenance and the bookkeeping that
# make the saved answer mean what it says.
#
# `mst_plot$mst_clusters()` is deliberately untouched. It clusters the drawing
# the user is looking at, at whatever the slider holds, and names the result by
# size - right for a figure, wrong for a record.

box::use(
  DBI[dbDisconnect, dbExecute, dbGetQuery, dbListTables],
  openssl[sha256],
  rlang[`%||%`],
  stats[setNames],
)

box::use(
  app / logic / cgmlst_overview[load_cgmlst_overview],
  app / logic / db_compat[REF_SOUCHE],
  app / logic / db_connect[connect],
  app / logic / db_import[isolate_profile_hashes, ready_profile_hashes],
  app / logic / field_labels[CLUSTER_COL_PREFIX],
  app / logic / logging[log_event, or_log],
  app / logic / phylo[compute_distance],
)

#' Default missing-data policy for a stored cluster.
#'
#' `ignore_na` is the only one a published threshold was derived under, so it
#' is the default and the one a cross-laboratory comparison should use. The
#' others are offered because they answer real questions, and each distorts a
#' cluster in a way the caption has to name: `omit` drops every locus missing
#' in any isolate of the set, so adding one isolate changes every distance -
#' `dist_cache.R` already refuses to treat it as pairwise - and `category`
#' scores missing-against-missing as a match, which turns a shared sequencing
#' failure into apparent relatedness.
#' @export
CLUSTER_NA_POLICY <- "ignore_na"

#' The missing-data policies a stored run may be computed under.
#' @export
CLUSTER_NA_POLICIES <- c("ignore_na", "omit", "category")

#' Default share of the scheme's loci an isolate must have called.
#'
#' 90 percent is SeqSphere's own cluster-alert quality threshold - the share of
#' "good targets" a sample must have before it is clustered at all - so it is
#' the figure the published cluster distances were drawn under. It is not
#' `LOW_COMPLETENESS`: that is the threshold the overview *flags* an isolate
#' at, a different question, and borrowing it silently dropped whole datasets
#' that the field considers typeable.
#'
#' The gate also does second duty as a correctness guard. Under `ignore_na` a
#' pair's distance counts only loci called in both, so two isolates sharing no
#' called locus would be at distance 0 and collapse into one node; at a gate of
#' g percent any two eligible isolates share at least `2g - 100` percent of the
#' scheme, which `cluster_run_caption()` states outright.
#'
#' Configurable, because a gate that cannot be moved is not a safe default but
#' an invisible one: a laboratory whose assemblies sit just under it gets an
#' empty result with nothing to act on. The value used is stored on the run and
#' travels in the caption, so two laboratories can still see that they differ.
#' @export
CLUSTER_MIN_COMPLETENESS <- 90

#' Characters of the profile hash an anchor carries.
#'
#' Fixed, and never widened on collision: whether two clusters collide is a
#' property of the local isolate set, so widening would make the anchor depend
#' on the holdings of the laboratory that printed it, which is the one thing it
#' must not do. 16 hex is 64 bits.
#' @export
CLUSTER_ANCHOR_WIDTH <- 16L

#' Value a clustered isolate's column takes when it is in no cluster.
#' @export
CLUSTER_UNCLUSTERED <- "Unclustered"

#' Value for an isolate the gate left out.
#'
#' Distinct from `CLUSTER_UNCLUSTERED` on purpose. "In no cluster" and "too
#' incomplete to place" are different answers to a public-health question and
#' must never collapse into the same blank cell.
#' @export
CLUSTER_INCOMPLETE <- "Not clustered (incomplete)"

# Shapes accepted when reading back. Databases are exchanged between
# laboratories and everything in one is untrusted, so a row that does not look
# like something this module wrote is dropped rather than displayed.
.LABEL_RE <- "^PT-[0-9]{4,9}$"
.ANCHOR_RE <- "^[0-9a-f]{16}$"
.STATUSES <- c("clustered", "unclustered", "excluded")
# `defined` and `redefined` are the two events about the assignment rather
# than about a label, so their rows carry the column name instead of a PT-
# label: the first says what the definition was created as, the second what
# about it changed.
.EVENTS <- c(
  "new", "grown", "shrunk", "split", "merged", "retired", "defined", "redefined"
)
.HISTORY_SUBJECT_RE <- paste0(
  "(", .LABEL_RE, ")|(^", CLUSTER_COL_PREFIX, "t[0-9]{1,9}$)"
)

#' DDL for the cluster tables.
#'
#' Idempotent, so a database written by an older release gains them on first
#' save and opens unchanged until then. Plain `CREATE TABLE` by requirement:
#' `db_connect$refuse_foreign_schema()` admits only tables and indexes.
#' @export
CLUSTER_SCHEMA_DDL <- c(
  # One row per threshold: the run that produced the current assignment, and
  # the provenance that has to travel with any name it issued.
  "CREATE TABLE IF NOT EXISTS phylotrace_cluster_runs (
     threshold INTEGER PRIMARY KEY,
     na_policy TEXT NOT NULL,
     min_completeness REAL NOT NULL,
     min_called REAL,
     min_shared INTEGER,
     scheme_version TEXT,
     loci INTEGER,
     isolates INTEGER NOT NULL,
     excluded INTEGER NOT NULL,
     clusters INTEGER NOT NULL,
     isolates_digest TEXT NOT NULL,
     created TEXT NOT NULL
   )",
  # One row per label ever issued at a threshold. Append-only: a label that
  # stops being used is retired, never deleted, so a label quoted in a report
  # written months ago still resolves to something.
  "CREATE TABLE IF NOT EXISTS phylotrace_clusters (
     threshold INTEGER NOT NULL,
     label TEXT NOT NULL,
     serial INTEGER NOT NULL,
     anchor TEXT,
     isolates INTEGER NOT NULL,
     created TEXT NOT NULL,
     retired TEXT,
     PRIMARY KEY (threshold, label)
   )",
  "CREATE TABLE IF NOT EXISTS phylotrace_cluster_members (
     threshold INTEGER NOT NULL,
     isolate TEXT NOT NULL,
     label TEXT,
     status TEXT NOT NULL,
     PRIMARY KEY (threshold, isolate)
   )",
  "CREATE TABLE IF NOT EXISTS phylotrace_cluster_history (
     id INTEGER PRIMARY KEY AUTOINCREMENT,
     threshold INTEGER NOT NULL,
     at TEXT NOT NULL,
     event TEXT NOT NULL,
     label TEXT NOT NULL,
     detail TEXT
   )"
)

.CLUSTER_TABLES <- c(
  "phylotrace_cluster_runs",
  "phylotrace_clusters",
  "phylotrace_cluster_members",
  "phylotrace_cluster_history"
)

.now <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

# The two settings that decide a cluster alongside the distance. Both are
# validated here rather than at the control, because a stored run is read back
# by other laboratories and the value in it has to mean what the caption says.
.gate <- function(x) {
  gate <- suppressWarnings(as.numeric(x))
  stopifnot(length(gate) == 1L, !is.na(gate), gate >= 0, gate <= 100)
  gate
}

.policy <- function(x) {
  policy <- as.character(x)
  stopifnot(length(policy) == 1L, policy %in% CLUSTER_NA_POLICIES)
  policy
}

#' How each policy reads in a caption. Named, not described: the caption is one
#' line and the card's hint carries what each one does to a distance. Exported
#' so the panel's summary line and a stored run's caption cannot word the same
#' policy differently.
#' @export
CLUSTER_NA_LABELS <- c(
  ignore_na = "missing ignored per pair",
  omit = "loci missing anywhere omitted",
  category = "missing treated as an allele"
)

.usable <- function(db_path) {
  !is.null(db_path) &&
    length(db_path) == 1 &&
    !is.na(db_path) &&
    nzchar(db_path) &&
    file.exists(db_path)
}

# Columns added to a cluster table after the first release that shipped it.
# `CREATE TABLE IF NOT EXISTS` leaves an existing table exactly as it is, so a
# database saved by an earlier version keeps the shape it was written with
# until one of these puts the column back. Each is nullable and each reader
# treats a missing value as "not recorded", so an old run stays readable
# rather than being rewritten with a number nobody computed.
.CLUSTER_SCHEMA_COLUMNS <- list(
  phylotrace_cluster_runs = c(min_shared = "INTEGER")
)

.ensure_tables <- function(con) {
  for (sql in CLUSTER_SCHEMA_DDL) {
    dbExecute(con, sql)
  }
  for (table in names(.CLUSTER_SCHEMA_COLUMNS)) {
    want <- .CLUSTER_SCHEMA_COLUMNS[[table]]
    have <- tryCatch(
      dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 0", table)),
      error = or_log("Reading the cluster table's columns")
    )
    if (is.null(have)) {
      next
    }
    for (column in setdiff(names(want), names(have))) {
      dbExecute(
        con,
        sprintf("ALTER TABLE %s ADD COLUMN %s %s", table, column, want[[column]])
      )
    }
  }
  invisible(NULL)
}

#' Column name for one threshold.
#' @param threshold Integer allelic distance.
#' @return Character, e.g. `"cluster_t10"`.
#' @export
cluster_column <- function(threshold) {
  paste0(CLUSTER_COL_PREFIX, "t", as.integer(threshold))
}

#' Single-linkage clusters of a distance matrix.
#'
#' The connected components of the graph of pairs at or below the threshold,
#' which is single linkage exactly - not an approximation of it. Singletons are
#' dropped: a cluster of one is not a cluster, and naming one would put a code
#' next to a lone isolate in a line list for a reader to misread.
#'
#' @param dist Labelled integer distance matrix from `phylo$compute_distance()`.
#' @param threshold Numeric allelic distance.
#' @return List of character vectors of isolate names, each of length >= 2,
#'   ordered largest first then by first member, so the order is reproducible.
#' @export
cluster_components <- function(dist, threshold) {
  thr <- suppressWarnings(as.numeric(threshold))
  n <- if (is.null(dist)) 0L else nrow(dist)
  if (!n || !length(thr) || !is.finite(thr)) {
    return(list())
  }

  # Union-find a row at a time, rather than a second n-by-n logical and an
  # igraph graph built from it. The answer is the same - these are the
  # connected components either way - but the distance matrix is already
  # dense, and on a large collection the copy and the graph were two more
  # objects of its size to hold at once. `mst_plot$mst_clusters()` answers the
  # same question about the MST's edges the same way.
  #
  # A pair whose distance is NA is not within the threshold: unreachable
  # through `compute_distance()`, which counts loci and so cannot produce one,
  # but `dist_fn` is the caller's to supply and igraph used to stop dead on it.
  parent <- seq_len(n)
  # Path halving, so a long chain of near-identical isolates - the shape an
  # outbreak actually has - does not make every lookup walk it end to end.
  find <- function(i) {
    while (parent[[i]] != i) {
      parent[[i]] <<- parent[[parent[[i]]]]
      i <- parent[[i]]
    }
    i
  }
  for (i in seq_len(n - 1L)) {
    rest <- seq.int(i + 1L, n)
    hit <- rest[which(dist[i, rest] <= thr)]
    for (j in hit) {
      ra <- find(i)
      rb <- find(j)
      if (ra != rb) {
        parent[[ra]] <- rb
      }
    }
  }
  comp <- vapply(seq_len(n), find, integer(1))

  labels <- rownames(dist)
  members <- split(labels, comp)
  members <- members[lengths(members) > 1L]
  if (!length(members)) {
    return(list())
  }
  unname(members[order(-lengths(members), vapply(members, min, character(1)))])
}

#' The anchor of a cluster.
#'
#' The smallest profile hash among its members, truncated. Content-derived, so
#' two laboratories holding the same isolates print the same anchor without
#' having asked anyone; it moves when an isolate with a smaller hash joins,
#' which is why the label exists beside it.
#'
#' @param members Character vector of isolate names.
#' @param keys Named character vector, isolate -> profile hash.
#' @return Character of `CLUSTER_ANCHOR_WIDTH` hex characters, or NA when no
#'   member has a key.
#' @export
cluster_anchor <- function(members, keys) {
  have <- keys[intersect(members, names(keys))]
  have <- have[!is.na(have) & nzchar(have)]
  if (!length(have)) {
    return(NA_character_)
  }
  substr(min(have), 1L, CLUSTER_ANCHOR_WIDTH)
}

# Serial number inside a label, for "oldest wins" comparisons.
.serial_of <- function(label) {
  suppressWarnings(as.integer(sub("^PT-", "", label)))
}

.label_for <- function(serial) sprintf("PT-%04d", as.integer(serial))

#' Give this run's clusters their labels.
#'
#' A cluster that is unchanged or has only gained isolates keeps its label. One
#' that absorbed others keeps the oldest label among them and the rest are
#' retired. Adding isolates can never split a cluster under single linkage, but
#' removing them can: then the part holding most of the old cluster keeps the
#' label and the others are minted fresh. Every one of those is written to the
#' history, so a label that changed meaning can still be traced.
#'
#' Labels are handed out oldest first, and a cluster that loses its first
#' choice falls back to the next-oldest label it actually contains. Without
#' that fallback a cluster made of two halves of two old clusters would retire
#' a label it still holds every member of.
#'
#' @param members List of character vectors from `cluster_components()`.
#' @param anchors Character vector of anchors, parallel to `members`.
#' @param previous Named character vector, isolate -> label, from the stored
#'   assignment at this threshold. Empty for a first run.
#' @param serials Named integer vector, label -> serial, for every label ever
#'   issued at this threshold.
#' @return List of `labels` (parallel to `members`), `events`
#'   (`data.frame(event, label, detail)`) and `retired` (labels no longer used).
#' @export
assign_cluster_labels <- function(
  members,
  anchors,
  previous = character(0),
  serials = integer(0)
) {
  n <- length(members)
  previous <- previous[!is.na(previous) & grepl(.LABEL_RE, previous)]
  used <- unique(c(names(serials), unname(previous)))
  labels <- rep(NA_character_, n)

  # What each cluster could inherit, oldest first.
  prior <- lapply(members, function(m) {
    was <- unique(unname(previous[intersect(m, names(previous))]))
    was[order(.serial_of(was))]
  })

  # Hand the old labels out oldest first. Each goes to the cluster that holds
  # most of its former members - the part a reader would still call by that
  # name - with ties broken by cluster size and then by anchor, so the result
  # never depends on the order the components came out in.
  for (lab in used[order(.serial_of(used))]) {
    claim <- which(is.na(labels) & vapply(prior, function(p) lab %in% p, logical(1)))
    if (!length(claim)) {
      next
    }
    kept <- vapply(
      members[claim],
      function(m) sum(previous[intersect(m, names(previous))] == lab),
      integer(1)
    )
    labels[[claim[order(-kept, -lengths(members[claim]), anchors[claim])][[1]]]] <- lab
  }

  # A serial is never reused, so it must clear every label either table has
  # ever carried - not only the ones the cluster table still lists.
  next_serial <- max(c(0L, .serial_of(used)), na.rm = TRUE) + 1L
  events <- list()
  clustered <- unlist(members, use.names = FALSE)
  for (i in seq_len(n)) {
    if (!is.na(labels[[i]])) {
      absorbed <- setdiff(prior[[i]], labels[[i]])
      if (length(absorbed)) {
        events[[length(events) + 1L]] <- c(
          "merged",
          labels[[i]],
          paste("absorbed", paste(absorbed, collapse = ", "))
        )
      }
      # Isolates the cluster did not have: newly typed, or previously in no
      # cluster at all. Recorded separately from the merge above, because an
      # isolate arriving from outside and one renamed by a merge are different
      # facts and a reader filtering the history for one should not find the
      # other hidden in its detail. This is what a cluster alert reports, and
      # until now it was the one thing a run did that left no trace: a label
      # that simply gained members kept its name and said nothing.
      joined <- setdiff(members[[i]], names(previous))
      if (length(joined)) {
        events[[length(events) + 1L]] <- c(
          "grown",
          labels[[i]],
          sprintf(
            "%d isolate%s joined",
            length(joined),
            if (length(joined) == 1L) "" else "s"
          )
        )
      }
      # In no cluster any more. Only a removal does this: under single linkage
      # an added isolate never takes a link away.
      left <- setdiff(names(previous)[previous == labels[[i]]], clustered)
      if (length(left)) {
        events[[length(events) + 1L]] <- c(
          "shrunk",
          labels[[i]],
          sprintf("%d isolate%s left", length(left), if (length(left) == 1L) "" else "s")
        )
      }
      next
    }
    labels[[i]] <- .label_for(next_serial)
    next_serial <- next_serial + 1L
    events[[length(events) + 1L]] <- if (length(prior[[i]])) {
      c("split", labels[[i]], paste("split from", prior[[i]][[1]]))
    } else {
      c("new", labels[[i]], NA_character_)
    }
  }

  retired <- setdiff(unique(unname(previous)), labels)
  for (lab in retired) {
    events[[length(events) + 1L]] <- c("retired", lab, NA_character_)
  }

  list(labels = labels, events = .events_frame(events), retired = retired)
}

.no_events <- function() {
  data.frame(
    event = character(0),
    label = character(0),
    detail = character(0),
    stringsAsFactors = FALSE
  )
}

.events_frame <- function(events) {
  if (!length(events)) {
    return(.no_events())
  }
  m <- do.call(rbind, events)
  data.frame(
    event = m[, 1],
    label = m[, 2],
    detail = m[, 3],
    stringsAsFactors = FALSE
  )
}

#' The isolates a run may cluster, and the ones the gate leaves out.
#'
#' Every typed isolate in the database, never a plot's selection: a name taken
#' from an ad-hoc selection would carry exactly the set-dependence the stored
#' nomenclature exists to remove.
#'
#' @param db_path Character path to the database.
#' @param overview An already-loaded `cgmlst_overview$load_cgmlst_overview()`
#'   result, when the caller has one. It is the tab's own heaviest read, so a
#'   panel that redraws on a keystroke must pass it rather than repeat it.
#' @return List of `eligible` and `excluded` (character vectors of isolate
#'   names), `min_called` (lowest completeness among the eligible),
#'   `loci` and `scheme_version`.
#' @param min_completeness Percent of the scheme an isolate must have called.
#' @export
cluster_scope <- function(
  db_path,
  overview = NULL,
  min_completeness = CLUSTER_MIN_COMPLETENESS
) {
  gate <- .gate(min_completeness)
  empty <- list(
    eligible = character(0),
    excluded = character(0),
    min_called = NA_real_,
    loci = NA_integer_,
    scheme_version = NA_character_
  )
  if (!.usable(db_path)) {
    return(empty)
  }
  ov <- overview %||% load_cgmlst_overview(db_path)
  iso <- ov$isolates
  if (is.null(iso) || !nrow(iso)) {
    return(empty)
  }

  # `isolate_table()` drops the reference strain already; the guard is here so
  # the gate does not depend on that staying true.
  typed <- iso$typed & iso$isolate != REF_SOUCHE
  # An unknown completeness is not a pass. It means the locus count is unknown
  # or the isolate was never typed, and neither is a basis for a name.
  ok <- typed & !is.na(iso$completeness) & iso$completeness >= gate

  list(
    eligible = iso$isolate[ok],
    excluded = iso$isolate[typed & !ok],
    min_called = if (any(ok)) min(iso$completeness[ok]) else NA_real_,
    loci = ov$locus_count %||% NA_integer_,
    scheme_version = ov$scheme_version %||% NA_character_
  )
}

# The fewest loci any pair in the run was actually compared at.
#
# The one figure that says how much of the scheme a distance rests on, and it
# is not the gate. Under `ignore_na` a pair is compared at the loci called in
# both, which the gate bounds from below at `2g - 100` of the scheme. Under
# `omit` every pair is compared at the loci called in *all* of them, and
# nothing bounds that at all: the more isolates, the smaller the intersection,
# until every distance is drawn from a fraction of the scheme and reads far
# too low. On 253 *P. aeruginosa* genomes at a gate of 90 that is 2,398 of
# 3,867 loci, a median distance of 8 where `ignore_na` gives 19, and one
# cluster of 252 where `ignore_na` gives two. Nothing on screen said so.
#
# `shared_loci` comes from `phylo$compute_dist_matrix()` and is counted under
# the policy in force, so it answers for whichever one was chosen. NA when the
# matrix carries no such count or there is no pair to count over.
.min_shared <- function(dist) {
  shared <- attr(dist, "shared_loci")
  if (is.null(shared) || !length(dist) || nrow(dist) < 2L) {
    return(NA_integer_)
  }
  pairs <- shared[upper.tri(shared)]
  if (!length(pairs) || all(is.na(pairs))) {
    return(NA_integer_)
  }
  as.integer(min(pairs, na.rm = TRUE))
}

# A fingerprint of what the run saw, so staleness is a fact rather than a
# guess. Keyed on isolate AND profile hash, so a rename or a retyped isolate
# shows up as well as a new one.
.scope_digest <- function(isolates, keys) {
  if (!length(isolates)) {
    return(as.character(sha256("")))
  }
  pairs <- paste(isolates, keys[isolates], sep = "\t")
  as.character(sha256(paste(sort(pairs), collapse = "\n")))
}

#' Compute and store the cluster assignment at one threshold.
#'
#' Replaces whatever was stored for this threshold, inheriting labels from it.
#'
#' @param db_path Character path to the database.
#' @param threshold Integer allelic distance.
#' @param min_completeness Percent of the scheme an isolate must have called.
#' @param na_policy One of `CLUSTER_NA_POLICIES`.
#' @param dist_fn Function with `phylo$compute_distance()`'s signature. Pass a
#'   session distance cache's `get()` so the matrix the user was just shown is
#'   the one that gets saved, rather than an identical one computed again.
#' @param overview,keys An already-loaded cgMLST overview and the isolates'
#'   profile hashes, for a caller running several definitions in a row.
#' @return The run row, invisibly, as a one-row data frame, carrying the
#'   labels this run retired in its `"retired"` attribute and the ones that
#'   came out smaller - `label`, `now`, `was` - in its `"shrank"` one.
#' @export
save_clusters <- function(
  db_path,
  threshold,
  min_completeness = CLUSTER_MIN_COMPLETENESS,
  na_policy = CLUSTER_NA_POLICY,
  dist_fn = compute_distance,
  overview = NULL,
  keys = NULL
) {
  stopifnot(.usable(db_path))
  thr <- as.integer(threshold)
  stopifnot(length(thr) == 1L, !is.na(thr), thr >= 0L)
  gate <- .gate(min_completeness)
  policy <- .policy(na_policy)

  scope <- cluster_scope(db_path, overview, gate)
  keys <- keys %||% isolate_profile_hashes(db_path)
  dist <- if (length(scope$eligible) > 1L) {
    dist_fn(db_path, policy, scope$eligible)
  } else {
    NULL
  }
  members <- cluster_components(dist, thr)
  anchors <- vapply(members, cluster_anchor, character(1), keys = keys)
  now <- .now()

  run <- data.frame(
    threshold = thr,
    na_policy = policy,
    min_completeness = gate,
    min_called = scope$min_called,
    min_shared = .min_shared(dist),
    scheme_version = scope$scheme_version,
    loci = as.integer(scope$loci),
    isolates = length(scope$eligible),
    excluded = length(scope$excluded),
    clusters = length(members),
    isolates_digest = .scope_digest(scope$eligible, keys),
    created = now,
    stringsAsFactors = FALSE
  )

  # Which labels this run inherits is decided inside the write transaction,
  # from the same connection that then writes them: read it out here and two
  # windows saving the same threshold at once could both see the same highest
  # serial and mint the same label.
  named <- .write_run(db_path, run, members, anchors, scope, now)

  log_event(
    "CLUSTER",
    "phylotrace_clusters",
    sprintf(
      "%d cluster(s) at <= %d alleles over %d isolate(s), %d left out",
      length(members),
      thr,
      length(scope$eligible),
      length(scope$excluded)
    )
  )
  # Which labels this run took out of use, for a caller that has to report it.
  # On the run rather than worked out again from the database, because a label
  # whose every isolate has gone leaves no member row behind to find it by -
  # which is the whole reason `cluster_watch$assignment_diff()` cannot see it.
  attr(run, "retired") <- named$retired
  # And which kept labels came out smaller, as `label`, `now` and `was`: the
  # isolates that went are in neither assignment for the alert to diff, so
  # this is the only way it can report a cluster that merely shrank.
  attr(run, "shrank") <- named$shrank
  invisible(run)
}

#' Remove the assignment stored at one threshold.
#'
#' Deletes the run and the memberships, so the variable `cluster_t10` leaves
#' Browse Entries and the plots and the definition leaves the picker.
#'
#' It does not erase the labels. They are retired and kept, for the same
#' reason a redefinition keeps them: a serial that is handed out twice makes
#' `PT-0007` in last month's report resolve to a cluster it never described,
#' and this module cannot know what has been reported. A definition saved at
#' this distance afterwards therefore numbers on from the highest serial ever
#' issued here rather than starting again at one. The cost is a cosmetic gap
#' in the numbering; the alternative is a silently wrong citation.
#'
#' @param db_path Character path to the database.
#' @param threshold Integer allelic distance.
#' @return The number of labels retired, invisibly.
#' @export
delete_clusters <- function(db_path, threshold) {
  stopifnot(.usable(db_path))
  thr <- as.integer(threshold)
  stopifnot(length(thr) == 1L, !is.na(thr), thr >= 0L)

  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  .ensure_tables(con)
  now <- .now()

  # BEGIN IMMEDIATE for the same reason `.write_run()` uses it: the count that
  # goes into the history row is read inside the transaction that writes it.
  dbExecute(con, "BEGIN IMMEDIATE")
  retired <- 0L
  tryCatch(
    {
      retired <- nrow(dbGetQuery(
        con,
        "SELECT label FROM phylotrace_clusters
          WHERE threshold = ? AND retired IS NULL",
        params = list(thr)
      ))
      dbExecute(
        con,
        "UPDATE phylotrace_clusters SET retired = ?
          WHERE threshold = ? AND retired IS NULL",
        params = list(now, thr)
      )
      dbExecute(
        con,
        "DELETE FROM phylotrace_cluster_members WHERE threshold = ?",
        params = list(thr)
      )
      dbExecute(
        con,
        "DELETE FROM phylotrace_cluster_runs WHERE threshold = ?",
        params = list(thr)
      )
      # One line, like a redefinition: the labels did not each do something,
      # the definition they belonged to was removed. No brackets - the detail
      # has to survive `.clean_history()`'s whitelist on the way back out.
      dbExecute(
        con,
        "INSERT INTO phylotrace_cluster_history
           (threshold, at, event, label, detail) VALUES (?, ?, ?, ?, ?)",
        params = list(
          thr,
          now,
          "retired",
          cluster_column(thr),
          sprintf("definition deleted, %d label%s retired", retired, if (retired == 1L) "" else "s")
        )
      )
      dbExecute(con, "COMMIT")
    },
    error = function(e) {
      dbExecute(con, "ROLLBACK")
      stop(e)
    }
  )

  log_event(
    "CLUSTER",
    "phylotrace_clusters",
    sprintf(
      "definition at <= %d alleles deleted, %d label(s) retired",
      thr,
      retired
    )
  )
  invisible(retired)
}

#' What these settings would produce, without writing anything.
#'
#' The answer to "what does this knob do" has to be reachable without minting a
#' name. Every real nomenclature pins its parameters precisely because a name
#' outlives the session that chose them (EnteroBase freezes a HierCC
#' designation once assigned; ReporTree's own workflow is to sweep thresholds
#' first and assign nomenclature afterwards). PhyloTrace lets the parameters
#' move, so it owes the same separation: explore here, commit with
#' `save_clusters()`.
#'
#' The Clusters panel calls this on every settings change, so everything it
#' can be handed instead of re-reading, it takes as an argument.
#'
#' @param db_path Character path to the database.
#' @param threshold Integer allelic distance.
#' @param min_completeness Percent of the scheme an isolate must have called.
#' @param na_policy One of `CLUSTER_NA_POLICIES`.
#' @param dist_fn Function with `phylo$compute_distance()`'s signature, so a
#'   caller holding a session distance cache can pass its `get()`. Under a
#'   pairwise policy that makes a changed threshold free and a changed gate a
#'   slice, which is what lets the panel recompute as the user types.
#' @param overview An already-loaded cgMLST overview, as `cluster_scope()`.
#' @param keys Named isolate -> profile hash vector for the anchors. NULL asks
#'   the database for the hashes it already has; it never re-hashes, so a
#'   database mid-import simply shows no anchors rather than stalling a redraw.
#' @return List of `threshold`, `min_completeness`, `na_policy`, `clustered`,
#'   `excluded`, `unclustered`, `clusters`, `largest`, `min_shared` (the fewest
#'   loci any pair was compared at, NA when unknown) and `loci` (the scheme's
#'   own count), `table` (a frame of
#'   `anchor` and `isolates`, largest cluster first), `redefines` - the
#'   sentence a save would log, or NULL when a save would simply update - and
#'   `changes`, what that redefinition does to the stored labels: `kept` and
#'   `retired` (labels) and `new` (how many are issued). NULL likewise.
#' @export
cluster_preview <- function(
  db_path,
  threshold,
  min_completeness = CLUSTER_MIN_COMPLETENESS,
  na_policy = CLUSTER_NA_POLICY,
  dist_fn = compute_distance,
  overview = NULL,
  keys = NULL
) {
  thr <- as.integer(threshold)
  gate <- .gate(min_completeness)
  policy <- .policy(na_policy)
  scope <- cluster_scope(db_path, overview, gate)
  dist <- if (length(scope$eligible) > 1L) {
    dist_fn(db_path, policy, scope$eligible)
  } else {
    NULL
  }
  members <- cluster_components(dist, thr)
  sizes <- lengths(members)
  keys <- keys %||% ready_profile_hashes(db_path) %||% character(0)

  runs <- cluster_runs(db_path)
  was <- runs[runs$threshold == thr, , drop = FALSE]
  redefines <- .definition_change(was, list(
    min_completeness = gate,
    na_policy = policy
  ))
  list(
    threshold = thr,
    min_completeness = gate,
    na_policy = policy,
    clustered = sum(sizes),
    excluded = length(scope$excluded),
    unclustered = length(scope$eligible) - sum(sizes),
    clusters = length(members),
    largest = if (length(sizes)) max(sizes) else 0L,
    min_shared = .min_shared(dist),
    loci = as.integer(scope$loci),
    # Same shape and order as `cluster_table()`'s, minus the label and serial,
    # which do not exist until a save issues them.
    table = data.frame(
      anchor = vapply(members, cluster_anchor, character(1), keys = keys),
      isolates = as.integer(sizes),
      members = vapply(members, .member_text, character(1)),
      stringsAsFactors = FALSE
    ),
    redefines = redefines,
    changes = if (!is.null(redefines)) {
      .label_changes(.stored_members(db_path, thr), members)
    }
  )
}

# What new settings do to the stored labels. A label stays only on a cluster of
# exactly the isolates it had: there it still means what a report citing it
# meant. Any other cluster gets a new one, because under other settings it is
# not the old cluster grown or shrunk but the answer to another question.
#
# `stored` is label -> `.member_text()`, `members` as `cluster_components()`.
.label_changes <- function(stored, members) {
  now <- vapply(members, .member_text, character(1))
  kept <- names(stored)[stored %in% now]
  list(
    kept = kept,
    retired = setdiff(names(stored), kept),
    new = length(members) - length(kept)
  )
}

# The settings a definition was created under, as the sentence its first
# history row carries. Kept inside `.clean_history()`'s whitelist - no angle
# brackets, no entities - because the history renders unescaped.
.run_detail <- function(run) {
  sprintf(
    "distance %d, gate %g%%, missing %s, %d cluster%s over %d isolate%s",
    as.integer(run$threshold),
    run$min_completeness,
    run$na_policy,
    run$clusters,
    if (identical(as.integer(run$clusters), 1L)) "" else "s",
    run$isolates,
    if (identical(as.integer(run$isolates), 1L)) "" else "s"
  )
}

# What changed between the stored definition and the one being written, as the
# sentence the history row carries - or NULL when nothing did, which is the
# ordinary case of re-running the same definition over changed data.
#
# The threshold is not compared: it is the assignment's key, so a different
# threshold is a different column, never a redefinition of this one.
.definition_change <- function(was, run) {
  if (is.null(was) || !nrow(was)) {
    return(NULL)
  }
  parts <- character(0)
  if (!isTRUE(all.equal(was$min_completeness[[1]], run$min_completeness))) {
    parts <- c(parts, sprintf(
      "gate %g%% to %g%%",
      was$min_completeness[[1]],
      run$min_completeness
    ))
  }
  if (!identical(was$na_policy[[1]], run$na_policy)) {
    parts <- c(parts, sprintf(
      "missing %s to %s",
      was$na_policy[[1]],
      run$na_policy
    ))
  }
  if (!length(parts)) {
    return(NULL)
  }
  paste(parts, collapse = ", ")
}

# A label that came out of this run smaller than the cluster table says it
# was, as one `shrunk` event each.
#
# `assign_cluster_labels()` reports a shrink by naming the isolates that left
# the cluster, which it finds by comparing the stored membership with the new
# one. Isolates *removed from the database* are not in either: their member
# rows went with them, so a cluster that lost two patients' isolates and
# nothing else looked, to the pure function, exactly like a cluster that had
# always been that size. The size on the label row is the only thing that
# still remembers, so the reduction is read from there.
#
# Deliberately beside that event rather than instead of it, and worded as a
# plain before-and-after: the two answer different questions - which
# surviving isolates left, and how many fewer there are - and when both
# happen at once both are true. No parentheses in the detail: the history
# reader's whitelist drops anything it cannot vouch for, and they are not on
# it.
.shrinkage <- function(labels, sizes, issued, active) {
  had <- setNames(suppressWarnings(as.integer(issued$isolates)), issued$label)
  known <- labels %in% active
  was <- rep(NA_integer_, length(labels))
  was[known] <- unname(had[labels[known]])
  smaller <- !is.na(was) & was > sizes
  data.frame(
    label = labels[smaller],
    now = as.integer(sizes[smaller]),
    was = was[smaller],
    stringsAsFactors = FALSE
  )
}

# Those same reductions as history rows.
.shrink_events <- function(shrank) {
  .events_frame(lapply(seq_len(nrow(shrank)), function(i) {
    c(
      "shrunk",
      shrank$label[[i]],
      sprintf(
        "%d isolate%s, down from %d",
        shrank$now[[i]],
        if (shrank$now[[i]] == 1L) "" else "s",
        shrank$was[[i]]
      )
    )
  }))
}

# The whole write, in one transaction: a half-saved assignment would hand the
# next run a previous state that never existed.
.write_run <- function(db_path, run, members, anchors, scope, now) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  .ensure_tables(con)

  thr <- run$threshold
  # BEGIN IMMEDIATE, not a plain BEGIN: the previous assignment is read inside
  # this transaction and decides the names written at the end of it, so the
  # write lock has to be held across the read.
  dbExecute(con, "BEGIN IMMEDIATE")
  named <- NULL
  tryCatch(
    {
      stored <- .clean_members(dbGetQuery(
        con,
        "SELECT isolate, label, status FROM phylotrace_cluster_members
          WHERE threshold = ?",
        params = list(thr)
      ))
      previous <- setNames(stored$label, stored$isolate)
      previous <- previous[!is.na(previous)]
      issued <- dbGetQuery(
        con,
        "SELECT label, serial, retired, isolates FROM phylotrace_clusters
          WHERE threshold = ?",
        params = list(thr)
      )
      serials <- .label_serials(issued)
      # The labels the cluster table still presents as current. Read beside
      # the serials rather than derived from `previous`, because the two can
      # disagree: removing every isolate of a cluster deletes its member rows,
      # so the label vanishes from `previous` while still standing in this
      # table. See the retirement sweep below.
      active <- intersect(names(serials), issued$label[is.na(issued$retired)])

      # A different gate or missing-value policy is a different question, not
      # new data: the partition it produces is not an evolution of the stored
      # one, so only a cluster of exactly the same isolates keeps its label
      # (see `.label_changes()`). Read the definition inside the transaction
      # for the same reason the labels are.
      was <- .clean_runs(dbGetQuery(
        con,
        "SELECT * FROM phylotrace_cluster_runs WHERE threshold = ?",
        params = list(thr)
      ))
      change <- .definition_change(was, run)
      if (!is.null(change)) {
        effect <- .label_changes(
          vapply(split(names(previous), unname(previous)), .member_text, character(1)),
          members
        )
        previous <- previous[previous %in% effect$kept]
        # Still in the way of a new serial when the cluster table lost it.
        lost <- setdiff(effect$retired, names(serials))
        serials <- c(serials, setNames(.serial_of(lost), lost))
      }

      # Serials carry over even then, so a retired label is never handed to a
      # second, different cluster.
      named <- assign_cluster_labels(members, anchors, previous, serials)

      # Every label this table still presents as current that the run did not
      # issue and `assign_cluster_labels()` did not already account for.
      #
      # It sees only what the member rows remember, and those are deleted with
      # the isolates themselves: remove every isolate of a cluster - a purge, a
      # re-typing, an overwriting merge - and its label leaves no trace for the
      # next run to retire, so it stayed live for ever. The Clusters table then
      # listed a cluster that no longer existed, with the isolate count it had
      # on the day it vanished, and every figure drawn from those rows counted
      # it: a database whose 253 isolates had been typed again showed 4
      # clusters over 498 isolates, two of them ghosts of the first run.
      #
      # Swept here rather than in `assign_cluster_labels()` because only the
      # transaction can see the cluster table; the pure function is still the
      # one that decides what the labels of a run *are*.
      orphans <- setdiff(
        active,
        c(named$labels, named$retired, if (!is.null(change)) effect$retired)
      )
      if (!is.null(change)) {
        named$retired <- c(effect$retired, orphans)
        # One line, not one per label: the labels did not each do something,
        # the assignment was replaced.
        named$events <- .events_frame(list(c(
          "redefined",
          cluster_column(thr),
          sprintf(
            "%s, %d kept, %d retired, %d new",
            change,
            length(effect$kept),
            length(effect$retired) + length(orphans),
            effect$new
          )
        )))
      } else if (!nrow(was)) {
        # The definition's own birth, ahead of the labels it issued. Without
        # it the history opened on a list of PT- numbers with nothing saying
        # what question they answer, and the settings they were drawn under -
        # the thing a reader tracing an old label actually needs - were
        # recorded nowhere but the run row, which a later redefinition
        # overwrites. `.definition_change()` covers every change after this
        # one; this is the only event that states the starting point.
        named$events <- rbind(
          .events_frame(list(c("defined", cluster_column(thr), .run_detail(run)))),
          named$events
        )
      }
      # Outside a redefinition each one is its own event, exactly as a label
      # retired the ordinary way: the data did move, and the history is where
      # a reader tracing the label finds out when it stopped meaning anything.
      if (is.null(change) && length(orphans)) {
        named$retired <- c(named$retired, orphans)
        named$events <- rbind(
          named$events,
          .events_frame(lapply(orphans, function(l) c("retired", l, NA_character_)))
        )
      }
      # Carried on the result as well as written to the history: the alert
      # cannot work it out either, for exactly the same reason.
      named$shrank <- if (is.null(change)) {
        .shrinkage(named$labels, lengths(members), issued, active)
      } else {
        # A redefinition answers another question, so its labels are not the
        # old ones grown or shrunk and a before-and-after would be comparing
        # two different things. It has its own one-line summary.
        .shrinkage(character(0), integer(0), issued, active)
      }
      if (nrow(named$shrank)) {
        named$events <- rbind(named$events, .shrink_events(named$shrank))
      }

      dbExecute(
        con,
        "DELETE FROM phylotrace_cluster_runs WHERE threshold = ?",
        params = list(thr)
      )
      dbExecute(
        con,
        "INSERT INTO phylotrace_cluster_runs
           (threshold, na_policy, min_completeness, min_called, min_shared,
            scheme_version, loci, isolates, excluded, clusters,
            isolates_digest, created)
         VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
        params = unname(as.list(run))
      )

      dbExecute(
        con,
        "DELETE FROM phylotrace_cluster_members WHERE threshold = ?",
        params = list(thr)
      )
      rows <- .member_rows(thr, members, named$labels, scope)
      if (nrow(rows)) {
        dbExecute(
          con,
          "INSERT INTO phylotrace_cluster_members
             (threshold, isolate, label, status) VALUES (?, ?, ?, ?)",
          params = list(rows$threshold, rows$isolate, rows$label, rows$status)
        )
      }

      # Labels are append-only. A label seen again has its size and anchor
      # refreshed and any retirement lifted; one no longer in use is stamped.
      if (length(members)) {
        dbExecute(
          con,
          "INSERT INTO phylotrace_clusters
             (threshold, label, serial, anchor, isolates, created, retired)
           VALUES (?, ?, ?, ?, ?, ?, NULL)
           ON CONFLICT(threshold, label) DO UPDATE SET
             anchor = excluded.anchor,
             isolates = excluded.isolates,
             retired = NULL",
          params = list(
            rep(thr, length(members)),
            named$labels,
            .serial_of(named$labels),
            anchors,
            lengths(members),
            rep(now, length(members))
          )
        )
      }
      if (length(named$retired)) {
        dbExecute(
          con,
          "UPDATE phylotrace_clusters SET retired = ?
            WHERE threshold = ? AND label = ?",
          params = list(
            rep(now, length(named$retired)),
            rep(thr, length(named$retired)),
            named$retired
          )
        )
      }

      if (nrow(named$events)) {
        dbExecute(
          con,
          "INSERT INTO phylotrace_cluster_history
             (threshold, at, event, label, detail) VALUES (?, ?, ?, ?, ?)",
          params = list(
            rep(thr, nrow(named$events)),
            rep(now, nrow(named$events)),
            named$events$event,
            named$events$label,
            named$events$detail
          )
        )
      }
      dbExecute(con, "COMMIT")
    },
    error = function(e) {
      dbExecute(con, "ROLLBACK")
      stop(e)
    }
  )
  invisible(named)
}

# label -> serial for every label the cluster table still lists at a
# threshold. Rows this module could not have written are dropped, exactly as
# `.read_clusters()` drops them, so a foreign file cannot steer the numbering.
.label_serials <- function(df) {
  if (!nrow(df)) {
    return(stats::setNames(integer(0), character(0)))
  }
  label <- as.character(df$label)
  serial <- suppressWarnings(as.integer(df$serial))
  ok <- grepl(.LABEL_RE, label) & !is.na(serial)
  setNames(serial[ok], label[ok])
}

# One row per isolate the run looked at, in the three states it can be in. The
# states are stored rather than derived so that a later read does not have to
# re-run the gate to tell "no cluster" from "not clusterable".
.member_rows <- function(threshold, members, labels, scope) {
  clustered <- unlist(members, use.names = FALSE) %||% character(0)
  lab <- rep(labels, lengths(members))
  lone <- setdiff(scope$eligible, clustered)
  isolate <- c(clustered, lone, scope$excluded)

  data.frame(
    # Repeated by hand: nothing recycles to no rows, and there are none once
    # every isolate was removed.
    threshold = rep(threshold, length(isolate)),
    isolate = isolate,
    label = c(lab, rep(NA_character_, length(lone) + length(scope$excluded))),
    status = c(
      rep("clustered", length(clustered)),
      rep("unclustered", length(lone)),
      rep("excluded", length(scope$excluded))
    ),
    stringsAsFactors = FALSE
  )
}

.read_table <- function(db_path, table, sql, params, cols) {
  empty <- as.data.frame(
    setNames(rep(list(character(0)), length(cols)), cols),
    stringsAsFactors = FALSE
  )
  if (!.usable(db_path)) {
    return(empty)
  }
  con <- tryCatch(connect(db_path), error = or_log("Opening the database for its clusters"))
  if (is.null(con)) {
    return(empty)
  }
  on.exit(dbDisconnect(con))
  # A database written before this feature, or by another tool, simply has no
  # clusters - not an error worth showing anyone.
  if (!table %in% dbListTables(con)) {
    return(empty)
  }
  # A table of this name in a foreign file need not have the columns this
  # query asks for. That is a reason to show no clusters, not to fail the read
  # that was really about metadata - but it is logged, because a swallowed
  # error here is indistinguishable from an empty database.
  tryCatch(
    if (length(params)) {
      dbGetQuery(con, sql, params = params)
    } else {
      dbGetQuery(con, sql)
    },
    error = function(e) {
      log_event("CLUSTER", table, paste("unreadable:", conditionMessage(e)))
      empty
    }
  )
}

# Anything that does not look like this module's own output is dropped. The
# file may have come from another laboratory.
.clean_members <- function(df) {
  if (!nrow(df)) {
    return(df)
  }
  df$isolate <- as.character(df$isolate)
  df$label <- as.character(df$label)
  df$status <- as.character(df$status)
  ok <- !is.na(df$isolate) &
    nzchar(df$isolate) &
    df$status %in% .STATUSES &
    (is.na(df$label) | grepl(.LABEL_RE, df$label))
  df[ok, , drop = FALSE]
}

.read_clusters <- function(db_path, threshold) {
  out <- .read_table(
    db_path,
    "phylotrace_clusters",
    "SELECT label, serial, anchor, isolates, created, retired
       FROM phylotrace_clusters WHERE threshold = ?",
    list(as.integer(threshold)),
    c("label", "serial", "anchor", "isolates", "created", "retired")
  )
  if (!nrow(out)) {
    return(out)
  }
  out$label <- as.character(out$label)
  out$serial <- suppressWarnings(as.integer(out$serial))
  out$anchor <- as.character(out$anchor)
  # Shown in the panel, so it is text from a file like everything else here.
  out$created <- as.character(out$created)
  out$created[!grepl("^[0-9 :-]{0,40}$", out$created)] <- NA
  ok <- grepl(.LABEL_RE, out$label) &
    !is.na(out$serial) &
    (is.na(out$anchor) | grepl(.ANCHOR_RE, out$anchor))
  out[ok, , drop = FALSE]
}

# SQLite's column affinity is a preference, not a constraint: a file from
# elsewhere can hold "abc" in `isolates` or 2.5 in `clusters`. Everything the
# caption formats as a number is coerced here, and a row whose threshold is
# not a number is not a run at all.
.clean_runs <- function(df) {
  if (!nrow(df)) {
    return(df)
  }
  # A run saved before this column existed simply has no answer, and a read
  # never runs the DDL that would add it. Same shape either way, so no caller
  # has to ask which release wrote the row.
  if (is.null(df$min_shared)) {
    df$min_shared <- NA_integer_
  }
  for (col in c("threshold", "loci", "isolates", "excluded", "clusters", "min_shared")) {
    df[[col]] <- suppressWarnings(as.integer(df[[col]]))
  }
  for (col in c("min_completeness", "min_called")) {
    df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  }
  for (col in c("na_policy", "scheme_version", "isolates_digest", "created")) {
    df[[col]] <- as.character(df[[col]])
  }
  # The gate and the policy are read back out of a file another laboratory may
  # have written, and both are fed to code that assumes they are in range: a
  # run carrying a gate of 999 or a policy nothing implements is not a run.
  ok <- !is.na(df$threshold) &
    !is.na(df$isolates) &
    !is.na(df$excluded) &
    !is.na(df$clusters) &
    !is.na(df$min_completeness) &
    df$min_completeness >= 0 &
    df$min_completeness <= 100 &
    df$na_policy %in% CLUSTER_NA_POLICIES
  df[ok, , drop = FALSE]
}

#' The stored runs, newest threshold first.
#' @param db_path Character path to the database.
#' @return Data frame of run rows, empty when none are stored.
#' @export
cluster_runs <- function(db_path) {
  .clean_runs(.read_table(
    db_path,
    "phylotrace_cluster_runs",
    "SELECT * FROM phylotrace_cluster_runs ORDER BY threshold",
    list(),
    c(
      "threshold", "na_policy", "min_completeness", "min_called", "min_shared",
      "scheme_version", "loci", "isolates", "excluded", "clusters",
      "isolates_digest", "created"
    )
  ))
}

#' Whether a database has isolates to cluster and nothing saved that does.
#'
#' The question the prompt shown on opening a database asks. Both halves
#' matter: a database with no definition and no typed isolate has nothing to
#' define a cluster over, and telling its owner to go and set one up before
#' they have typed anything is noise. One connection and two counts, because
#' this runs on every open; `cluster_scope()` answers a richer version of the
#' same question but loads the whole cgMLST overview to do it.
#'
#' @param db_path Character path to the database.
#' @return TRUE when at least one isolate is typed and no run is stored.
#' @export
cluster_setup_pending <- function(db_path) {
  if (!.usable(db_path)) {
    return(FALSE)
  }
  con <- tryCatch(connect(db_path), error = or_log("Opening the database for its clusters"))
  if (is.null(con)) {
    return(FALSE)
  }
  on.exit(dbDisconnect(con))
  tables <- tryCatch(
    dbListTables(con),
    error = or_log("Listing the database tables", character(0))
  )
  if (!"mlst" %in% tables) {
    return(FALSE)
  }
  # The reference strain is a row in `mlst` like any other and is not an
  # isolate anyone clusters, so a database holding only it is empty here.
  typed <- tryCatch(
    dbGetQuery(
      con,
      "SELECT COUNT(DISTINCT souche) AS n FROM mlst WHERE souche IS NOT ?",
      params = list(REF_SOUCHE)
    )$n,
    error = or_log("Counting the typed isolates", 0L)
  )
  if (!length(typed) || is.na(typed) || typed < 1L) {
    return(FALSE)
  }
  if (!"phylotrace_cluster_runs" %in% tables) {
    return(TRUE)
  }
  runs <- tryCatch(
    dbGetQuery(con, "SELECT COUNT(*) AS n FROM phylotrace_cluster_runs")$n,
    error = or_log("Counting the cluster definitions", NA_integer_)
  )
  isTRUE(length(runs) == 1L && !is.na(runs) && runs == 0L)
}

#' The clusters stored at one threshold, with their anchors.
#' @param db_path Character path to the database.
#' @param threshold Integer allelic distance.
#' @param include_retired Keep labels no longer in use.
#' @return Data frame of `label`, `serial`, `anchor`, `isolates`, `retired`.
#' @export
cluster_table <- function(db_path, threshold, include_retired = FALSE) {
  out <- .read_clusters(db_path, threshold)
  if (!nrow(out)) {
    return(out)
  }
  if (!include_retired) {
    out <- out[is.na(out$retired), , drop = FALSE]
  }
  out$members <- .stored_members(db_path, threshold)[out$label]
  out
}

# Isolate names per label, one comma-separated string each, as the panel and
# its CSV show them. Sorted, so the same cluster reads the same way whatever
# order the rows came back in.
.member_text <- function(x) paste(sort(x), collapse = ", ")

# The members of each live label at one threshold. A retired label's member
# rows are deleted with the run, so it reads NA rather than empty: nobody is
# recorded in it any more, which is not the same as it having had nobody.
.stored_members <- function(db_path, threshold) {
  rows <- .clean_members(.read_table(
    db_path,
    "phylotrace_cluster_members",
    "SELECT isolate, label, status FROM phylotrace_cluster_members
       WHERE threshold = ? AND status = 'clustered'",
    list(as.integer(threshold)),
    c("isolate", "label", "status")
  ))
  if (!nrow(rows)) {
    return(setNames(character(0), character(0)))
  }
  vapply(split(rows$isolate, rows$label), .member_text, character(1))
}

#' What happened to the labels at one threshold, newest first.
# Same reason as `.clean_members()`: the Label History card shows this text,
# and the file it came from may be a colleague's. The event and the detail are
# written by this module, so anything that does not look like it is dropped.
.clean_history <- function(df) {
  if (!nrow(df)) {
    return(df)
  }
  df$label <- as.character(df$label)
  df$event <- as.character(df$event)
  df$detail <- as.character(df$detail)
  df$at <- as.character(df$at)
  # The whitelist stays deliberately narrow - no angle brackets, no entities -
  # because `key_value_table()` renders with escape = FALSE. `%` and `_` are
  # here for the redefinition detail ("gate 90% to 85%, missing ignore_na ...").
  ok <- grepl(.HISTORY_SUBJECT_RE, df$label) &
    df$event %in% .EVENTS &
    (is.na(df$detail) | grepl("^[A-Za-z0-9 ,.%_-]{0,200}$", df$detail))
  df[ok, , drop = FALSE]
}

#' @param db_path Character path to the database.
#' @param threshold Integer allelic distance, or NULL for every threshold.
#' @return Data frame of `threshold`, `at`, `event`, `label`, `detail`.
#' @export
cluster_history <- function(db_path, threshold = NULL) {
  if (is.null(threshold)) {
    return(.clean_history(.read_table(
      db_path,
      "phylotrace_cluster_history",
      "SELECT threshold, at, event, label, detail FROM phylotrace_cluster_history
        ORDER BY id DESC",
      list(),
      c("threshold", "at", "event", "label", "detail")
    )))
  }
  .clean_history(.read_table(
    db_path,
    "phylotrace_cluster_history",
    "SELECT threshold, at, event, label, detail FROM phylotrace_cluster_history
      WHERE threshold = ? ORDER BY id DESC",
    list(as.integer(threshold)),
    c("threshold", "at", "event", "label", "detail")
  ))
}

#' Whether a stored run still describes the database.
#'
#' Compares the fingerprint of what the run saw with the isolates in scope now,
#' so the answer is a fact and not a count. A stale run is reported, never
#' silently recomputed: a stored name that moves on its own is worse than one
#' the user is told to refresh.
#'
#' @param db_path Character path to the database.
#' @param threshold Integer allelic distance.
#' @param overview An already-loaded cgMLST overview, as `cluster_scope()`.
#' @param keys Already-read profile hashes, as `ready_profile_hashes()`.
#' @return TRUE when the scope has changed since the run, FALSE when it has
#'   not, NA when nothing is stored at this threshold or the question cannot
#'   be answered without re-hashing the database.
#' @export
cluster_stale <- function(
  db_path,
  threshold,
  overview = NULL,
  keys = ready_profile_hashes(db_path)
) {
  runs <- cluster_runs(db_path)
  row <- runs[runs$threshold == as.integer(threshold), , drop = FALSE]
  if (!nrow(row)) {
    return(NA)
  }
  # Deliberately the reader that refuses to re-hash: this runs on a redraw,
  # and staging a copy of the whole database to answer "is this still
  # current?" would cost more than the answer is worth.
  if (!length(keys)) {
    return(NA)
  }
  # The run's own gate, not the current default or whatever the control says:
  # the question is whether the isolates have moved under the assignment that
  # was saved, and a different gate is a different assignment, not a stale one.
  scope <- cluster_scope(db_path, overview, row$min_completeness[[1]])
  !identical(.scope_digest(scope$eligible, keys), row$isolates_digest[[1]])
}

#' The saved definitions whose isolates changed since they were run.
#'
#' Reads every isolate's profile hash, which takes seconds on a thousand
#' isolates, and only when a definition is saved: for when a database is opened
#' or a report is written, not for a redraw.
#'
#' @param db_path Character path to the database.
#' @param overview,keys What the caller has read already, as [cluster_stale()].
#'   Only evaluated when a definition is saved.
#' @return Integer vector of allelic distances, empty when all are current.
#' @export
stale_definitions <- function(
  db_path,
  overview = load_cgmlst_overview(db_path),
  keys = ready_profile_hashes(db_path)
) {
  thresholds <- cluster_runs(db_path)$threshold
  if (!length(thresholds) || !length(keys)) {
    return(integer(0))
  }
  Filter(
    function(thr) isTRUE(cluster_stale(db_path, thr, overview, keys)),
    thresholds
  )
}

#' The stored assignments as one wide frame.
#'
#' One column per threshold, named by `cluster_column()`.
#'
#' @param db_path Character path to the database.
#' @return Data frame with an `isolate` column, or NULL when nothing is stored.
#' @export
load_clusters <- function(db_path) {
  rows <- .clean_members(.read_table(
    db_path,
    "phylotrace_cluster_members",
    "SELECT threshold, isolate, label, status FROM phylotrace_cluster_members",
    list(),
    c("threshold", "isolate", "label", "status")
  ))
  if (!nrow(rows)) {
    return(NULL)
  }
  rows$threshold <- suppressWarnings(as.integer(rows$threshold))
  rows <- rows[!is.na(rows$threshold), , drop = FALSE]
  if (!nrow(rows)) {
    return(NULL)
  }

  rows$value <- ifelse(
    rows$status == "clustered",
    rows$label,
    ifelse(rows$status == "excluded", CLUSTER_INCOMPLETE, CLUSTER_UNCLUSTERED)
  )
  isolates <- sort(unique(rows$isolate))
  out <- data.frame(isolate = isolates, stringsAsFactors = FALSE)
  for (thr in sort(unique(rows$threshold))) {
    part <- rows[rows$threshold == thr, , drop = FALSE]
    out[[cluster_column(thr)]] <- part$value[match(isolates, part$isolate)]
  }
  out
}

#' Append the stored cluster columns to a metadata frame.
#'
#' Display only, like the MLST and AMR appenders: the Browse Entries grid shows
#' them read-only and strips them before a save.
#'
#' @param meta Metadata data frame with an `isolate` column.
#' @param db_path Character path to the database.
#' @return `meta` with the cluster columns added, their names recorded in the
#'   `"cluster_cols"` attribute.
#' @export
append_cluster <- function(meta, db_path) {
  if (
    !is.data.frame(meta) || !nrow(meta) || isFALSE("isolate" %in% names(meta))
  ) {
    return(meta)
  }

  appended <- character(0)
  wide <- load_clusters(db_path)
  if (!is.null(wide)) {
    add <- setdiff(names(wide), c("isolate", names(meta)))
    if (length(add)) {
      idx <- match(meta$isolate, wide$isolate)
      for (col in add) {
        meta[[col]] <- wide[[col]][idx]
      }
      appended <- add
    }
  }

  attr(meta, "cluster_cols") <- appended
  meta
}

#' The one sentence that has to accompany a stored cluster.
#'
#' Computed once and reused verbatim in the panel and in reports, so the two
#' cannot drift apart. It names everything a second laboratory needs in order
#' to get the same answer, and says plainly what the label is not.
#'
#' @param run One row of `cluster_runs()`.
#' @param short Return only the settings and counts, without the caveats. The
#'   panel uses this: it has a hint of its own to carry them, and a paragraph
#'   of prose under a button is a paragraph nobody reads. A report has no such
#'   hint, so it takes the whole thing.
#' @return Character of length one, or `NA_character_` for no run.
#' @export
cluster_run_caption <- function(run, short = FALSE) {
  if (is.null(run) || !is.data.frame(run) || !nrow(run)) {
    return(NA_character_)
  }
  run <- run[1, , drop = FALSE]
  scheme <- if (is.na(run$scheme_version) || !nzchar(run$scheme_version)) {
    "the database's scheme"
  } else {
    paste("scheme version", run$scheme_version)
  }
  policy <- CLUSTER_NA_LABELS[[run$na_policy]]
  # Two isolates each at the gate can still share only 2 * gate - 100 percent
  # of the scheme, and a distance counted over fewer loci reads low. Saying so
  # costs a clause and is the difference between a number and an honest number.
  shared <- max(0, 2 * run$min_completeness - 100)

  # `run$isolates` is what the run *looked at* - every typed isolate at or
  # above the gate - not what ended up in a cluster, which the row does not
  # carry (it is the sum of the member counts). The sentence used to read
  # "%d isolate(s) in %d cluster(s)" off it, which overstated the clustered
  # count by however many isolates stood alone: 1,068 in 37 clusters where
  # 1,042 were clustered and 26 were in none. Said as a denominator it is
  # true, and the panel's tiles carry the breakdown.
  head <- sprintf(
    paste0(
      "Single linkage at \u2264 %d alleles over %s (%s loci), gate %g%%, %s. ",
      "%d cluster(s) over %d isolate(s) at or above the gate; %d below it.%s"
    ),
    run$threshold,
    scheme,
    format(run$loci, big.mark = ","),
    run$min_completeness,
    policy,
    run$clusters,
    run$isolates,
    run$excluded,
    # How much of the scheme the distances actually rest on. Under "omit" this
    # is the whole story and the gate says nothing about it, so it belongs in
    # the short caption too - the one a report carries.
    if (is.na(run$min_shared)) {
      ""
    } else {
      sprintf(
        " No pair was compared at fewer than %s loci.",
        format(run$min_shared, big.mark = ",")
      )
    }
  )
  if (isTRUE(short)) {
    return(head)
  }

  paste0(
    head,
    sprintf(
      paste0(
        " Two isolates at the gate may share as little as %g%% of the ",
        "scheme, so a distance can read low. "
      ),
      shared
    ),
    "Labels (PT-) are local to this database and to this distance. The ",
    "anchor is the smallest allele-profile hash in the cluster and is the ",
    "same in any laboratory holding the same isolates; it is not a ",
    "cgMLST.org complex type, an EnteroBase HierCC code or a BIGSdb LIN ",
    "code, and no authority has issued it. Single linkage bounds the ",
    "distance to the nearest member, not the width of the cluster: a chain ",
    "of near-identical isolates can span far more than the distance end to ",
    "end. A threshold is a triage trigger, not evidence of transmission."
  )
}
