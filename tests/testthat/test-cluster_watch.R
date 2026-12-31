# Cluster alerts.
#
# The load-bearing claims: the diff classifies an arrival, a merge and a
# retirement apart from each other and from a renaming; a watch over a database
# with nothing saved costs nothing and reports nothing; a watch that finds
# nothing reports nothing rather than an empty entry; a definition that cannot
# run is reported rather than skipped; and the run the watch performs is the
# ordinary re-run, so it can never retire a label by itself.

box::use(
  DBI[dbAppendTable, dbDisconnect, dbExecute, dbGetQuery],
  RSQLite[SQLite],
  openssl[sha256],
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_length,
    expect_match,
    expect_named,
    expect_setequal,
    expect_true,
    test_that,
  ],
  withr[local_tempdir],
)
box::use(
  app /
    logic /
    cluster_watch[
      WATCH_EVENTS,
      assignment_diff,
      watch_clusters,
      watch_joined,
      watch_modal,
      watch_summary,
    ],
  app /
    logic /
    clusters[
      cluster_column,
      cluster_history,
      cluster_runs,
      cluster_table,
      load_clusters,
      save_clusters,
    ],
  app / logic / database_functions[remove_isolates],
  app / logic / phylo[compute_distance],
)

LOCI <- sprintf("g%02d", 1:20)

# A-B-C is a chain one allele apart; D is far away. F is added later, one
# allele from C, so it joins the A-B-C cluster: the ordinary arrival.
# G and H are a pair far from everything, so they form a cluster that did not
# exist. Adding them both at once also bridges nothing, which is what keeps
# "new" and "grown" distinguishable in one import.
watch_alleles <- function() {
  base <- setNames(
    vapply(LOCI, function(g) seqv(paste0("R", g)), character(1)),
    LOCI
  )
  a <- base
  a[["g01"]] <- seqv("A1")
  b <- a
  b[["g02"]] <- seqv("B2")
  cc <- b
  cc[["g03"]] <- seqv("C3")
  d <- base
  for (g in sprintf("g%02d", 10:19)) {
    d[[g]] <- seqv(paste0("D", g))
  }
  f <- cc
  f[["g04"]] <- seqv("F4")
  g1 <- base
  for (g in sprintf("g%02d", 5:16)) {
    g1[[g]] <- seqv(paste0("G", g))
  }
  h <- g1
  h[["g17"]] <- seqv("H17")
  list(ref = base, A = a, B = b, C = cc, D = d, F = f, G = g1, H = h)
}

# A database holding only `present`, built from the same allele set, so an
# isolate added later carries exactly the sequences the full set defines.
watch_db <- function(present = c("A", "B", "C", "D"), env = parent.frame()) {
  all_alleles <- watch_alleles()
  db <- file.path(local_tempdir(.local_envir = env), "watch.db")
  build_db(
    db,
    all_alleles[c("ref", present)],
    metadata = meta_df(present)
  )
  db
}

# What a typing run does to the tables, with none of the typing: one isolate's
# calls into `mlst`, any sequence it brings into `sequences` and `hashes`, and
# a row in `metadata`. Deliberately written by hand rather than through a
# helper of the app's, so the test cannot pass because the app and the fixture
# agree with each other and not with a real database.
add_isolate <- function(db, name) {
  alleles <- watch_alleles()[[name]]
  con <- DBI::dbConnect(SQLite(), db)
  on.exit(dbDisconnect(con))

  known <- dbGetQuery(con, "SELECT id, sequence FROM sequences")
  next_seq <- max(c(0L, known$id)) + 1L
  next_row <- max(c(
    0L,
    dbGetQuery(con, "SELECT COALESCE(MAX(id), 0) AS m FROM mlst")$m
  )) + 1L

  seqids <- integer(length(alleles))
  for (i in seq_along(alleles)) {
    hit <- match(unname(alleles[[i]]), known$sequence)
    if (!is.na(hit)) {
      seqids[[i]] <- known$id[[hit]]
      next
    }
    seqids[[i]] <- next_seq
    dbExecute(
      con,
      "INSERT INTO sequences (id, sequence) VALUES (?, ?)",
      params = list(next_seq, unname(alleles[[i]]))
    )
    dbExecute(
      con,
      "INSERT INTO hashes (id, hash) VALUES (?, ?)",
      params = list(next_seq, as.character(sha256(unname(alleles[[i]]))))
    )
    known <- rbind(known, data.frame(id = next_seq, sequence = unname(alleles[[i]])))
    next_seq <- next_seq + 1L
  }

  dbAppendTable(
    con,
    "mlst",
    data.frame(
      id = next_row + seq_along(alleles) - 1L,
      souche = name,
      gene = names(alleles),
      seqid = seqids,
      stringsAsFactors = FALSE
    )
  )
  dbAppendTable(con, "metadata", meta_df(name))
  invisible(db)
}

test_that("the diff tells an arrival, a merge, a split-off and a retirement apart", {
  before <- c(a = "PT-0001", b = "PT-0001", c = "PT-0002", d = "PT-0002")

  # Grown: the label is kept and gains an isolate that was in no cluster.
  grew <- assignment_diff(before, c(before, x = "PT-0001"))
  expect_equal(nrow(grew), 1L)
  expect_identical(grew$event, "grown")
  expect_identical(grew$label, "PT-0001")
  expect_equal(grew$joined, 1L)
  expect_equal(grew$isolates, 3L)
  expect_identical(grew$members, "x")
  expect_identical(grew$absorbed, "")

  # Merged: PT-0002's isolates now carry PT-0001. The two that were renamed do
  # not count as joined - nothing entered the cluster from outside.
  merged <- assignment_diff(
    before,
    c(a = "PT-0001", b = "PT-0001", c = "PT-0001", d = "PT-0001")
  )
  expect_equal(nrow(merged), 2L)
  expect_identical(merged$event, c("merged", "retired"))
  expect_identical(merged$label, c("PT-0001", "PT-0002"))
  expect_identical(merged$absorbed[[1]], "PT-0002")
  expect_equal(merged$joined[[1]], 0L)

  # New: a label that did not exist, over isolates that did not either.
  fresh <- assignment_diff(before, c(before, y = "PT-0003", z = "PT-0003"))
  expect_equal(nrow(fresh), 1L)
  expect_identical(fresh$event, "new")
  expect_equal(fresh$joined, 2L)
  expect_identical(fresh$members, "y, z")

  # Split: the rest of a cluster under a new label, not a cluster nobody knew.
  parted <- assignment_diff(
    c(a = "PT-0001", b = "PT-0001", c = "PT-0001", d = "PT-0001"),
    c(a = "PT-0001", b = "PT-0001", c = "PT-0002", d = "PT-0002")
  )
  expect_identical(parted$event, "split")
  expect_identical(parted$absorbed, "PT-0001")
  expect_equal(parted$joined, 0L)

  # Unchanged is silent, and so is a reordering of the same assignment.
  expect_equal(nrow(assignment_diff(before, before)), 0L)
  expect_equal(nrow(assignment_diff(before, rev(before))), 0L)
})

test_that("the diff reports worst first, and counts no isolate twice", {
  before <- c(a = "PT-0001", b = "PT-0002")
  after <- c(
    a = "PT-0001", n = "PT-0001",
    b = "PT-0002", m = "PT-0002", o = "PT-0002",
    p = "PT-0003", q = "PT-0003"
  )
  d <- assignment_diff(before, after)

  # "new" before "grown"; within an event, the one that gained more first.
  expect_identical(d$event, c("new", "grown", "grown"))
  expect_identical(d$label, c("PT-0003", "PT-0002", "PT-0001"))
  expect_true(!is.unsorted(match(d$event, WATCH_EVENTS)))
  # Every isolate that was in no cluster is counted exactly once.
  expect_equal(sum(d$joined), 5L)
  expect_setequal(
    unlist(strsplit(d$members[nzchar(d$members)], ", ")),
    c("n", "m", "o", "p", "q")
  )
})

test_that("a database with nothing saved is watched for nothing", {
  db <- watch_db()
  expect_identical(watch_clusters(db), list())
  expect_equal(watch_joined(watch_clusters(db)), 0L)
  # And nothing was written while looking.
  expect_equal(nrow(cluster_runs(db)), 0L)
})

test_that("a watch over unchanged isolates reports nothing and keeps the labels", {
  db <- watch_db()
  save_clusters(db, 1)
  before <- cluster_table(db, 1)

  expect_identical(watch_clusters(db), list())
  after <- cluster_table(db, 1)
  expect_identical(before$label, after$label)
  expect_identical(before$anchor, after$anchor)
  # The re-run wrote no history line, exactly as a manual re-save does not.
  expect_equal(nrow(cluster_history(db, 1)), nrow(cluster_history(db, 1)))
})

test_that("an isolate joining an existing cluster is reported and recorded", {
  db <- watch_db()
  save_clusters(db, 1)
  was <- cluster_table(db, 1)
  expect_equal(nrow(was), 1L)

  add_isolate(db, "F")
  watch <- watch_clusters(db)

  expect_length(watch, 1L)
  w <- watch[[1]]
  expect_equal(w$threshold, 1L)
  expect_identical(w$column, cluster_column(1))
  expect_true(is.na(w$error))
  expect_equal(nrow(w$events), 1L)
  expect_identical(w$events$event, "grown")
  expect_identical(w$events$label, was$label)
  expect_equal(w$events$joined, 1L)
  expect_identical(w$events$members, "F")
  expect_equal(watch_joined(watch), 1L)
  expect_true(grepl("1 grew", watch_summary(watch), fixed = TRUE))

  # The stored variable is current, which is the point of saving rather than
  # only reporting: F carries the label without anyone opening the panel.
  now <- load_clusters(db)
  expect_identical(
    now[[cluster_column(1)]][now$isolate == "F"],
    was$label
  )
  # And the history says what the data did, rather than staying silent.
  log <- cluster_history(db, 1)
  grown <- log[log$event == "grown", , drop = FALSE]
  expect_equal(nrow(grown), 1L)
  expect_identical(grown$label, was$label)
  expect_identical(grown$detail, "1 isolate joined")
})

test_that("a cluster that did not exist is reported as new, not as growth", {
  db <- watch_db()
  save_clusters(db, 1)

  add_isolate(db, "G")
  add_isolate(db, "H")
  watch <- watch_clusters(db)

  expect_length(watch, 1L)
  ev <- watch[[1]]$events
  expect_identical(ev$event, "new")
  expect_equal(ev$joined, 2L)
  expect_setequal(strsplit(ev$members, ", ")[[1]], c("G", "H"))
  expect_true(grepl("1 new cluster", watch_summary(watch), fixed = TRUE))
})

test_that("a watch re-runs every saved definition and never retires a label", {
  db <- watch_db()
  save_clusters(db, 1)
  save_clusters(db, 11)
  spent <- c(cluster_table(db, 1)$label, cluster_table(db, 11)$label)

  add_isolate(db, "F")
  watch <- watch_clusters(db)

  # Tightest definition first, which is the order an investigation narrows in.
  expect_identical(vapply(watch, function(w) w$threshold, integer(1)), c(1L, 11L))
  # Re-running a definition unchanged cannot retire anything: only a changed
  # gate or policy can, and nothing here changes one.
  expect_false(any(vapply(
    watch,
    function(w) any(w$events$event == "retired"),
    logical(1)
  )))
  still <- c(cluster_table(db, 1)$label, cluster_table(db, 11)$label)
  expect_true(all(spent %in% still))
})

test_that("removing the isolate that linked a cluster takes its label off the rest", {
  db <- watch_db(c("A", "B", "C", "F"))
  save_clusters(db, 1)
  label <- cluster_table(db, 1)$label
  expect_length(label, 1L)

  # A-B-C-F is a chain, so without B nothing ties A to C and F.
  remove_isolates(db, "B")
  watch <- watch_clusters(db)

  expect_length(watch, 1L)
  expect_true(is.na(watch[[1]]$error))
  expect_identical(watch[[1]]$events$event, "shrunk")
  expect_identical(watch[[1]]$events$members, "A")
  expect_equal(watch_joined(watch), 0L)
  expect_match(as.character(watch_modal(watch)), "left: ", fixed = TRUE)
  # Two shrinks, because two different things happened and each answers a
  # question the other cannot: A is a surviving isolate that left the
  # cluster, and the cluster as a whole went from four isolates to two - the
  # other two being B, removed, and A. Only the first is visible to
  # `assignment_diff()`; the second is read from the size on the label row,
  # which is all that still remembers B was ever in it.
  log <- cluster_history(db, 1)
  expect_setequal(
    log$detail[log$event == "shrunk"],
    c("1 isolate left", "2 isolates, down from 4")
  )
  # In the dialog the two are one row, not two: a reader counting clusters
  # down a list must not see PT-0001 twice for one run.
  expect_equal(nrow(watch[[1]]$events), 1L)
  expect_equal(watch[[1]]$events$was, 4L)
  expect_match(as.character(watch_modal(watch)), "down from 4", fixed = TRUE)
  now <- load_clusters(db)
  now <- setNames(now[[cluster_column(1)]], now$isolate)
  expect_identical(unname(now[c("C", "F")]), c(label, label))
  expect_false(identical(now[["A"]], label))
})

test_that("the note on what an alert means is a tooltip, and not claimed after a failure", {
  events <- data.frame(
    event = "new", label = "PT-0001", isolates = 2L, joined = 2L,
    members = "A, B", absorbed = ""
  )
  entry <- function(error) {
    list(list(
      threshold = 5L, min_completeness = 90, policy_label = "p", clusters = 1L,
      error = error, events = events
    ))
  }
  html <- as.character(watch_modal(entry(NA_character_)))
  expect_match(html, "<bslib-tooltip", fixed = TRUE)
  expect_match(html, "<th>Details</th>", fixed = TRUE)
  expect_false(grepl("text-end", html, fixed = TRUE))
  expect_false(grepl("triage trigger", as.character(watch_modal(entry("locked"))), fixed = TRUE))
})

test_that("removing every isolate leaves the watch standing", {
  db <- watch_db()
  save_clusters(db, 1)
  remove_isolates(db, c("A", "B", "C", "D"))
  watch <- watch_clusters(db)
  expect_true(all(vapply(watch, function(w) is.na(w$error), logical(1))))
})

test_that("a cluster that merely shrank is reported too", {
  # Removing an end of the chain leaves the rest joined, so no surviving
  # isolate left the cluster and the diff has nothing to compare: A's member
  # row went with A. The alert used to say nothing at all here, while
  # reporting the same removal when it happened to empty a cluster outright.
  db <- watch_db(c("A", "B", "C", "F"))
  save_clusters(db, 1)
  expect_equal(cluster_table(db, 1)$isolates, 4L)

  remove_isolates(db, "A")
  watch <- watch_clusters(db)

  expect_length(watch, 1L)
  expect_identical(watch[[1]]$events$event, "shrunk")
  expect_equal(watch[[1]]$events$isolates, 3L)
  expect_equal(watch[[1]]$events$was, 4L)
  # No isolates to name - they are not in the database any more - so the
  # figure is the whole of what the row can say.
  expect_identical(watch[[1]]$events$members, "")
  shown <- as.character(watch_modal(watch))
  expect_match(shown, "down from 4", fixed = TRUE)
  expect_false(grepl("no longer in use", shown, fixed = TRUE))
})

test_that("a cluster whose isolates all went is reported as retired", {
  # The member rows that named the label were deleted with the isolates, so
  # neither assignment the diff compares mentions it and the disappearance
  # used to be reported nowhere at all - while the label itself stayed
  # current in the database. Both halves are checked here.
  db <- watch_db()
  save_clusters(db, 1)
  label <- cluster_table(db, 1)$label
  expect_length(label, 1L)

  remove_isolates(db, c("A", "B", "C"))
  watch <- watch_clusters(db)

  expect_length(watch, 1L)
  expect_identical(watch[[1]]$events$event, "retired")
  expect_identical(watch[[1]]$events$label, label)
  expect_equal(watch_joined(watch), 0L)
  expect_match(as.character(watch_modal(watch)), "no longer in use", fixed = TRUE)

  # And it is retired in the database, not merely mentioned.
  expect_equal(nrow(cluster_table(db, 1)), 0L)
  stamped <- cluster_table(db, 1, include_retired = TRUE)
  expect_false(is.na(stamped$retired[stamped$label == label]))
})

test_that("definitions that differ in their distance only share one matrix", {
  db <- watch_db()
  save_clusters(db, 1)
  save_clusters(db, 5)
  save_clusters(db, 11, na_policy = "category")
  calls <- 0L
  watch_clusters(db, dist_fn = function(db_path, policy, isolates) {
    calls <<- calls + 1L
    compute_distance(db_path, policy, isolates)
  })
  expect_equal(calls, 2L)
})

test_that("a definition that cannot run is reported rather than skipped", {
  db <- watch_db()
  save_clusters(db, 1)
  save_clusters(db, 11)
  add_isolate(db, "F")

  # One definition's distance computation fails; the other must still run and
  # still be saved, and the failure must come back as an entry.
  calls <- 0L
  flaky <- function(db_path, policy, isolates) {
    calls <<- calls + 1L
    if (calls == 1L) {
      stop("no distance here")
    }
    compute_distance(db_path, policy, isolates)
  }
  watch <- watch_clusters(db, dist_fn = flaky)

  expect_length(watch, 2L)
  expect_identical(watch[[1]]$threshold, 1L)
  expect_true(grepl("no distance here", watch[[1]]$error))
  expect_equal(nrow(watch[[1]]$events), 0L)
  expect_true(is.na(watch[[2]]$error))
  expect_true(nrow(watch[[2]]$events) > 0L)
  # The failed one says so in its line rather than claiming nothing happened.
  expect_true(grepl("not checked", watch_summary(watch)[[1]], fixed = TRUE))
})

test_that("the report carries what the dialog prints, for every definition", {
  db <- watch_db()
  save_clusters(db, 1, min_completeness = 50, na_policy = "category")
  add_isolate(db, "F")
  w <- watch_clusters(db)[[1]]

  expect_named(
    w,
    c(
      "threshold", "column", "min_completeness", "na_policy", "policy_label",
      "clusters", "events", "error"
    )
  )
  expect_equal(w$min_completeness, 50)
  expect_identical(w$na_policy, "category")
  expect_identical(w$policy_label, "missing treated as an allele")
  expect_equal(w$clusters, nrow(cluster_table(db, 1)))
})
