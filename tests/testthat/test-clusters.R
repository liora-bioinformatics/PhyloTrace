# Stored cgMLST clusters.
#
# The load-bearing claims: the partition is exact single linkage and nests with
# the threshold; the anchor is a function of the members and nothing else; a
# label survives growth and a merge; the completeness gate is part of the
# cluster definition, not a display filter; and a database written elsewhere
# cannot put anything into a column.

box::use(
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_length,
    expect_named,
    expect_null,
    expect_setequal,
    expect_true,
    test_that,
  ],
  withr[local_tempdir],
)
box::use(
  app /
    logic /
    clusters[
      CLUSTER_INCOMPLETE,
      CLUSTER_MIN_COMPLETENESS,
      CLUSTER_NA_POLICIES,
      CLUSTER_UNCLUSTERED,
      append_cluster,
      assign_cluster_labels,
      cluster_anchor,
      cluster_column,
      cluster_components,
      cluster_history,
      cluster_preview,
      cluster_run_caption,
      cluster_runs,
      cluster_scope,
      cluster_setup_pending,
      cluster_stale,
      cluster_table,
      delete_clusters,
      load_clusters,
      save_clusters,
      stale_definitions,
    ],
  app / logic / database_functions[remove_isolates],
  app / logic / mst_plot[mst_clusters],
  app / logic / phylo[compute_distance, mst_from_distance],
  DBI[dbConnect, dbDisconnect, dbExecute],
  RSQLite[SQLite],
)

LOCI <- sprintf("g%02d", 1:20)

# A 20-locus scheme. A-B-C is a chain one allele at a time; D sits ten alleles
# away; E is deliberately both a bridge between them and too incomplete to be
# allowed to act as one.
fixture_alleles <- function() {
  base <- setNames(vapply(LOCI, function(g) seqv(paste0("R", g)), character(1)), LOCI)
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
  e <- a
  for (g in sprintf("g%02d", 10:14)) {
    e[[g]] <- d[[g]]
  }
  e <- e[setdiff(LOCI, c("g18", "g19", "g20"))]

  list(ref = base, A = a, B = b, C = cc, D = d, E = e)
}

fixture_db <- function(env = parent.frame()) {
  db <- file.path(local_tempdir(.local_envir = env), "clusters.db")
  alleles <- fixture_alleles()
  build_db(db, alleles, metadata = meta_df(c("A", "B", "C", "D", "E")))
  db
}

test_that("components are exact single linkage and drop singletons", {
  db <- fixture_db()
  dist <- compute_distance(db, "ignore_na", c("A", "B", "C", "D"))

  # A-B = 1, B-C = 1, A-C = 2: a chain joins at 1 even though its ends are 2
  # apart. That is the whole point of single linkage.
  expect_equal(dist["A", "B"], 1L)
  expect_equal(dist["A", "C"], 2L)

  at1 <- cluster_components(dist, 1)
  expect_length(at1, 1L)
  expect_setequal(at1[[1]], c("A", "B", "C"))

  # D never joins anything, so it is no cluster at all rather than a cluster
  # of one.
  expect_false("D" %in% unlist(cluster_components(dist, 2)))
  expect_length(cluster_components(dist, 0), 0L)
})

test_that("a pair with no distance is simply not within the threshold", {
  # `dist_fn` is the caller's to supply, and the matrix it hands back used to
  # go straight into igraph, which stops dead on an NA. A and C have no
  # distance here, so nothing joins them directly - they are in one cluster
  # only because B is within reach of both.
  dist <- matrix(
    c(0, 1, NA, 1, 0, 2, NA, 2, 0),
    nrow = 3,
    dimnames = list(c("A", "B", "C"), c("A", "B", "C"))
  )
  expect_setequal(cluster_components(dist, 5)[[1]], c("A", "B", "C"))

  # Without B there is no edge left at all, so neither is in a cluster.
  expect_length(cluster_components(dist[c("A", "C"), c("A", "C")], 5), 0L)
})

test_that("the partition nests as the threshold grows", {
  db <- fixture_db()
  dist <- compute_distance(db, "ignore_na", c("A", "B", "C", "D"))

  for (t in 0:12) {
    fine <- cluster_components(dist, t)
    coarse <- cluster_components(dist, t + 1)
    for (cl in fine) {
      # Every finer cluster lies inside exactly one coarser one. Single linkage
      # guarantees it; the test is here to catch a later swap to another
      # linkage, which would not.
      inside <- vapply(coarse, function(k) all(cl %in% k), logical(1))
      expect_equal(sum(inside), 1L)
    }
  }
})

test_that("components agree with the MST tab's own clustering", {
  db <- fixture_db()
  dist <- compute_distance(db, "ignore_na", c("A", "B", "C", "D"))
  graph <- mst_from_distance(dist)
  ids <- igraph::V(graph)$name
  edges <- igraph::as_edgelist(graph)

  for (t in c(1, 2, 5, 11)) {
    mine <- lapply(cluster_components(dist, t), sort)
    theirs <- mst_clusters(
      ids,
      edges[, 1],
      edges[, 2],
      igraph::E(graph)$weight,
      t
    )
    by_cluster <- split(ids, theirs$node)
    # The MST collapses identical profiles into one node whose id joins the
    # names with a newline, so compare the isolate sets, not the node sets.
    theirs <- lapply(unname(by_cluster), function(ids) {
      sort(unlist(strsplit(ids, "\n", fixed = TRUE)))
    })
    expect_setequal(
      vapply(mine, paste, character(1), collapse = "|"),
      vapply(theirs, paste, character(1), collapse = "|")
    )
  }
})

test_that("the anchor is the smallest member hash and nothing else", {
  keys <- c(
    A = paste(rep("b", 64), collapse = ""),
    B = paste(rep("a", 64), collapse = ""),
    C = paste(rep("c", 64), collapse = "")
  )
  expect_identical(cluster_anchor(c("A", "B", "C"), keys), strrep("a", 16))
  # Order of the member vector cannot matter, or two laboratories listing the
  # same isolates differently would print different anchors.
  expect_identical(
    cluster_anchor(c("C", "A", "B"), keys),
    cluster_anchor(c("A", "B", "C"), keys)
  )
  expect_identical(cluster_anchor(c("X", "Y"), keys), NA_character_)
})

test_that("a cluster that only grows keeps its label and records the growth", {
  previous <- c(A = "PT-0001", B = "PT-0001")
  out <- assign_cluster_labels(
    list(c("A", "B", "Z")),
    "aaaaaaaaaaaaaaaa",
    previous,
    c("PT-0001" = 1L)
  )
  expect_identical(out$labels, "PT-0001")
  expect_length(out$retired, 0L)
  # Growth is data, not a parameter the user was trying out, so it is recorded
  # - and it is what a cluster alert reports. The count is of isolates the
  # cluster did not have, so a merge's renamed members never show up here.
  expect_equal(nrow(out$events), 1L)
  expect_identical(out$events$event, "grown")
  expect_identical(out$events$label, "PT-0001")
  expect_identical(out$events$detail, "1 isolate joined")
  # Nothing joined means nothing to say, which is what keeps an unchanged
  # re-run silent.
  same <- assign_cluster_labels(
    list(c("A", "B")),
    "aaaaaaaaaaaaaaaa",
    previous,
    c("PT-0001" = 1L)
  )
  expect_equal(nrow(same$events), 0L)
})

test_that("a merge keeps the oldest label and retires the rest", {
  previous <- c(A = "PT-0001", B = "PT-0001", X = "PT-0004", Y = "PT-0004")
  out <- assign_cluster_labels(
    list(c("A", "B", "X", "Y")),
    "aaaaaaaaaaaaaaaa",
    previous,
    c("PT-0001" = 1L, "PT-0004" = 4L)
  )
  expect_identical(out$labels, "PT-0001")
  expect_identical(out$retired, "PT-0004")
  # The absorbing cluster records the merge; the absorbed label records that it
  # stopped being used, so neither half of the story is only implied.
  expect_identical(out$events$event, c("merged", "retired"))
  expect_true(grepl("PT-0004", out$events$detail[[1]]))
})

test_that("a split keeps the label on the larger part and mints the other", {
  previous <- c(A = "PT-0002", B = "PT-0002", C = "PT-0002", D = "PT-0002")
  out <- assign_cluster_labels(
    list(c("A", "B", "C"), c("D", "E")),
    c("aaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbb"),
    previous,
    c("PT-0002" = 2L)
  )
  expect_identical(out$labels[[1]], "PT-0002")
  # The serial continues past every label ever issued here, so a number is
  # never handed to a second, different cluster.
  expect_identical(out$labels[[2]], "PT-0003")
  expect_identical(out$events$event, "split")
})

test_that("a first run numbers from one and reports every cluster as new", {
  out <- assign_cluster_labels(
    list(c("A", "B"), c("C", "D")),
    c("aaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbb")
  )
  expect_identical(out$labels, c("PT-0001", "PT-0002"))
  expect_identical(out$events$event, c("new", "new"))
})

test_that("an isolate below the gate is left out and cannot bridge clusters", {
  db <- fixture_db()
  scope <- cluster_scope(db)

  # E has 17 of 20 loci: 85 percent, under the gate.
  expect_true(CLUSTER_MIN_COMPLETENESS > 85)
  expect_setequal(scope$eligible, c("A", "B", "C", "D"))
  expect_identical(scope$excluded, "E")

  # With E in, everything is one cluster at 5; the gate is what keeps D apart.
  with_e <- compute_distance(db, "ignore_na", c("A", "B", "C", "D", "E"))
  expect_true(with_e["A", "E"] <= 5 && with_e["D", "E"] <= 5)
  expect_length(cluster_components(with_e, 5), 1L)

  save_clusters(db, 5)
  wide <- load_clusters(db)
  col <- cluster_column(5)
  expect_identical(wide[[col]][wide$isolate == "E"], CLUSTER_INCOMPLETE)
  expect_identical(wide[[col]][wide$isolate == "D"], CLUSTER_UNCLUSTERED)
  expect_identical(
    unique(wide[[col]][wide$isolate %in% c("A", "B", "C")]),
    "PT-0001"
  )
})

test_that("the column tells apart no cluster, too incomplete and not seen", {
  db <- fixture_db()
  save_clusters(db, 5)
  meta <- data.frame(
    isolate = c("A", "D", "E", "NEVER"),
    stringsAsFactors = FALSE
  )
  out <- append_cluster(meta, db)
  col <- cluster_column(5)

  expect_identical(attr(out, "cluster_cols"), col)
  expect_identical(
    out[[col]],
    c("PT-0001", CLUSTER_UNCLUSTERED, CLUSTER_INCOMPLETE, NA_character_)
  )
})

test_that("a saved run records its provenance and the caption states it", {
  db <- fixture_db()
  run <- save_clusters(db, 5)
  stored <- cluster_runs(db)

  expect_equal(nrow(stored), 1L)
  expect_identical(stored$na_policy, "ignore_na")
  expect_equal(stored$min_completeness, as.numeric(CLUSTER_MIN_COMPLETENESS))
  expect_equal(stored$isolates, 4L)
  expect_equal(stored$excluded, 1L)
  expect_equal(stored$clusters, 1L)

  caption <- cluster_run_caption(stored)
  expect_true(grepl("Single linkage", caption))
  expect_true(grepl("triage trigger", caption))
  # The three counts, each said as the thing it is. `isolates` on the run row
  # is what the run looked at, not what ended up in a cluster - the caption
  # read it as the latter and so put 1,068 isolates in 37 clusters where 1,042
  # were clustered. Pinned here because the sentence is what a report carries,
  # and nothing downstream would notice it drifting back.
  expect_true(grepl(
    "1 cluster(s) over 4 isolate(s) at or above the gate; 1 below it.",
    caption,
    fixed = TRUE
  ))
  expect_false(grepl("in 1 cluster(s)", caption, fixed = TRUE))
  # The disavowal is the part a reader most needs and the part most easily
  # dropped in an edit.
  expect_true(grepl("not a cgMLST.org complex type", caption, fixed = TRUE))

  tbl <- cluster_table(db, 5)
  expect_equal(nrow(tbl), 1L)
  expect_identical(tbl$label, "PT-0001")
  expect_true(grepl("^[0-9a-f]{16}$", tbl$anchor))
  # Who is in it, the same text the preview gives, so the table reads the same
  # before and after a save.
  expect_identical(tbl$members, "A, B, C")
  expect_identical(tbl$members, cluster_preview(db, 5)$table$members)

  # A retired label has no member rows left, so it reads NA rather than "":
  # nobody is recorded in it, which is not the same as it having had nobody.
  save_clusters(db, 5, min_completeness = 0)
  kept <- cluster_table(db, 5, include_retired = TRUE)
  expect_true(any(is.na(kept$members[!is.na(kept$retired)])))
})

test_that("re-saving after a merge keeps the older label and logs it", {
  db <- fixture_db()
  # At 1 allele A-B-C is one cluster and D is alone; at 11 they are together.
  save_clusters(db, 11)
  first <- load_clusters(db)[[cluster_column(11)]]
  expect_true(all(c("PT-0001") %in% first))

  save_clusters(db, 11)
  again <- load_clusters(db)[[cluster_column(11)]]
  expect_identical(first, again)
  # A second identical run must not invent anything to write: the two rows are
  # the definition's own "defined" line and the one label it issued.
  expect_equal(nrow(cluster_history(db, 11)), 2L)
})

test_that("staleness is reported, never repaired behind the user", {
  db <- fixture_db()
  save_clusters(db, 5)
  expect_false(cluster_stale(db, 5))
  expect_true(is.na(cluster_stale(db, 7)))
})

test_that("the definitions behind their isolates are named, and only those", {
  db <- fixture_db()
  expect_identical(stale_definitions(db), integer(0))
  save_clusters(db, 1)
  save_clusters(db, 5)
  expect_identical(stale_definitions(db), integer(0))

  remove_isolates(db, "B")
  save_clusters(db, 5)
  expect_identical(stale_definitions(db), 1L)
})

test_that("a label whose isolates were all removed is retired, not left live", {
  # The member rows are what a run remembers of the last one, and
  # `remove_isolates()` deletes them along with the isolates. A cluster that
  # lost every member therefore leaves nothing for the next run to retire,
  # and before this it simply stayed current: the Clusters table went on
  # listing it with the isolate count it had on the day it vanished, and the
  # panel's tiles counted its isolates again on top of the real ones. A
  # database whose isolates had all been typed again showed twice the
  # clusters it had, over twice as many isolates as it held.
  db <- fixture_db()
  save_clusters(db, 5)
  gone <- cluster_table(db, 5)
  expect_identical(gone$label, "PT-0001")

  remove_isolates(db, c("A", "B", "C"))
  save_clusters(db, 5)

  expect_equal(nrow(cluster_table(db, 5)), 0L)
  expect_equal(cluster_runs(db)$clusters, 0L)
  kept <- cluster_table(db, 5, include_retired = TRUE)
  expect_identical(kept$label, "PT-0001")
  expect_false(is.na(kept$retired))

  # Said once, where a reader tracing the label looks for it.
  log <- cluster_history(db, 5)
  retired <- log[log$event == "retired", , drop = FALSE]
  expect_identical(retired$label, "PT-0001")

  # And still spent: the serial is not handed to whatever is clustered next.
  expect_false("PT-0001" %in% cluster_table(db, 1)$label)
})

test_that("a cluster that lost isolates to a removal records the shrink", {
  # Removing C leaves A and B joined, so no *surviving* isolate left the
  # cluster and `assign_cluster_labels()` has nothing to compare: C's member
  # row went with C. The cluster quietly went from three isolates to two with
  # nothing anywhere to say so, which for a label somebody may have cited is
  # exactly the thing the history exists to record.
  db <- fixture_db()
  save_clusters(db, 5)
  expect_equal(cluster_table(db, 5)$isolates, 3L)

  remove_isolates(db, "C")
  save_clusters(db, 5)

  expect_identical(cluster_table(db, 5)$label, "PT-0001")
  expect_equal(cluster_table(db, 5)$isolates, 2L)
  log <- cluster_history(db, 5)
  shrunk <- log[log$event == "shrunk", , drop = FALSE]
  expect_equal(nrow(shrunk), 1L)
  expect_identical(shrunk$label, "PT-0001")
  expect_identical(shrunk$detail, "2 isolates, down from 3")
  # And it survives the reader's whitelist, which decides whether a row
  # written here is ever shown again - parentheses would not have.
  expect_true(grepl("^[A-Za-z0-9 ,.%_-]{0,200}$", shrunk$detail))

  # Saying it once is the point: a re-run that changes nothing adds no row.
  save_clusters(db, 5)
  expect_equal(sum(cluster_history(db, 5)$event == "shrunk"), 1L)
})

test_that("a run whose settings changed also retires the labels left behind", {
  # The same sweep on the redefinition path, where the retirements are
  # counted into the one history line instead of being listed.
  db <- fixture_db()
  save_clusters(db, 5)
  remove_isolates(db, c("A", "B", "C"))
  # The lower gate lets D and E in, so this run has a cluster of its own -
  # a new one, which must not inherit the name of the one that is gone.
  save_clusters(db, 5, min_completeness = 80)

  expect_identical(cluster_table(db, 5)$label, "PT-0002")
  kept <- cluster_table(db, 5, include_retired = TRUE)
  expect_false(is.na(kept$retired[kept$label == "PT-0001"]))
  redefined <- cluster_history(db, 5)
  redefined <- redefined[redefined$event == "redefined", , drop = FALSE]
  expect_equal(nrow(redefined), 1L)
  expect_true(grepl("1 retired", redefined$detail, fixed = TRUE))
})

test_that("a database with nothing stored yields no columns", {
  db <- fixture_db()
  expect_null(load_clusters(db))
  meta <- data.frame(isolate = c("A", "B"), stringsAsFactors = FALSE)
  out <- append_cluster(meta, db)
  expect_named(out, "isolate")
  expect_identical(attr(out, "cluster_cols"), character(0))
})

test_that("rows another laboratory's file could carry are dropped on read", {
  db <- fixture_db()
  save_clusters(db, 5)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(
    con,
    "INSERT INTO phylotrace_cluster_members (threshold, isolate, label, status)
     VALUES (5, 'EVIL', '<img src=x onerror=alert(1)>', 'clustered'),
            (5, 'ODD', 'PT-0001', 'something else')"
  )
  DBI::dbDisconnect(con)

  wide <- load_clusters(db)
  expect_false("EVIL" %in% wide$isolate)
  expect_false("ODD" %in% wide$isolate)
})

test_that("the next serial clears every label ever issued, not just the live ones", {
  # A run whose serial index has been lost (an older database, a hand-edited
  # file) still must not hand PT-0007's number to a second, different cluster.
  out <- assign_cluster_labels(
    list(c("A", "B"), c("C", "D")),
    c("aaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbb"),
    c(A = "PT-0007", B = "PT-0007")
  )
  expect_identical(out$labels, c("PT-0007", "PT-0008"))
})

test_that("a run that leaves nothing clustered still retires the old labels", {
  out <- assign_cluster_labels(
    list(),
    character(0),
    c(A = "PT-0001", B = "PT-0001"),
    c("PT-0001" = 1L)
  )
  expect_length(out$labels, 0L)
  expect_identical(out$retired, "PT-0001")
  expect_identical(out$events$event, "retired")
})

test_that("a cluster that loses a label contest falls back to its next-oldest", {
  # Both halves descend from PT-0001; the half that keeps most of its members
  # keeps the name, and the other falls back to the older of the labels it
  # still carries rather than being minted a new one.
  previous <- c(
    A = "PT-0001", B = "PT-0001", C = "PT-0001",
    X = "PT-0001", Y = "PT-0005", Z = "PT-0005"
  )
  out <- assign_cluster_labels(
    list(c("A", "B", "C"), c("X", "Y", "Z")),
    c("aaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbb"),
    previous,
    c("PT-0001" = 1L, "PT-0005" = 5L)
  )
  expect_identical(out$labels, c("PT-0001", "PT-0005"))
  expect_length(out$retired, 0L)
})

test_that("a history row another laboratory's file could carry is dropped on read", {
  db <- fixture_db()
  save_clusters(db, 5)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(
    con,
    "INSERT INTO phylotrace_cluster_history (threshold, at, event, label, detail)
     VALUES (5, '2026-01-01', 'new', 'PT-0001',
             '<img src=x onerror=alert(1)>'),
            (5, '2026-01-01', '<b>bad</b>', 'PT-0001', 'absorbed PT-0002')"
  )
  DBI::dbDisconnect(con)

  log <- cluster_history(db, 5)
  expect_false(any(grepl("<", log$detail, fixed = TRUE)))
  expect_false(any(grepl("<", log$event, fixed = TRUE)))
})

test_that("the gate decides who is eligible and is not fixed at the default", {
  db <- fixture_db()

  # E has 17 of 20 loci: 85 percent. The default gate leaves it out; a gate it
  # clears lets it in, which is the whole point of the control. This is also
  # the case the default gate exists to prevent - E bridges A..C and D.
  expect_true(CLUSTER_MIN_COMPLETENESS > 85)
  expect_identical(cluster_scope(db)$excluded, "E")
  expect_setequal(cluster_scope(db, NULL, 80)$eligible, c("A", "B", "C", "D", "E"))
  expect_length(cluster_scope(db, NULL, 80)$excluded, 0L)

  save_clusters(db, 5, min_completeness = 80)
  wide <- load_clusters(db)
  col <- cluster_column(5)
  expect_equal(length(unique(wide[[col]])), 1L)
  expect_identical(cluster_runs(db)$min_completeness, 80)
})

test_that("the default gate is the 90 percent cgMLST.org calls good targets", {
  # Guards the bug this replaced: the gate was LOW_COMPLETENESS (95), the
  # figure the overview *flags* at, which excluded whole ordinary datasets.
  expect_equal(CLUSTER_MIN_COMPLETENESS, 90)
})

test_that("the missing-value policy is stored and named in the caption", {
  db <- fixture_db()
  save_clusters(db, 5, na_policy = "category")
  run <- cluster_runs(db)

  expect_identical(run$na_policy, "category")
  expect_true(grepl("missing treated as an allele", cluster_run_caption(run)))
  expect_true(grepl(
    "missing ignored per pair",
    cluster_run_caption(save_clusters(db, 5))
  ))
})

test_that("a gate or policy nothing implements is refused", {
  db <- fixture_db()
  expect_error(save_clusters(db, 5, min_completeness = 101))
  expect_error(save_clusters(db, 5, min_completeness = NA))
  expect_error(save_clusters(db, 5, na_policy = "whatever"))
  expect_identical(CLUSTER_NA_POLICIES, c("ignore_na", "omit", "category"))
})

test_that("a run row another laboratory's file could carry is dropped on read", {
  db <- fixture_db()
  save_clusters(db, 5)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "UPDATE phylotrace_cluster_runs SET min_completeness = 999")
  DBI::dbDisconnect(con)

  # Out of range, so the row is not a run: dropped rather than passed to
  # cluster_stale(), which would stop on it.
  expect_equal(nrow(cluster_runs(db)), 0L)
  expect_true(is.na(cluster_stale(db, 5)))
})

test_that("the loci a run actually compared are recorded and carried", {
  # The gate bounds how much of the scheme a pair shares only under
  # "ignore_na". Under "omit" the loci compared are those called in *every*
  # isolate, which nothing bounds and which shrinks as the collection grows -
  # the distances then read low and clusters merge that otherwise would not.
  # This is the figure that says so, and before it the card and the caption
  # named the policy without ever naming its cost.
  db <- fixture_db()
  save_clusters(db, 5, min_completeness = 0)
  wide <- cluster_runs(db)
  expect_false(is.na(wide$min_shared))
  expect_true(wide$min_shared <= wide$loci)
  expect_true(grepl(
    sprintf("fewer than %s loci", format(wide$min_shared, big.mark = ",")),
    cluster_run_caption(wide, short = TRUE)
  ))

  # E is missing three of the twenty loci, so "omit" drops those three for
  # every pair and leaves 17. Here that happens to equal the worst pair under
  # "ignore_na", because E is the only incomplete isolate; the two diverge as
  # soon as isolates are missing *different* loci, which is what makes the
  # figure worth recording at all - on 253 real genomes it is 3,744 against
  # 2,398. So the claim that holds in general is the inequality.
  save_clusters(db, 5, min_completeness = 0, na_policy = "omit")
  narrow <- cluster_runs(db)
  expect_equal(narrow$min_shared, 17L)
  expect_true(narrow$min_shared <= wide$min_shared)

  # The preview answers it too, which is where the choice is actually made.
  seen <- cluster_preview(db, 5, 0, "omit")
  expect_equal(seen$min_shared, narrow$min_shared)
  expect_equal(seen$loci, narrow$loci)
})

test_that("a run saved before the column existed still reads, and gains it", {
  db <- fixture_db()
  save_clusters(db, 5)

  # A database written by the release before this one: the table is created
  # with CREATE TABLE IF NOT EXISTS, so it keeps the shape it was made with.
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "ALTER TABLE phylotrace_cluster_runs DROP COLUMN min_shared")
  DBI::dbDisconnect(con)

  old <- cluster_runs(db)
  expect_equal(nrow(old), 1L)
  expect_true(is.na(old$min_shared))
  # Nothing claimed in the caption that was never computed.
  expect_false(grepl("fewer than", cluster_run_caption(old, short = TRUE)))

  save_clusters(db, 5)
  expect_false(is.na(cluster_runs(db)$min_shared))
})

test_that("the short caption carries the settings and drops the caveats", {
  db <- fixture_db()
  run <- cluster_runs(db)[0, , drop = FALSE]
  expect_true(is.na(cluster_run_caption(run, short = TRUE)))

  save_clusters(db, 5)
  run <- cluster_runs(db)
  short <- cluster_run_caption(run, short = TRUE)
  expect_true(grepl("gate 90%", short, fixed = TRUE))
  expect_true(grepl("missing ignored per pair", short, fixed = TRUE))
  expect_false(grepl("triage trigger", short, fixed = TRUE))
  # Same opening, so the panel and a report cannot state different settings.
  expect_true(startsWith(cluster_run_caption(run), short))
})

test_that("staleness is judged against the gate the run was saved under", {
  db <- fixture_db()
  # Saved with E in. Asked again, the stored gate is what decides who should
  # be in scope - not the default, which would drop E and read as a change.
  save_clusters(db, 5, min_completeness = 80)
  expect_false(cluster_stale(db, 5))
})

test_that("new settings keep a label only on exactly the same isolates", {
  db <- fixture_db()
  save_clusters(db, 5)
  born <- cluster_table(db, 5)
  expect_identical(born$label, "PT-0001")
  expect_null(cluster_preview(db, 5)$changes)

  # Another policy, the same three isolates: the label means what it meant.
  expect_identical(
    cluster_preview(db, 5, na_policy = "category")$changes,
    list(kept = "PT-0001", retired = character(0), new = 0L)
  )
  save_clusters(db, 5, na_policy = "category")
  expect_identical(cluster_table(db, 5)$label, "PT-0001")
  expect_identical(cluster_table(db, 5)$created, born$created)
  log <- cluster_history(db, 5)
  redefined <- log[log$event == "redefined", , drop = FALSE]
  expect_equal(nrow(redefined), 1L)
  expect_identical(redefined$label, cluster_column(5))
  expect_identical(
    redefined$detail,
    "missing ignore_na to category, 1 kept, 0 retired, 0 new"
  )

  # A lower gate lets D and E in. That is not the old cluster grown, so the old
  # label must not carry over, must not be reused, and must leave one line in
  # the history - not a merge or a split, which would claim the data moved.
  expect_identical(
    cluster_preview(db, 5, 80)$changes,
    list(kept = character(0), retired = "PT-0001", new = 1L)
  )
  save_clusters(db, 5, min_completeness = 80)
  expect_identical(cluster_table(db, 5)$label, "PT-0002")
  log <- cluster_history(db, 5)
  expect_equal(sum(log$event == "redefined"), 2L)
  expect_false(any(log$event %in% c("split", "merged", "grown")))
  expect_true(grepl("0 kept, 1 retired, 1 new", log$detail[[1]], fixed = TRUE))

  # Retired, not deleted: a report citing PT-0001 still resolves.
  all_labels <- cluster_table(db, 5, include_retired = TRUE)
  expect_false(is.na(all_labels$retired[all_labels$label == "PT-0001"]))
})

test_that("re-running the same definition still inherits labels", {
  db <- fixture_db()
  save_clusters(db, 5)
  save_clusters(db, 5)
  log <- cluster_history(db, 5)

  expect_false(any(log$event == "redefined"))
  expect_identical(cluster_table(db, 5)$label, "PT-0001")
})

test_that("a gate change redefines and names the gate in the one history line", {
  db <- fixture_db()
  save_clusters(db, 5)
  save_clusters(db, 5, min_completeness = 80)
  redefined <- cluster_history(db, 5)
  redefined <- redefined[redefined$event == "redefined", , drop = FALSE]

  expect_equal(nrow(redefined), 1L)
  expect_true(grepl("gate 90% to 80%", redefined$detail, fixed = TRUE))
})

test_that("a preview reports the assignment and writes nothing", {
  db <- fixture_db()
  seen <- cluster_preview(db, 5)

  expect_equal(seen$clusters, 1L)
  expect_equal(seen$clustered, 3L)
  expect_equal(seen$unclustered, 1L)
  expect_equal(seen$excluded, 1L)
  expect_equal(seen$largest, 3L)
  expect_null(seen$redefines)
  # The point of the whole thing: no run, no label, no history.
  expect_equal(nrow(cluster_runs(db)), 0L)
  expect_equal(nrow(cluster_history(db, 5)), 0L)

  save_clusters(db, 5)
  expect_null(cluster_preview(db, 5)$redefines)
  expect_true(grepl(
    "missing ignore_na to omit",
    cluster_preview(db, 5, na_policy = "omit")$redefines
  ))
  # Still nothing written by asking: the save left the "defined" line and the
  # one label it issued, and the previews added nothing.
  expect_equal(nrow(cluster_history(db, 5)), 2L)
})

test_that("a preview carries the rows the panel draws before anything is saved", {
  # The panel's figures follow the controls, so the unsaved table is drawn from
  # the preview alone. Same columns and same order as a saved assignment -
  # largest cluster first - so switching between saved and edited settings does
  # not reorder the rows under the reader.
  db <- fixture_db()
  rows <- cluster_preview(db, 5)$table

  expect_named(rows, c("anchor", "isolates", "members"))
  expect_equal(nrow(rows), 1L)
  expect_equal(rows$isolates, 3L)
  expect_true(grepl("^[0-9a-f]{16}$", rows$anchor))
  # Who is in the cluster, sorted and comma-separated, as the table shows it.
  expect_equal(rows$members, "A, B, C")

  # A threshold nothing joins at still gives a frame, not NULL: the panel asks
  # it for nrow() before it asks it for anything else.
  none <- cluster_preview(db, 0)$table
  expect_equal(nrow(none), 0L)
  expect_named(none, c("anchor", "isolates", "members"))

  # Largest first, as cluster_components() orders them.
  wide <- cluster_preview(db, 10, min_completeness = 50)$table
  expect_false(is.unsorted(rev(wide$isolates)))
})

test_that("the distance function can be supplied, and is what gets saved", {
  # The panel hands in a session distance cache so that changing the threshold
  # reuses the matrix instead of recomputing it. A cache that returned anything
  # other than what compute_distance() gives would silently rename clusters, so
  # the injection point is exercised here rather than trusted.
  db <- fixture_db()
  calls <- 0L
  counting <- function(...) {
    calls <<- calls + 1L
    compute_distance(...)
  }

  seen <- cluster_preview(db, 5, dist_fn = counting)
  expect_equal(calls, 1L)
  expect_equal(seen$clusters, cluster_preview(db, 5)$clusters)

  run <- save_clusters(db, 5, dist_fn = counting)
  expect_equal(calls, 2L)
  expect_equal(run$clusters, seen$clusters)
  expect_setequal(cluster_table(db, 5)$anchor, seen$table$anchor)
})

test_that("deleting a definition removes the variable and keeps the labels", {
  # The point of the whole nomenclature is that a serial is spent once. A
  # delete that erased the labels would hand PT-0001 to a different cluster
  # the next time this distance is saved, and a report citing the first would
  # resolve to the second with nothing anywhere to say so.
  db <- fixture_db()
  save_clusters(db, 5)
  save_clusters(db, 0)
  before <- cluster_table(db, 5)
  expect_equal(nrow(before), 1L)

  gone <- delete_clusters(db, 5)
  expect_equal(gone, 1L)

  # The definition and the variable are gone ...
  expect_false(5 %in% cluster_runs(db)$threshold)
  expect_equal(nrow(cluster_table(db, 5)), 0L)
  expect_false(cluster_column(5) %in% names(load_clusters(db)))
  # ... and the other distance is untouched.
  expect_true(0 %in% cluster_runs(db)$threshold)
  expect_true(cluster_column(0) %in% names(load_clusters(db)))

  # ... but the labels are retired, not erased.
  kept <- cluster_table(db, 5, include_retired = TRUE)
  expect_setequal(kept$label, before$label)
  expect_true(all(!is.na(kept$retired)))

  # One line in the history, and one that survives the reader's whitelist. The
  # column's other line is the "defined" row the save wrote; the two together
  # are the definition's whole life.
  log <- cluster_history(db, 5)
  column <- log[log$label == cluster_column(5), , drop = FALSE]
  expect_setequal(column$event, c("defined", "retired"))
  deletion <- column[column$event == "retired", , drop = FALSE]
  expect_equal(nrow(deletion), 1L)
  expect_true(grepl("definition deleted", deletion$detail, fixed = TRUE))
})

test_that("a definition saved after a delete does not reuse a serial", {
  db <- fixture_db()
  save_clusters(db, 5)
  spent <- cluster_table(db, 5)$label
  delete_clusters(db, 5)
  save_clusters(db, 5)
  issued <- cluster_table(db, 5)$label

  expect_length(intersect(spent, issued), 0L)
  expect_true(min(as.integer(sub("^PT-", "", issued))) >
    max(as.integer(sub("^PT-", "", spent))))
})

test_that("cluster_table carries every column the Clusters panel renders", {
  # A column the panel asks for and the reader does not return makes
  # renderDT() throw, and a DT that never reaches initComplete never clears
  # its loading overlay - the panel sits on "Loading clusters ..." forever
  # with no error anywhere the user can see. Lock the contract here.
  db <- fixture_db()
  save_clusters(db, 5)
  rows <- cluster_table(db, 5)

  expect_true(all(
    c("label", "anchor", "isolates", "created", "retired") %in% names(rows)
  ))
  expect_true(all(nzchar(rows$created)))
  expect_silent(data.frame(
    Label = rows$label,
    Anchor = rows$anchor,
    Isolates = rows$isolates,
    Share = sprintf("%.1f%%", 100 * rows$isolates / sum(rows$isolates)),
    `First seen` = rows$created,
    check.names = FALSE,
    stringsAsFactors = FALSE
  ))
})

test_that("a definition's history opens with the settings it was created under", {
  # Without this row the history was a list of PT- numbers with nothing
  # saying what question they answer: the settings lived only on the run row,
  # which the next redefinition overwrites.
  db <- fixture_db()
  save_clusters(db, 5, min_completeness = 0)

  log <- cluster_history(db, 5)
  birth <- log[log$event == "defined", , drop = FALSE]
  expect_equal(nrow(birth), 1L)
  expect_identical(birth$label, cluster_column(5))
  expect_true(grepl("distance 5", birth$detail, fixed = TRUE))
  expect_true(grepl("gate 0%", birth$detail, fixed = TRUE))
  expect_true(grepl("missing ignore_na", birth$detail, fixed = TRUE))
  # It survives the reader's whitelist, which is what decides whether a row
  # written here is ever shown again.
  expect_true(grepl("^[A-Za-z0-9 ,.%_-]{0,200}$", birth$detail))

  # Only ever once: a re-run of the same definition is not a second birth.
  save_clusters(db, 5, min_completeness = 0)
  expect_equal(sum(cluster_history(db, 5)$event == "defined"), 1L)

  # And a change of settings is a redefinition, not another one.
  save_clusters(db, 5, min_completeness = 50)
  events <- cluster_history(db, 5)$event
  expect_equal(sum(events == "defined"), 1L)
  expect_equal(sum(events == "redefined"), 1L)
})

test_that("the setup prompt fires only where there is something to cluster", {
  # Both halves of the question the prompt asks on opening a database.
  db <- fixture_db()
  expect_true(cluster_setup_pending(db))

  save_clusters(db, 5, min_completeness = 0)
  expect_false(cluster_setup_pending(db))

  delete_clusters(db, 5)
  expect_true(cluster_setup_pending(db))

  # Nothing typed is not the same question: a database created a moment ago
  # has nothing to define a cluster over.
  empty <- tempfile("empty", fileext = ".db")
  con <- dbConnect(SQLite(), empty)
  dbExecute(con, "CREATE TABLE mlst (souche TEXT, gene TEXT, allele TEXT)")
  dbDisconnect(con)
  expect_false(cluster_setup_pending(empty))

  expect_false(cluster_setup_pending(tempfile("missing", fileext = ".db")))
})
