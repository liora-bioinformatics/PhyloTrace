box::use(
  igraph[graph_from_data_frame, set_edge_attr],
  rlang[`%||%`],
  stats[setNames],
  testthat[
    expect_equal,
    expect_false,
    expect_gt,
    expect_gte,
    expect_identical,
    expect_lt,
    expect_lte,
    expect_named,
    expect_null,
    expect_true,
    test_that,
  ],
)
box::use(
  app / logic / database_functions,
  app / logic / mst_plot,
)

impl <- attr(mst_plot, "namespace")

# --- fixtures ----------------------------------------------------------------

# An MST as compute_mst() hands it over: a weighted undirected igraph whose
# vertex names are newline-joined isolate lists (that is how zero-distance
# isolates are merged, and it is also where the per-node isolate count comes
# from).
mst_graph <- function(from, to, weight, ids = NULL) {
  ids <- ids %||% unique(c(from, to))
  g <- graph_from_data_frame(
    data.frame(from = from, to = to, stringsAsFactors = FALSE),
    directed = FALSE,
    vertices = data.frame(name = ids, stringsAsFactors = FALSE)
  )
  set_edge_attr(g, "weight", value = weight)
}

# A star with one merged centre, one long branch and two short ones.
demo_graph <- function() {
  mst_graph(
    from = c("a", "a", "a", "d"),
    to = c("b\nc", "d", "e", "f"),
    weight = c(1, 3, 400, 2),
    ids = c("a", "b\nc", "d", "e", "f")
  )
}

demo_meta <- function() {
  data.frame(
    isolate = c("a", "b", "c", "d", "e", "f"),
    country = c("Kenya", "Kenya", "Peru", "Peru", NA, "Chile"),
    year = c(2019, 2020, 2021, 2021, 2022, NA),
    stringsAsFactors = FALSE
  )
}

# Randomly shaped trees, including the two shapes an equal-angle layout is most
# likely to fold onto itself: a path (every node has one child) and a star.
random_tree <- function(n, shape) {
  from <- switch(
    shape,
    star = rep(1L, n - 1L),
    chain = seq_len(n - 1L),
    binary = (2:n) %/% 2L,
    random = vapply(2:n, function(i) sample.int(i - 1L, 1L), integer(1))
  )
  data.frame(from = paste0("n", from), to = paste0("n", 2:n),
             stringsAsFactors = FALSE)
}

# --- 1. Edge length model ----------------------------------------------------

test_that("the median edge is drawn at the base length in every transform", {
  w <- c(1, 1, 2, 3, 5, 40, 3145)
  for (mode in c("log", "real", "uniform")) {
    len <- mst_plot$mst_edge_lengths(w, mode, spread = 15, shorten = FALSE)$length
    # Whatever the transform, the middle of the distribution lands in the same
    # place, so switching transform re-proportions the drawing without resizing
    # it.
    expect_equal(stats::median(len), impl$MST_BASE_EDGE_PX, tolerance = 1e-8)
  }
})

# The defect this model exists to fix: log(1) is 0, so every single-allele
# difference used to be drawn at length zero and its two isolates landed on top
# of each other.
test_that("no edge is ever drawn at zero length", {
  expect_true(all(mst_plot$mst_edge_lengths(c(1, 1, 1, 2), "log")$length > 0))
  # A one-allele edge among mostly distant ones is where the transform would
  # otherwise vanish it: log1p(1) is a twentieth of log1p(600), and before the
  # floor that was a zero-length edge with two isolates stacked on it.
  len <- mst_plot$mst_edge_lengths(c(1, 500, 600, 700), "log")$length
  expect_equal(min(len), impl$MST_BASE_EDGE_PX * impl$MST_MIN_EDGE_FRAC)
})

test_that("a branch too long to draw to scale is capped and reported", {
  out <- mst_plot$mst_edge_lengths(c(1, 2, 2, 3, 5000), "real", shorten = TRUE)
  expect_identical(out$shortened, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(max(out$length), impl$MST_BASE_EDGE_PX * impl$MST_MAX_EDGE_MULT)
  # Nothing is capped when the caller says not to, and then the drawing really
  # is to scale — at whatever size that takes.
  loose <- mst_plot$mst_edge_lengths(c(1, 2, 2, 3, 5000), "real", shorten = FALSE)
  expect_false(any(loose$shortened))
  expect_gt(max(loose$length), impl$MST_BASE_EDGE_PX * impl$MST_MAX_EDGE_MULT)
})

test_that("the cap multiplier is configurable, not fixed at MST_MAX_EDGE_MULT", {
  weights <- c(1, 2, 2, 3, 5000)
  tight <- mst_plot$mst_edge_lengths(weights, "real", shorten = TRUE, cap_mult = 3)
  expect_equal(max(tight$length), impl$MST_BASE_EDGE_PX * 3)
  expect_identical(tight$shortened, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  # A weight now capped at 3x that was not capped at the default 7x.
  loose <- mst_plot$mst_edge_lengths(weights, "real", shorten = TRUE)
  expect_lt(sum(loose$shortened), sum(tight$shortened) + 1L)
  expect_gt(max(loose$length), max(tight$length))
  # A cap below 1 is nonsensical (nothing would ever draw to scale), so it is
  # floored rather than honoured.
  floored <- mst_plot$mst_edge_lengths(weights, "real", shorten = TRUE, cap_mult = 0)
  expect_equal(max(floored$length), impl$MST_BASE_EDGE_PX)
})

test_that("uniform lengths ignore the weights entirely", {
  len <- mst_plot$mst_edge_lengths(c(1, 17, 900), "uniform")$length
  expect_equal(length(unique(len)), 1L)
})

test_that("spread scales the whole drawing and is bounded", {
  base <- mst_plot$mst_edge_lengths(c(1, 2, 4), "log", spread = 15)$length
  wide <- mst_plot$mst_edge_lengths(c(1, 2, 4), "log", spread = 30)$length
  expect_equal(wide, base * 2)
  # Past the clamp the numbers stop growing, so no control value can produce a
  # drawing no canvas can hold.
  huge <- mst_plot$mst_edge_lengths(c(1, 2, 4), "log", spread = 1e6)$length
  expect_equal(huge, base * 4)
})

test_that("the transform is chosen from the spread of the weights", {
  expect_identical(mst_plot$mst_length_mode(c(1, 2, 3, 4)), "real")
  expect_identical(mst_plot$mst_length_mode(c(1, 2, 3, 3145)), "log")
  expect_identical(mst_plot$mst_length_mode(numeric(0)), "uniform")
})

# --- 2. Layout ---------------------------------------------------------------

# The crossing counter is what every planarity claim below rests on, so it is
# checked against a drawing that certainly does cross before it is trusted to
# report that others do not.
test_that("the crossing counter finds a crossing that is really there", {
  coords <- data.frame(
    id = c("a", "b", "c", "d"),
    x = c(-1, 1, 0, 0),
    y = c(0, 0, -1, 1),
    stringsAsFactors = FALSE
  )
  expect_identical(
    mst_plot$mst_count_crossings(coords, c("a", "c"), c("b", "d")),
    1L
  )
  # Two segments that share an endpoint meet by construction and are not a
  # crossing.
  expect_identical(
    mst_plot$mst_count_crossings(coords, c("a", "a"), c("b", "c")),
    0L
  )
})

test_that("the layout never crosses an edge, whatever the shape or transform", {
  set.seed(11)
  for (shape in c("star", "chain", "binary", "random")) {
    for (n in c(2L, 5L, 25L, 80L)) {
      edges <- random_tree(n, shape)
      w <- sample(c(1, 1, 2, 3, 8, 60, 400, 3000), nrow(edges), replace = TRUE)
      ids <- paste0("n", seq_len(n))
      # With and without a clustering: handing the layout a cluster assignment
      # must not cost the planarity everything here rests on.
      cl <- mst_plot$mst_clusters(ids, edges$from, edges$to, w, 5)$node
      for (mode in c("log", "real", "uniform")) {
        len <- mst_plot$mst_edge_lengths(w, mode)$length
        for (fan in list(NULL, cl)) {
          coords <- mst_plot$mst_layout(
            edges$from, edges$to, len, ids, cluster = fan
          )
          expect_identical(
            mst_plot$mst_count_crossings(coords, edges$from, edges$to),
            0L,
            info = paste(shape, n, mode, is.null(fan))
          )
          expect_true(all(is.finite(c(coords$x, coords$y))))
        }
      }
    }
  }
})

test_that("every edge is drawn at exactly the length it was given", {
  edges <- random_tree(30L, "random")
  set.seed(3)
  len <- runif(nrow(edges), 20, 400)
  ids <- paste0("n", seq_len(30))
  coords <- mst_plot$mst_layout(edges$from, edges$to, len, ids)
  ix <- stats::setNames(seq_len(nrow(coords)), coords$id)
  drawn <- sqrt(
    (coords$x[ix[edges$from]] - coords$x[ix[edges$to]])^2 +
      (coords$y[ix[edges$from]] - coords$y[ix[edges$to]])^2
  )
  expect_equal(drawn, len, tolerance = 1e-8)
})

test_that("the same graph always lays out identically", {
  edges <- random_tree(40L, "random")
  ids <- paste0("n", seq_len(40))
  len <- rep(50, nrow(edges))
  first <- mst_plot$mst_layout(edges$from, edges$to, len, ids)
  # A saved analysis has to reopen as the same picture, so nothing here may
  # depend on hash order or on chance.
  expect_identical(first, mst_plot$mst_layout(edges$from, edges$to, len, ids))
})

test_that("the root is the graph centre, and the busiest node breaks a tie", {
  # A path of five: the middle vertex is the only one of minimum eccentricity.
  edges <- random_tree(5L, "chain")
  ids <- paste0("n", 1:5)
  coords <- mst_plot$mst_layout(edges$from, edges$to, rep(40, 4), ids)
  expect_identical(coords$id[coords$root], "n3")
  expect_identical(coords$depth[coords$root], 0L)
  # A path of four has two equally central vertices; the one holding more
  # isolates wins.
  edges4 <- random_tree(4L, "chain")
  ids4 <- paste0("n", 1:4)
  rooted <- mst_plot$mst_layout(
    edges4$from, edges4$to, rep(40, 3), ids4,
    weight = c(1, 1, 9, 1)
  )
  expect_identical(rooted$id[rooted$root], "n3")
})

test_that("a hub off the graph centre is still where the drawing fans from", {
  # A path of four ending in a node with four leaves. The centre by
  # eccentricity is n4; the busiest node is n5, and only the root's fan gets a
  # full circle — rooted anywhere else, its leaves share less than half of one.
  from <- c("n1", "n2", "n3", "n4", rep("n5", 4))
  to <- c("n2", "n3", "n4", "n5", paste0("l", 1:4))
  ids <- unique(c(from, to))
  coords <- mst_plot$mst_layout(from, to, rep(40, length(from)), ids)
  expect_identical(coords$id[coords$root], "n5")
})

# How often a node of `radius` lies on another node, or on a branch that is not
# its own.
collisions <- function(z, from, to, radius) {
  r <- rep_len(radius, nrow(z))
  f <- match(from, z$id)
  t <- match(to, z$id)
  d <- as.matrix(stats::dist(cbind(z$x, z$y)))
  nodes <- sum(d[upper.tri(d)] < (outer(r, r, "+")[upper.tri(d)] - 1e-6))
  branches <- sum(vapply(
    seq_along(f),
    function(i) {
      k <- setdiff(seq_len(nrow(z)), c(f[[i]], t[[i]]))
      sum(vapply(
        k,
        function(v) {
          impl$.point_seg_dist(
            z$x[[v]], z$y[[v]],
            z$x[[f[[i]]]], z$y[[f[[i]]]], z$x[[t[[i]]]], z$y[[t[[i]]]]
          ) < r[[v]] - 1e-6
        },
        logical(1)
      ))
    },
    numeric(1)
  ))
  c(nodes = nodes, branches = branches)
}

test_that("a limb's outline covers everything drawn in it", {
  # The no-crossing guarantee rests on this: a point of a branch outside the
  # outline could meet a neighbouring limb.
  set.seed(4)
  rings <- seq(0, 1, length.out = impl$MST_PACK_RINGS + 1L)^1.5 * 500
  for (k in 1:40) {
    a <- c(runif(1, 5, 300), runif(1, -200, 200))
    b <- c(runif(1, 5, 300), runif(1, -200, 200))
    out <- impl$.limb_outlines(
      a[[1]], a[[2]], b[[1]], b[[2]], 6, 1L, 1L, rings
    )
    s <- seq(0, 1, length.out = 200)
    x <- a[[1]] + s * (b[[1]] - a[[1]])
    y <- a[[2]] + s * (b[[2]] - a[[2]])
    ring <- findInterval(sqrt(x^2 + y^2), rings, all.inside = TRUE)
    expect_true(all(atan2(y, x) >= out$lines_lo[ring, 1] - 1e-9))
    expect_true(all(atan2(y, x) <= out$lines_hi[ring, 1] + 1e-9))
  }
})

test_that("a crowded fan clears every node at its exact length", {
  # Forty leaves on one hub at four lengths, ten in a row at each: shared out
  # evenly each gets 9 degrees, eight pixels of arc at the shortest length for a
  # node twelve across.
  leaves <- paste0("l", 1:40)
  from <- rep("hub", 40)
  ids <- c("hub", leaves)
  len <- mst_plot$mst_edge_lengths(rep(1:4, each = 10), "log")$length
  coords <- mst_plot$mst_layout(from, leaves, len, ids, radius = 6)
  expect_identical(sum(collisions(coords, from, leaves, 6)), 0)
  expect_identical(attr(coords, "crowding"), 0)
  expect_equal(sqrt(
    (coords$x[-1] - coords$x[[1]])^2 + (coords$y[-1] - coords$y[[1]])^2
  ), len, tolerance = 1e-8)
})

test_that("no node lies on another or on a branch that is not its own", {
  set.seed(8)
  for (n in c(12L, 60L, 150L)) {
    edges <- random_tree(n, "random")
    w <- sample(c(1, 1, 2, 3, 8, 60), nrow(edges), replace = TRUE)
    ids <- paste0("n", seq_len(n))
    len <- mst_plot$mst_edge_lengths(w, "log")$length
    coords <- mst_plot$mst_layout(edges$from, edges$to, len, ids, radius = 5)
    expect_identical(sum(collisions(coords, edges$from, edges$to, 5)), 0)
  }
})

test_that("a tree with no room for its nodes says so and still does not cross", {
  # Two hundred equal branches on one hub: 1.7 pixels of arc for each node.
  from <- c(rep("hub", 200), paste0("l", 1:20))
  to <- c(paste0("l", 1:200), paste0("m", 1:20))
  ids <- unique(c(from, to))
  coords <- mst_plot$mst_layout(
    from, to, rep(54, length(from)), ids, radius = 8
  )
  expect_gt(attr(coords, "crowding"), 0)
  expect_identical(mst_plot$mst_count_crossings(coords, from, to), 0L)
  small <- mst_plot$mst_layout(
    from, to, rep(54, length(from)), ids, radius = 0.5
  )
  # Smaller nodes need less, which is how the fit clears such a tree.
  expect_lt(attr(small, "crowding"), attr(coords, "crowding"))
})

test_that("the layout cache hands back exactly what a fresh solve makes", {
  edges <- random_tree(40L, "random")
  ids <- paste0("n", 1:40)
  len <- rep(60, nrow(edges))
  fresh <- mst_plot$mst_layout(
    edges$from, edges$to, len, ids, radius = 8
  )
  first <- impl$.cached_layout(
    edges$from, edges$to, len, ids, radius = 8
  )
  again <- impl$.cached_layout(
    edges$from, edges$to, len, ids, radius = 8
  )
  expect_identical(first, fresh)
  expect_identical(again, fresh)
})

test_that("a graph too small to lay out still returns one row per node", {
  none <- character(0)
  expect_identical(
    nrow(mst_plot$mst_layout(none, none, numeric(0), c("a", "b"))),
    2L
  )
  expect_identical(
    nrow(mst_plot$mst_layout(none, none, numeric(0), none)),
    0L
  )
})

# --- 3. The fit --------------------------------------------------------------

test_that("the fit reproduces the shipped defaults at the anchor", {
  fit <- mst_plot$mst_auto_layout(15, c(1, 1, 2, 2, 3, 4, 12), label_chars = 12)
  expect_equal(fit$node_size, mst_plot$MST_FIT_DEFAULTS$node_size)
  expect_equal(fit$node_size_min, mst_plot$MST_FIT_DEFAULTS$node_size_min)
  expect_equal(fit$node_font_size, mst_plot$MST_FIT_DEFAULTS$node_font_size)
  expect_equal(fit$edge_font_size, mst_plot$MST_FIT_DEFAULTS$edge_font_size)
  expect_true(fit$show_label)
})

test_that("a node is never wider than the gap to its nearest neighbour", {
  for (spread in c(3, 15, 60)) {
    for (w in list(c(1, 1, 2), c(1, 4, 900), c(30, 31, 32))) {
      fit <- mst_plot$mst_auto_layout(20, w, spread = spread)
      shortest <- min(mst_plot$mst_edge_lengths(w, fit$length_mode, spread)$length)
      # Two radii have to fit inside the shortest edge, or the two nodes it
      # joins merge into the single blob the drawing exists to separate. The one
      # exception is a radius already at its legibility floor: below about six
      # pixels a node is not a node, so at the smallest spreads the floor wins
      # and the reader zooms instead.
      expect_true(
        2 * fit$node_size <= shortest * 1.01 || fit$node_size <= 6,
        info = paste(spread, paste(w, collapse = "/"))
      )
    }
  }
})

test_that("labels are switched off once there are too many nodes to read them", {
  small <- mst_plot$mst_auto_layout(20, c(1, 2, 3), label_chars = 10)
  large <- mst_plot$mst_auto_layout(400, c(1, 2, 3), label_chars = 10)
  expect_true(small$show_label)
  expect_false(large$show_label)
  expect_false(large$labels_legible)
  # And a merged node stops listing its members, which is the other half of the
  # same problem.
  expect_identical(large$label_lines, 1L)
})

test_that("the label source decides legibility as much as the node count", {
  w <- c(1, 1, 2, 2, 3, 4, 12)
  # Twelve characters of host species fit beside twenty nodes; thirty-five
  # characters of assembly accession do not.
  expect_true(mst_plot$mst_auto_layout(20, w, label_chars = 12)$labels_legible)
  expect_false(mst_plot$mst_auto_layout(20, w, label_chars = 35)$labels_legible)
  # And a wider spread makes room for them again, which is what makes that
  # control the answer to the notification rather than a dead end.
  expect_true(
    mst_plot$mst_auto_layout(20, w, label_chars = 35, spread = 45)$labels_legible
  )
})

# --- 4. Clustering -----------------------------------------------------------

test_that("the threshold defaults to the scheme's own complex-type distance", {
  overview <- data.frame(
    key = c("Name", "Locus Count", "Complex Type Distance"),
    value = c("P. aeruginosa cgMLST", "3,867", "12"),
    stringsAsFactors = FALSE
  )
  expect_identical(database_functions$scheme_cluster_distance(overview), 12L)
})

test_that("a scheme that does not publish a distance keeps the fallback", {
  expect_identical(database_functions$scheme_cluster_distance(NULL), 10L)
  expect_identical(
    database_functions$scheme_cluster_distance(
      data.frame(key = "Name", value = "x", stringsAsFactors = FALSE)
    ),
    10L
  )
  # Present but unusable is the same case as absent.
  expect_identical(
    database_functions$scheme_cluster_distance(
      data.frame(key = "Complex Type Distance", value = "n/a",
                 stringsAsFactors = FALSE)
    ),
    10L
  )
})

test_that("a locally set distance fills in where the scheme publishes none", {
  local <- data.frame(
    key = c("Name", "Cluster Distance (local)"),
    value = c("L. pneumophila cgMLST", "7"),
    stringsAsFactors = FALSE
  )
  expect_identical(database_functions$scheme_cluster_distance(local), 7L)
  expect_identical(database_functions$cluster_distance_source(local), "local")

  # A distance pinned here wins over the published one. It is the only
  # choice somebody in this laboratory made deliberately - the Clusters panel
  # pins the first definition saved in a database, and offers "Make this the
  # default" for the rest - so a provider's number overriding it would make
  # that choice unenactable on every scheme that ships one. Clearing the pin
  # puts the published figure back untouched, which is why the two are kept
  # as separate keys.
  both <- rbind(local, data.frame(
    key = "Complex Type Distance", value = "12", stringsAsFactors = FALSE
  ))
  expect_identical(database_functions$scheme_cluster_distance(both), 7L)
  expect_identical(database_functions$cluster_distance_source(both), "local")
  expect_identical(database_functions$cluster_distance_source(NULL), "none")
})

test_that("clusters are the single-linkage components at the threshold", {
  ids <- c("a", "b", "c", "d", "e")
  from <- c("a", "b", "c", "d")
  to <- c("b", "c", "d", "e")
  # Two links at 2 and 3 alleles, then a 90-allele gap, then another link.
  out <- mst_plot$mst_clusters(ids, from, to, c(2, 3, 90, 1), threshold = 10)
  expect_identical(
    out$node,
    c("Cluster 1", "Cluster 1", "Cluster 1", "Cluster 2", "Cluster 2")
  )
  # The edge that spans the gap belongs to neither cluster: the threshold
  # rejected it, and a halo drawn along it would claim the opposite.
  expect_identical(is.na(out$edge), c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(out$table$cluster, c("Cluster 1", "Cluster 2"))
  expect_identical(out$table$nodes, c(3L, 2L))
})

test_that("clusters are numbered from the largest down", {
  ids <- c("a", "b", "c", "d", "e", "f")
  out <- mst_plot$mst_clusters(
    ids,
    from = c("a", "c", "d", "e"),
    to = c("b", "d", "e", "f"),
    weight = c(1, 1, 1, 1),
    threshold = 5
  )
  expect_identical(out$table$cluster, c("Cluster 1", "Cluster 2"))
  expect_identical(out$table$nodes, c(4L, 2L))
  expect_identical(out$node[[1]], "Cluster 2")
})

test_that("a node's isolate count, not its node count, sizes a cluster", {
  ids <- c("a\nb\nc", "d", "e")
  out <- mst_plot$mst_clusters(
    ids, from = "a\nb\nc", to = "d", weight = 1, threshold = 5,
    sizes = mst_plot$mst_node_sizes(ids)
  )
  expect_identical(out$table$nodes, 2L)
  expect_identical(out$table$isolates, 4L)
})

test_that("nothing clusters below the threshold, and singletons are not clusters", {
  ids <- c("a", "b", "c")
  out <- mst_plot$mst_clusters(ids, c("a", "b"), c("b", "c"), c(30, 40), 10)
  expect_true(all(is.na(out$node)))
  expect_identical(nrow(out$table), 0L)
})

# --- A saved definition's clusters, read rather than recomputed ---------------

test_that("a stored assignment is read back as the plot's clusters", {
  ids <- c("a", "b", "c", "d")
  out <- mst_plot$mst_stored_clusters(
    ids,
    from = c("a", "b", "c"),
    to = c("b", "c", "d"),
    values = c("PT-0001", "PT-0001", "PT-0002", "PT-0002"),
    isolates = c("a", "b", "c", "d")
  )
  expect_identical(out$node, c("PT-0001", "PT-0001", "PT-0002", "PT-0002"))
  # The middle edge leaves its cluster, exactly as a computed one would.
  expect_identical(is.na(out$edge), c(FALSE, TRUE, FALSE))
  expect_identical(out$table$cluster, c("PT-0001", "PT-0002"))
  expect_identical(out$table$isolates, c(2L, 2L))
})

test_that("an isolate the definition did not name leaves its node unclustered", {
  # What the gate left out never reaches here - the caller drops the stored
  # sentinels - so it arrives as an isolate with no entry at all, and must
  # read as grey rather than as a cluster of its own.
  out <- mst_plot$mst_stored_clusters(
    ids = c("a", "b", "c"),
    from = c("a", "b"),
    to = c("b", "c"),
    values = c("PT-0001", "PT-0001"),
    isolates = c("a", "b")
  )
  expect_identical(out$node, c("PT-0001", "PT-0001", NA_character_))
  expect_identical(out$table$cluster, "PT-0001")
  expect_identical(nrow(out$table), 1L)
})

test_that("a collapsed node its isolates disagree about is in no cluster", {
  # Colouring it for the majority would put a label on an isolate the
  # definition did not give it to, which is the one thing reading the stored
  # assignment is supposed to rule out.
  out <- mst_plot$mst_stored_clusters(
    ids = c("a\nb", "c\nd"),
    from = "a\nb",
    to = "c\nd",
    values = c("PT-0001", "PT-0002", "PT-0003", "PT-0003"),
    isolates = c("a", "b", "c", "d"),
    sizes = mst_plot$mst_node_sizes(c("a\nb", "c\nd"))
  )
  expect_identical(out$node, c(NA_character_, "PT-0003"))
  expect_identical(out$table$cluster, "PT-0003")
  expect_identical(out$table$isolates, 2L)
})

test_that("stored clusters are ordered largest first, as computed ones are", {
  out <- mst_plot$mst_stored_clusters(
    ids = c("a", "b", "c", "d", "e"),
    from = c("a", "b", "c", "d"),
    to = c("b", "c", "d", "e"),
    values = c("PT-0009", "PT-0002", "PT-0002", "PT-0002", "PT-0009"),
    isolates = c("a", "b", "c", "d", "e")
  )
  expect_identical(out$table$cluster, c("PT-0002", "PT-0009"))
  expect_identical(out$table$isolates, c(3L, 2L))
})

test_that("nothing stored leaves the plot with no clusters at all", {
  out <- mst_plot$mst_stored_clusters(
    ids = c("a", "b"),
    from = "a",
    to = "b",
    values = character(0),
    isolates = character(0)
  )
  expect_true(all(is.na(out$node)))
  expect_identical(nrow(out$table), 0L)
})

test_that("the drawing takes its clusters from the column when one is named", {
  # The contract .found_clusters() exists for: both passes of the drawing ask
  # it, so the layout and the regions cannot be built from different answers.
  ids <- c("a", "b", "c")
  edges <- list(from = c("a", "b"), to = c("b", "c"), weight = c(1, 1))
  meta <- data.frame(
    isolate = c("a", "b", "c"),
    cluster_t10 = c("PT-0001", "PT-0001", "Not clustered (incomplete)"),
    stringsAsFactors = FALSE
  )
  stored <- impl$.found_clusters(
    ids,
    edges,
    c(1L, 1L, 1L),
    meta,
    list(
      cluster_column = "cluster_t10",
      cluster_not_in = c("Unclustered", "Not clustered (incomplete)"),
      cluster_threshold = 10
    )
  )
  expect_identical(stored$node, c("PT-0001", "PT-0001", NA_character_))

  # Without the column it is the threshold that decides, and at 10 alleles
  # every one of these three is in one cluster - which is exactly the
  # disagreement with the saved definition that naming the column resolves.
  live <- impl$.found_clusters(
    ids,
    edges,
    c(1L, 1L, 1L),
    meta,
    list(cluster_threshold = 10)
  )
  expect_identical(live$node, rep("Cluster 1", 3L))
})

test_that("a cluster's region follows its own subtree", {
  coords <- data.frame(
    id = c("a", "b", "c", "d"),
    x = c(0, 100, 400, 500),
    y = c(0, 0, 0, 0),
    stringsAsFactors = FALSE
  )
  cl <- mst_plot$mst_clusters(
    coords$id, c("a", "b", "c"), c("b", "c", "d"), c(1, 90, 1), 10
  )
  blobs <- mst_plot$mst_cluster_blobs(
    coords, cl$node, cl$edge, c("a", "b", "c"), c("b", "c", "d"),
    radius = 12, pad = 6
  )
  expect_named(blobs, c("Cluster 1", "Cluster 2"))
  # Two members and the one edge between them — never the edge that leaves the
  # cluster, which is what let a region swallow its neighbour.
  expect_identical(length(blobs[["Cluster 1"]]$x), 2L)
  expect_identical(nrow(blobs[["Cluster 1"]]$seg), 1L)
  expect_equal(blobs[["Cluster 1"]]$radius, 18)
})

# How much daylight there is between one node and a cluster's region, measured
# the way the region is actually drawn: every disc at its own half-width, every
# band at its own two. A negative answer means the node is inside the shape.
region_gap <- function(b, x, y, r) {
  d <- sqrt((x - b$x)^2 + (y - b$y)^2) - b$r
  if (nrow(b$seg)) {
    d <- c(
      d,
      impl$.point_seg_dist(
        x, y, b$seg[, 1], b$seg[, 2], b$seg[, 3], b$seg[, 4]
      ) - pmax(b$seg_r[, 1], b$seg_r[, 2])
    )
  }
  min(d) - r
}

test_that("point-to-segment distance answers for every point it is given", {
  # Vectorised over either argument, and the second direction is the one that
  # matters: the region cap asks one branch against every node outside the
  # cluster at once. Written with ifelse() it returned only the first node's
  # answer — the cap then ignored all the rest, which is how an unclustered node
  # ended up inside a region that was supposed to have made room for it.
  seg <- c(0, 0, 100, 0)
  px <- c(50, 50, 50)
  py <- c(400, 5, 900)
  d <- impl$.point_seg_dist(px, py, seg[[1]], seg[[2]], seg[[3]], seg[[4]])
  expect_equal(d, c(400, 5, 900))
  # And the other way round: one point against many segments.
  expect_equal(
    impl$.point_seg_dist(50, 5, c(0, 0), c(0, 100), c(100, 100), c(0, 100)),
    c(5, 95)
  )
  # Past an end, the nearer endpoint rather than the infinite line.
  expect_equal(impl$.point_seg_dist(-30, 0, 0, 0, 100, 0), 30)
  # A branch of zero length is its own endpoint.
  expect_equal(impl$.point_seg_dist(3, 4, 0, 0, 0, 0), 5)
})

test_that("a region never reaches another cluster's node", {
  # Membership is a claim the threshold made. A region wide enough to cover a
  # node the threshold put in a *different* cluster makes the drawing say the
  # opposite, and neither region can give way to the other by being cut.
  coords <- data.frame(
    id = c("a", "b", "c", "d"),
    x = c(0, 100, 140, 240),
    y = c(0, 0, 0, 0),
    stringsAsFactors = FALSE
  )
  cl <- mst_plot$mst_clusters(
    coords$id, c("a", "b", "c"), c("b", "c", "d"), c(1, 90, 1), 10
  )
  expect_identical(cl$node, c("Cluster 1", "Cluster 1", "Cluster 2", "Cluster 2"))
  # A padding wide enough to swallow "c" outright — 12 + 60 reaches x = 172.
  b <- mst_plot$mst_cluster_blobs(
    coords, cl$node, cl$edge, c("a", "b", "c"), c("b", "c", "d"),
    radius = 12, pad = 60
  )[["Cluster 1"]]
  # Daylight, not a touch.
  expect_equal(region_gap(b, 140, 0, 12), impl$MST_BLOB_CLEARANCE)
  # Narrowed only where it had to be: "a" is 140 from the intruder and keeps the
  # width it asked for, "b" is 40 away and gives it up. A single width for the
  # whole cluster could do one or the other, never both.
  expect_equal(b$r, c(72, 25))
  # The band between them tapers to the disc at each end, so a branch leaving a
  # large node no longer runs at that width all the way to a small one.
  expect_equal(b$seg_r[1, ], c(25, 25))

  # A cluster with nothing near it still gets the padding it asked for.
  far <- coords
  far$x[c(3, 4)] <- c(900, 1000)
  b <- mst_plot$mst_cluster_blobs(
    far, cl$node, cl$edge, c("a", "b", "c"), c("b", "c", "d"),
    radius = 12, pad = 60
  )[["Cluster 1"]]
  expect_equal(b$r, c(72, 72))
  expect_equal(b$radius, 72)
})

test_that("a region narrows around a node in no cluster as well", {
  # Leaving it to the ring cut out of the finished region kept the outline
  # smooth while halos were wide, and on the 991-isolate reference collection
  # left 70 unclustered nodes inside a region with a white ring round each. An
  # unclustered node is a node the region must not claim, like any other.
  coords <- data.frame(
    id = c("a", "b", "c"),
    x = c(0, 100, 140),
    y = c(0, 0, 0),
    stringsAsFactors = FALSE
  )
  cl <- mst_plot$mst_clusters(coords$id, c("a", "b"), c("b", "c"), c(1, 90), 10)
  expect_true(is.na(cl$node[[3]]))
  b <- mst_plot$mst_cluster_blobs(
    coords, cl$node, cl$edge, c("a", "b"), c("b", "c"),
    radius = 12, pad = 60
  )[["Cluster 1"]]
  expect_equal(b$r, c(72, 25))
  expect_equal(region_gap(b, 140, 0, 12), impl$MST_BLOB_CLEARANCE)
})

test_that("a band tapers between two differently sized nodes", {
  # The reference database's largest cluster holds one 16px merged node among
  # 175 mostly 6px ones. A band at the thicker end's width from end to end is
  # what covered the nodes beside the thin end.
  coords <- data.frame(
    id = c("a", "b"), x = c(0, 300), y = c(0, 0), stringsAsFactors = FALSE
  )
  cl <- mst_plot$mst_clusters(coords$id, "a", "b", 1, 10)
  b <- mst_plot$mst_cluster_blobs(
    coords, cl$node, cl$edge, "a", "b", radius = c(16, 6), pad = 0
  )[["Cluster 1"]]
  expect_equal(b$r, c(16, 6))
  expect_equal(b$seg_r[1, ], c(16, 6))
})

test_that("no region on a real-shaped tree covers a node outside it", {
  set.seed(11)
  edges <- random_tree(60, "random")
  w <- sample(c(1, 2, 3, 4, 30, 90), nrow(edges), replace = TRUE)
  ids <- unique(c(edges$from, edges$to))
  cl <- mst_plot$mst_clusters(ids, edges$from, edges$to, w, 5)
  lens <- mst_plot$mst_edge_lengths(w, "log", spread = 15)
  radius <- rep(14, length(ids))
  coords <- mst_plot$mst_layout(
    edges$from, edges$to, lens$length, ids, radius = radius
  )
  blobs <- mst_plot$mst_cluster_blobs(
    coords, cl$node, cl$edge, edges$from, edges$to,
    radius = radius, pad = 40
  )
  expect_true(length(blobs) > 1L)
  for (nm in names(blobs)) {
    b <- blobs[[nm]]
    outside <- which(!is.na(cl$node) & cl$node != nm)
    for (o in outside) {
      expect_gte(
        region_gap(b, coords$x[o], coords$y[o], radius[[o]]),
        impl$MST_BLOB_CLEARANCE - 1e-9
      )
    }
  }
})

test_that("node sizes that vary do not widen a region past its neighbours", {
  # The shape the real failure took: one big merged node in a cluster of small
  # ones, with unclustered nodes close to the small ones.
  set.seed(29)
  edges <- random_tree(80, "random")
  w <- sample(c(1, 1, 2, 3, 40, 120), nrow(edges), replace = TRUE)
  ids <- unique(c(edges$from, edges$to))
  cl <- mst_plot$mst_clusters(ids, edges$from, edges$to, w, 5)
  lens <- mst_plot$mst_edge_lengths(w, "log", spread = 15)
  radius <- sample(c(6, 6, 6, 6, 16), length(ids), replace = TRUE)
  coords <- mst_plot$mst_layout(
    edges$from, edges$to, lens$length, ids, radius = radius
  )
  for (pad in c(0, 14, 60)) {
    blobs <- mst_plot$mst_cluster_blobs(
      coords, cl$node, cl$edge, edges$from, edges$to,
      radius = radius, pad = pad
    )
    for (nm in names(blobs)) {
      for (o in which(!is.na(cl$node) & cl$node != nm)) {
        expect_gte(
          region_gap(blobs[[nm]], coords$x[o], coords$y[o], radius[[o]]),
          impl$MST_BLOB_CLEARANCE - 1e-9
        )
      }
    }
  }
})

# --- 5. Node content ---------------------------------------------------------

test_that("a merged node reports how many isolates it stands for", {
  expect_identical(
    mst_plot$mst_node_sizes(c("a", "b\nc", "d\ne\nf")),
    c(1L, 2L, 3L)
  )
})

test_that("a node label lists a few members and counts the rest", {
  meta <- demo_meta()
  labels <- mst_plot$mst_node_labels(
    c("a", "b\nc\nd\ne\nf"), meta, "isolate", max_lines = 2L
  )
  expect_identical(labels[[1]], "a")
  expect_identical(labels[[2]], "b\nc\n+ 3 more")
})

test_that("a label source with no value says so rather than showing a blank", {
  labels <- mst_plot$mst_node_labels("e", demo_meta(), "country")
  expect_identical(labels[[1]], "Not recorded")
})

test_that("node area, not radius, is proportional to the isolate count", {
  r <- mst_plot$mst_node_radii(c(1, 4, 16), c(10, 30))
  expect_equal(r[[1]], 10)
  expect_equal(r[[3]], 30)
  # 4 isolates out of 16 is a quarter of the area, so the radius sits at the
  # square root of the way up the range.
  expect_equal(r[[2]], 10 + 20 * sqrt(3 / 15))
  # One fixed size means one radius for every node, however many isolates.
  expect_equal(mst_plot$mst_node_radii(c(1, 9), 20), c(20, 20))
})

test_that("a node's hover text names its isolates and its cluster", {
  titles <- mst_plot$mst_node_titles(
    c("a", "b\nc"), demo_meta(), fields = "country",
    cluster = c(NA, "Cluster 1")
  )
  expect_true(grepl("<b>a</b>", titles[[1]], fixed = TRUE))
  expect_true(grepl("2 isolates", titles[[2]], fixed = TRUE))
  expect_true(grepl("Cluster 1", titles[[2]], fixed = TRUE))
  expect_true(grepl("Kenya", titles[[2]], fixed = TRUE))
})

# --- 6. Variable mapping -----------------------------------------------------

test_that("a merged node's value is a distribution, not a value", {
  vals <- mst_plot$mst_node_values(c("a", "b\nc"), demo_meta(), "country")
  expect_identical(vals$shares[[1]], stats::setNames(1, "Kenya"))
  expect_equal(sum(vals$shares[[2]]), 1)
  expect_identical(sort(names(vals$shares[[2]])), c("Kenya", "Peru"))
})

test_that("a value nobody recorded is its own level, last, not a gap", {
  vals <- mst_plot$mst_node_values(c("a", "e"), demo_meta(), "country")
  expect_identical(names(vals$shares[[2]]), "Not recorded")
  # Last, so the one category carrying no information does not head the legend
  # or take the palette's first colour.
  expect_identical(vals$levels[[length(vals$levels)]], "Not recorded")
})

# A date column the way SQLite hands it over: character, not Date.
date_meta <- function() {
  data.frame(
    isolate = c("a", "b", "c", "d", "e", "f"),
    collected = c("2024-01-05", "2024-01-20", "2024-02-11", "2024-02-28",
                  "2024-03-03", NA),
    stringsAsFactors = FALSE
  )
}

test_that("a mapped date is no longer one slice per distinct date string", {
  # It arrives as character, so without the transform it fell to the discrete
  # branch and drew a level per date — the MST never honoured the layer.
  layer <- list(field = "collected", transform = "as_date",
                granularity = "month")
  vals <- mst_plot$mst_node_values(c("a", "b\nc"), date_meta(), "collected",
                                   layer)

  # Levels come from the whole column, so every month present is one.
  expect_identical(
    vals$levels,
    c("2024-01", "2024-02", "2024-03", "Not recorded")
  )
  # The merged node splits across the two months it actually spans.
  expect_equal(sum(vals$shares[[2]]), 1)
  expect_identical(sort(names(vals$shares[[2]])), c("2024-01", "2024-02"))
})

test_that("an unbinned date drives the gradient rather than a pie", {
  layer <- list(field = "collected", transform = "as_date")
  vals <- mst_plot$mst_node_values(c("a", "f"), date_meta(), "collected", layer)

  expect_null(vals$levels)
  expect_true(vals$date)
  expect_equal(vals$value[[1]], as.numeric(as.Date("2024-01-05")))
  expect_true(is.na(vals$value[[2]]))
})

test_that("a continuous variable collapses to the node's mean", {
  vals <- mst_plot$mst_node_values(c("b\nc", "f"), demo_meta(), "year")
  expect_identical(vals$levels, NULL)
  expect_equal(vals$value[[1]], 2020.5)
  # Nothing recorded at all is NA rather than NaN, so the colour ramp can find
  # it and give it grey.
  expect_true(is.na(vals$value[[2]]))
})

# --- 7. Legend ---------------------------------------------------------------

test_that("the legend names every cluster and the threshold that made them", {
  clusters <- data.frame(
    cluster = c("Cluster 1", "Cluster 2"),
    nodes = c(3L, 2L),
    isolates = c(7L, 2L),
    stringsAsFactors = FALSE
  )
  items <- mst_plot$mst_legend_items(
    clusters = clusters,
    cluster_colors = stats::setNames(c("#111111", "#222222"), clusters$cluster),
    threshold = 12
  )
  kinds <- vapply(items, function(i) i$kind, character(1))
  labels <- vapply(items, function(i) i$label, character(1))
  expect_identical(kinds, c("header", "key", "key"))
  expect_true(grepl("12 alleles", labels[[1]]))
  expect_identical(labels[[2]], "Cluster 1 \u2013 7 isolates")
  # Isolates and nothing else. How many nodes they came out as is a fact about
  # the drawing rather than about the clustering, and the caption gives it once
  # for the whole tree.
  expect_false(any(grepl("node", labels)))
})

test_that("the legend accounts for the isolates no cluster claimed", {
  # The cluster keys are not a partition on their own — a singleton is in no
  # cluster — so without this the reader cannot tell 249 clustered isolates out
  # of 253 from 249 out of 249.
  clusters <- data.frame(
    cluster = "Cluster 1", nodes = 3L, isolates = 9L, stringsAsFactors = FALSE
  )
  colors <- stats::setNames("#111111", "Cluster 1")
  labels <- function(...) {
    vapply(
      mst_plot$mst_legend_items(clusters = clusters, cluster_colors = colors, ...),
      function(i) i$label,
      character(1)
    )
  }
  expect_true(any(grepl("Unclustered . 4 isolates$", labels(unclustered = 4))))
  # Counted in isolates, and singular when there is one of them.
  expect_true(any(grepl("Unclustered . 1 isolate$", labels(unclustered = 1))))
  # Nothing left over, nothing to say.
  expect_false(any(grepl("Unclustered", labels(unclustered = 0))))
  expect_false(any(grepl("Unclustered", labels())))
})

# A mapping layer's legend record: `n` levels named "<title> <i>", each met
# `counts` times on the drawing (the most frequent first unless told otherwise).
legend_layer <- function(title, n, counts = rev(seq_len(n)), width = 0L) {
  lev <- paste(strrep("x", width), title, seq_len(n))
  list(
    title = title,
    levels = lev,
    counts = setNames(as.integer(counts), lev),
    colors = setNames(rep("#123456", n), lev),
    shapes = setNames(rep("dot", n), lev)
  )
}

legend_keys <- function(items) {
  vapply(
    Filter(function(i) identical(i$kind, "key"), items),
    function(i) i$label,
    character(1)
  )
}

legend_labels <- function(items) vapply(items, function(i) i$label, character(1))

test_that("a mapped variable's level counts follow the drawn isolates", {
  vals <- mst_plot$mst_node_values(c("a", "b\nc", "e"), demo_meta(), "country")
  expect_identical(
    vals$counts[c("Kenya", "Peru", "Not recorded")],
    c(Kenya = 2L, Peru = 1L, `Not recorded` = 1L)
  )
  # Chile is a level of the column but on no drawn node.
  expect_identical(vals$counts[["Chile"]], 0L)
})

test_that("the legend's items list every key; the layout decides how many fit", {
  items <- mst_plot$mst_legend_items(list(legend_layer("Country", 46)))
  expect_identical(length(legend_keys(items)), 46L)
})

test_that("a long legend wraps into columns before its type shrinks (L1)", {
  items <- mst_plot$mst_legend_items(list(legend_layer("Host", 12)))
  # 13 entries; one column at 16px holds 9 of them on a 300px-high canvas.
  geom <- mst_plot$mst_legend_layout(items, c(900, 300))
  expect_identical(geom$font_size, impl$MST_LEGEND_FONT_PX)
  expect_identical(geom$ncol, 2L)
  expect_true(geom$complete)
  expect_identical(length(legend_keys(geom$items)), 12L)
  # Never more than the wrap allows, however short the canvas.
  short <- mst_plot$mst_legend_layout(items, c(900, 200))
  expect_lte(short$ncol, impl$MST_LEGEND_WRAP_MAX)
})

test_that("a legend too wide to wrap shrinks its type before any key is cut", {
  # Labels long enough that the width holds one column at any size.
  items <- mst_plot$mst_legend_items(list(legend_layer("Host", 14, width = 24L)))
  geom <- mst_plot$mst_legend_layout(items, c(900, 360))
  expect_identical(geom$ncol, 1L)
  expect_lt(geom$font_size, impl$MST_LEGEND_FONT_PX)
  expect_gte(geom$font_size, impl$MST_LEGEND_FONT_MIN_PX)
  expect_true(geom$complete)
  expect_identical(length(legend_keys(geom$items)), 14L)
})

test_that("keys are cut only at the floor, least frequent first, and say so", {
  layer <- legend_layer("Host", 14, counts = c(1, 9, 2, 8, 3, 7, 4, 6, 5, 10:14),
                        width = 24L)
  # The value nobody recorded keeps its key however rare: its grey cannot be
  # guessed from the others.
  layer$levels[[1]] <- "Not recorded"
  names(layer$counts)[[1]] <- "Not recorded"
  items <- mst_plot$mst_legend_items(list(layer))
  geom <- mst_plot$mst_legend_layout(items, c(900, 250))
  expect_identical(geom$font_size, impl$MST_LEGEND_FONT_MIN_PX)
  expect_false(geom$complete)
  kept <- legend_keys(geom$items)
  # The room the canvas has, not a fixed budget: header, keys and the note.
  per_col <- floor(250 * impl$MST_LEGEND_HEIGHT_SHARE /
                     round(impl$MST_LEGEND_FONT_MIN_PX * impl$MST_LEGEND_ROW_EM))
  expect_identical(length(geom$items), as.integer(per_col))
  expect_identical(kept[[1]], "Not recorded")
  # The rest are the most frequent, in the scale's own order.
  others <- layer$levels[-1]
  top <- others[sort(order(-layer$counts[-1])[seq_len(length(kept) - 1L)])]
  expect_identical(kept[-1], top)
  last <- geom$items[[length(geom$items)]]
  expect_identical(last$kind, "note")
  expect_identical(last$label, sprintf("+ %d more", 14L - length(kept)))
})

test_that("a mapped variable lists at most LEGEND_FULL_MAX keys, room or not (L2)", {
  items <- mst_plot$mst_legend_items(list(legend_layer("Country", 46)))
  geom <- mst_plot$mst_legend_layout(items, c(4000, 4000))
  expect_identical(length(legend_keys(geom$items)), 18L)
  expect_identical(legend_labels(geom$items)[[length(geom$items)]], "+ 28 more")
  # A legend under the cap is left whole.
  whole <- mst_plot$mst_legend_items(list(legend_layer("Host", 18)))
  expect_identical(
    length(legend_keys(mst_plot$mst_legend_layout(whole, c(4000, 4000))$items)),
    18L
  )
})

test_that("two mapped variables share the room instead of doubling it", {
  items <- mst_plot$mst_legend_items(
    list(legend_layer("A", 40, width = 24L), legend_layer("B", 40, width = 24L))
  )
  geom <- mst_plot$mst_legend_layout(items, c(900, 600))
  per_col <- floor(600 * impl$MST_LEGEND_HEIGHT_SHARE / round(geom$font_size * 1.9))
  expect_lte(length(geom$items), per_col * geom$ncol)
  labels <- legend_keys(geom$items)
  # Each section still says something: one key per variable is no legend.
  expect_gte(sum(grepl(" A ", labels)), 4L)
  expect_gte(sum(grepl(" B ", labels)), 4L)
  expect_identical(sum(grepl("^\\+ \\d+ more$", legend_labels(geom$items))), 2L)
})

test_that("a trimmed cluster section keeps the largest and the unclustered note", {
  n <- 30L
  clusters <- data.frame(
    cluster = sprintf("Cluster %d", seq_len(n)),
    nodes = rep(2L, n),
    isolates = rev(seq_len(n)) + 1L,
    stringsAsFactors = FALSE
  )
  items <- mst_plot$mst_legend_items(
    clusters = clusters,
    cluster_colors = setNames(rep("#111111", n), clusters$cluster),
    threshold = 5,
    unclustered = 3
  )
  geom <- mst_plot$mst_legend_layout(items, c(900, 300))
  labels <- legend_labels(geom$items)
  expect_identical(labels[[length(labels)]], "Unclustered \u2013 3 isolates")
  expect_true(grepl("^\\+ \\d+ more$", labels[[length(labels) - 1L]]))
  # Clusters come ordered by size, so the kept ones are the head of the list.
  kept <- legend_keys(geom$items)
  expect_identical(sub(" \u2013.*", "", kept), clusters$cluster[seq_along(kept)])
})

test_that("the legend gains columns and loses type size as it grows", {
  one <- lapply(1:4, function(i) {
    list(kind = "key", label = paste("Key", i), color = "#111111", shape = "dot")
  })
  many <- lapply(1:60, function(i) {
    list(kind = "key", label = paste("Key", i), color = "#111111", shape = "dot")
  })
  small <- mst_plot$mst_legend_layout(one, c(900, 600))
  big <- mst_plot$mst_legend_layout(many, c(900, 600))
  expect_identical(small$ncol, 1L)
  expect_gt(big$ncol, small$ncol)
  expect_lt(big$font_size, small$font_size)
  # However many keys, the legend may not take the canvas over.
  expect_lt(big$width, 0.35)
})

test_that("the legend layout survives whatever the browser reports", {
  items <- list(list(kind = "key", label = "K", color = "#111", shape = "dot"))
  for (canvas in list(NULL, list(900, 600), c(10, 10), c(NA, NA))) {
    geom <- mst_plot$mst_legend_layout(items, canvas)
    expect_true(is.finite(geom$width))
    expect_gt(geom$font_size, 0)
  }
})

# --- 8. Frames and widget ----------------------------------------------------

base_opts <- function(...) {
  # Assigned one by one rather than through modifyList(), which merges list
  # values recursively and so drops the unnamed records inside `layers`.
  opts <- list(
    show_label = TRUE, field = "isolate", label_lines = 3L,
    show_edge_label = TRUE, node_font_size = 13, edge_font_size = 14,
    node_font_color = "#000000", node_color = "#B2FACA",
    edge_color = "#000000",
    edge_font_color = "#000000", background = "#ffffff", transparent = TRUE,
    scale_nodes = TRUE, node_size = c(10, 24), shape = "dot", shadow = TRUE,
    length_mode = "log", spread = 15, shorten_long = TRUE, cap_mult = 7,
    rotation = 0,
    layers = list(),
    show_clusters = FALSE, cluster_threshold = 10,
    cluster_col_scale = "viridis", cluster_width = 14,
    cluster_label_size = 18,
    show_legend = TRUE, legend_ori = "left", show_caption = TRUE,
    canvas_px = c(900, 620)
  )
  overrides <- list(...)
  for (name in names(overrides)) {
    opts[[name]] <- overrides[[name]]
  }
  opts
}

test_that("frames carry a laid-out, crossing-free drawing", {
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts())
  expect_identical(nrow(fr$nodes), 5L)
  expect_identical(nrow(fr$edges), 4L)
  expect_true(all(c("x", "y") %in% names(fr$nodes)))
  expect_identical(
    mst_plot$mst_count_crossings(fr$coords, fr$edges$from, fr$edges$to),
    0L
  )
  # Under log the 400-allele branch is still inside the cap; drawn to scale it
  # is 160 times the median and is capped and dashed instead.
  expect_false(any(fr$edges$dashes))
  real <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(length_mode = "real")
  )
  expect_identical(real$edges$dashes, c(FALSE, FALSE, TRUE, FALSE))
  # Nothing is mapped, so the cheap native shapes are used.
  expect_false(fr$custom)
})

test_that("frames report the clusters at the threshold even with the regions hidden", {
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts(show_clusters = FALSE))
  expect_null(fr$clusters)
  expect_identical(nrow(fr$cluster_table), 1L)
  # Four nodes, five isolates: the far branch (400 alleles) stays outside.
  expect_identical(fr$cluster_table$nodes, 4L)
  expect_identical(fr$cluster_table$isolates, 5L)
})

test_that("no branch is drawn exactly level, where vis-network loses its label", {
  # A path fanned out from its middle leaves along the root's axis, so turned a
  # quarter it is level. vis-network truncates positions to whole numbers, and
  # the frames hand it whole numbers so that what it draws is what was checked.
  path <- mst_graph(c("a", "b"), c("b", "c"), c(5, 5))
  meta <- data.frame(isolate = c("a", "b", "c"))
  for (rotation in c(0, 90, 180, 270)) {
    fr <- mst_plot$mst_frames(path, meta, base_opts(rotation = rotation))
    expect_identical(fr$nodes$y, round(fr$nodes$y))
    expect_identical(fr$nodes$x, round(fr$nodes$x))
    y <- setNames(fr$nodes$y, fr$nodes$id)
    expect_true(all(y[fr$edges$from] != y[fr$edges$to]))
  }
  # Lifting a node levels nothing further along a level chain.
  y <- impl$.unlevel_branches(c(0, 0, 0, 0), c(1, 2, 3), c(2, 3, 4))
  expect_true(all(y[1:3] != y[2:4]))
  expect_lte(max(abs(y)), 3)
})

test_that("a mapping turns the node into a pie of its members' values", {
  opts <- base_opts(layers = list(list(
    field = "country", title = "Country", aesthetic = "node_fill",
    palette = "viridis"
  )))
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  expect_true(fr$custom)
  expect_identical(unique(fr$nodes$shape), "custom")
  # The merged node holds one Kenya and one Peru, so its spec carries two
  # half-slices; a single-isolate node carries one.
  merged <- fr$nodes$metadata[fr$nodes$id == "b\nc"]
  expect_identical(lengths(regmatches(merged, gregexpr('"v":', merged))), 2L)
  single <- fr$nodes$metadata[fr$nodes$id == "a"]
  expect_identical(lengths(regmatches(single, gregexpr('"v":', single))), 1L)
  expect_true(length(fr$legend) > 1L)
})

test_that("clusters are drawn as regions, never as node fill", {
  fr <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 5)
  )
  expect_identical(nrow(fr$clusters$table), 1L)
  expect_identical(length(fr$blobs), 1L)
  # The fill still belongs to the node colour: a cluster that took it over is
  # what made switching clusters on with a mapping active a no-op.
  expect_identical(unique(fr$nodes$color.background), "#B2FACA")
  expect_true(any(grepl("Cluster", vapply(
    fr$legend, function(i) i$label %||% "", character(1)
  ))))
})

test_that("clustering never adds edges to the drawing", {
  plain <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts())
  clustered <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 5)
  )
  # The region is painted by a hook, not by a second, thicker copy of every
  # intra-cluster edge — which is what the old "Skeleton" rendering did.
  expect_identical(nrow(clustered$edges), nrow(plain$edges))
})

test_that("the region width is the control, not the node radius", {
  narrow <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 5, cluster_width = 4)
  )
  wide <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 5, cluster_width = 40)
  )
  expect_equal(
    wide$blobs[[1]]$radius - narrow$blobs[[1]]$radius,
    36
  )
})

test_that("every node in no cluster is handed to the renderer to cut around", {
  # The cut is what separates it from the region, so a node left out of this
  # list is a node with nothing between it and the shading.
  opts <- base_opts(show_clusters = TRUE, cluster_threshold = 3)
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  loose <- which(is.na(fr$clusters$node))
  expect_true(length(loose) > 0L)
  expect_equal(fr$loose$x, fr$coords$x[loose])
  expect_equal(fr$loose$r, fr$nodes$size[loose])

  # Nothing to cut out of when no region is drawn.
  plain <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(show_clusters = FALSE)
  )
  expect_null(plain$loose)

  # And the renderer erases rather than painting: the canvas may be transparent
  # over the panel's own backdrop, where a disc of "background" is a white disc.
  js <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts, fr
  )$x$events$beforeDrawing
  expect_true(grepl("destination-out", js, fixed = TRUE))
})

test_that("the region is one path at the fixed opacity", {
  opts <- base_opts(show_clusters = TRUE, cluster_threshold = 5,
                    cluster_label_size = 22)
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  hook <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts, fr
  )$x$events$beforeDrawing
  expect_true(grepl(
    paste0("var A=", impl$MST_CLUSTER_OPACITY),
    hook,
    fixed = TRUE
  ))
  expect_equal(impl$MST_CLUSTER_OPACITY, 0.77)
  # One beginPath and one fill per region: a fill per disc and capsule is what
  # made a translucent region composite into a patchwork. The cut around the
  # nodes in no cluster is a single fill of its own, run once for all of them.
  count <- function(js, what) {
    lengths(regmatches(js, gregexpr(what, js, fixed = TRUE)))
  }
  expect_identical(count(hook, "c.fillStyle=b.c;c.fill()"), 1L)
  expect_identical(count(hook, "ctx.fill()"), 1L)
  bare <- mst_plot$build_mst_visnetwork(
    demo_graph(),
    demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 400),
    mst_plot$mst_frames(
      demo_graph(),
      demo_meta(),
      base_opts(show_clusters = TRUE, cluster_threshold = 400)
    )
  )$x$events$beforeDrawing
  # Nothing outside the cluster, nothing to cut.
  expect_identical(count(bare, "ctx.fill()"), 0L)
})

test_that("a filled cluster's key is the colour its region comes out as", {
  drawn <- function(...) {
    fr <- mst_plot$mst_frames(
      demo_graph(),
      demo_meta(),
      base_opts(show_clusters = TRUE, cluster_threshold = 5, ...)
    )
    keys <- Filter(function(i) identical(i$kind, "key"), fr$legend)
    list(
      region = grDevices::col2rgb(unname(fr$cluster_colors)),
      key = grDevices::col2rgb(vapply(keys, function(k) k$color, ""))
    )
  }
  over <- function(region, canvas) {
    a <- impl$MST_CLUSTER_OPACITY
    region * a + as.vector(grDevices::col2rgb(canvas)) * (1 - a)
  }
  dark <- drawn(background = "#102030", transparent = FALSE)
  expect_gt(ncol(dark$key), 0L)
  expect_true(all(abs(dark$key - over(dark$region, "#102030")) <= 1))
  # A transparent canvas ignores the colour picked for it and counts as white.
  clear <- drawn(background = "#102030", transparent = TRUE)
  expect_true(all(abs(clear$key - over(clear$region, "#ffffff")) <= 1))
})

test_that("an outlined cluster is stroked in the edge colour, not filled", {
  opts <- base_opts(
    show_clusters = TRUE, cluster_threshold = 5, cluster_style = "outline",
    edge_color = "#123456"
  )
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  expect_true(length(fr$blobs) > 0L)
  expect_true(all(fr$cluster_colors == "#123456"))
  keys <- Filter(function(i) identical(i$kind, "key"), fr$legend)
  expect_true(all(vapply(keys, function(k) k$shape, "") == "outline"))
  expect_true(all(vapply(keys, function(k) k$color, "") == "#123456"))
  hook <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts, fr
  )$x$events$beforeDrawing
  expect_true(grepl(
    paste0("var OW=", impl$MST_CLUSTER_OUTLINE_WIDTH, ";"),
    hook,
    fixed = TRUE
  ))
  expect_true(grepl('"c":"#123456"', hook, fixed = TRUE))
  filled <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), base_opts(show_clusters = TRUE, cluster_threshold = 5)
  )$x$events$beforeDrawing
  expect_true(grepl("var OW=0;", filled, fixed = TRUE))
})

test_that("the legend lists only the sections it is asked to", {
  layer <- list(
    field = "country", title = "Country", aesthetic = "node_fill",
    palette = "viridis"
  )
  headers <- function(...) {
    fr <- mst_plot$mst_frames(
      demo_graph(),
      demo_meta(),
      base_opts(
        show_clusters = TRUE, cluster_threshold = 5, layers = list(layer), ...
      )
    )
    vapply(Filter(function(i) identical(i$kind, "header"), fr$legend), function(i) i$label, "")
  }
  both <- headers()
  expect_true("Country" %in% both)
  expect_true(any(startsWith(both, "Clusters")))
  expect_false(any(startsWith(headers(legend_clusters = FALSE), "Clusters")))
  expect_false("Country" %in% headers(legend_layers = FALSE))
  expect_length(headers(legend_clusters = FALSE, legend_layers = FALSE), 0L)
})

test_that("a cluster's name is drawn over the graph, not under it", {
  opts <- base_opts(show_clusters = TRUE, cluster_threshold = 5,
                    cluster_label_size = 22)
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  widget <- mst_plot$build_mst_visnetwork(demo_graph(), demo_meta(), opts, fr)
  # It used to ride along in the region hook — a beforeDrawing handler — so any
  # name that landed on the tree was painted underneath it and simply vanished.
  expect_false(grepl("LS=22", widget$x$events$beforeDrawing, fixed = TRUE))
  after <- widget$x$events$afterDrawing
  expect_true(grepl("var LS=22", after, fixed = TRUE))
  expect_true(grepl("Cluster 1", after, fixed = TRUE))
  # And a halo behind the glyphs, for the part of a name that does cross a
  # branch.
  expect_true(grepl("strokeText", after, fixed = TRUE))
  # Size 0 is off: no label pass at all.
  off <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 5,
              cluster_label_size = 0)
  )$x$events$afterDrawing
  expect_false(grepl("strokeText", off, fixed = TRUE))
})

test_that("the node tooltip is kept inside the plot (PB-72)", {
  # visNetwork's own popup is position: fixed at the cursor and never pulled
  # back in; the showPopup hook caps and clamps it to the plot.
  widget <- mst_plot$build_mst_visnetwork(demo_graph(), demo_meta(), base_opts())
  hook <- widget$x$events$showPopup
  expect_true(grepl("getBoundingClientRect", hook, fixed = TRUE))
  expect_true(grepl("maxHeight", hook, fixed = TRUE))
})

test_that("every edge carries an id, so an update updates rather than adds", {
  # vis.js's DataSet.update() looks an item up by id and *appends* the ones it
  # cannot find, so an id-less edge table pushed through visUpdateEdges() added
  # a second copy of every branch. It showed as allelic distances that could be
  # switched on but never off: the new unlabelled edges were drawn on top of
  # the labelled ones, which were still there.
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts())
  expect_true("id" %in% names(fr$edges))
  expect_identical(anyDuplicated(fr$edges$id), 0L)
  # And the same edge keeps the same id when only its styling changes, or the
  # update would still be an append.
  off <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(show_edge_label = FALSE)
  )
  expect_identical(off$edges$id, fr$edges$id)
  # A space, not "": vis.js only overwrites an edge label on update when the
  # new value is truthy, so "" is silently ignored and the old label sticks.
  expect_identical(unique(off$edges$label), " ")
  expect_false(identical(unique(fr$edges$label), " "))
})

test_that("collapsing merges nodes no further apart than the threshold", {
  plain <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts())
  # The demo tree's branches are 1, 2, 400 and 3 alleles.
  at3 <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(collapse_threshold = 3)
  )
  expect_lt(nrow(at3$nodes), nrow(plain$nodes))
  expect_identical(at3$collapsed, 3L)
  # A contraction of a tree is a tree: no branch is lost or duplicated.
  expect_identical(nrow(at3$edges), nrow(at3$nodes) - 1L)
  # No isolate goes missing — the merged node's id is its members' names, which
  # is the same shape a zero-distance merge already produces.
  expect_identical(sum(at3$counts), sum(plain$counts))
  # Only the 400-allele branch is left, so every node but two is now in one.
  expect_true(all(at3$edges$weight > 3))
  # 0 collapses nothing, and is the default.
  expect_identical(
    mst_plot$mst_frames(
      demo_graph(), demo_meta(), base_opts(collapse_threshold = 0)
    )$collapsed,
    0L
  )
})

test_that("a threshold that folds the whole tree still draws", {
  # One node and no edges at all. Every constant edge column has to be built at
  # length zero rather than as a scalar, or data.frame() refuses the frame and
  # the module dies mid-render.
  whole <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(collapse_threshold = 10000)
  )
  expect_identical(nrow(whole$nodes), 1L)
  expect_identical(nrow(whole$edges), 0L)
  expect_identical(whole$counts, 6L)
  expect_silent(
    mst_plot$build_mst_visnetwork(
      demo_graph(), demo_meta(),
      base_opts(collapse_threshold = 10000), whole
    )
  )
})

test_that("rotation moves the drawing without changing the tree", {
  base <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts())
  turned <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(rotation = 90)
  )
  expect_false(isTRUE(all.equal(base$coords$x, turned$coords$x)))
  # A rotation is an isometry: every branch keeps its length and the layout
  # stays crossing-free. Up to the whole-number positions the frames hand
  # vis-network, which move each end by at most a unit and a lift.
  seg_len <- function(fr) {
    ix <- setNames(seq_len(nrow(fr$coords)), fr$coords$id)
    f <- ix[fr$edges$from]
    t <- ix[fr$edges$to]
    sqrt((fr$coords$x[f] - fr$coords$x[t])^2 +
           (fr$coords$y[f] - fr$coords$y[t])^2)
  }
  expect_lte(max(abs(seg_len(base) - seg_len(turned))), 3)
  expect_identical(
    mst_plot$mst_count_crossings(
      turned$coords, turned$edges$from, turned$edges$to
    ),
    0L
  )
  # 360 is a full turn, and 0 is a no-op.
  expect_equal(
    mst_plot$mst_frames(
      demo_graph(), demo_meta(), base_opts(rotation = 360)
    )$coords$x,
    base$coords$x
  )
  # The control runs -180 to 180 rather than 0 to 360, but -90 and 270 are the
  # same rotation, so the geometry has to agree either way.
  expect_equal(
    mst_plot$mst_frames(
      demo_graph(), demo_meta(), base_opts(rotation = -90)
    )$coords,
    mst_plot$mst_frames(
      demo_graph(), demo_meta(), base_opts(rotation = 270)
    )$coords
  )
})

test_that("the widget is built without physics and with the layout baked in", {
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), base_opts())
  widget <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), base_opts(), fr
  )
  expect_false(widget$x$options$physics$enabled)
  # Dragging a node would move it away from the coordinates that *are* the
  # data, and the cluster regions — baked into a canvas hook at build time —
  # cannot follow it.
  expect_false(widget$x$options$interaction$dragNodes)
  expect_false(widget$x$options$edges$smooth)
  # Coordinates travel with the nodes, which is what there is instead of a
  # client-side simulation.
  expect_true(all(c("x", "y") %in% names(widget$x$nodes)))
  # Nothing is mapped and nothing is clustered, so there is nothing to key: an
  # empty legend panel over the drawing would be furniture.
  expect_false(grepl("L.items", widget$x$events$afterDrawing, fixed = TRUE))
})

test_that("the branch font travels as edge data, not as a widget option", {
  # In the widget's options it was unreachable: the incremental update path
  # pushes node and edge tables and nothing else, so a font size or colour set
  # there changed nothing at all until the next full rebuild.
  fr <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(edge_font_size = 27, edge_font_color = "#FF0000")
  )
  expect_identical(unique(fr$edges$font.size), 27)
  expect_identical(unique(fr$edges$font.color), "#FF0000")
})

test_that("the size slider drives the radii while duplicates scale them", {
  small <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(scale_nodes = TRUE, node_size = c(6, 12))
  )
  large <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(scale_nodes = TRUE, node_size = c(20, 50))
  )
  # The builder used to fall back to the fitted defaults here, so both handles
  # of the slider did nothing whenever scaling was on.
  expect_equal(range(small$nodes$size), c(6, 12))
  expect_equal(range(large$nodes$size), c(20, 50))
  # One handle, one radius.
  fixed <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(scale_nodes = FALSE, node_size = 31)
  )
  expect_identical(unique(fixed$nodes$size), 31)
})

test_that("a keyed drawing carries its legend into the draw hook", {
  opts <- base_opts(show_clusters = TRUE, cluster_threshold = 5)
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  widget <- mst_plot$build_mst_visnetwork(demo_graph(), demo_meta(), opts, fr)
  # Drawn onto the main canvas rather than handed to visLegend(), so the
  # evidence is in the after-draw handler: the keys, the side, and the fit
  # giving up the strip they occupy.
  drawn <- widget$x$events$afterDrawing
  expect_true(grepl("Cluster 1", drawn, fixed = TRUE))
  expect_true(grepl('"pos":"left"', drawn, fixed = TRUE))
  expect_true(grepl("__ptReserve", drawn, fixed = TRUE))
  expect_true(is.null(widget$x$legend))
})

test_that("a category name with a quote in it cannot break the legend's JS", {
  meta <- demo_meta()
  meta$country <- c("O'Hare", 'A "B"', "C\\D", "Peru", "Peru", "Chile")
  opts <- base_opts(layers = list(list(
    field = "country", title = "Country", aesthetic = "node_fill",
    palette = "viridis"
  )))
  fr <- mst_plot$mst_frames(demo_graph(), meta, opts)
  drawn <- mst_plot$build_mst_visnetwork(
    demo_graph(), meta, opts, fr
  )$x$events$afterDrawing
  expect_true(grepl('A \\"B\\"', drawn, fixed = TRUE))
})

test_that("the legend can be switched off without hiding the caption", {
  opts <- base_opts(show_clusters = TRUE, cluster_threshold = 5,
                    show_legend = FALSE)
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  drawn <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts, fr
  )$x$events$afterDrawing
  # The two switches are independent: which length transform drew the branches
  # is not the reader's own choice the way a mapping or a cluster threshold is,
  # so it keeps its own control rather than riding along with the legend's.
  expect_false(grepl("L.items", drawn, fixed = TRUE))
  expect_true(grepl("Branch length", drawn, fixed = TRUE))
})

test_that("the caption has its own switch, off by default disabled", {
  opts <- base_opts(show_caption = FALSE)
  drawn <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts,
    mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  )$x$events$afterDrawing
  expect_false(grepl("Branch length", drawn, fixed = TRUE))
})

test_that("the caption states which length transform drew the branches", {
  # A reader who assumes proportional length while looking at a log-scaled tree
  # misjudges how related two clusters are, and nothing else on the canvas says
  # which of the three drew it.
  expect_match(mst_plot$mst_scale_caption("real"), "proportional to allelic")
  expect_match(mst_plot$mst_scale_caption("log"), "log-scaled")
  expect_match(mst_plot$mst_scale_caption("uniform"), "not to scale")
  # The cap only exists where length carries distance, and states the
  # multiplier actually in force rather than the constant default.
  expect_match(mst_plot$mst_scale_caption("log", TRUE, 12), "12x the median")
  expect_false(grepl("capped", mst_plot$mst_scale_caption("log", FALSE)))
  expect_false(grepl("capped", mst_plot$mst_scale_caption("uniform", TRUE)))

  opts <- base_opts(length_mode = "uniform")
  drawn <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts,
    mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  )$x$events$afterDrawing
  expect_true(grepl("not to scale", drawn, fixed = TRUE))
})

test_that("the caption states what the drawing is made of", {
  # Node count is the only place the collapse — zero-distance merging here — is
  # stated: six isolates drawn as five dots is a different claim from six dots.
  expect_match(
    mst_plot$mst_stats_caption(c(1, 2, 1, 1, 1), c(1, 3, 400, 2)),
    "^6 isolates in 5 nodes;"
  )
  # Median against mean is the long-tailed case the log scale exists for, so
  # both are named rather than one summary.
  expect_match(
    mst_plot$mst_stats_caption(c(1, 2, 1, 1, 1), c(1, 3, 400, 2)),
    "branch length median 2.5, mean 101.5, range 1.400 alleles"
  )
  # A tree of one node has no branches to summarise, and no plural either.
  expect_identical(mst_plot$mst_stats_caption(1, numeric(0)), "1 isolate in 1 node.")
  expect_identical(mst_plot$mst_stats_caption(numeric(0), numeric(0)), "")
})

test_that("the summary statistics ride on the caption bar and its switch", {
  drawn <- function(...) {
    opts <- base_opts(...)
    mst_plot$build_mst_visnetwork(
      demo_graph(), demo_meta(), opts,
      mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
    )$x$events$afterDrawing
  }
  expect_true(grepl("6 isolates in 5 nodes", drawn(), fixed = TRUE))
  expect_false(grepl("6 isolates in 5 nodes", drawn(show_caption = FALSE), fixed = TRUE))
  # Collapsing is what the node count is there to report.
  expect_true(grepl(
    "6 isolates in 2 nodes",
    drawn(collapse_threshold = 3),
    fixed = TRUE
  ))
})

test_that("the frames count the unclustered isolates for the legend", {
  # At 3, everything but "e" (400 alleles out) joins one cluster.
  fr <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 3)
  )
  labels <- vapply(fr$legend, function(i) i$label, character(1))
  expect_true(any(grepl("Unclustered . 1 isolate", labels)))
  # And nothing is left over once the threshold takes the whole tree.
  loose <- mst_plot$mst_frames(
    demo_graph(), demo_meta(),
    base_opts(show_clusters = TRUE, cluster_threshold = 400)
  )
  expect_false(any(grepl(
    "Unclustered",
    vapply(loose$legend, function(i) i$label, character(1))
  )))
})

test_that("the cap multiplier is a control, not just a constant", {
  # The demo tree's longest branch is 400 alleles against a median of 2.5 —
  # ~160x, so a 2x cap bites and a 200x one does not.
  tight <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(length_mode = "real", cap_mult = 2)
  )
  loose <- mst_plot$mst_frames(
    demo_graph(), demo_meta(), base_opts(length_mode = "real", cap_mult = 200)
  )
  expect_true(any(tight$edges$dashes))
  expect_false(any(loose$edges$dashes))
  expect_gt(max(loose$coords$x) - min(loose$coords$x),
            max(tight$coords$x) - min(tight$coords$x))
})

test_that("a cluster's branches stay together, the ones leaving it aside", {
  # Six leaves on a hub, alternately in its cluster and not: around the hub the
  # clustered ones come out as one run, so their region is one shape.
  leaves <- paste0("l", 1:6)
  coords <- mst_plot$mst_layout(
    c("up", rep("hub", 6)), c("hub", leaves), rep(90, 7),
    c("up", "hub", leaves),
    cluster = c(NA, "A", rep(c("A", NA), 3)), radius = 6
  )
  at <- atan2(coords$y[3:8] - coords$y[[2]], coords$x[3:8] - coords$x[[2]])
  inside <- rep(c(TRUE, FALSE), 3)[order(at)]
  # One run on the circle: membership changes twice going round it.
  expect_identical(sum(inside != c(inside[-1], inside[[1]])), 2L)
})

test_that("a clustering keeps every promise the plain layout makes", {
  set.seed(5)
  edges <- random_tree(50, "random")
  w <- sample(c(1, 1, 2, 3, 40, 90), nrow(edges), replace = TRUE)
  ids <- unique(c(edges$from, edges$to))
  cl <- mst_plot$mst_clusters(ids, edges$from, edges$to, w, 5)
  len <- mst_plot$mst_edge_lengths(w, "log", spread = 15)$length
  coords <- mst_plot$mst_layout(
    edges$from, edges$to, len, ids, cluster = cl$node, radius = 6
  )
  expect_identical(
    mst_plot$mst_count_crossings(coords, edges$from, edges$to), 0L
  )
  expect_identical(sum(collisions(coords, edges$from, edges$to, 6)), 0)
  ix <- stats::setNames(seq_len(nrow(coords)), coords$id)
  expect_equal(sqrt(
    (coords$x[ix[edges$to]] - coords$x[ix[edges$from]])^2 +
      (coords$y[ix[edges$to]] - coords$y[ix[edges$from]])^2
  ), len)
})

test_that("switching the regions on does not move a single node", {
  # Reported: the same database drew a visibly different arrangement with
  # "Show clusters" off. The cluster assignment follows the *threshold*, which
  # is an analysis parameter; whether the regions are painted is a display
  # choice, and a display choice must never reach the layout.
  g <- mst_graph(
    from = c("a", "a", "a", "d", "d", "f"),
    to = c("b", "c", "d", "e", "f", "g"),
    weight = c(1, 2, 40, 1, 3, 90),
    ids = c("a", "b", "c", "d", "e", "f", "g")
  )
  meta <- data.frame(isolate = letters[1:7], stringsAsFactors = FALSE)
  frames <- function(...) {
    mst_plot$mst_frames(g, meta, base_opts(cluster_threshold = 5, ...))
  }
  on <- frames(show_clusters = TRUE)
  off <- frames(show_clusters = FALSE)
  expect_equal(on$coords$x, off$coords$x)
  expect_equal(on$coords$y, off$coords$y)
  # The regions themselves are the only difference.
  expect_true(length(on$blobs) > 0L)
  expect_identical(length(off$blobs), 0L)

  # Nor does any other display-only control.
  for (o in list(
    list(cluster_col_scale = "Dark2"),
    list(cluster_label_size = 30),
    list(show_legend = FALSE)
  )) {
    alt <- do.call(frames, c(list(show_clusters = TRUE), o))
    expect_equal(alt$coords$x, on$coords$x, info = names(o))
  }

  # The threshold is allowed to move it — it changes which nodes are in a
  # cluster, so the fan has different branches to steer. Asserted on a real
  # collection rather than here, where seven nodes can fan the same way either
  # way by coincidence.
})

test_that("cluster names are placed clear of one another", {
  # Two regions side by side, their topmost members level: named above each,
  # the names overlap; placement moves the second one to a free side.
  blobs <- list(
    `Cluster 1` = list(x = c(0, 0), y = c(0, 60), radius = 10),
    `Cluster 2` = list(x = c(40, 40), y = c(0, 60), radius = 10)
  )
  spots <- impl$.place_cluster_labels(
    blobs, x = c(0, 0, 40, 40), y = c(0, 60, 0, 60), radius = 6, size = 14
  )
  expect_false(any(spots$clash))
  apart <- spots$x1[[1]] <= spots$x0[[2]] || spots$x1[[2]] <= spots$x0[[1]] ||
    spots$y1[[1]] <= spots$y0[[2]] || spots$y1[[2]] <= spots$y0[[1]]
  expect_true(apart)
})

test_that("cluster names are left off when there are too many of them", {
  many <- stats::setNames(
    lapply(seq_len(impl$MST_CLUSTER_LABEL_MAX + 1L), function(i) {
      list(x = c(i * 1000, i * 1000), y = c(0, 50), radius = 10)
    }),
    paste("Cluster", seq_len(impl$MST_CLUSTER_LABEL_MAX + 1L))
  )
  expect_identical(
    impl$.cluster_label_fit(many, 0, 0, 1, zoom = 1, px_per_pt = 2.4),
    0
  )
  # A handful, far apart, are named at the size the fit aims for.
  few <- many[1:3]
  size <- impl$.cluster_label_fit(few, 0, 0, 1, zoom = 1, px_per_pt = 2.4)
  expect_equal(size, round(impl$MST_CLUSTER_LABEL_PT * 2.4))
})

test_that("an allelic-distance label too long for its own branch overflows", {
  # One edge, so `.edge_labels_clash` (which needs a neighbour to collide
  # with) sees nothing wrong at any size — only the overflow check catches a
  # number stranded on a branch shorter than it is.
  fr <- list(
    coords = data.frame(id = c("a", "b"), x = c(0, 30), y = c(0, 0)),
    edges = data.frame(from = "a", to = "b", weight = 12345L)
  )
  expect_false(impl$.edge_labels_clash(fr, 20))
  expect_false(impl$.edge_labels_overflow(fr, 6))
  expect_true(impl$.edge_labels_overflow(fr, 20))
})

test_that("label size search shrinks a clashing size before hiding the label", {
  # Two edges in a row; at the print-anchored size their labels collide, but a
  # smaller size in the same search range does not. A one-shot fit (compute
  # the anchor size, hide on clash) would have given up outright; the search
  # is expected to find the smaller size instead.
  fr <- list(
    coords = data.frame(id = c("a", "b", "c"), x = c(0, 38, 76), y = c(0, 0, 0)),
    nodes = data.frame(
      id = c("a", "b", "c"), label = c("a", "b", "c"), size = c(2, 2, 2)
    ),
    edges = data.frame(from = c("a", "b"), to = c("b", "c"), weight = c(100L, 100L))
  )
  zoom <- 1
  px_per_pt <- 20 / impl$MST_EDGE_LABEL_PT
  expect_true(impl$.edge_labels_clash(fr, 20))
  fit <- impl$.edge_label_fit(fr, zoom, px_per_pt)
  expect_true(fit$show)
  expect_lt(fit$size, 20)
  expect_false(impl$.edge_labels_clash(fr, fit$size))
  expect_false(impl$.edge_labels_overflow(fr, fit$size))

  # Same shape of search for node labels: three-letter names 30 apart clash at
  # the anchor size but not at a smaller one in range.
  node_fr <- list(
    coords = data.frame(id = c("a", "b", "c"), x = c(0, 30, 60), y = c(0, 0, 0)),
    nodes = data.frame(
      id = c("a", "b", "c"), label = c("aaa", "bbb", "ccc"), size = c(2, 2, 2)
    )
  )
  node_zoom <- 1
  node_px_per_pt <- 20 / impl$MST_LABEL_PT
  expect_true(impl$.node_labels_clash(node_fr, 20))
  node_fit <- impl$.node_label_fit(node_fr, node_zoom, node_px_per_pt, 3, 1000)
  expect_true(node_fit$show)
  expect_lt(node_fit$size, 20)
  expect_false(impl$.node_labels_clash(node_fr, node_fit$size))
})

test_that("the view is framed on everything drawn, not on the nodes", {
  opts <- base_opts(
    show_clusters = TRUE, cluster_threshold = 5, cluster_label_size = 22
  )
  fr <- mst_plot$mst_frames(demo_graph(), demo_meta(), opts)
  ext <- fr$extent
  for (b in fr$blobs) {
    expect_lte(ext[[1]], min(b$x - b$r) + 1e-9)
    expect_gte(ext[[3]], max(b$x + b$r) - 1e-9)
    expect_lte(ext[[2]], b$label$y0 + 1e-9)
  }
  after <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), opts, fr
  )$x$events$afterDrawing
  expect_true(grepl("moveTo", after, fixed = TRUE))
  expect_false(grepl("this.fit(", after, fixed = TRUE))
})

test_that("the fit shrinks nodes as a collection crowds its drawing", {
  set.seed(21)
  small_edges <- random_tree(8L, "star")
  big_edges <- random_tree(300L, "random")
  graph_of <- function(e) {
    mst_graph(e$from, e$to, sample(c(1, 2, 5, 30, 80), nrow(e), replace = TRUE))
  }
  meta_of <- function(e) {
    data.frame(isolate = unique(c(e$from, e$to)), stringsAsFactors = FALSE)
  }
  opts <- base_opts(show_clusters = TRUE, cluster_threshold = 3)
  small <- mst_plot$mst_fit_drawing(
    graph_of(small_edges), meta_of(small_edges), opts, label_chars = 4
  )
  big <- mst_plot$mst_fit_drawing(
    graph_of(big_edges), meta_of(big_edges), opts, label_chars = 4
  )
  expect_lt(big$node_size, small$node_size)
  expect_false(big$show_label)
  for (fit in list(small, big)) {
    expect_gte(fit$rotation, -90)
    expect_lte(fit$rotation, 90)
    expect_identical(fit$rotation %% 5, 0)
    expect_lte(fit$node_size_min, fit$node_size_max)
  }
})

test_that("with nothing clustered the layout is the plain one", {
  # `cl` is all-NA when no clustering is in play, and the membership test
  # answers FALSE for every child of an NA parent — which read as "every branch
  # leaves the cluster" and re-ordered every fan in the tree. A node in no
  # cluster has no region at it and so nothing to point away from.
  set.seed(17)
  edges <- random_tree(40, "random")
  w <- sample(c(1, 2, 3, 20, 60), nrow(edges), replace = TRUE)
  ids <- unique(c(edges$from, edges$to))
  len <- mst_plot$mst_edge_lengths(w, "log", spread = 15)$length

  plain <- mst_plot$mst_layout(edges$from, edges$to, len, ids, radius = 10)
  none <- mst_plot$mst_layout(
    edges$from, edges$to, len, ids,
    cluster = rep(NA_character_, length(ids)), radius = 10
  )
  expect_equal(none$x, plain$x)
  expect_equal(none$y, plain$y)

  # A threshold that clusters nothing is the same thing arriving by another
  # route, and must land in the same place.
  empty <- mst_plot$mst_clusters(ids, edges$from, edges$to, w, 0)$node
  quiet <- mst_plot$mst_layout(
    edges$from, edges$to, len, ids,
    cluster = empty, radius = 10
  )
  expect_equal(quiet$x, plain$x)
})

test_that("a container resize re-frames around the legend, not with vis.js's fit", {
  # The visNetwork binding calls network.fit() whenever its container resizes.
  after <- mst_plot$build_mst_visnetwork(
    demo_graph(), demo_meta(), base_opts()
  )$x$events$afterDrawing
  expect_true(grepl(
    "this.fit=function(){this.__ptFitted=false;this.redraw();}",
    after,
    fixed = TRUE
  ))
  # Without an extent the framing itself falls back on vis.js's fit(), which
  # must then stay vis.js's own or the two would call each other forever.
  bare <- impl$.drawn_js(extent = NULL)
  expect_true(grepl("this.fit({animation:false})", bare, fixed = TRUE))
  expect_false(grepl("this.fit=function", bare, fixed = TRUE))
})

test_that("only a key's label is given room for a symbol, and no box is stroked (PB-140)", {
  note <- strrep("n", 30)
  key <- impl$.legend_entry("key", "a", "#000000", section = 1L)
  box <- function(kind) {
    impl$.legend_box_px(list(key, impl$.legend_entry(kind, note)), c(1200, 700))[[1]]
  }
  symbol <- mst_plot$mst_legend_layout(list(key), c(1200, 700))$symbol_size
  expect_equal(box("key") - box("note"), symbol * 2.2)

  drawn <- function(...) {
    opts <- base_opts(show_clusters = TRUE, cluster_threshold = 5, ...)
    mst_plot$build_mst_visnetwork(demo_graph(), demo_meta(), opts)$x$events$afterDrawing
  }
  expect_false(grepl("strokeRect", drawn(), fixed = TRUE))
  expect_true(grepl("var R=false", drawn(legend_ori = "left"), fixed = TRUE))
  expect_true(grepl("var R=true", drawn(legend_ori = "right"), fixed = TRUE))
})

test_that("a mapping's nodes take its picked colours and palette direction", {
  channel <- attr(mst_plot, "namespace")$.layer_channel
  md <- data.frame(isolate = c("a", "b"), v = c("R", ""), n = c(1, 9))
  got <- channel(
    list(field = "v", palette = "Set1", colors = list(R = "#D7191C")),
    c("a", "b"), md, "#000000"
  )
  expect_identical(unname(got$node_color), c("#D7191C", "#9E9E9E"))
  ramp <- function(...) {
    channel(list(field = "n", palette = "viridis", ...), c("a", "b"), md, "#000000")$node_color
  }
  expect_identical(ramp(reverse = TRUE), rev(ramp()))
})
