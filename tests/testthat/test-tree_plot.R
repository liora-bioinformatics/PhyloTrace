box::use(
  ape[nj, node.depth.edgelength, read.tree],
  ggplotify[as.ggplot],
  stats[as.dist],
  utils[modifyList],
)
box::use(
  app / logic / amr_plot,
  app / logic / tree_plot,
  app / logic / viz_fit,
)

impl <- attr(tree_plot, "namespace")

# Rows of tip pitch that actually end up under the last tip: what the strip,
# the dendrogram and the class-name anchors draw for themselves, plus what the
# expansion reserves on top. The reserve alone says nothing — it is a fraction
# of a range the drawn band is already part of, so a deeper dendrogram grows
# the room while leaving the fraction where it was.
rows_below <- function(opts, n = 40, runs = list()) {
  impl$.bottom_band_drawn(opts, n, runs) +
    tree_plot$heatmap_class_frac(opts, n, runs) * impl$.y_span_rows(opts, n, runs)
}

# The same for the top, where nothing but the header offset is drawn.
rows_above <- function(opts, n = 40) {
  tree_plot$heatmap_header_frac(opts, n) * impl$.y_span_rows(opts, n)
}

# The calibration anchor. tree_auto_layout's constants were chosen so that the
# fit reproduces the values this module shipped as fixed defaults at the one
# dataset size they suited — if this drifts, every other fitted plot has moved
# with it.
test_that("the fit reproduces its calibration at ~15 tips", {
  # The anchor. TIP_ROW_IN is the one number the whole linear fit hangs off,
  # and these are what it produces at the one dataset size the module once
  # shipped fixed defaults for — if this drifts, every other fitted plot has
  # moved with it. The values came down with TIP_ROW_IN itself, which was
  # lowered to stop the plots coming out taller than they need to be.
  fit <- tree_plot$tree_auto_layout(15, width_in = 5.7, label_chars = 20)
  expect_equal(fit$aspect, 0.5)
  expect_equal(fit$tiplab_size, 3.3)
  expect_true(fit$labels_legible)
})

test_that("every fitted size keeps its proportions at ~15 tips", {
  fit <- tree_plot$tree_auto_layout(15, width_in = 5.7, label_chars = 20)
  # The other sizes are read off the same row pitch, so they move with it.
  expect_equal(fit$branch_size, 3.3)
  expect_equal(fit$tippoint_size, 3.3)
})

test_that("the sizes stay in proportion at every tree size", {
  for (n in c(5, 50, 346)) {
    fit <- tree_plot$tree_auto_layout(n, width_in = 5.7, label_chars = 36)
    # Only the tip labels answer to label width, so they are the first to be
    # squeezed below what the row alone would allow.
    expect_true(fit$tiplab_size <= fit$branch_size)
  }
})

test_that("taller plots and smaller labels as the tree grows", {
  fits <- lapply(
    c(10, 30, 100, 300),
    function(n) tree_plot$tree_auto_layout(n, width_in = 5.7, label_chars = 20)
  )
  aspects <- vapply(fits, function(f) f$aspect, numeric(1))
  sizes <- vapply(fits, function(f) f$tiplab_size, numeric(1))

  expect_false(is.unsorted(aspects))
  expect_false(is.unsorted(rev(sizes)))
  # Strictly, not just weakly, over a range this wide.
  expect_gt(aspects[4], aspects[1])
  expect_lt(sizes[4], sizes[1])
})

test_that("long labels cap the size before the row pitch does", {
  # Few enough tips that the rows leave plenty of vertical room, so only the
  # label width can be what limits the font.
  roomy <- tree_plot$tree_auto_layout(8, width_in = 5.7, label_chars = 6)
  cramped <- tree_plot$tree_auto_layout(8, width_in = 5.7, label_chars = 36)

  expect_lt(cramped$tiplab_size, roomy$tiplab_size)
  # 36-character isolate names on a 5.7in panel: the old fixed size of 4 needed
  # 55% of the panel, which is what clipped them.
  expect_lt(cramped$tiplab_size, 4)
})

test_that("a wider panel earns a squatter plot and larger labels", {
  # Long labels deliberately: the row pitch a linear fit produces does not move
  # with the panel width (it is TIP_USABLE * TIP_ROW_IN either way), so a wider
  # panel only buys type size where the *label length* is what binds.
  narrow <- tree_plot$tree_auto_layout(60, width_in = 4, label_chars = 36)
  wide <- tree_plot$tree_auto_layout(60, width_in = 10, label_chars = 36)

  expect_lt(wide$aspect, narrow$aspect)
  expect_gt(wide$tiplab_size, narrow$tiplab_size)
})

test_that("every fitted value stays within its bounds at any tree size", {
  sizes <- c("tiplab_size", "branch_size", "tippoint_size")
  for (n in c(1, 3, 344, 5000)) {
    fit <- tree_plot$tree_auto_layout(n, width_in = 5.7, label_chars = 36)
    expect_gte(fit$aspect, impl$TIP_ASPECT_MIN)
    expect_lte(fit$aspect, impl$TIP_ASPECT_MAX)
    for (s in sizes) {
      expect_gte(fit[[s]], impl$TIP_SIZE_MIN)
      # Free to shrink, but never grown far past what the sidebar ships with —
      # a four-tip tree has rows deep enough to justify 12mm tip points.
      expect_lte(
        fit[[s]],
        impl$TIP_GROWTH * tree_plot$TREE_FIT_DEFAULTS[[s]]
      )
    }
  }
})

test_that("labels stay legible for a couple of hundred tips and give up past that", {
  # `labels = TRUE` is "the reader has asked for them": the fit then buys the
  # row depth a name needs. Left to itself it would not, past the count at
  # which it stops drawing them at all - which is the next case but one.
  #
  # Where "past that" falls is how many rows the tallest page the fit will ask
  # for (`TIP_ASPECT_MAX`) divides into: a couple of hundred is where they stop
  # being deep enough to hold a name.
  expect_true(
    tree_plot$tree_auto_layout(
      200,
      width_in = 5.7,
      label_chars = 36,
      labels = TRUE
    )$labels_legible
  )
  expect_false(
    tree_plot$tree_auto_layout(
      5000,
      width_in = 5.7,
      label_chars = 36,
      labels = TRUE
    )$labels_legible
  )
})

test_that("a tree whose labels cannot be drawn is not made tall for them", {
  chars <- 36
  # Past mapping_engine's TIP_MAPPING_MAX the labels come off, and the row
  # pitch that was buying room for them is room nothing uses.
  bare <- tree_plot$tree_auto_layout(100, 5.5, "rectangular", chars)
  asked <- tree_plot$tree_auto_layout(100, 5.5, "rectangular", chars, TRUE)
  expect_false(bare$labels_legible)
  expect_lt(bare$aspect, asked$aspect / 1.5)
  # Still true at four hundred, now well up the taller scale the fit reaches: a
  # bare tree is not bought the row depth a label needs just because a labelled
  # one would be, and neither answer runs past the fit's own ceiling.
  bare400 <- tree_plot$tree_auto_layout(400, 5.5, "rectangular", chars)$aspect
  asked400 <- tree_plot$tree_auto_layout(
    400, 5.5, "rectangular", chars, TRUE
  )$aspect
  expect_lt(bare400, asked400)
  expect_lte(asked400, impl$TIP_ASPECT_MAX)
  # Small enough to keep the labels, and nothing changes.
  small <- tree_plot$tree_auto_layout(20, 5.5, "rectangular", chars)
  expect_true(small$labels_legible)
  expect_identical(
    small$aspect,
    tree_plot$tree_auto_layout(20, 5.5, "rectangular", chars, TRUE)$aspect
  )
})

test_that("every tree is drawn to the edges of its canvas", {
  linear <- tree_plot$tree_auto_layout(50, width_in = 5.5)
  circ <- tree_plot$tree_auto_layout(50, width_in = 5.5, layout = "circular")

  # as.ggplot(scale = zoom) spends (1 - zoom) of the canvas on a blank border,
  # half of it above the plot and half below. Nothing in either layout can run
  # off the edge now — the tip labels are the only thing drawn past the tree,
  # and .tiplab_xlim reserves for them in both — so both take the whole canvas.
  # The 0.95/-0.05 a radial tree used to carry was compensation for a reserve
  # it did not have.
  expect_equal(linear$zoom, 1)
  expect_equal(linear$h, 0)
  expect_equal(circ$zoom, 1)
  expect_equal(circ$h, 0)
})

test_that("a circular panel is square, whatever the tip count", {
  # The tree is a disc: its height is its width, and the aspect slider has
  # nothing to choose. A linear tree of the same size is far taller than wide.
  for (n in c(20, 80, 400)) {
    circ <- tree_plot$tree_auto_layout(n, width_in = 5.7, layout = "circular")
    expect_equal(circ$aspect, 1)
  }
  expect_gt(tree_plot$tree_auto_layout(400, width_in = 5.7)$aspect, 1)
})

test_that("the circular fit follows the circumference, not a fixed guess", {
  # The old fit assumed the tips sat at 0.35 of the panel however many there
  # were, so it returned the same type size at twenty tips as at eighty — and
  # ran it off the canvas at both. Room per tip is arc length, so it has to
  # fall as tips are added.
  sizes <- vapply(
    c(20, 80, 400),
    function(n) {
      tree_plot$tree_auto_layout(
        n, width_in = 5.7, layout = "circular", label_chars = 20
      )$tiplab_size
    },
    numeric(1)
  )
  expect_true(all(diff(sizes) < 0))

  # And a long label costs type size, because the ring it needs is taken off
  # the circle the tips sit on.
  short <- tree_plot$tree_auto_layout(
    80, width_in = 5.7, layout = "circular", label_chars = 8
  )
  long <- tree_plot$tree_auto_layout(
    80, width_in = 5.7, layout = "circular", label_chars = 40
  )
  expect_gt(short$tiplab_size, long$tiplab_size)
})

test_that("a circular tree of a few hundred tips gives up on its labels", {
  circ <- tree_plot$tree_auto_layout(
    400, width_in = 5.7, layout = "circular", label_chars = 10
  )
  expect_false(circ$labels_legible)
})

test_that("an unusable panel width falls back rather than erroring", {
  fallback <- tree_plot$tree_auto_layout(15, width_in = NULL)
  expect_equal(fallback, tree_plot$tree_auto_layout(15, width_in = 5.5))
  expect_equal(fallback, tree_plot$tree_auto_layout(15, width_in = 0))
  expect_equal(fallback, tree_plot$tree_auto_layout(15, width_in = NA_real_))
})

# --- Tip-label reserve -------------------------------------------------------

test_that("the label reserve follows the labels being drawn", {
  md <- data.frame(
    isolate = c("short", "a-much-longer-isolate-name-here"),
    stringsAsFactors = FALSE
  )
  opts <- list(tiplab_show = TRUE, tiplab = "isolate", width_in = 5.7)

  small <- impl$.tiplab_frac(modifyList(opts, list(tiplab_size = 2)), md)
  large <- impl$.tiplab_frac(modifyList(opts, list(tiplab_size = 6)), md)

  expect_lt(small, large)
  expect_lte(large, 0.5)
  # Hidden labels need no reserve at all; an unknown panel width falls back to
  # the flat 0.375 the plot used to reserve unconditionally.
  expect_lt(
    impl$.tiplab_frac(
      modifyList(opts, list(tiplab_show = FALSE, tiplab_size = 4)),
      md
    ),
    0.05
  )
  expect_equal(
    impl$.tiplab_frac(
      list(tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 4),
      md
    ),
    0.375
  )
})

test_that("the x limit hands the labels their share of the whole panel", {
  md <- data.frame(isolate = strrep("A", 36), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE,
    tiplab = "isolate",
    tiplab_size = 2.3,
    width_in = 5.5,
    rootedge_show = TRUE
  )
  max_x <- 1
  tree_data <- data.frame(x = c(0, 0.5, max_x))

  solved <- impl$.tiplab_xlim(opts, md, tree_data, max_x)
  lim <- solved$limit
  frac <- impl$.tiplab_frac(opts, md)
  x_min <- -max_x * 0.05 # the root edge

  # What the labels actually get, once the root edge, ggplot's expansion and the
  # clearance the annotation matrix needs are counted in, is what was asked for.
  expect_equal(
    (lim - max_x) / ((lim - x_min) * impl$X_EXPANSION),
    frac
  )
  # The reserve is where the labels end, so an annotation matrix starting there
  # begins past them and still inside the axis.
  expect_true(solved$reserve > 0)
  expect_lt(max_x + solved$reserve, lim * 1.001)
  # The naive max_x/(1 - frac) is the version that under-reserved and clipped
  # long isolate names at the panel edge.
  expect_gt(lim, max_x / (1 - frac))
})

# --- Annotations, legend and scale bar ---------------------------------------

test_that("the legend wraps once it is taller than the plot", {
  expect_identical(tree_plot$tree_legend_ncol(6), 1L)
  expect_identical(tree_plot$tree_legend_ncol(18), 1L)
  expect_true(tree_plot$tree_legend_ncol(46) > 1L)
  # Never so many columns that the legend crowds out the tree.
  expect_true(tree_plot$tree_legend_ncol(400) <= 4L)
})

test_that("the scale bar carries a round number", {
  expect_equal(tree_plot$tree_nice_width(1.36116098546807), 1)
  expect_equal(tree_plot$tree_nice_width(137.4), 100)
  expect_equal(tree_plot$tree_nice_width(268), 200)
  expect_equal(tree_plot$tree_nice_width(0.084), 0.05)
  # Degenerate trees (a single distance of zero) must not produce Inf or NaN.
  expect_true(is.finite(tree_plot$tree_nice_width(0)))
})

test_that("every strip gets the same width, whatever the count", {
  # Strips used to divide a fixed budget between them, which meant one strip
  # took all of it and a heatmap beside it was left the floor — a 15-column
  # matrix in a tenth of the tree's width. They no longer compete: each is a
  # fixed physical width and the canvas grows (see tree_panel_width_in).
  md <- data.frame(isolate = strrep("A", 20), stringsAsFactors = FALSE)
  base <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3, width_in = 5.5,
    heatmaps = list()
  )
  one <- base
  one$layers <- list(list(aesthetic = "tile", field = "a"))
  four <- base
  four$layers <- lapply(1:4, function(i) {
    list(aesthetic = "tile", field = paste0("v", i))
  })

  expect_equal(
    tree_plot$tree_annotation_width(tree_plot$resolve_annotation_widths(one, md)),
    tree_plot$tree_annotation_width(
      tree_plot$resolve_annotation_widths(four, md)
    )
  )
  # Still a fraction of the tree, not a multiple of it: the 2 this shipped with
  # drew a strip twice as wide as the tree it annotates.
  expect_lt(tree_plot$tree_annotation_width(one), 1)
  expect_gt(tree_plot$tree_annotation_width(one), 0)
})

test_that("annotations are sized by what they have to show", {
  tiles <- function(n) {
    list(
      layers = lapply(seq_len(n), function(i) {
        list(aesthetic = "tile", field = paste0("v", i))
      }),
      heatmaps = list()
    )
  }
  heat <- function(n) {
    # `paste0("c", seq_len(0))` is "c", not character(0) — R recycles a
    # zero-length argument to "". So "no heatmap" has to be an empty panel list.
    panels <- if (n) list(list(kind = "amr", cols = paste0("c", seq_len(n)))) else list()
    list(layers = list(), heatmaps = panels)
  }

  # More strips, more room — they do not share a fixed allowance.
  expect_gt(tree_plot$tile_total(tiles(3)), tree_plot$tile_total(tiles(1)))
  # More columns, more room.
  expect_gt(tree_plot$heatmap_total(heat(15)), tree_plot$heatmap_total(heat(3)))
  # Nothing mapped, nothing reserved.
  expect_equal(tree_plot$tile_total(tiles(0)), 0)
  expect_equal(tree_plot$heatmap_total(heat(0)), 0)
})

test_that("a heatmap beside a tile strip keeps its own width", {
  # The reported fault: one strip took the whole budget and the matrix collapsed
  # to the floor. A strip must cost the heatmap nothing.
  cols <- paste0("c", 1:15)
  alone <- list(layers = list(), heatmaps = list(list(kind = "amr", cols = cols)))
  beside <- list(
    layers = list(list(aesthetic = "tile", field = "v")),
    heatmaps = list(list(kind = "amr", cols = cols))
  )
  expect_equal(
    tree_plot$heatmap_total(alone),
    tree_plot$heatmap_total(beside)
  )
})

test_that("a heatmap starts past the tile strips, not on top of them", {
  # gheatmap's offset is absolute from the tree's edge, geom_fruit's is relative
  # to the annotation before it — so the strips are invisible to the heatmap's
  # placement unless counted. Not counting them drew the matrix over the strip.
  cols <- c("a", "b", "c")
  bare <- list(layers = list(), heatmaps = list(list(kind = "amr", cols = cols)))
  tiled <- list(
    layers = list(list(aesthetic = "tile", field = "v")),
    heatmaps = list(list(kind = "amr", cols = cols))
  )
  off_bare <- tree_plot$heatmap_panels(bare, 1, 0.5)$panels[[1]]$offset
  off_tiled <- tree_plot$heatmap_panels(tiled, 1, 0.5)$panels[[1]]$offset

  # Pushed out by at least the strip's own width.
  expect_gte(off_tiled - off_bare, tree_plot$tile_total(tiled) * 0.99)
})

test_that("annotations together never dwarf the tree", {
  huge <- list(
    layers = lapply(1:4, function(i) list(aesthetic = "tile", field = paste0("v", i))),
    heatmaps = list(list(kind = "amr", cols = paste0("c", 1:60)))
  )
  # The columns are what the squeeze bounds; the lead and the slack are gutters
  # either side of them and are not part of the ceiling.
  expect_lte(
    tree_plot$annotation_total(huge),
    impl$ANNOTATION_SPAN_MAX + impl$ANNOTATION_LEAD + impl$ANNOTATION_SLACK +
      1e-9
  )
})

# A linear geometry by hand: branches as runs along the page, `across` in mm.
linear_geom <- function(from, to, across, conn_at = numeric(0),
                        conn_lo = numeric(0), conn_hi = numeric(0)) {
  list(
    from = from, to = to, across = across, across_per_row = 1, radial = FALSE,
    conn_at = conn_at, conn_lo = conn_lo, conn_hi = conn_hi
  )
}

test_that("a branch too short to hold its number does not get one", {
  # A 1600-allele stem across the page and hairlines inside a cluster, drawn far
  # shorter than their own digits.
  geom <- linear_geom(
    from = c(0, 100, 100, 100),
    to = c(100, 100.2, 100.5, 100.6),
    across = c(10, 20, 30, 40)
  )
  placed <- tree_plot$tree_branch_keep(c(1600, 3.8, 9.7, 11), geom, 8, 2)
  expect_equal(placed$i, 1L)
})

test_that("a label never sits on another branch or a connector", {
  # Branch 2's line runs 1 mm above branch 1, through the slot 1's number needs.
  geom <- linear_geom(from = c(0, 0, 0), to = c(50, 50, 50), across = c(10, 11, 30))
  placed <- tree_plot$tree_branch_keep(c(40, 30, 20), geom, 10, 2)
  expect_setequal(placed$i, c(2L, 3L))

  crossed <- linear_geom(0, 50, 10, conn_at = 25, conn_lo = 5, conn_hi = 20)
  expect_equal(nrow(tree_plot$tree_branch_keep(40, crossed, 10, 2)), 0L)
})

test_that("where two numbers would overprint, the more important one wins", {
  geom <- linear_geom(from = c(0, 0), to = c(50, 50), across = c(10, 10.5))
  expect_equal(tree_plot$tree_branch_keep(c(40, 30), geom, 10, 2)$i, 1L)

  # One allowed below takes the slot under its own branch instead.
  placed <- tree_plot$tree_branch_keep(
    c(40, 30), geom, 10, 2,
    below = c(FALSE, TRUE)
  )
  expect_equal(placed$i, c(1L, 2L))
  expect_equal(placed$side, c(1, -1))

  # Priority, not length, decides the order.
  placed <- tree_plot$tree_branch_keep(c(40, 30), geom, 10, 2, priority = c(1, 2))
  expect_equal(placed$i, 2L)
})

test_that("on a disc a label keeps off branches converging on the centre", {
  # Two radial branches 0.05 rad apart: half a millimetre apart near the centre,
  # five millimetres apart a hundred millimetres out.
  near <- list(
    from = c(5, 5), to = c(15, 15), across = c(1, 1.05), across_per_row = 0.05,
    radial = TRUE, conn_at = numeric(0), conn_lo = numeric(0),
    conn_hi = numeric(0)
  )
  expect_equal(nrow(tree_plot$tree_branch_keep(c(40, 30), near, 8, 1.5)), 0L)

  far <- modifyList(near, list(from = c(95, 95), to = c(105, 105)))
  expect_equal(nrow(tree_plot$tree_branch_keep(c(40, 30), far, 8, 1.5)), 2L)
})

test_that("the number placed is bounded however many would fit", {
  n <- 40L
  geom <- linear_geom(rep(0, n), rep(50, n), seq_len(n) * 10)
  placed <- tree_plot$tree_branch_keep(rep(50, n), geom, 10, 2, max_labels = 5L)
  expect_equal(nrow(placed), 5L)
})

test_that("nothing labellable places nothing rather than erroring", {
  empty <- linear_geom(numeric(0), numeric(0), numeric(0))
  expect_equal(nrow(tree_plot$tree_branch_keep(numeric(0), empty, 10, 2)), 0L)
  five <- linear_geom(rep(0, 5), rep(50, 5), 1:5 * 10)
  expect_equal(nrow(tree_plot$tree_branch_keep(rep(0, 5), five, 10, 2)), 0L)
  expect_equal(nrow(tree_plot$tree_branch_keep(c(1, 2), NULL, 10, 2)), 0L)
  two <- linear_geom(c(0, 0), c(50, 50), c(10, 30))
  expect_equal(nrow(tree_plot$tree_branch_keep(c(1, 2), two, 10, 0)), 0L)
})

test_that("branch numbers are as large as the pitch allows, never under the floor", {
  expect_equal(impl$.branch_label_size(list(branch_size = 4)), 4 * impl$BRANCH_ABOVE_SHRINK)
  expect_equal(impl$.branch_label_size(list(branch_size = 0.5)), impl$TIP_SIZE_FLOOR)
  # The floor is physical, so it scales with the design.
  expect_equal(
    impl$.branch_label_size(list(branch_size = 0.5, scale = 2)),
    2 * impl$TIP_SIZE_FLOOR
  )
})

test_that("branch geometry is measured on the drawn figure", {
  td <- data.frame(
    node = 1:3, parent = c(3, 3, 3), x = c(1, 2, 0), y = c(1, 2, 1.5),
    branch = c(0.5, 1, 0), isTip = c(TRUE, TRUE, FALSE),
    branch.length = c(1, 2, 0)
  )
  # Two tree units across 20 mm: 10 mm a unit.
  geom <- tree_plot$tree_branch_geometry(
    td, list(layout = "rectangular", row_mm = 4), 2, 20 / 25.4
  )
  expect_equal(geom$from, c(0, 0, 0))
  expect_equal(geom$to, c(10, 20, 0))
  expect_equal(geom$across, c(4, 8, 6))
  expect_equal(geom$conn_at, 0)
  expect_equal(c(geom$conn_lo, geom$conn_hi), c(4, 8))

  expect_null(tree_plot$tree_branch_geometry(td, list(), 0, 1))
})

test_that("a label and its mark sit on the line where it passes the midpoint", {
  # Child at row 1, parent at row 3, 20 mm apart along and 8 mm across.
  td <- data.frame(
    node = 1:2, parent = c(2, 2), x = c(2, 0), y = c(1, 3),
    branch = c(1, 0), isTip = c(TRUE, FALSE), branch.length = c(2, 0)
  )
  at <- function(layout) {
    tree_plot$tree_branch_geometry(td, list(layout = layout, row_mm = 4), 2, 20 / 25.4)
  }

  # Level along the child's row; halfway up a slanted line, along its slope.
  expect_equal(at("rectangular")$at[1], 4)
  expect_equal(at("rectangular")$slope[1], 0)
  expect_equal(at("slanted")$at[1], 8)
  expect_equal(at("slanted")$slope[1], -8 / 20)
  expect_length(at("slanted")$conn_at, 0L)

  # Drawn short, it is still on its curve there: strictly between the rows,
  # descending.
  short <- within(td, x <- c(0.5, 0))
  ellipse <- tree_plot$tree_branch_geometry(
    short, list(layout = "ellipse", row_mm = 4), 2, 20 / 25.4
  )
  expect_gt(ellipse$at[1], 4)
  expect_lt(ellipse$at[1], 12)
  expect_lt(ellipse$slope[1], 0)

  # A long one has reached its row by the midpoint.
  expect_equal(at("ellipse")$at[1], 4)
  expect_equal(at("ellipse")$slope[1], 0)
})

test_that("a label on a sloping line turns with it and clears it", {
  geom <- linear_geom(from = 0, to = 40, across = 0)
  geom$at <- 20
  geom$slope <- 1
  placed <- tree_plot$tree_branch_keep(40, geom, 10, 2)
  expect_equal(placed$i, 1L)
  expect_equal(placed$offset, 0)

  # Another line on the slope through the label's box blocks it, although
  # level at its child's row it would sit well clear.
  geom2 <- linear_geom(from = c(0, 0), to = c(40, 40), across = c(20, 21.5))
  geom2$at <- c(0, 1.5)
  geom2$slope <- c(1, 1)
  geom2$line_slope <- c(1, 1)
  expect_equal(nrow(tree_plot$tree_branch_keep(c(40, 1), geom2, 10, 2)), 0L)
  geom2$line_slope <- NULL
  expect_equal(nrow(tree_plot$tree_branch_keep(c(40, 1), geom2, 10, 2)), 1L)
})

test_that("one decimal count serves the whole figure", {
  # Allelic distances count mismatched loci, so they are integral; NJ halves
  # them at most. Both print exactly, without dragging "8.00" behind "12.50".
  expect_equal(tree_plot$tree_branch_digits(c(1, 5, 120)), 0L)
  expect_equal(tree_plot$tree_branch_digits(c(1.5, 3, 12.5)), 1L)
  expect_equal(tree_plot$tree_branch_format(c(1.5, 3), 1L), c("1.5", "3.0"))

  # Anything else keeps about three significant figures, so a 1600-unit branch
  # is not printed to two decimals beside a 3-unit one.
  expect_equal(tree_plot$tree_branch_digits(c(3.78, 1600.38)), 0L)
  expect_equal(tree_plot$tree_branch_digits(c(0.013, 0.4)), 2L)
  expect_equal(tree_plot$tree_branch_digits(numeric(0)), 0L)
})

# --- Branch lengths as drawn -------------------------------------------------

# Lineages a few dozen alleles deep, joined at the saturated distances a tree
# spanning lineages has: the shape truncation exists for.
lineage_tree <- function(lineages = 3L, per = 8L) {
  set.seed(7)
  groups <- rep(seq_len(lineages), each = per)
  n <- length(groups)
  d <- matrix(0, n, n)
  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      pool <- if (groups[i] == groups[j]) 10:60 else 1600:1680
      d[i, j] <- d[j, i] <- sample(pool, 1)
    }
  }
  tree <- nj(as.dist(d))
  tree$edge.length <- pmax(tree$edge.length, 0)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  tree
}

branch_opts <- function(mode, ...) {
  modifyList(
    list(
      root = "Automatic", layout = "rectangular", line_color = "#000000",
      bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
      tiplab_color = "#000000", layers = list(), branch_show = FALSE,
      branch_size = 3, branch_color = "#000000", tippoint_show = FALSE,
      tippoint_alpha = 1, tippoint_size = 3, tippoint_color = "#3A4657",
      tippoint_shape = 16, nodelabel_show = FALSE, heatmaps = list(),
      rootedge_show = FALSE, width_in = 7, zoom = 1, h = 0, v = 0,
      legend_orientation = "vertical", legend_size = 9, branch_mode = mode
    ),
    list(...)
  )
}

# The ggplot the builder assembles, caught before it is wrapped into a grob.
build_inner <- function(tree, opts) {
  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow
  suppressMessages(suppressWarnings(
    build(tree, data.frame(isolate = tree$tip.label), opts)
  ))
  inner
}

# The whole-tree axis is the one segment layer that is a single horizontal
# line starting at the root below the tips.
axis_drawn <- function(p) {
  any(vapply(p$layers, function(l) {
    d <- l$data
    inherits(l$geom, "GeomSegment") && is.data.frame(d) && nrow(d) == 1L &&
      isTRUE(d$x == 0 && d$y < 0 && d$y == d$yend)
  }, logical(1)))
}

text_labels <- function(p) {
  unlist(lapply(p$layers, function(l) {
    if (inherits(l$geom, "GeomText") && is.data.frame(l$data)) l$data$label
  }))
}

test_that("the stems joining lineages are cut, and only they", {
  tree <- lineage_tree()
  len <- tree$edge.length
  out <- tree_plot$tree_shorten_branches(tree)

  expect_true(any(out$broken))
  expect_true(all(len[out$broken] > 500))
  expect_true(all(len[!out$broken] < 200))
  # With no room to solve against, a cut branch is drawn at the cut-off.
  expect_equal(out$drawn, out$cap)
  expect_equal(out$tree$edge.length[out$broken], rep(out$drawn, sum(out$broken)))
  expect_equal(out$tree$edge.length[!out$broken], len[!out$broken])
})

test_that("a cut branch is drawn exactly as long as its mark needs", {
  tree <- lineage_tree()
  out <- tree_plot$tree_shorten_branches(tree, need = 0.05)
  expect_lt(out$drawn, out$cap)
  # The tightest path is solved exactly: the mark takes precisely its share.
  depth <- max(node.depth.edgelength(out$tree))
  expect_equal(out$drawn, 0.05 * depth, tolerance = 1e-6)

  # Where no length could fit, it stays at the cut-off...
  expect_equal(tree_plot$tree_shorten_branches(tree, need = 0.9)$drawn, out$cap)
  # ...unless a later, smaller share (the mark alone) does.
  expect_equal(
    tree_plot$tree_shorten_branches(tree, need = c(2, 0.05))$drawn,
    out$drawn
  )
})

test_that("a tree without outlying branches is drawn exactly to scale", {
  one <- lineage_tree(lineages = 1L, per = 24L)
  out <- tree_plot$tree_shorten_branches(one)
  expect_false(any(out$broken))
  expect_identical(out$tree, one)

  # Too few branches for a quartile to mean anything.
  expect_false(any(tree_plot$tree_shorten_branches(lineage_tree(2L, 2L))$broken))
})

test_that("a tree reports whether it has anything worth truncating", {
  expect_true(tree_plot$tree_has_long_branches(lineage_tree()))
  expect_false(
    tree_plot$tree_has_long_branches(lineage_tree(lineages = 1L, per = 24L))
  )
  # Too few branches for a quartile to mean anything, same as the cut-off test.
  expect_false(tree_plot$tree_has_long_branches(lineage_tree(2L, 2L)))
})

test_that("a long branch that takes nothing from the depth is not cut", {
  # Forty rungs of 1 set the depth; the 20-unit side branch is twelve times the
  # quartile, but cutting it would give back none of the width.
  chain <- "x40:1"
  for (i in 39:0) {
    chain <- sprintf("(t%d:1,%s):1", i, chain)
  }
  tree <- read.tree(text = sprintf("(%s,long:20);", chain))
  expect_false(any(tree_plot$tree_shorten_branches(tree)$broken))
  expect_false(tree_plot$tree_has_long_branches(tree))
})

test_that("each branch mode carries the one distance read-out it can support", {
  legacy <- list(axis_show = FALSE, treescale_show = TRUE)
  expect_identical(tree_plot$tree_distance_marks(legacy), legacy)

  scaled <- tree_plot$tree_distance_marks(list(branch_mode = "scaled"))
  expect_true(scaled$axis_show)
  expect_false(scaled$treescale_show)

  cut <- tree_plot$tree_distance_marks(list(branch_mode = "shortened", axis_show = TRUE))
  expect_false(cut$axis_show)
  expect_true(cut$treescale_show)

  clado <- tree_plot$tree_distance_marks(
    list(branch_mode = "cladogram", branch_show = FALSE)
  )
  expect_false(clado$axis_show)
  expect_false(clado$treescale_show)
  expect_true(clado$branch_show)
})

test_that("the tree's own shape picks its layout and how its branches are drawn", {
  few <- lineage_tree()
  auto <- tree_plot$tree_auto_choices(few, 5.5, 5)
  expect_equal(auto$layout, "rectangular")
  expect_equal(auto$branch_mode, "shortened")

  expect_equal(
    tree_plot$tree_auto_choices(lineage_tree(1L, 24L), 5.5, 5)$branch_mode,
    "scaled"
  )
  # Past the tips a page of names can carry, the disc.
  expect_equal(tree_plot$tree_auto_choices(lineage_tree(4L, 30L), 5.5, 5)$layout, "circular")

  flat <- few
  flat$edge.length[] <- 0
  expect_equal(tree_plot$tree_auto_choices(flat, 5.5, 5)$branch_mode, "cladogram")

  # Crowded, but its tips crowd the root: a disc would leave most of itself
  # empty, so it stays rectangular.
  deep <- "d20:5"
  for (i in 19:1) {
    deep <- sprintf("(d%d:5,%s):5", i, deep)
  }
  shallow <- paste0("s", 1:80, ":2", collapse = ",")
  lopsided <- read.tree(text = sprintf("((%s):1,%s);", shallow, deep))
  expect_equal(tree_plot$tree_auto_choices(lopsided, 5.5, 5)$layout, "rectangular")
})

test_that("a radial phylogram opens its centre only when its tips crowd the root", {
  # Most tips near the root, a few far out: opened until the median tip sits at
  # OPEN_CENTRE_TIP_RADIUS of the radius.
  crowded <- c(rep(5, 90), rep(100, 10))
  open <- tree_plot$tree_open_centre(crowded)
  expect_gt(open, 0)
  expect_equal((5 + open) / (100 + open), impl$OPEN_CENTRE_TIP_RADIUS)
  # Bounded however crowded; closed for a balanced tree or none.
  expect_lte(
    tree_plot$tree_open_centre(c(rep(0, 99), 100)),
    impl$OPEN_CENTRE_MAX * 100
  )
  expect_equal(tree_plot$tree_open_centre(c(60, 80, 100)), 0)
  expect_equal(tree_plot$tree_open_centre(numeric(0)), 0)
})

test_that("a crowded radial phylogram is drawn around an open centre", {
  star <- paste0("t", 1:20, ":1", collapse = ",")
  tree <- read.tree(text = sprintf("((%s):1,far:100);", star))
  lower <- function(p) p$scales$get_scales("x")$limits[1]

  expect_lt(lower(build_inner(tree, branch_opts("scaled", layout = "circular"))), 0)
  # A column has no centre, and a cladogram's tips all sit on the rim.
  expect_true(is.na(lower(build_inner(tree, branch_opts("scaled")))))
  expect_true(is.na(lower(
    build_inner(tree, branch_opts("cladogram", layout = "circular"))
  )))
})

test_that("a truncated tree draws its stems cut and says how long they are", {
  tree <- lineage_tree()
  scaled <- build_inner(tree, branch_opts("scaled"))
  short <- build_inner(tree, branch_opts("shortened"))

  # The clusters get the width the stems gave back.
  expect_lt(max(short$data$x), 0.25 * max(scaled$data$x))

  stems <- tree$edge.length[tree_plot$tree_shorten_branches(tree)$broken]
  expected <- tree_plot$tree_branch_format(
    stems,
    tree_plot$tree_branch_digits(tree$edge.length)
  )
  # The true distances are written even with the branch labels switched off.
  expect_true(all(expected %in% text_labels(short)))
  expect_false(any(expected %in% text_labels(scaled)))

  # The gap is cut in the background colour.
  expect_true(any(vapply(short$layers, function(l) {
    inherits(l$geom, "GeomSegment") && identical(l$aes_params$colour, "#ffffff")
  }, logical(1))))

  # Past a cut a position is no longer a distance, so the axis goes.
  expect_true(axis_drawn(scaled))
  expect_false(axis_drawn(short))

  for (layout in c("slanted", "circular", "inward")) {
    expect_true(inherits(
      build_inner(tree, branch_opts("shortened", layout = layout)),
      "ggplot"
    ))
  }
})

test_that("a truncated branch's value stands clear of its mark on a disc", {
  tree <- lineage_tree()
  p <- build_inner(tree, branch_opts("shortened", layout = "circular"))
  is_label <- function(l) inherits(l$geom, "GeomText") && "vjust" %in% names(l$data)
  label <- Filter(is_label, p$layers)[[1]]$data
  # Centred on a point square off its branch, not drawn from the branch with a
  # vjust that a flipped label turns back across it.
  expect_true(all(label$vjust == 0.5))
  own <- match(label$x, p$data$branch)
  expect_false(anyNA(own))
  expect_true(all(label$y > p$data$y[own]))
})

test_that("a cladogram aligns its tips and writes its distances unasked", {
  tree <- lineage_tree()
  clado <- build_inner(tree, branch_opts("cladogram"))

  expect_length(unique(clado$data$x[clado$data$isTip]), 1L)
  expect_false(axis_drawn(clado))

  printed <- text_labels(clado)
  expect_gt(length(printed), 0L)
  expect_true(all(printed %in% tree_plot$tree_branch_format(
    tree$edge.length,
    tree_plot$tree_branch_digits(tree$edge.length)
  )))
})

test_that("a circular tree turns its branch numbers along their branches", {
  layer <- impl$tree_branch_layer(
    list(branch_show = TRUE, branch_size = 4, layout = "circular"),
    data.frame(
      branch.length = c(10, 10), branch = c(50, 50), y = c(1, 2),
      isTip = c(TRUE, TRUE)
    ),
    100,
    5.5
  )
  angles <- layer$data$angle
  expect_true(all(angles != 0))
  # Upright on the left half of the disc, never upside down.
  expect_true(all((angles %% 360) <= 90 | (angles %% 360) >= 270))
})

# --- Whole-tree distance axis -------------------------------------------------

test_that("axis ticks land at round distances within the tree's own depth", {
  breaks <- tree_plot$tree_axis_breaks(1637)
  expect_true(all(breaks >= 0 & breaks <= 1637))
  expect_false(is.unsorted(breaks))
  expect_equal(breaks[1], 0)

  # A degenerate span draws no axis at all rather than erroring.
  expect_length(tree_plot$tree_axis_breaks(0), 0)
  expect_length(tree_plot$tree_axis_breaks(NA_real_), 0)
  expect_length(tree_plot$tree_axis_breaks(-5), 0)
})

test_that("the axis switch is independent of the scale bar", {
  # Switched off draws nothing.
  expect_null(impl$tree_axis_layer(list(axis_show = FALSE), 100, -1))

  # Switched on with a real span draws the axis line, the tick marks and the
  # value labels — three layers, the last of which is text.
  layers <- impl$tree_axis_layer(
    list(axis_show = TRUE, line_color = "#000000", branch_size = 4),
    100,
    -1
  )
  expect_equal(length(layers), 3L)
  expect_true(inherits(layers[[1]]$geom, "GeomSegment"))
  expect_true(inherits(layers[[2]]$geom, "GeomSegment"))
  expect_true(inherits(layers[[3]]$geom, "GeomText"))
})

test_that("a zero-depth tree draws no axis rather than a single stuck tick", {
  expect_null(
    impl$tree_axis_layer(list(axis_show = TRUE, line_color = "#000000"), 0, -1)
  )
})

# --- The legend's reserved column --------------------------------------------

test_that("nothing mapped costs the legend no width", {
  md <- data.frame(country = rep("Germany", 5), stringsAsFactors = FALSE)
  expect_equal(tree_plot$tree_legend_width_in(list(), md, 10, 5.5), 0)
})

test_that("the legend reserve grows with the labels it has to hold", {
  short <- data.frame(v = rep(c("a", "b"), 10), stringsAsFactors = FALSE)
  long <- data.frame(
    v = rep(c("a very long category name indeed", "b"), 10),
    stringsAsFactors = FALSE
  )
  layer <- list(field = "v", title = "V", n_levels = 2L)

  narrow <- tree_plot$tree_legend_width_in(list(layer), short, 10, 5.5)
  wide <- tree_plot$tree_legend_width_in(list(layer), long, 10, 5.5)

  expect_gt(narrow, 0)
  expect_gt(wide, narrow)
})

test_that("the legend can never take more than its share of the canvas", {
  # A 46-level mapping with long labels must not squeeze the tree to nothing —
  # which is what an unbounded guide box beside a fixed canvas would do.
  md <- data.frame(
    v = sprintf("an extremely long label number %02d", 1:46),
    stringsAsFactors = FALSE
  )
  layer <- list(field = "v", title = "V", n_levels = 46L)
  w <- tree_plot$tree_legend_width_in(list(layer), md, 10, 5.5)
  expect_lte(w, 0.35 * 5.5)
})

# --- Branch labels -----------------------------------------------------------

test_that("branch numbers are text above the line, not a box on it", {
  # They used to be geom_label2 centred on the branch, which hid the very line
  # the number describes behind an opaque panel. Guards the revert.
  td <- data.frame(
    branch.length = c(10, 20, 30),
    branch = c(5, 15, 25),
    y = c(1, 20, 40)
  )
  layer <- impl$tree_branch_layer(
    list(branch_show = TRUE, branch_size = 4, branch_color = "#000000"),
    td,
    30,
    5.5
  )
  expect_true(inherits(layer$geom, "GeomText"))
  expect_false(inherits(layer$geom, "GeomLabel"))
  # Lifted clear of the line rather than centred on it.
  expect_true(all(layer$data$vjust < 0))
  # The chosen branches carry the layer as their own data, so an unchosen one
  # contributes nothing to it at all.
  expect_true(is.data.frame(layer$data))
  expect_setequal(names(layer$data), c("x", "y", "label", "vjust", "angle"))
})

test_that("branch labels switched off draw nothing", {
  expect_null(impl$tree_branch_layer(list(branch_show = FALSE), NULL, 1, 5.5))
})

test_that("a tree with no drawable branch length draws no label layer", {
  td <- data.frame(branch.length = c(0, NA, 0), branch = 1:3, y = 1:3)
  expect_null(
    impl$tree_branch_layer(
      list(branch_show = TRUE, branch_size = 4, branch_color = "#000000"),
      td,
      1,
      5.5
    )
  )
})

# --- Annotation geometry -----------------------------------------------------

test_that("the axis solve accounts for every annotation drawn beside the tree", {
  # Leaving the tile strips out of this is what drew a mapped strip outside the
  # panel, where it silently disappeared.
  bare <- list(layers = list(), heatmaps = list())
  tiled <- list(
    layers = list(list(aesthetic = "tile", field = "v")),
    heatmaps = list()
  )
  heated <- list(
    layers = list(),
    heatmaps = list(list(kind = "amr", cols = c("a", "b")))
  )

  expect_equal(tree_plot$annotation_total(bare), 0)
  expect_gt(tree_plot$annotation_total(tiled), 0)
  expect_gt(tree_plot$annotation_total(heated), 0)
})

test_that("stacked heatmap panels are laid out end to end, never overlapping", {
  opts <- list(
    layers = list(),
    heatmaps = list(
      list(kind = "amr", cols = c("a", "b"), title = "AMR"),
      list(kind = "custom", cols = "c", title = "Custom")
    )
  )
  panels <- tree_plot$heatmap_panels(opts, tree_span = 1, label_reserve = 0.5)$panels

  expect_identical(length(panels), 2L)
  # The second starts past the end of the first.
  expect_gte(panels[[2]]$offset, panels[[1]]$offset + panels[[1]]$width)
  # Both clear the tip labels.
  expect_gte(panels[[1]]$offset, 0.5)
  # Width follows column count: two columns get more room than one.
  expect_gt(panels[[1]]$width, panels[[2]]$width)
})

test_that("the heatmap header reserve follows the longest column name", {
  short <- list(heatmaps = list(list(kind = "custom", cols = "a")))
  long <- list(heatmaps = list(list(
    kind = "amr",
    cols = "amr_Beta-lactam-and-then-some-more"
  )))
  expect_lt(
    tree_plot$heatmap_header_frac(short, 40),
    tree_plot$heatmap_header_frac(long, 40)
  )
  # No heatmaps, no reserve worth taking from the tree.
  expect_lt(tree_plot$heatmap_header_frac(list(heatmaps = list()), 40), 0.05)
})

test_that("two heatmap panels build as two independent fill scales", {
  # gheatmap chaining is not a documented use, and a shared fill scale across
  # panels would collapse AMR's two-colour key and a custom panel's categories
  # into one legend that explains neither. This is the guard.
  set.seed(11)
  n <- 12
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  meta <- data.frame(
    isolate = tree$tip.label,
    `amr_Beta-lactam` = rep(c("blaOXA", ""), length.out = n),
    custom_ward = rep(c("ICU", "ER"), length.out = n),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000", layers = list(),
    branch_show = FALSE, branch_size = 3,
    branch_color = "#000000", tippoint_show = FALSE, tippoint_alpha = 1,
    tippoint_size = 3, tippoint_color = "#3A4657", tippoint_shape = 16,
    nodelabel_show = FALSE, parentnodes = character(0),
    clade_color = "#D0F221",
    heatmaps = list(
      list(kind = "amr", cols = "amr_Beta-lactam", palette = "Reds",
        title = "AMR screening"),
      list(kind = "custom", cols = "custom_ward", palette = "Blues",
        title = "Custom variables")
    ),
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  # Capture the plot before build_tree_ggtree wraps it into a fixed-size grob,
  # so the tile layers can be inspected as data.
  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    ggplotify::as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow

  msgs <- character(0)
  p <- withCallingHandlers(
    suppressWarnings(build(tree, meta, opts)),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_true(inherits(p, "ggplot"))
  # The message ggplot2 emits when a second scale replaces the first — exactly
  # what would mean the two panels had collapsed into one key.
  expect_false(any(grepl("Scale for fill is already present", msgs)))

  # gheatmap warns about "removed rows" while sizing an intermediate plot; the
  # finished one must still carry every isolate in both panels. This is the
  # assertion .muffled_tree_warnings leans on.
  built <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(inner)))
  tiles <- which(vapply(
    inner$layers,
    function(l) grepl("Tile", class(l$geom)[1]),
    logical(1)
  ))
  expect_identical(length(tiles), 2L)
  for (i in tiles) {
    expect_identical(nrow(built$data[[i]]), as.integer(n))
    expect_false(any(is.na(built$data[[i]]$fill)))
  }
})

test_that("a gene heatmap renders in the shared confidence palette", {
  # The full path the AMR heatmap crashed on: level = "gene" with an
  # amr_matrix, and a gene (aac(6')-Ib) filed under two drug classes so the
  # panel carries its column twice. It must render, drop the repeat, and colour
  # every tile from amr_confidence_palette — the same colours the AMR-plot
  # engine's gene heatmap uses.
  set.seed(21)
  n <- 10
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  meta <- data.frame(isolate = tree$tip.label, stringsAsFactors = FALSE)

  states <- amr_plot$AMR_CONFIDENCE_STATES
  pick <- rep(states, length.out = n)
  amr_matrix <- data.frame(
    isolate = tree$tip.label,
    amr_g1 = factor(pick, levels = states),
    amr_g2 = factor(rev(pick), levels = states),
    amr_g3 = factor(rev(pick), levels = states),
    stringsAsFactors = FALSE
  )

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000", layers = list(),
    branch_show = FALSE, branch_size = 3, branch_color = "#000000",
    tippoint_show = FALSE, tippoint_alpha = 1, tippoint_size = 3,
    tippoint_color = "#3A4657", tippoint_shape = 16, nodelabel_show = FALSE,
    parentnodes = character(0), clade_color = "#D0F221",
    heatmaps = list(list(
      kind = "amr", level = "gene", section = "amr",
      cols = c("amr_g1", "amr_g2", "amr_g3"),
      labels = c("blaOXA-2", "aac(6')-Ib", "aac(6')-Ib"),
      classes = c("Beta-lactam", "Aminoglycoside", "Quinolone"),
      palette = "Reds", title = "AMR genes"
    )),
    amr_matrix = amr_matrix,
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    ggplotify::as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow

  p <- suppressWarnings(suppressMessages(build(tree, meta, opts)))
  expect_true(inherits(p, "ggplot"))

  built <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(inner)))
  tiles <- which(vapply(
    inner$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  ))
  fills <- unique(unlist(lapply(tiles, function(i) built$data[[i]]$fill)))
  palette <- tree_plot$AMR_CONFIDENCE_FILL
  expect_true(all(fills %in% palette))
  # The doubled aac(6')-Ib column is drawn once: two distinct gene columns.
  expect_identical(
    length(unique(unlist(lapply(tiles, function(i) built$data[[i]]$x)))),
    2L
  )
})

test_that("a clustered gene heatmap renders in the panel's own colours", {
  # The same path with both of the edit modal's settings on it: the panel is
  # clustered and carries four colours of its own, so nothing it draws may come
  # from the shared defaults.
  set.seed(23)
  n <- 12
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  meta <- data.frame(isolate = tree$tip.label, stringsAsFactors = FALSE)

  states <- amr_plot$AMR_CONFIDENCE_STATES
  tier <- function(on) factor(ifelse(on, "Perfect", "Absent"), levels = states)
  first <- rep(c(TRUE, FALSE), each = n / 2L)
  amr_matrix <- data.frame(
    isolate = tree$tip.label,
    g1 = tier(first),
    g2 = tier(!first),
    g3 = tier(first),
    stringsAsFactors = FALSE
  )
  colors <- c(
    absent = "#AABBCC", partial = "#778899",
    strong = "#445566", present = "#112233"
  )

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000", layers = list(),
    branch_show = FALSE, branch_size = 3, branch_color = "#000000",
    tippoint_show = FALSE, tippoint_alpha = 1, tippoint_size = 3,
    tippoint_color = "#3A4657", tippoint_shape = 16, nodelabel_show = FALSE,
    parentnodes = character(0), clade_color = "#D0F221",
    heatmaps = list(list(
      kind = "amr", level = "gene", element = "AMR",
      cols = c("g1", "g2", "g3"), labels = c("g1", "g2", "g3"),
      classes = c("Beta-lactam", "Aminoglycoside", "Quinolone"),
      palette = "Reds", title = "Resistance genes",
      cluster = TRUE, dend_depth = 10,
      cluster_distance = "binary", cluster_method = "ward.D2",
      color_absent = colors[["absent"]], color_partial = colors[["partial"]],
      color_strong = colors[["strong"]], color_present = colors[["present"]]
    )),
    amr_matrix = amr_matrix,
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    ggplotify::as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow

  p <- suppressWarnings(suppressMessages(build(tree, meta, opts)))
  expect_true(inherits(p, "ggplot"))

  built <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(inner)))
  tiles <- which(vapply(
    inner$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  ))
  # Two tile layers now: the matrix itself, one cell per isolate per gene, and
  # the drug-class strip under it, one tile per gene.
  cells <- vapply(tiles, function(i) nrow(built$data[[i]]), integer(1))
  matrix_fills <- unique(built$data[[tiles[[which.max(cells)]]]]$fill)
  strip_fills <- unique(built$data[[tiles[[which.min(cells)]]]]$fill)

  expect_true(all(matrix_fills %in% do.call(
    amr_plot$amr_confidence_palette, as.list(unname(colors))
  )))
  expect_false(any(matrix_fills %in% tree_plot$AMR_CONFIDENCE_FILL))
  # All three genes still drawn, only reordered — and each carries a strip tile
  # of its own class, three classes so three colours.
  expect_identical(length(unique(built$data[[tiles[[which.max(cells)]]]]$x)), 3L)
  expect_identical(min(cells), 3L)
  expect_identical(length(strip_fills), 3L)

  # And the dendrogram the ordering came from, drawn under the strip.
  segs <- which(vapply(
    inner$layers, function(l) grepl("Segment", class(l$geom)[1]), logical(1)
  ))
  expect_true(length(segs) > 0L)
  expect_true(any(vapply(
    segs, function(i) nrow(built$data[[i]]) == 6L, logical(1)
  )))
})

test_that("a clustered panel's strip honours the panel's own strip_scale", {
  # The strip defaults to CLASS_STRIP_SCALE so a class matches the AMR tab, but
  # a panel may name another qualitative palette and the strip must be keyed by
  # that one rather than the shared default.
  set.seed(23)
  n <- 12
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  meta <- data.frame(isolate = tree$tip.label, stringsAsFactors = FALSE)

  states <- amr_plot$AMR_CONFIDENCE_STATES
  tier <- function(on) factor(ifelse(on, "Perfect", "Absent"), levels = states)
  first <- rep(c(TRUE, FALSE), each = n / 2L)
  amr_matrix <- data.frame(
    isolate = tree$tip.label,
    g1 = tier(first), g2 = tier(!first), g3 = tier(first),
    stringsAsFactors = FALSE
  )
  colors <- c(
    absent = "#AABBCC", partial = "#778899",
    strong = "#445566", present = "#112233"
  )
  classes <- c("Beta-lactam", "Aminoglycoside", "Quinolone")
  levels <- sort(unique(classes))

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000", layers = list(),
    branch_show = FALSE, branch_size = 3, branch_color = "#000000",
    tippoint_show = FALSE, tippoint_alpha = 1, tippoint_size = 3,
    tippoint_color = "#3A4657", tippoint_shape = 16, nodelabel_show = FALSE,
    parentnodes = character(0), clade_color = "#D0F221",
    heatmaps = list(list(
      kind = "amr", level = "gene", element = "AMR",
      cols = c("g1", "g2", "g3"), labels = c("g1", "g2", "g3"),
      classes = classes, palette = "Reds", title = "Resistance genes",
      cluster = TRUE, dend_depth = 0, strip_scale = "Dark2",
      cluster_distance = "binary", cluster_method = "ward.D2",
      color_absent = colors[["absent"]], color_partial = colors[["partial"]],
      color_strong = colors[["strong"]], color_present = colors[["present"]]
    )),
    amr_matrix = amr_matrix,
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    ggplotify::as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow

  suppressWarnings(suppressMessages(build(tree, meta, opts)))
  built <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(inner)))
  tiles <- which(vapply(
    inner$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  ))
  cells <- vapply(tiles, function(i) nrow(built$data[[i]]), integer(1))
  strip_fills <- sort(unique(built$data[[tiles[[which.min(cells)]]]]$fill))

  want <- sort(unname(amr_plot$amr_palette(
    levels, amr_plot$amr_fit_scale("Dark2", length(levels))
  )))
  expect_identical(strip_fills, want)
  # And not the shared default the panel opted out of.
  default <- sort(unname(amr_plot$amr_palette(
    levels, amr_plot$amr_fit_scale(tree_plot$CLASS_STRIP_SCALE, length(levels))
  )))
  expect_false(identical(strip_fills, default))
})

test_that("the element-type label draws above the names, or below the band", {
  # The reserve tests say the room is booked; this says the text is actually in
  # it, and at the end it was sent to.
  set.seed(23)
  n <- 10
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  meta <- data.frame(isolate = tree$tip.label, stringsAsFactors = FALSE)

  states <- amr_plot$AMR_CONFIDENCE_STATES
  tier <- function(on) factor(ifelse(on, "Perfect", "Absent"), levels = states)
  first <- rep(c(TRUE, FALSE), each = n / 2L)
  amr_matrix <- data.frame(
    isolate = tree$tip.label,
    g1 = tier(first), g2 = tier(!first), g3 = tier(first),
    stringsAsFactors = FALSE
  )

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000", layers = list(),
    branch_show = FALSE, branch_size = 3, branch_color = "#000000",
    tippoint_show = FALSE, tippoint_alpha = 1, tippoint_size = 3,
    tippoint_color = "#3A4657", tippoint_shape = 16, nodelabel_show = FALSE,
    parentnodes = character(0), clade_color = "#D0F221",
    heatmaps = list(list(
      kind = "amr", level = "gene", element = "AMR",
      cols = c("g1", "g2", "g3"), labels = c("g1", "g2", "g3"),
      classes = c("Beta-lactam", "Beta-lactam", "Aminoglycoside"),
      palette = "Reds", title = "Resistance genes",
      show_gene_names = TRUE, show_class_names = TRUE,
      show_element_type = TRUE, element_pos = "top"
    )),
    amr_matrix = amr_matrix,
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  draw <- function(o) {
    inner <- NULL
    build <- impl$.build_tree_ggtree
    shadow <- new.env(parent = environment(build))
    assign("as.ggplot", function(plot, ...) {
      inner <<- plot
      ggplotify::as.ggplot(plot, ...)
    }, envir = shadow)
    environment(build) <- shadow
    suppressWarnings(suppressMessages(build(tree, meta, o)))
    inner
  }

  # The layer carrying exactly our one label, and the y it sits at.
  label_row <- function(p) {
    hits <- Filter(
      function(d) is.data.frame(d) &&
        !is.null(d$label) &&
        identical(as.character(d$label), "Resistance"),
      lapply(p$layers, function(l) l$data)
    )
    expect_identical(length(hits), 1L)
    hits[[1]]
  }

  top <- label_row(draw(opts))
  # Above the last tip, and clear of the gene names that start there.
  expect_true(top$y > n + 0.5)

  opts$heatmaps[[1]]$element_pos <- "bottom"
  bottom <- label_row(draw(opts))
  # Under the first tip, below the class band rather than above the matrix.
  expect_true(bottom$y < 0.5)

  # Both sit over the middle of the run of columns they name, not over the tree.
  expect_equal(top$x, bottom$x, tolerance = 1e-8)

  # Switched off, no such layer is added at all.
  opts$heatmaps[[1]]$show_element_type <- FALSE
  off <- draw(opts)
  expect_false(any(vapply(
    off$layers,
    function(l) {
      d <- l$data
      is.data.frame(d) &&
        !is.null(d$label) &&
        any(as.character(d$label) == "Resistance")
    },
    logical(1)
  )))
})

test_that("a layer naming a column the database no longer has is dropped", {
  # A saved Analysis can outlive the column it mapped; reaching aes() with it
  # would error rather than degrade.
  set.seed(12)
  tree <- ape::rtree(6)
  tree$tip.label <- sprintf("iso%02d", 1:6)
  meta <- data.frame(isolate = tree$tip.label, stringsAsFactors = FALSE)

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000",
    layers = list(list(id = "L1", field = "gone_away", title = "Gone",
      aesthetic = "tiplab_color", palette = "Set1", n_levels = 3L,
      continuous = FALSE, transform = NULL, auto = TRUE)),
    branch_show = FALSE, branch_size = 3,
    branch_color = "#000000", tippoint_show = FALSE, tippoint_alpha = 1,
    tippoint_size = 3, tippoint_color = "#3A4657", tippoint_shape = 16,
    nodelabel_show = FALSE, parentnodes = character(0),
    clade_color = "#D0F221", heatmaps = list(),
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  expect_true(inherits(tree_plot$build_tree_ggtree(tree, meta, opts), "ggplot"))
})

test_that("the background colour is the legend's background too", {
  # ggplot2 leaves the guide box on its own theme colours — white behind the
  # box, grey behind each key — so a legend on a dark background arrived as a
  # pale block stuck to the tree. One colour control, one background.
  set.seed(13)
  tree <- ape::rtree(6)
  tree$tip.label <- sprintf("iso%02d", 1:6)
  meta <- data.frame(
    isolate = tree$tip.label,
    ward = rep(c("ICU", "ER"), 3),
    stringsAsFactors = FALSE
  )

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#ffffff",
    bg = "#101820", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#ffffff",
    layers = list(list(id = "L1", field = "ward", title = "Ward",
      aesthetic = "tippoint_color", palette = "Set1", n_levels = 2L,
      continuous = FALSE, transform = NULL, auto = TRUE)),
    branch_show = FALSE, branch_size = 3,
    branch_color = "#ffffff", tippoint_show = TRUE, tippoint_alpha = 1,
    tippoint_size = 3, tippoint_color = "#3A4657", tippoint_shape = 16,
    nodelabel_show = FALSE, parentnodes = character(0),
    clade_color = "#D0F221", heatmaps = list(),
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 7,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  # The theme is set on the ggtree plot before it is wrapped into a grob, so
  # intercept it there (same trick as the heatmap-panels test above).
  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    ggplotify::as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow
  suppressWarnings(suppressMessages(build(tree, meta, opts)))

  for (el in c("legend.background", "legend.box.background", "legend.key")) {
    expect_identical(inner$theme[[el]]$fill, opts$bg)
  }
})

# --- Missing values ----------------------------------------------------------

test_that("blanks and NA become one explicit level, last", {
  m <- tree_plot$mapped_values(c("b", "", "a", NA, "  ", "b"))
  expect_identical(levels(m), c("a", "b", tree_plot$MISSING_LABEL))
  # Three of the six values were unrecorded, one way or another.
  expect_identical(sum(m == tree_plot$MISSING_LABEL), 3L)
})

test_that("a column with nothing missing gains no extra level", {
  m <- tree_plot$mapped_values(c("a", "b", "a"))
  expect_identical(levels(m), c("a", "b"))
  expect_false(tree_plot$MISSING_LABEL %in% levels(m))
})

test_that("numeric-looking levels order by value, not as text", {
  m <- tree_plot$mapped_values(c("10", "2", "1", "9"))
  expect_identical(levels(m), c("1", "2", "9", "10"))
})

test_that("numeric-looking levels sort first, non-numeric ones after them", {
  # A hospital ward numbered 1-25 plus a literal "ER": the numbers should read
  # in order, with the one level that isn't a number placed after them rather
  # than breaking the whole column back to lexical order.
  m <- tree_plot$mapped_values(c("10", "ER", "2", "1"))
  expect_identical(levels(m), c("1", "2", "10", "ER"))
})

test_that("numbers and dates pass through untouched", {
  expect_identical(tree_plot$mapped_values(c(1, 2, NA)), c(1, 2, NA))
  d <- as.Date(c("2024-01-01", NA))
  expect_identical(tree_plot$mapped_values(d), d)
})

test_that("the scale covers every level the data actually has", {
  # The reported crash: "Insufficient values in manual scale. 8 needed but only
  # 7 provided." field_levels() counts distinct values *excluding* blanks, but
  # the scale it sized was handed the raw column, where "" is a level of its
  # own. Levels and colours now come from the same place.
  raw <- c(rep(paste0("cat", 1:7), 3), "", NA)
  vals <- tree_plot$mapped_values(raw)
  cols <- tree_plot$tree_level_colors(levels(vals), "Set1")

  expect_identical(length(cols), 8L)
  expect_identical(names(cols), levels(vals))
  expect_true(all(levels(vals) %in% names(cols)))
})

test_that("the missing level is grey whichever palette is chosen", {
  lv <- c("a", "b", tree_plot$MISSING_LABEL)
  for (pal in c("Set1", "viridis", "Blues", NULL)) {
    cols <- tree_plot$tree_level_colors(lv, pal)
    expect_identical(cols[[tree_plot$MISSING_LABEL]], tree_plot$MISSING_COLOR)
    # And it never takes a colour a real category is using.
    expect_false(tree_plot$MISSING_COLOR %in% cols[c("a", "b")])
  }
})

test_that("a mapping with blanks builds without erroring", {
  # End to end, because the crash only appeared once the scale met the data.
  set.seed(21)
  n <- 24
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("iso%02d", seq_len(n))
  meta <- data.frame(
    isolate = tree$tip.label,
    purpose = c(rep(paste0("cat", 1:7), 3), "", "", NA),
    stringsAsFactors = FALSE
  )

  opts <- list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000",
    layers = list(list(id = "L1", field = "purpose", title = "Purpose",
      aesthetic = "tiplab_color", palette = "Set1", n_levels = 7L,
      continuous = FALSE, transform = NULL, auto = TRUE)),
    branch_show = FALSE, branch_size = 3,
    branch_color = "#000000", tippoint_show = FALSE, tippoint_alpha = 1,
    tippoint_size = 3, tippoint_color = "#3A4657", tippoint_shape = 16,
    nodelabel_show = FALSE, parentnodes = character(0),
    clade_color = "#D0F221", heatmaps = list(),
    rootedge_show = TRUE, treescale_show = TRUE, width_in = 5.5,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )

  expect_no_error(suppressWarnings(
    tree_plot$build_tree_ggtree(tree, meta, opts)
  ))
})

test_that("a shape mapping keeps a mark for the missing level", {
  # The engine caps shapeable variables at six levels, but "not recorded" is a
  # seventh the reader still needs to see — TREE_SHAPES alone would run out.
  expect_identical(length(tree_plot$TREE_SHAPES), 6L)
  m <- tree_plot$mapped_values(c(paste0("g", 1:6), ""))
  expect_identical(length(levels(m)), 7L)
})

# --- Legend width ------------------------------------------------------------

test_that("a long legend label is wrapped, not left to widen the guide box", {
  # ggplot2 sizes the guide box from its widest label and caps nothing, so one
  # 37-character category claimed nearly half a 5.5in canvas and left the tree a
  # hairline.
  wrapped <- impl$.wrap_legend_labels("Antimicrobial resistance surveillance")
  expect_true(grepl("\n", wrapped, fixed = TRUE))
  expect_true(all(
    nchar(strsplit(wrapped, "\n", fixed = TRUE)[[1]]) <=
      tree_plot$LEGEND_LABEL_WRAP
  ))
  # Short labels are left alone.
  expect_identical(impl$.wrap_legend_labels("Clinical"), "Clinical")
})

test_that("the legend estimate is bounded by the wrap", {
  short <- data.frame(v = rep("ab", 4), stringsAsFactors = FALSE)
  long <- data.frame(
    v = rep(strrep("x", 120), 4),
    stringsAsFactors = FALSE
  )
  layer <- list(field = "v", title = "V", n_levels = 1L)
  # A 120-character label cannot ask for 120 characters of guide box.
  expect_equal(
    tree_plot$tree_legend_width_in(list(layer), long, 10, 5.5),
    tree_plot$tree_legend_width_in(
      list(layer),
      data.frame(v = rep(strrep("x", 60), 4), stringsAsFactors = FALSE),
      10, 5.5
    )
  )
  expect_gt(
    tree_plot$tree_legend_width_in(list(layer), long, 10, 5.5),
    tree_plot$tree_legend_width_in(list(layer), short, 10, 5.5)
  )
})

# --- The adaptive canvas -----------------------------------------------------

test_that("the panel grows so the tree keeps its own width", {
  md <- data.frame(isolate = strrep("A", 30), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 2.5, width_in = 5.5,
    layers = list(), heatmaps = list()
  )
  # Nothing beside the tree: the panel is the tree's budget, unchanged.
  expect_equal(tree_plot$tree_panel_width_in(opts, md, 5.5), 5.5)

  # A heatmap has to come out of extra canvas, not out of the tree.
  heated <- opts
  heated$heatmaps <- list(list(kind = "amr", cols = c("a", "b", "c")))
  expect_gt(tree_plot$tree_panel_width_in(heated, md, 5.5), 5.5)

  # And a tile strip likewise.
  tiled <- opts
  tiled$layers <- list(list(aesthetic = "tile", field = "v"))
  expect_gt(tree_plot$tree_panel_width_in(tiled, md, 5.5), 5.5)
})

test_that("the grown panel leaves the tree exactly its budget", {
  # This is the invariant the whole fix rests on, so it is checked against the
  # axis solve rather than asserted in prose: of the widened panel, the share
  # the tree and its labels occupy must be the original budget.
  md <- data.frame(isolate = strrep("A", 30), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 2.5, width_in = 5.5,
    layers = list(), rootedge_show = FALSE,
    heatmaps = list(list(kind = "amr", cols = c("a", "b", "c")))
  )
  panel <- tree_plot$tree_panel_width_in(opts, md, 5.5)

  max_x <- 1
  tree_data <- data.frame(x = c(0, 0.5, max_x))
  fit <- impl$.tiplab_xlim(
    opts, md, tree_data, max_x, tree_plot$annotation_total(opts)
  )
  axis <- fit$limit - 0 # x_min is 0 with the root edge off
  # Physical inches the tree and its labels get out of the widened panel.
  tree_and_labels <- panel * (max_x / axis + fit$reserve / axis)

  expect_equal(tree_and_labels, 5.5, tolerance = 0.02)
})

# --- Grouping a mapped date --------------------------------------------------

date_md <- function(n = 24) {
  data.frame(
    isolate = sprintf("ISO-%02d", seq_len(n)),
    sample_collection_date = as.character(
      seq(as.Date("2024-01-01"), by = "15 days", length.out = n)
    ),
    stringsAsFactors = FALSE
  )
}

test_that("an unbinned date still reaches the plot as a continuous Date", {
  md <- date_md()
  layer <- list(field = "sample_collection_date", transform = "as_date")

  expect_s3_class(
    impl$.layer_values(layer, md$sample_collection_date),
    "Date"
  )
})

test_that("a binned date reaches the plot as its interval labels", {
  # The whole point: 24 distinct dates would be 24 unordered colours, where
  # twelve months is a legend a reader can follow.
  md <- date_md()
  layer <- list(
    field = "sample_collection_date",
    transform = "as_date",
    granularity = "month"
  )
  out <- impl$.layer_values(layer, md$sample_collection_date)

  expect_s3_class(out, "factor")
  expect_identical(levels(out)[1], "2024-01")
  expect_identical(length(levels(out)), 12L)
})

test_that("the binned column is written back, so scale and data agree", {
  # aes() references md[[field]] directly, so a scale built from binned levels
  # over raw dates is exactly the mismatch that errored.
  md <- date_md()
  opts <- list(layers = list(list(
    field = "sample_collection_date",
    transform = "as_date",
    granularity = "year"
  )))
  out <- impl$.normalize_mapped_columns(opts, md)

  expect_identical(as.character(unique(out$sample_collection_date)), "2024")
})

# --- What the annotations actually draw --------------------------------------

# The finished ggplot, before build_tree_ggtree() wraps it into a fixed-size
# grob, so its layers can be inspected as data. Everything below asks the same
# question — did the tiles survive the x scale — and only the built plot knows.
.built_tree <- function(tree, meta, opts) {
  inner <- NULL
  build <- impl$.build_tree_ggtree
  shadow <- new.env(parent = environment(build))
  assign("as.ggplot", function(plot, ...) {
    inner <<- plot
    ggplotify::as.ggplot(plot, ...)
  }, envir = shadow)
  environment(build) <- shadow
  suppressWarnings(suppressMessages(build(tree, meta, opts)))
  inner
}

# Rows each tile layer of a built plot draws, in layer order. `xlim()` censors
# rather than clips, so an annotation past the limit comes back as a layer of
# NAs — which is what "the strip has a header and a legend but no tiles" is.
.tile_rows <- function(p) {
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  # unname: a named `p$layers` (ggtree 4) would carry its names through
  # `which()` into the result.
  keep <- unname(which(vapply(
    p$layers,
    function(l) grepl("Tile", class(l$geom)[1]),
    logical(1)
  )))
  vapply(keep, function(i) sum(!is.na(b$data[[i]]$xmax)), integer(1))
}

.annot_opts <- function(tips) {
  list(
    root = "Automatic", layout = "rectangular", line_color = "#000000",
    bg = "#ffffff", tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3,
    tiplab_color = "#000000", layers = list(),
    branch_show = FALSE, branch_size = 3, branch_color = "#000000",
    tippoint_show = FALSE, tippoint_alpha = 1, tippoint_size = 3,
    tippoint_color = "#3A4657", tippoint_shape = 16,
    nodelabel_show = FALSE, parentnodes = character(0),
    clade_color = "#D0F221", heatmaps = list(),
    rootedge_show = FALSE, treescale_show = FALSE, width_in = 5.5,
    zoom = 1, h = 0, v = 0, legend_orientation = "vertical", legend_size = 9
  )
}

.annot_fixture <- function(n = 16) {
  set.seed(21)
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("isolate-%02d", seq_len(n))
  list(
    tree = tree,
    meta = data.frame(
      isolate = tree$tip.label,
      ward = rep(c("ICU", "ER", "Ward"), length.out = n),
      source = rep(c("Blood", "Urine"), length.out = n),
      `amr_Beta-lactam` = rep(c("blaOXA", ""), length.out = n),
      amr_Colistin = rep(c("mcr-1", ""), length.out = n),
      amr_Quinolone = rep(c("gyrA", ""), length.out = n),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  )
}

.tile_layer <- function(id, field, palette) {
  list(
    id = id, field = field, title = field, aesthetic = "tile",
    palette = palette, family = "Qualitative", n_levels = 3L,
    continuous = FALSE, transform = NULL, granularity = NULL, auto = TRUE
  )
}

test_that("a lone tile strip draws its tiles, not just a header and a legend", {
  # The reported fault. The strips fill their reserve exactly, so the far edge
  # of the last one landed on the x limit — and xlim() censors, so the whole
  # column went. Adding a second strip made the first one appear, because it
  # was no longer the outermost.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  expect_identical(.tile_rows(.built_tree(f$tree, f$meta, opts)), 16L)
})

test_that("the outermost of several tile strips draws too", {
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(
    .tile_layer("L1", "ward", "Set1"),
    .tile_layer("L2", "source", "Dark2")
  )

  expect_identical(.tile_rows(.built_tree(f$tree, f$meta, opts)), c(16L, 16L))
})

test_that("every heatmap column is drawn, the last one included", {
  # gheatmap centres column k at offset + k * cell, so the matrix it draws sits
  # half a column further out than heatmap_panels reserved for it — and the
  # outermost column fell off the axis. With one column that is the whole
  # panel: a header and a legend over nothing at all.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$heatmaps <- list(list(
    kind = "amr", level = "class",
    cols = c("amr_Beta-lactam", "amr_Colistin", "amr_Quinolone"),
    palette = "Reds", title = "AMR classes"
  ))

  expect_identical(.tile_rows(.built_tree(f$tree, f$meta, opts)), 48L)
})

test_that("a single-column heatmap draws its one column", {
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$heatmaps <- list(list(
    kind = "amr", level = "class", cols = "amr_Colistin",
    palette = "Reds", title = "AMR classes"
  ))

  expect_identical(.tile_rows(.built_tree(f$tree, f$meta, opts)), 16L)
})

test_that("a tile strip and a heatmap beside it both draw in full", {
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))
  opts$heatmaps <- list(list(
    kind = "amr", level = "class",
    cols = c("amr_Beta-lactam", "amr_Colistin"),
    palette = "Reds", title = "AMR classes"
  ))

  expect_identical(.tile_rows(.built_tree(f$tree, f$meta, opts)), c(16L, 32L))
})

test_that("a grouped date keeps its intervals as the levels the scale colours", {
  # The reported fault: a collection date grouped by year drew one grey strip
  # and no legend, because the binned column was binned a second time — and
  # as.Date("2024") is NA for every tip, so the scale had nothing in it but the
  # missing level.
  n <- 24
  set.seed(22)
  tree <- ape::rtree(n)
  tree$tip.label <- sprintf("ISO-%02d", seq_len(n))
  meta <- data.frame(
    isolate = tree$tip.label,
    collected = as.character(
      seq(as.Date("2023-01-01"), by = "40 days", length.out = n)
    ),
    stringsAsFactors = FALSE
  )
  opts <- .annot_opts()
  opts$layers <- list(list(
    id = "L1", field = "collected", title = "Collection Date",
    aesthetic = "tile", palette = "Set1", family = "Qualitative",
    n_levels = 3L, continuous = FALSE, transform = "as_date",
    granularity = "year", auto = TRUE
  ))

  p <- .built_tree(tree, meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  tile <- which(vapply(
    p$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  ))[[1]]

  # Every year present is drawn, and in a colour of its own rather than the
  # grey that stands for "not recorded".
  fills <- unique(b$data[[tile]]$fill)
  expect_identical(length(fills), 3L)
  expect_false(impl$MISSING_COLOR %in% fills)
})

test_that("the header reserve follows the size the headers are set at", {
  # A fifteen-column matrix fits about a millimetre of type per column, and
  # reserving for HEADER_SIZE_MAX there took a third of the page for headers
  # that needed an eighth of it — which is also what floated the legend that
  # far above the tree.
  wide <- list(heatmaps = list(list(
    kind = "amr", level = "gene", cols = paste0("g", 1:15),
    labels = rep("Amikacin/Kanamycin/Tobramycin", 15)
  )))
  # tree_span 1, axis 3, panel 5.5in: a real solve, so the fitted size applies.
  fitted <- tree_plot$heatmap_header_frac(wide, 45, 1, 3, 5.5)
  capped <- tree_plot$heatmap_header_frac(wide, 45)

  expect_lt(fitted, capped)
  expect_lt(fitted, 0.25)
})

test_that("a heatmap panel is budgeted for the legend it draws", {
  # A panel draws a guide whether or not anything is mapped beside it. Left out
  # of the canvas budget, that guide came out of the panel — and the tip labels
  # it had squeezed were drawn over the matrix.
  md <- data.frame(isolate = strrep("A", 30), stringsAsFactors = FALSE)
  panels <- list(list(kind = "amr", level = "class", cols = "amr_Colistin",
    title = "AMR classes"))

  expect_identical(tree_plot$tree_legend_width_in(list(), md, 9, 5.5), 0)
  expect_gt(
    tree_plot$tree_legend_width_in(list(), md, 9, 5.5, panels),
    0.5
  )
  # A panel with no columns draws nothing, so it needs nothing.
  expect_identical(
    tree_plot$tree_legend_width_in(
      list(), md, 9, 5.5, list(list(kind = "amr", cols = character(0)))
    ),
    0
  )
})

test_that("the outermost annotation stops short of the x limit", {
  # The invariant behind both faults above, stated as geometry rather than as a
  # render: the annotations are placed to fill their reserve exactly, so
  # without ANNOTATION_SLACK the far edge of the outermost one lands *on* the
  # limit — and whether xlim() then censors it is down to floating point.
  md <- data.frame(isolate = strrep("A", 24), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3, width_in = 5.5,
    rootedge_show = FALSE,
    layers = list(
      list(aesthetic = "tile", field = "a"),
      list(aesthetic = "tile", field = "b")
    ),
    heatmaps = list(list(kind = "amr", cols = c("c1", "c2", "c3")))
  )

  max_x <- 4
  tree_data <- data.frame(x = c(0, 2, max_x))
  tree_span <- max_x
  fit <- impl$.tiplab_xlim(
    opts, md, tree_data, max_x, tree_plot$annotation_total(opts)
  )

  panels <- tree_plot$heatmap_panels(opts, tree_span, fit$reserve)$panels
  last <- panels[[length(panels)]]
  # heatmap_panels' offset is the panel's near edge — the builder converts it
  # to gheatmap's own convention, so the matrix ends here.
  heat_edge <- max_x + last$offset + last$width * tree_span

  centres <- tree_plot$tile_centres(
    opts, 2L, fit$reserve / tree_span, max_x, tree_span
  )
  tile_edge <- max(centres) + impl$.tile_span(opts) * tree_span / 2

  expect_lt(tile_edge, heat_edge)
  expect_equal(
    fit$limit - heat_edge,
    impl$ANNOTATION_SLACK * tree_span,
    tolerance = 1e-8
  )
})

# --- What the tip labels are actually given -----------------------------------

# Inches of the finished panel the label reserve takes. The reserve is solved
# as a fraction of the x axis and the axis spans the grown panel, so only the
# two together say how much room the labels really got.
.reserve_in <- function(opts, md, panel_in = 5.5) {
  # Resolved first: the axis solve and the panel solve have to be asking about
  # the same column widths, or they answer about different plots.
  opts <- tree_plot$resolve_annotation_widths(opts, md)
  max_x <- 1
  fit <- impl$.tiplab_xlim(
    opts, md, data.frame(x = c(0, max_x)), max_x,
    tree_plot$annotation_total(opts)
  )
  tree_plot$tree_panel_width_in(opts, md, panel_in) * fit$reserve / fit$limit
}

test_that("the label reserve is a width, not a share of the grown canvas", {
  # `.tiplab_frac()` measures the labels against the tree-and-labels budget,
  # but the reserve is spent on the *axis*, which spans the whole grown panel.
  # Spending the budget's fraction of the grown axis is how a thirty-column
  # heatmap reserved three inches for labels that needed two — a band of dead
  # space between the tips and the first strip, and an inch off the tree.
  md <- data.frame(isolate = strrep("A", 36), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 2.3, width_in = 5.5,
    rootedge_show = FALSE, layers = list(), heatmaps = list()
  )
  # Label text plus the tip-point nudge the reserve now carries, at X_EXPANSION
  # and grossed up for the plot margin, which is width outside the panel that a
  # fraction of the whole figure never buys.
  needed <- (36 * impl$TIP_CHAR_EM * 2.3 / 25.4 +
    impl$.tiplab_point_gap_mm(opts) / 25.4) *
    impl$X_EXPANSION *
    5.5 / (5.5 - impl$PLOT_MARGIN_IN)

  narrow <- opts
  narrow$heatmaps <- list(list(kind = "amr", cols = paste0("c", 1:3)))
  wide <- opts
  wide$heatmaps <- list(list(kind = "amr", cols = paste0("c", 1:30)))

  expect_equal(.reserve_in(narrow, md), needed, tolerance = 0.01)
  # The one that mattered: thirty columns must not buy the labels more room.
  expect_equal(.reserve_in(wide, md), needed, tolerance = 0.01)
})

test_that("what the labels stop taking goes to the tree, not the annotations", {
  # The other half of the same solve. The tree-and-labels budget is 5.5in
  # whatever the matrix beside it does, so the tree gets the rest of it.
  md <- data.frame(isolate = strrep("A", 36), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 2.3, width_in = 5.5,
    rootedge_show = FALSE, layers = list(),
    heatmaps = list(list(kind = "amr", cols = paste0("c", 1:30)))
  )
  needed <- (36 * impl$TIP_CHAR_EM * 2.3 / 25.4 +
    impl$.tiplab_point_gap_mm(opts) / 25.4) *
    impl$X_EXPANSION *
    5.5 / (5.5 - impl$PLOT_MARGIN_IN)

  expect_equal(5.5 - .reserve_in(opts, md), 5.5 - needed, tolerance = 0.02)
})

test_that("a date left ungrouped labels its colour bar with dates", {
  # Days since the epoch is what a Date is to a continuous scale, and a scale
  # not told otherwise puts 17250 and 18000 on the keys — which is what "Exact
  # date" drew. The interval the breaks land on follows the span.
  span <- function(days) {
    v <- seq(as.Date("2020-01-01"), by = "1 day", length.out = days)
    sc <- impl$tree_scale(v, "viridis", "fill", "Collection Date")
    sc$train(range(as.numeric(v)))
    sc$get_labels()
  }

  expect_true(all(grepl("^20\\d\\d$", span(2000))))
  expect_true(all(grepl("20\\d\\d$", span(400))))
  # And nothing anywhere reads as a bare day count.
  expect_false(
    any(grepl("^1[678]\\d{3}$", c(span(60), span(400), span(2000))))
  )
})

test_that("a numeric variable still gets a plain continuous scale", {
  # `transform = "date"` over a column that is not a date would relabel plain
  # numbers as calendar dates, which is the same fault the other way round.
  sc <- impl$tree_scale(c(3, 900), "viridis", "fill", "Alleles")
  sc$train(c(3, 900))

  expect_true(all(grepl("^[0-9]+$", sc$get_labels())))
})

# --- Annotation columns as physical widths -----------------------------------

test_that("an annotation column is a width in inches, not a share of the tree", {
  # The header over a column is set in real type, so the column has to be a
  # real width. Held as a fraction of the tree span it moved with the label
  # reserve: the same matrix drew wide columns beside short tip labels and
  # hairlines beside long ones.
  short <- data.frame(isolate = strrep("A", 8), stringsAsFactors = FALSE)
  long <- data.frame(isolate = strrep("A", 40), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 3, width_in = 5.5,
    layers = list(list(aesthetic = "tile", field = "a")), heatmaps = list()
  )

  inches <- function(md) {
    o <- tree_plot$resolve_annotation_widths(opts, md)
    # Span times the tree's own width in inches is the column on the page.
    tree_plot$tree_annotation_width(o) * 5.5 * (1 - impl$.tiplab_budget_frac(o, md))
  }

  expect_equal(inches(short), impl$TILE_COL_IN, tolerance = 1e-8)
  expect_equal(inches(long), impl$TILE_COL_IN, tolerance = 1e-8)
  # And in tree spans they differ, which is the point: long labels leave the
  # tree less of the page, so the same inch is a bigger share of it.
  expect_gt(
    tree_plot$tree_annotation_width(
      tree_plot$resolve_annotation_widths(opts, long)
    ),
    tree_plot$tree_annotation_width(
      tree_plot$resolve_annotation_widths(opts, short)
    )
  )
})

test_that("a wide gene matrix still gets headers a reader can read", {
  # The reported fault: thirty gene names came out at the minimum type size,
  # because the fit was against the tree-and-labels budget while the panel the
  # matrix is drawn on is nearly twice that wide.
  md <- data.frame(isolate = strrep("A", 36), stringsAsFactors = FALSE)
  opts <- list(
    tiplab_show = TRUE, tiplab = "isolate", tiplab_size = 2.3, width_in = 5.5,
    rootedge_show = FALSE, layers = list(),
    heatmaps = list(list(kind = "amr", level = "gene",
      cols = paste0("g", 1:30), labels = paste0("gene", 1:30)))
  )
  opts <- tree_plot$resolve_annotation_widths(opts, md)

  max_x <- 1
  tree_span <- max_x
  fit <- impl$.tiplab_xlim(
    opts, md, data.frame(x = c(0, max_x)), max_x,
    tree_plot$annotation_total(opts)
  )
  panel <- tree_plot$tree_panel_width_in(opts, md, 5.5)
  axis_units <- fit$limit
  cell <- impl$.heat_span(opts) * tree_span

  # Fitted against the panel the matrix is actually drawn on.
  expect_equal(
    tree_plot$tree_header_size(cell, axis_units, panel),
    impl$HEADER_SIZE_MAX,
    tolerance = 0.15
  )
  # Against the tree's budget alone — the old fit — it would be far smaller.
  expect_lt(tree_plot$tree_header_size(cell, axis_units, 5.5), impl$HEADER_SIZE_MAX)
})

test_that("the gene heatmap frame carries AMRFinderPlus's confidence tiers", {
  md <- data.frame(
    isolate = c("ISO-1", "ISO-2"),
    label = c("ISO-1", "ISO-2"),
    stringsAsFactors = FALSE
  )
  states <- amr_plot$AMR_CONFIDENCE_STATES
  amr_matrix <- data.frame(
    isolate = c("ISO-1", "ISO-2"),
    amr_g1 = factor(c("Perfect", "Absent"), levels = states),
    amr_g2 = factor(c("Putative", "Strong"), levels = states),
    stringsAsFactors = FALSE
  )
  panel <- list(
    level = "gene",
    cols = c("amr_g1", "amr_g2"),
    labels = c("blaOXA-2", "exoU")
  )

  frame <- impl$.heatmap_frame(panel, md, amr_matrix)
  expect_identical(names(frame), c("blaOXA-2", "exoU"))
  # Every cell is one of the shared five tiers, levelled the same way.
  expect_identical(levels(frame[["blaOXA-2"]]), states)
  expect_identical(as.character(frame[["exoU"]]), c("Putative", "Strong"))
})

test_that("a gene column that repeats a label draws once", {
  # amr_field_map can hand the same gene symbol to two positional columns when
  # abritamr filed it under two drug classes. gheatmap reshapes the frame by
  # column name and rejects duplicates, so the repeat is dropped here.
  md <- data.frame(
    isolate = c("ISO-1", "ISO-2"),
    label = c("ISO-1", "ISO-2"),
    stringsAsFactors = FALSE
  )
  states <- amr_plot$AMR_CONFIDENCE_STATES
  amr_matrix <- data.frame(
    isolate = c("ISO-1", "ISO-2"),
    amr_g1 = factor(c("Strong", "Absent"), levels = states),
    amr_g2 = factor(c("Strong", "Absent"), levels = states),
    stringsAsFactors = FALSE
  )
  panel <- list(
    level = "gene",
    cols = c("amr_g1", "amr_g2"),
    labels = c("aac(6')-Ib", "aac(6')-Ib")
  )

  frame <- impl$.heatmap_frame(panel, md, amr_matrix)
  expect_identical(names(frame), "aac(6')-Ib")
  expect_identical(as.character(frame[["aac(6')-Ib"]]), c("Strong", "Absent"))
})

# --- Clustering one heatmap panel's gene columns -----------------------------

# The gene axis is the only one a tree heatmap can reorder — the rows are the
# tree's tips — so this is the whole of what "cluster" means on this panel.

test_that("a clustered panel puts genes with the same carriers together", {
  # Two genes carried by the same four isolates and one carried by the other
  # four, handed to the panel interleaved. Clustered, the pair has to end up
  # adjacent whichever end of the order it lands at.
  states <- amr_plot$AMR_CONFIDENCE_STATES
  isolates <- sprintf("ISO-%d", 1:8)
  md <- data.frame(
    isolate = isolates,
    label = isolates,
    stringsAsFactors = FALSE
  )
  tier <- function(on) {
    factor(ifelse(on, "Perfect", "Absent"), levels = states)
  }
  first <- rep(c(TRUE, FALSE), each = 4L)
  amr_matrix <- data.frame(
    isolate = isolates,
    twinA = tier(first),
    lone = tier(!first),
    twinB = tier(first),
    stringsAsFactors = FALSE
  )
  panel <- list(
    level = "gene",
    cols = c("twinA", "lone", "twinB"),
    labels = c("twinA", "lone", "twinB"),
    cluster = TRUE
  )

  drawn <- names(impl$.heatmap_frame(panel, md, amr_matrix))
  expect_setequal(drawn, c("twinA", "lone", "twinB"))
  expect_equal(abs(diff(match(c("twinA", "twinB"), drawn))), 1)

  # Off, the panel keeps the order the catalogue filed the genes in.
  panel$cluster <- FALSE
  expect_identical(
    names(impl$.heatmap_frame(panel, md, amr_matrix)),
    c("twinA", "lone", "twinB")
  )
})

test_that("a clustered panel draws no class band", {
  # Its columns are no longer in class order, so a bracket over them would
  # claim a grouping the drawn matrix does not have.
  panel <- list(
    level = "gene",
    cols = c("g1", "g2", "g3"),
    labels = c("g1", "g2", "g3"),
    classes = c("Beta-lactam", "Beta-lactam", "Aminoglycoside"),
    cluster = TRUE
  )
  expect_identical(
    nrow(tree_plot$heatmap_class_runs(panel, c("g1", "g2", "g3"))),
    0L
  )

  panel$cluster <- FALSE
  runs <- tree_plot$heatmap_class_runs(panel, c("g1", "g2", "g3"))
  expect_identical(runs$class, c("Beta-lactam", "Aminoglycoside"))
})

test_that("a clustered panel keeps the tree it was ordered by", {
  # The dendrogram is drawn from this rather than clustered a second time,
  # which is the one way the drawn tree and the drawn column order could
  # disagree.
  states <- amr_plot$AMR_CONFIDENCE_STATES
  isolates <- sprintf("ISO-%d", 1:8)
  md <- data.frame(isolate = isolates, label = isolates)
  tier <- function(on) factor(ifelse(on, "Perfect", "Absent"), levels = states)
  first <- rep(c(TRUE, FALSE), each = 4L)
  amr_matrix <- data.frame(
    isolate = isolates,
    a = tier(first),
    b = tier(!first),
    c = tier(first)
  )
  panel <- list(
    level = "gene",
    cols = c("a", "b", "c"),
    labels = c("a", "b", "c"),
    cluster = TRUE
  )

  frame <- impl$.heatmap_frame(panel, md, amr_matrix)
  hc <- attr(frame, "hclust")
  expect_true(inherits(hc, "hclust"))
  # The drawn order *is* the tree's leaf order.
  expect_identical(names(frame), c("a", "b", "c")[hc$order])
})

test_that("the dendrogram hangs from the columns it was built over", {
  hc <- impl$.cluster_heat_cols
  # Three leaves at known x positions, two merges: six segments, all inside
  # the band, and every leaf upright starting at the top.
  frame <- data.frame(
    a = factor(c("Perfect", "Absent"), levels = amr_plot$AMR_CONFIDENCE_STATES),
    b = factor(c("Absent", "Perfect"), levels = amr_plot$AMR_CONFIDENCE_STATES),
    c = factor(c("Perfect", "Absent"), levels = amr_plot$AMR_CONFIDENCE_STATES)
  )
  tree <- attr(hc(frame, "binary", "ward.D2"), "hclust")
  centres <- c(1, 2, 3)
  segs <- impl$.dendrogram_segments(tree, centres, top = 0, depth = 2)

  expect_identical(nrow(segs), 6L)
  expect_true(all(segs$y <= 0 & segs$yend <= 0))
  expect_true(all(segs$y >= -2 & segs$yend >= -2))
  # Every leaf is reached, at its own column's centre.
  expect_setequal(intersect(segs$x, centres), centres)
})

test_that("both dendrograms on a figure are drawn at one stroke", {
  # The tree's branches thin as they multiply, or a few hundred of them fill
  # in solid. A clustered panel's column dendrogram is the same drawing and
  # follows the same rule, so the two do not read as a tree with a hairline
  # sketch under it.
  expect_identical(tree_plot$tree_branch_width(60), impl$BRANCH_WIDTH)
  expect_lt(tree_plot$tree_branch_width(240), tree_plot$tree_branch_width(60))
  expect_identical(tree_plot$tree_branch_width(100000), impl$BRANCH_WIDTH_MIN)
  expect_identical(
    tree_plot$tree_auto_layout(120)$branch_width,
    tree_plot$tree_branch_width(120)
  )

  segs <- function(p) {
    keep <- which(vapply(
      p$layers,
      function(l) inherits(l$geom, "GeomSegment"),
      logical(1)
    ))
    unique(unlist(lapply(keep, function(i) p$layers[[i]]$aes_params$linewidth)))
  }
  f <- .annot_fixture(16)
  states <- amr_plot$AMR_CONFIDENCE_STATES
  tier <- function(on) factor(ifelse(on, "Perfect", "Absent"), levels = states)
  on <- rep(c(TRUE, FALSE), length.out = 16)
  mat <- data.frame(
    isolate = f$meta$isolate,
    g1 = tier(on), g2 = tier(!on), g3 = tier(on),
    stringsAsFactors = FALSE
  )
  opts <- .annot_opts(16)
  opts$branch_width <- 0.5
  opts$amr_matrix <- mat
  opts$heatmaps <- list(list(
    id = "H1", level = "gene", cols = c("g1", "g2", "g3"),
    labels = c("g1", "g2", "g3"), classes = c("A", "B", "A"),
    element = "AMR", title = "Resistance genes", cluster = TRUE,
    dend_depth = 10, show_class_strip = TRUE, show_gene_names = TRUE
  ))
  drawn <- segs(.built_tree(f$tree, f$meta, opts))
  expect_true(0.5 %in% drawn)
})

test_that("a clustered panel's class strip earns its own legend room", {
  clustered <- list(
    level = "gene",
    cols = c("g1", "g2", "g3"),
    classes = c("Beta-lactam", "Aminoglycoside", "Beta-lactam"),
    cluster = TRUE
  )
  plain <- clustered
  plain$cluster <- FALSE

  # Two guides for the clustered panel — its tiers and its classes — against
  # one for the same panel unclustered.
  expect_true(
    tree_plot$tree_legend_plan(list(), list(clustered))$rows >
      tree_plot$tree_legend_plan(list(), list(plain))$rows
  )
  # And "Aminoglycoside" is a longer key than any confidence tier, so the
  # guide column has to widen for it.
  md <- data.frame(isolate = c("A", "B"))
  expect_true(
    tree_plot$tree_legend_width_in(list(), md, 10, 5.5, list(clustered)) >
      tree_plot$tree_legend_width_in(list(), md, 10, 5.5, list(plain))
  )
})

test_that("the band under a clustered panel holds its strip and dendrogram", {
  clustered <- list(
    level = "gene",
    cols = c("g1", "g2"),
    classes = c("Beta-lactam", "Aminoglycoside"),
    cluster = TRUE,
    # The default depth is 0 (no tree), so a test about the dendrogram's room
    # has to ask for one.
    dend_depth = 10
  )
  opts <- list(heatmaps = list(clustered))
  # No class runs, because the columns are no longer in class order — yet the
  # bottom of the plot still has to make room for what replaced them.
  empty <- list(heatmaps = list())
  expect_true(rows_below(opts) > rows_below(empty))

  # A clustered panel whose genes carry no class draws no strip, so it needs a
  # shallower band — but it still draws its dendrogram, so it needs one.
  unclassed <- clustered
  unclassed$classes <- NULL
  bare <- rows_below(list(heatmaps = list(unclassed)))
  expect_true(bare > rows_below(empty))
  expect_true(bare < rows_below(opts))
})

test_that("the dendrogram's own depth is not reserved a second time", {
  # The band is drawn geometry, so ggplot trains the y scale on it. Expansion
  # measured against that range and charged for the same rows again is what
  # hung a page of white under a deep dendrogram: the reserve has to stay flat
  # while the room the band takes grows with the slider.
  panel <- function(depth) {
    list(
      heatmaps = list(list(
        level = "gene",
        cols = c("g1", "g2"),
        classes = c("Beta-lactam", "Aminoglycoside"),
        cluster = TRUE,
        dend_depth = depth
      ))
    )
  }
  expect_identical(
    tree_plot$heatmap_class_frac(panel(20), 40, list()),
    tree_plot$heatmap_class_frac(panel(0), 40, list())
  )
  expect_true(rows_below(panel(20)) > rows_below(panel(0)))
})

test_that("what a panel labels is the panel's to say", {
  panel <- list(
    level = "gene",
    cols = c("g1", "g2", "g3"),
    labels = c("g1", "g2", "g3"),
    classes = c("Beta-lactam", "Beta-lactam", "Aminoglycoside")
  )
  # Class names on (the default, and what a snapshot saved before the switch
  # existed restores as) bracket the runs; off draws none.
  expect_identical(
    nrow(tree_plot$heatmap_class_runs(panel, panel$labels)),
    2L
  )
  panel$show_class_names <- FALSE
  expect_identical(
    nrow(tree_plot$heatmap_class_runs(panel, panel$labels)),
    0L
  )

  # Gene names off costs the top of the plot nothing, since the reserve above
  # the matrix is measured from the names that go in it.
  opts <- list(heatmaps = list(panel), layers = list())
  named <- tree_plot$heatmap_header_frac(opts, 40)
  opts$heatmaps[[1]]$show_gene_names <- FALSE
  expect_true(tree_plot$heatmap_header_frac(opts, 40) < named)
})

test_that("the class strip and the dendrogram can each be switched off", {
  panel <- list(
    level = "gene",
    cols = c("g1", "g2"),
    classes = c("Beta-lactam", "Aminoglycoside"),
    cluster = TRUE,
    # A dendrogram to switch off — the default depth draws none.
    dend_depth = 10
  )
  full <- rows_below(list(heatmaps = list(panel)))

  # No strip: no class guide to size a legend from, and a shallower band.
  no_strip <- panel
  no_strip$show_class_strip <- FALSE
  expect_identical(
    tree_plot$tree_legend_plan(list(), list(no_strip))$rows,
    tree_plot$tree_legend_plan(
      list(),
      list(within(panel, cluster <- FALSE))
    )$rows
  )
  expect_true(rows_below(list(heatmaps = list(no_strip))) < full)

  # Depth zero keeps the clustered order but draws no tree, so the band is
  # shallower again — and shallower than dropping the strip alone.
  flat <- panel
  flat$dend_depth <- 0
  expect_true(rows_below(list(heatmaps = list(flat))) < full)
  # A deeper dendrogram claims more room, which is what the slider is for.
  deep <- panel
  deep$dend_depth <- 20
  expect_true(rows_below(list(heatmaps = list(deep))) > full)
})

test_that("a sequential scale can stand in for the four tier colours", {
  panel <- list(
    level = "gene",
    cols = c("g1", "g2"),
    color_absent = "#AABBCC", color_partial = "#778899",
    color_strong = "#445566", color_present = "#112233"
  )
  states <- amr_plot$AMR_CONFIDENCE_STATES

  # "tiers" is the default, and reads the four pickers.
  tiers <- impl$.heatmap_fill(panel)
  expect_identical(unname(tiers[["Absent"]]), "#AABBCC")
  expect_identical(unname(tiers[["Perfect"]]), "#112233")

  # "scale" ignores them and spreads one sequential ramp across the same five
  # tiers, in the same order the guide lists them.
  panel$color_mode <- "scale"
  panel$heat_scale <- "Blues"
  scaled <- impl$.heatmap_fill(panel)
  expect_identical(names(scaled), states)
  expect_identical(
    unname(scaled),
    unname(amr_plot$amr_palette(states, "Blues"))
  )
  # Five stops come straight out of the family, so nothing is interpolated and
  # every tier is a distinct colour.
  expect_identical(length(unique(unname(scaled))), 5L)

  # Light to dark: Absent is the palette's lightest stop, Perfect its darkest.
  luma <- function(hex) sum(grDevices::col2rgb(hex))
  expect_true(luma(scaled[["Absent"]]) > luma(scaled[["Perfect"]]))

  # A panel naming no scale still draws, on the shared default.
  panel$heat_scale <- NULL
  expect_identical(
    unname(impl$.heatmap_fill(panel)),
    unname(amr_plot$amr_palette(states, tree_plot$HEAT_SCALE_DEFAULT))
  )
})

test_that("the element-type label claims room at whichever end it is sent to", {
  panel <- list(
    level = "gene",
    cols = c("g1", "g2", "g3"),
    labels = c("g1", "g2", "g3"),
    classes = c("Beta-lactam", "Beta-lactam", "Aminoglycoside"),
    title = "Resistance genes"
  )
  opts <- list(heatmaps = list(panel), layers = list())

  top_off <- rows_above(opts)
  bottom_off <- rows_below(opts)

  # On top, it costs the header reserve and leaves the band below alone.
  on_top <- opts
  on_top$heatmaps[[1]]$show_element_type <- TRUE
  expect_true(rows_above(on_top) > top_off)
  expect_equal(rows_below(on_top), bottom_off)

  # Sent to the bottom, the two swap over.
  on_bottom <- on_top
  on_bottom$heatmaps[[1]]$element_pos <- "bottom"
  expect_equal(rows_above(on_bottom), top_off)
  expect_true(rows_below(on_bottom) > bottom_off)
})

test_that("the element label takes the gene names' row when they are off", {
  # The placement rule: above the names when there are names, in their place
  # when there are not — so switching the names off with the label on must not
  # cost the reserve *more* than the names did.
  panel <- list(
    level = "gene",
    cols = c("g1", "g2"),
    labels = c("aac(6')-Ib-cr", "blaOXA-48"),
    title = "Resistance genes",
    show_element_type = TRUE
  )
  opts <- list(heatmaps = list(panel), layers = list())
  with_names <- tree_plot$heatmap_header_frac(opts, 40)
  opts$heatmaps[[1]]$show_gene_names <- FALSE
  expect_true(tree_plot$heatmap_header_frac(opts, 40) < with_names)

  # And it is still charged for: the label alone needs more than no annotation
  # above the matrix at all.
  bare <- opts
  bare$heatmaps[[1]]$show_element_type <- FALSE
  expect_true(tree_plot$heatmap_header_frac(opts, 40) > (
    tree_plot$heatmap_header_frac(bare, 40)
  ))
})

test_that("the element label says the element, not the guide's heading", {
  panel <- list(level = "gene", cols = "g1", title = "Resistance genes")
  expect_identical(impl$.element_label_text(panel), "Resistance")
  # A title that is already bare survives unchanged.
  expect_identical(
    impl$.element_label_text(list(level = "gene", title = "Stress")),
    "Stress"
  )
  # Off unless switched on, and never for the presence/absence branch, which
  # has no element type to name.
  expect_false(impl$.element_label_drawn(panel))
  panel$show_element_type <- TRUE
  expect_true(impl$.element_label_drawn(panel))
  expect_false(impl$.element_label_drawn(within(panel, level <- "class")))
  # An unrecognised end reads as the default rather than drawing nothing.
  expect_identical(impl$.element_pos(panel), tree_plot$ELEMENT_POS_DEFAULT)
  expect_identical(impl$.element_pos(within(panel, element_pos <- "sideways")),
    tree_plot$ELEMENT_POS_DEFAULT)
  expect_identical(
    impl$.element_pos(within(panel, element_pos <- "bottom")),
    "bottom"
  )
})

test_that("a panel's own colours replace the shared confidence defaults", {
  panel <- list(
    level = "gene",
    color_absent = "#AABBCC",
    color_partial = "#778899",
    color_strong = "#445566",
    color_present = "#112233"
  )
  fill <- impl$.heatmap_fill(panel)
  expect_identical(names(fill), amr_plot$AMR_CONFIDENCE_STATES)
  expect_identical(unname(fill[["Perfect"]]), "#112233")
  expect_identical(unname(fill[["Absent"]]), "#AABBCC")

  # A panel carrying none — a restored Analysis saved before the pickers
  # existed — draws exactly as it did.
  expect_identical(
    impl$.heatmap_fill(list(level = "gene")),
    tree_plot$AMR_CONFIDENCE_FILL
  )
})

# --- Legends a reader can actually use ---------------------------------------

# The blank key a trimmed guide carries is punctuation, not a level: these
# count the real keys either side of it.
gap <- tree_plot$LEGEND_GAP_KEY
.real_keys <- function(keys) length(setdiff(keys$breaks, gap))

test_that("a long variable lists a few keys and counts the rest", {
  # 81 patient ids ran the guide box off the bottom of the canvas, and would
  # have been unusable had it fit. Dropping the guide outright lost the reader
  # the values entirely; this keeps a few and says how many it is not showing,
  # the way the MST legend does.
  n_over <- tree_plot$LEGEND_MAX_KEYS + 144L
  levels <- sprintf("p%03d", seq_len(n_over))
  keys <- tree_plot$tree_legend_breaks(levels)

  expect_identical(.real_keys(keys), tree_plot$LEGEND_MAX_KEYS)
  expect_identical(keys$hidden, 144L)
  expect_identical(keys$total, n_over)
  # No frequency to go on, so a nominal scale falls back to its own order, and
  # the blank key marks where the list was cut - here, at its end.
  expect_identical(
    keys$breaks,
    c(levels[seq_len(tree_plot$LEGEND_MAX_KEYS)], tree_plot$LEGEND_GAP_KEY)
  )
  expect_match(
    tree_plot$tree_legend_title("Patient Id", 144L, n_over),
    "9 of 153 shown",
    fixed = TRUE
  )

  # A variable that fits lists all of it and says nothing extra.
  short <- tree_plot$tree_legend_breaks(sprintf("p%03d", 1:4))
  expect_identical(short$hidden, 0L)
  expect_identical(tree_plot$tree_legend_title("Ward", 0L), "Ward")
})

test_that("an ordered scale keeps both of its ends", {
  # Nine consecutive keys off the front of eighty say nothing about the other
  # seventy-one. The reader of an ordered scale needs the extremes every colour
  # on the figure lies between, so the budget is split across them.
  keys <- tree_plot$tree_legend_breaks(as.character(1:80))
  # And the blank key between the halves, because the two are not neighbours.
  expect_identical(
    keys$breaks,
    c("1", "2", "3", "4", "5", tree_plot$LEGEND_GAP_KEY, "77", "78", "79", "80")
  )
  expect_identical(keys$hidden, 71L)

  # Binned dates are ordered too, in all four shapes date_bins produces.
  for (lv in list(
    sprintf("%d", 1990:2030),
    sprintf("2024-%02d", 1:12),
    sprintf("2024-W%02d", 1:20),
    format(as.Date("2024-01-01") + 0:40)
  )) {
    ends <- setdiff(tree_plot$tree_legend_breaks(lv)$breaks, gap)
    if (length(lv) > tree_plot$LEGEND_MAX_KEYS) {
      expect_identical(ends[[1L]], lv[[1L]])
      expect_identical(ends[[length(ends)]], lv[[length(lv)]])
    }
  }
})

test_that("a nominal scale gives its keys to the values on the plot", {
  # "First nine alphabetically" is an accident of the alphabet. The keys a
  # reader can use are the ones they will actually meet on the tree.
  levels <- sprintf("ward%02d", 1:30)
  values <- c(rep("ward17", 40), rep("ward04", 25), rep("ward29", 10), levels)
  keys <- tree_plot$tree_legend_breaks(levels, values)

  expect_true(all(c("ward04", "ward17", "ward29") %in% keys$breaks))
  # Still in the scale's own order, so the guide reads down the palette rather
  # than down a ranking.
  real <- setdiff(keys$breaks, gap)
  expect_identical(real, sort(real))
})

test_that("\"Not recorded\" never loses its key", {
  # It is the one level whose colour cannot be guessed from the others, and an
  # unexplained grey swatch is worse than one fewer real category.
  levels <- c(sprintf("ward%02d", 1:30), tree_plot$MISSING_LABEL)
  keys <- tree_plot$tree_legend_breaks(levels)
  expect_true(tree_plot$MISSING_LABEL %in% keys$breaks)
  expect_identical(keys$breaks[[length(keys$breaks)]], tree_plot$MISSING_LABEL)
})

test_that("a short list is completed before a long one is lengthened", {
  # Eight drug classes read "7 of 8" beside four confidence tiers with three
  # rows going spare, because the budget was divided equally: a guide wanting
  # four keys counted as costing the same as one wanting eighty.
  keys <- tree_plot$tree_legend_key_budget(c(28L, 7L, 4L, 8L, 4L, 2L), 54)
  expect_identical(keys[2:6], c(7L, 4L, 8L, 4L, 2L))
  # And the one that cannot be completed takes what is left of the rows.
  expect_gt(keys[[1]], impl$LEGEND_MIN_KEYS)
  expect_lt(keys[[1]], 28L)

  # A list short enough to read is listed in full where the box has room.
  roomy <- tree_plot$tree_legend_key_budget(c(1L, 13L, 4L), 89)
  expect_identical(roomy[[2]], 13L)

  # A box with no room at all still leaves every guide worth drawing.
  tight <- tree_plot$tree_legend_key_budget(rep(40L, 4L), 8)
  expect_true(all(tight == 4L))
})

test_that("a level nothing in the column uses is not a level of the scale", {
  # The reported fault. An AMR gene call is a factor of every state the caller
  # can report, and a screen that found the gene outright holds two of them —
  # so a guide over four declared levels said "2 of 4 shown" while the strip
  # beside it drew two colours and no more.
  col <- factor(
    rep(c("Match", "Absent"), 8),
    levels = c("Match", "Inexact", "Partial", "Absent")
  )
  drawn <- impl$mapped_values(col)

  expect_identical(levels(drawn), c("Match", "Absent"))
  # And a second pass over the normalised column leaves it exactly as it is.
  expect_identical(levels(impl$mapped_values(drawn)), levels(drawn))
})

test_that("a guide is budgeted for the levels it draws, not the values held", {
  # The two are different numbers whenever the column has gaps: "Not recorded"
  # is a level with a swatch and no value behind it, and a guide budgeted for
  # the smaller of the two lists one real level fewer than it has room for.
  md <- data.frame(
    v = c(rep(c("a", "b", "c"), 4), NA, NA),
    stringsAsFactors = FALSE
  )
  layer <- list(field = "v", title = "V", n_levels = 3L)

  expect_identical(impl$.layer_demand(layer, md), 4L)
  expect_identical(impl$.layer_demand(layer, NULL), 3L)
  # Which is what the plan then budgets keys against.
  plan <- tree_plot$tree_legend_plan(list(layer), list(), 10, 12, 1, md)
  expect_identical(unname(plan$keys[[1]]), 4L)
})

test_that("the rows a guide is given are what trims it, not a fixed ceiling", {
  # The reported fault, in the direction the reader sees it: nine of
  # twenty-seven wards listed beside a plot with room for the lot. Room is now
  # the only thing that decides, so a taller box lists more of the same scale.
  short <- tree_plot$tree_legend_key_budget(40L, 12)
  tall <- tree_plot$tree_legend_key_budget(40L, 40)

  expect_gt(tall, short)
  # Up to one column's worth. Past that a guide buys its keys by folding into
  # a second column, which is width taken off the tree.
  expect_identical(tall, impl$LEGEND_FULL_MAX)
  expect_identical(
    tree_plot$tree_legend_key_budget(impl$LEGEND_FULL_MAX + 1L, 400),
    impl$LEGEND_FULL_MAX
  )
})

test_that("the row budget is the one the box is afterwards measured against", {
  # The two used to be measured differently — the budget against the raw
  # height, the fit against the height less the margin and with every row
  # rounded up. So the budget promised keys the fit then found no room for,
  # and the type was shrunk to the print floor to hold them.
  for (h in c(4, 7, 14)) {
    room <- tree_plot$tree_legend_room(10, h, 1)
    expect_lte(
      room * impl$.legend_row_in(10, 1) * impl$LEGEND_HEIGHT_SAFETY,
      h - impl$PLOT_MARGIN_IN
    )
  }
})

test_that("a heatmap's two guides stack together, after the mapped variables", {
  # Four guides in the order the figure reads: what is drawn against the tips,
  # then each panel's own tiers followed by its own drug classes. Scattered,
  # the reader has to work out which "Drug class" belongs to which matrix.
  layers <- list(.tile_layer("L1", "ward", "Set1"))
  panels <- list(
    list(id = "H1", level = "gene", cols = c("g1", "g2"), cluster = TRUE,
         element = "AMR", classes = c("Beta-lactam", "Quinolone")),
    list(id = "H2", level = "gene", cols = c("g3", "g4"), cluster = TRUE,
         element = "STRESS", classes = c("Metal", "Biocide"))
  )
  plan <- tree_plot$tree_legend_plan(layers, panels, 10, 12)
  expect_identical(plan$ids, c(
    tree_plot$legend_guide_id("layer", layers[[1]]),
    "heat:H1", "class:H1", "heat:H2", "class:H2"
  ))
  expect_identical(unname(plan$order), 1:5)
  # A panel with no columns draws nothing and so carries no guide either.
  bare <- tree_plot$tree_legend_plan(layers, list(panels[[1]], list(cols = NULL)))
  expect_length(bare$ids, 3L)
})

test_that("a panel's class guide names the panel and takes its own palette", {
  res <- list(id = "H1", element = "AMR", classes = c("A", "B"), cluster = TRUE,
              cols = c("g1", "g2"), level = "gene")
  stress <- within(res, {
    id <- "H2"
    element <- "STRESS"
  })
  # "Drug class" twice over says nothing about which matrix each belongs to.
  expect_identical(impl$.class_guide_title(res), "Resistance drug class")
  expect_identical(impl$.class_guide_title(stress), "Stress drug class")
  # And the same green under two matrices reads as the same class, which it is
  # not - the two are not even filed by the same vocabulary.
  expect_false(identical(
    impl$.class_strip_scale(res),
    impl$.class_strip_scale(stress)
  ))
  # A panel the reader has given a palette keeps it.
  expect_identical(impl$.class_strip_scale(within(res, strip_scale <- "Set3")), "Set3")
})

test_that("a gene guide lists every tier, whatever the panel reached", {
  # A stress panel with nothing but perfect and strong calls listed two keys
  # beside a resistance panel's four, as though the two had been scored
  # differently. Absent is the case the reader most needs the key for, and it
  # is exactly the one an all-positive panel drops.
  panel <- list(level = "gene", cols = "g1")
  expect_identical(
    impl$.tier_guide_levels(panel, c("Perfect", "Strong")),
    setdiff(amr_plot$AMR_CONFIDENCE_STATES, impl$AMR_TIER_RARE)
  )
  # The rare one is listed only where the screen actually produced it.
  expect_true(
    impl$AMR_TIER_RARE %in%
      impl$.tier_guide_levels(panel, c("Perfect", impl$AMR_TIER_RARE))
  )
})

test_that("the legend type shrinks until the guide box fits the figure", {
  # ggplot2 has no guide-box wrapping: a box taller than the panel is simply
  # clipped, and the last guide is gone with no sign that it was there.
  many <- lapply(1:6, function(i) {
    list(field = paste0("v", i), title = paste("V", i), n_levels = 30L,
         aesthetic = "tile")
  })
  opts <- list(layers = many, heatmaps = list(), legend_size = 10)
  tall <- tree_plot$tree_legend_size(opts, 20)
  squat <- tree_plot$tree_legend_size(opts, 4)
  expect_lt(squat, tall)
  # A box with room to spare is left at the size it asked for.
  expect_identical(
    tree_plot$tree_legend_size(
      list(layers = many[1:2], heatmaps = list(), legend_size = 10),
      20
    ),
    10
  )
  # Never below what prints legibly - past that the guides are simply too many
  # for the figure, and shrinking further only makes them unreadable as well.
  expect_gte(squat, tree_plot$MIN_PRINT_PT)
  # What it settled on either fits, at the row height a guide box draws at, or
  # is the floor - which is the one case where nothing more can be done.
  rows <- tree_plot$tree_legend_plan(many, list(), squat, 4)$rows
  expect_true(
    rows * impl$.legend_row_in(squat) <= 4 ||
      isTRUE(all.equal(squat, tree_plot$MIN_PRINT_PT))
  )
  # Six thirty-level guides on a four-inch figure is that case, so check the
  # fit on one that is merely tight rather than impossible.
  few <- many[1:2]
  fitted <- tree_plot$tree_legend_size(
    list(layers = few, heatmaps = list(), legend_size = 10),
    4
  )
  expect_lte(
    tree_plot$tree_legend_plan(few, list(), fitted, 4)$rows *
      impl$.legend_row_in(fitted),
    4
  )
})

test_that("a figure too short for its guides grows rather than clipping them", {
  # ggplot2 clips a guide box taller than the figure, and the last guide is
  # simply gone. Once the type is at the print floor a taller canvas is the
  # only answer left - the same rule the width follows for a wide legend.
  many <- lapply(1:8, function(i) {
    list(field = paste0("v", i), title = paste("V", i), n_levels = 20L,
         aesthetic = "tile")
  })
  opts <- list(layers = many, heatmaps = list(), legend_size = 10)
  expect_gt(tree_plot$tree_legend_height_in(opts, 3), 3)
  # A figure with room to spare asks for nothing.
  expect_lt(tree_plot$tree_legend_height_in(opts, 30), 30)
  # And a plot with no guides at all asks for no height.
  expect_identical(
    tree_plot$tree_legend_height_in(list(layers = list(), heatmaps = list()), 3),
    0
  )
})

test_that("the axis numbers get the room they hang in", {
  # They are anchored at their top (vjust = 1), so ggplot trains the range on
  # the anchor and the glyphs fall outside it - cut in half by the panel edge.
  opts <- .annot_opts(20)
  opts$axis_show <- TRUE
  with_axis <- impl$.axis_frac(opts, 20, height_in = 3)
  expect_gt(with_axis, 0)
  # Bigger type hangs further down.
  expect_gt(impl$.axis_frac(within(opts, text_scale <- 2), 20, height_in = 3),
            with_axis)
  # Nothing under the tree, nothing reserved.
  off <- within(opts, {
    axis_show <- FALSE
    treescale_show <- FALSE
  })
  expect_identical(impl$.axis_frac(off, 20, height_in = 3), 0)
})

test_that("a truncated branch's own label gets room above the top row", {
  # tree_branch_layer() can lift a broken branch's value clear of its "//"
  # mark, above the branch's own row - which the header/flat reserve knew
  # nothing about and let the panel edge clip.
  opts <- .annot_opts(20)
  tree_data <- data.frame(y = c(1, 20), broken = c(FALSE, TRUE))
  expect_gt(impl$.branch_break_top_frac(opts, tree_data, 20, height_in = 3), 0)
  # No broken branch, nothing reserved.
  none <- data.frame(y = c(1, 20), broken = c(FALSE, FALSE))
  expect_identical(impl$.branch_break_top_frac(opts, none, 20, height_in = 3), 0)
  # Bigger branch-label type needs more room clear of the row above it.
  bigger <- within(opts, branch_size <- 8)
  expect_gt(
    impl$.branch_break_top_frac(bigger, tree_data, 20, height_in = 3),
    impl$.branch_break_top_frac(opts, tree_data, 20, height_in = 3)
  )
})

test_that("the last axis number gets the width it hangs in", {
  # pretty() can put the last tick on the tree's own depth, and the number is
  # centred on its tick - so half of "30" was drawn past the panel's right
  # edge and cut down its middle.
  opts <- .annot_opts(20)
  opts$axis_show <- TRUE
  opts$tiplab_show <- FALSE
  md <- data.frame(isolate = c("a", "b"), label = c("a", "b"))
  tree_data <- data.frame(x = c(0, 30), isTip = c(FALSE, TRUE))
  fit <- impl$.tiplab_xlim(opts, md, tree_data, 30)
  # The overhang, converted back to inches, covers the half-number it is for.
  units_per_in <- fit$limit / (5.5 - impl$PLOT_MARGIN_IN)
  expect_gt((fit$limit - 30) / units_per_in, impl$.axis_edge_in(opts, 30))
  # Bigger type hangs further right.
  bigger <- within(opts, text_scale <- 2)
  expect_gt(impl$.tiplab_xlim(bigger, md, tree_data, 30)$limit, fit$limit)
  # It is a floor on the reserve the labels already take, not an addition to
  # it: a tree with labels keeps far more room than a two-digit number needs.
  labelled <- within(opts, tiplab_show <- TRUE)
  wide <- impl$.tiplab_xlim(labelled, md, tree_data, 30)
  expect_identical(
    wide$limit,
    impl$.tiplab_xlim(within(labelled, axis_show <- FALSE), md, tree_data, 30)$limit
  )
})

test_that("a bare tree still reserves the room its axis needs", {
  # No annotations at all used to mean no y scale of our own, and ggtree's
  # default 5% never held a line of type.
  f <- .annot_fixture(20)
  opts <- .annot_opts(20)
  opts$axis_show <- TRUE
  b <- suppressWarnings(suppressMessages(
    ggplot2::ggplot_build(.built_tree(f$tree, f$meta, opts))
  ))
  y <- b$layout$panel_params[[1]]$y.range
  # The axis line sits at y = -1 with its ticks and numbers under it; the range
  # has to reach past the lot.
  expect_lt(y[[1]], -1 - impl$AXIS_TICK_LEN - impl$AXIS_LABEL_GAP)
})

test_that("the key budget shrinks as guides compete for the height", {
  # Four variables mapped on a squat tree get four keys each rather than nine
  # each off the bottom of the canvas.
  layers <- lapply(1:4, function(i) {
    list(field = paste0("v", i), title = paste("V", i), n_levels = 40L)
  })
  squat <- tree_plot$tree_legend_max_rows(layers, list(), 10, 2.5)
  tall <- tree_plot$tree_legend_max_rows(layers[1], list(), 10, 12)

  expect_identical(tree_plot$tree_legend_max_keys(squat), 4L)
  expect_identical(tree_plot$tree_legend_max_keys(tall), tree_plot$LEGEND_MAX_KEYS)
  expect_identical(
    .real_keys(tree_plot$tree_legend_breaks(
      sprintf("p%02d", 1:40),
      NULL,
      tree_plot$tree_legend_max_keys(squat)
    )),
    4L
  )
})

test_that("a capped guide still gets a scale, and only its keys are budgeted", {
  # The guide is drawn either way now — what changes is how many rows it has,
  # and so how much canvas it needs.
  many <- sprintf("p%03d", seq_len(tree_plot$LEGEND_MAX_KEYS + 40L))
  sc <- impl$tree_scale(many, "Set1", "fill", "Patient Id")

  expect_s3_class(sc$guide, "Guide")
  expect_identical(length(setdiff(sc$breaks, gap)), tree_plot$LEGEND_MAX_KEYS)
  expect_match(sc$name, "9 of 49 shown", fixed = TRUE)

  md <- data.frame(
    isolate = sprintf("i%03d", 1:60),
    patient = sprintf("patient-%03d", 1:60),
    stringsAsFactors = FALSE
  )
  over <- list(list(
    field = "patient", title = "Patient Id",
    n_levels = tree_plot$LEGEND_MAX_KEYS + 40L
  ))
  under <- list(list(
    field = "patient", title = "Patient Id",
    n_levels = tree_plot$LEGEND_MAX_KEYS
  ))

  # Both need room, and the long one needs no more than the short one: it is
  # sized from the keys it lists, not from the values it has.
  expect_equal(
    tree_plot$tree_legend_width_in(over, md, 9, 5.5),
    tree_plot$tree_legend_width_in(under, md, 9, 5.5)
  )
})

# --- The circular layout ------------------------------------------------------

# modifyList() is deliberately not used here: it recurses into list-valued
# entries and keeps only the *named* ones, which silently empties a heatmap or
# layer list built from unnamed records.
.circ_opts <- function(tiplab_size = 1.4, layers = list(), heatmaps = list(),
                       layout = "circular") {
  list(
    layout = layout, tiplab_show = TRUE, tiplab = "isolate",
    tiplab_size = tiplab_size, width_in = 5.5, rootedge_show = FALSE,
    layers = layers, heatmaps = heatmaps
  )
}

test_that("a radial image is the disc, not the square it is drawn in", {
  # The reported fault: a circular figure came out with a tenth of its height
  # in blank ring above the drawing and another tenth below, and the reader
  # cropped it off by hand after export.
  circ <- .circ_opts()
  linear <- .circ_opts(layout = "rectangular")
  panel <- 6.29

  expect_equal(tree_plot$tree_image_height_in(linear, panel), panel)
  expect_lt(tree_plot$tree_image_height_in(circ, panel), panel)
  # The disc itself, which CoordPolar draws across four fifths of the panel,
  # plus the ordinary margin either side of it.
  expect_equal(
    tree_plot$tree_image_height_in(circ, panel),
    panel * impl$COORD_POLAR_FRAC + impl$PLOT_MARGIN_IN
  )
})

test_that("the panel overhangs a radial image by exactly the blank ring", {
  # The other half of the same arrangement: the image is smaller than the panel
  # the disc needs, so the margin goes negative and the panel hangs over the
  # edges. What leaves the page is ring — the drawing is bounded by the disc.
  panel <- 6.29
  circ <- tree_plot$tree_plot_margin_in(.circ_opts(), panel)
  linear <- tree_plot$tree_plot_margin_in(.circ_opts(layout = "rectangular"), panel)

  expect_true(all(linear > 0))
  expect_equal(length(unique(linear)), 1L)
  expect_true(all(circ < 0))
  expect_equal(
    tree_plot$tree_image_height_in(.circ_opts(), panel) - 2 * circ[[1]],
    panel
  )
})

test_that("a radial image keeps its right margin for the guide box", {
  # A negative margin there does not crop the ring, it pushes the guide box
  # that many inches past the edge of the paper — which cropped the keys off.
  bare <- .circ_opts()
  guided <- .circ_opts(layers = list(.tile_layer("L1", "ward", "Set1")))
  panel <- 6.29

  expect_lt(tree_plot$tree_plot_margin_in(bare, panel)[[2]], 0)
  expect_gt(tree_plot$tree_plot_margin_in(guided, panel)[[2]], 0)
  # So a guided figure is that much wider than the disc, and a bare one is
  # square on it.
  expect_equal(
    tree_plot$tree_image_width_in(bare, panel),
    tree_plot$tree_image_height_in(bare, panel)
  )
  expect_gt(
    tree_plot$tree_image_width_in(guided, panel, 1.2),
    tree_plot$tree_image_height_in(guided, panel) + 1.2
  )
})

test_that("a radial axis is fitted tight to what it draws", {
  # Its x axis is a radius, so ggplot2's default expansion is not a margin at
  # the ends: the lower one punches a hole through the middle of the disc and
  # pushes every ring outward, and the drawing loses the outermost twentieth of
  # its radius to blank paper.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layout <- "circular"
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  p <- .built_tree(f$tree, f$meta, opts)
  rng <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$r.range
  limit <- impl$.tiplab_xlim(
    opts, f$meta, p$data, max(p$data$x[p$data$isTip]),
    tree_plot$annotation_total(opts)
  )$limit

  # The root is the centre of the disc, not a ring a twentieth of the way out.
  expect_equal(rng[[1]], 0)
  # And the outermost ring still has somewhere to be drawn.
  expect_gte(rng[[2]], limit)

  # A linear tree keeps its left-hand expansion: there the axis is a width, and
  # its lower end is a margin holding the root off the panel edge.
  flat <- opts
  flat$layout <- "rectangular"
  q <- .built_tree(f$tree, f$meta, flat)
  expect_lt(ggplot2::ggplot_build(q)$layout$panel_params[[1]]$x.range[[1]], 0)
})

test_that("a circular tree measures itself against its radius", {
  # Its x axis is a radius, and ggplot's CoordPolar draws that across
  # TREE_RADIAL_FRAC of a square panel. Measuring against the panel instead is
  # how the fit sized type for a radius longer than the one it got.
  circ <- .circ_opts()
  linear <- .circ_opts(layout = "rectangular")

  expect_equal(tree_plot$tree_budget_in(linear), 5.5)
  expect_equal(tree_plot$tree_budget_in(circ), 5.5 * impl$TREE_RADIAL_FRAC)
  expect_equal(tree_plot$tree_axis_in(circ, 9), 9 * impl$TREE_RADIAL_FRAC)
  expect_equal(tree_plot$tree_axis_in(linear, 9), 9)
})

test_that("the circular fit and the label reserve agree with each other", {
  # The invariant the layout stands on. The fit picks a type size from the
  # radius it thinks it has; the reserve keeps room for the labels that size
  # produces. Solved against different radii, the labels came out longer than
  # the room kept for them and were clipped mid-word.
  for (n in c(20, 60, 200)) {
    for (chars in c(10, 36)) {
      md <- data.frame(
        isolate = strrep("A", chars),
        stringsAsFactors = FALSE
      )
      fit <- tree_plot$tree_auto_layout(
        n, width_in = 5.5, layout = "circular", label_chars = chars
      )
      opts <- .circ_opts(tiplab_size = fit$tiplab_size)

      needed <- chars * impl$TIP_CHAR_EM * fit$tiplab_size / 25.4
      reserved <- impl$.tiplab_budget_frac(opts, md) *
        tree_plot$tree_budget_in(opts)

      expect_gte(reserved, needed)
    }
  }
})

test_that("a circular tree reserves radius for its labels", {
  # It used to be skipped outright, which is why a radial tree drew its labels
  # off every edge of the canvas.
  md <- data.frame(isolate = strrep("A", 30), stringsAsFactors = FALSE)
  opts <- .circ_opts(tiplab_size = 1.4)
  max_x <- 1
  fit <- impl$.tiplab_xlim(
    opts, md, data.frame(x = c(0, max_x)), max_x,
    tree_plot$annotation_total(opts)
  )

  expect_gt(fit$reserve, 0)
  expect_gt(fit$limit, max_x)
})

test_that("a circular tree gives its rings less room than a linear one", {
  # A column's share of the picture is its width; a ring's is its area, which
  # grows with the radius it sits at. The same ceiling in both left a radial
  # tree a knot at the centre of a dartboard.
  heat <- list(list(kind = "amr", level = "gene", cols = paste0("g", 1:30)))
  circ <- .circ_opts(heatmaps = heat)
  linear <- .circ_opts(heatmaps = heat, layout = "rectangular")

  expect_lt(impl$.annotation_span_max(circ), impl$.annotation_span_max(linear))
  expect_lt(tree_plot$annotation_total(circ), tree_plot$annotation_total(linear))
})

test_that("a circular tree draws its rings past its labels", {
  # The rings used to be pinned to the tree's own edge (gheatmap offset 0 and
  # no label reserve at all), so they were drawn straight over the tip labels.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layout <- "circular"
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  p <- .built_tree(f$tree, f$meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  tile <- which(vapply(
    p$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  ))[[1]]
  lab <- which(vapply(
    p$layers, function(l) grepl("TextGGtree", class(l$geom)[1]), logical(1)
  ))[[1]]

  # Every tile drawn, and the ring starts outside the radius the labels sit at.
  expect_identical(sum(!is.na(b$data[[tile]]$xmax)), 16L)
  expect_gt(min(b$data[[tile]]$xmin), max(b$data[[lab]]$x))
})

test_that("guides flow into columns rather than being cut off", {
  # ggplot2 stacks guides in one column and clips whatever runs past the panel.
  # A tab with a dozen mappings simply lost the last few legends off the bottom
  # of the canvas.
  many <- lapply(1:12, function(i) {
    list(field = paste0("v", i), title = paste("Var", i), n_levels = 8L)
  })

  # Tall enough for all of them: one column.
  expect_identical(tree_plot$tree_legend_cols(many, list(), 9, 40), 1L)
  # Short: they have to flow sideways instead.
  expect_gt(tree_plot$tree_legend_cols(many, list(), 9, 6), 1L)
  # And never wider than the ceiling, whatever is thrown at it.
  expect_lte(
    tree_plot$tree_legend_cols(many, list(), 9, 1),
    impl$LEGEND_MAX_COLS
  )
  # Nothing to draw, nothing to flow.
  expect_identical(tree_plot$tree_legend_cols(list(), list(), 9, 6), 1L)

  # The canvas is widened for every column the box flows into.
  md <- data.frame(
    isolate = sprintf("i%02d", 1:12),
    stringsAsFactors = FALSE
  )
  for (i in 1:12) md[[paste0("v", i)]] <- rep(letters[1:8], length.out = 12)
  tall <- tree_plot$tree_legend_width_in(many, md, 9, 5.5, list(), 40)
  short <- tree_plot$tree_legend_width_in(many, md, 9, 5.5, list(), 6)
  expect_gt(short, tall)
})

test_that("a capped guide counts as the rows it will actually draw", {
  # 150 values is the keys it was budgeted plus the counting line and the blank
  # key, not 150 — the whole point of capping the keys.
  huge <- list(list(field = "v", title = "Patient Id", n_levels = 150L))
  plan <- tree_plot$tree_legend_plan(huge)

  expect_lte(plan$keys[[1]], impl$LEGEND_FULL_MAX)
  expect_identical(plan$rows, as.integer(plan$keys[[1]] + 4L))
})

# --- Opening the circle -------------------------------------------------------

test_that("a radial tree opens far enough for its ring headers", {
  # With no wedge, ggtree draws every ring's header at one angle, on top of the
  # others — which is what a circular tree with a strip and a heatmap looked
  # like. The wedge has to fit the longest header as an arc at its own ring's
  # radius, and an inner ring is the tight one.
  md <- data.frame(isolate = strrep("A", 20), stringsAsFactors = FALSE)
  bare <- .circ_opts()
  expect_identical(tree_plot$tree_open_angle(bare, md), 0)

  tiled <- .circ_opts(layers = list(list(
    aesthetic = "tile", field = "v", title = "Collection Date"
  )))
  expect_gt(tree_plot$tree_open_angle(tiled, md), 0)

  # A longer header needs more of the circle than a short one on the same ring.
  short <- .circ_opts(layers = list(list(
    aesthetic = "tile", field = "v", title = "Ward"
  )))
  expect_gt(
    tree_plot$tree_open_angle(tiled, md),
    tree_plot$tree_open_angle(short, md)
  )

  # Never past the ceiling, whatever it is asked to fit.
  silly <- .circ_opts(layers = list(list(
    aesthetic = "tile", field = "v", title = strrep("x", 400)
  )))
  expect_lte(tree_plot$tree_open_angle(silly, md), impl$OPEN_ANGLE_MAX)

  # A linear tree has no circle to open.
  flat <- .circ_opts(layout = "rectangular", layers = tiled$layers)
  expect_identical(tree_plot$tree_open_angle(flat, md), 0)
})

test_that("a wider wedge takes more of the circle", {
  # ggtree opens the circle by widening the angular axis past the tip count and
  # mapping the whole of it onto 360 degrees — so the wedge is visible as how
  # much of that axis the tips do *not* occupy.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layout <- "circular"
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  theta <- function(angle) {
    o <- opts
    o$open_angle <- angle
    p <- .built_tree(f$tree, f$meta, o)
    b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
    diff(b$layout$panel_params[[1]]$theta.range)
  }
  expect_gt(theta(60), theta(15))
})

# --- The inward layout --------------------------------------------------------

test_that("an inward tree keeps a clear core so its labels stop converging", {
  # Inward labels run from their tips *toward* the centre, so they close on
  # each other as they go: left to reach the middle they meet at a point. The
  # fit solves their spacing at INWARD_CORE_FRAC of the radius, which is where
  # they stop.
  for (n in c(20, 90, 300)) {
    fit <- tree_plot$tree_auto_layout(
      n, width_in = 5.5, layout = "inward", label_chars = 30
    )
    expect_equal(fit$aspect, 1)
    expect_gt(fit$tiplab_size, 0)
  }
  # Room per label is an arc at a fixed radius, so it falls with the tip count.
  sizes <- vapply(
    c(20, 90, 300),
    function(n) {
      tree_plot$tree_auto_layout(
        n, width_in = 5.5, layout = "inward", label_chars = 30
      )$tiplab_size
    },
    numeric(1)
  )
  expect_true(all(diff(sizes) <= 0))
})

test_that("an inward tree maps onto its tips rather than into rings", {
  # The space past an inward tree's tips is the middle of the disc, where the
  # arc a ring is drawn along shrinks to nothing — a ring there comes out as a
  # filled circle with its labels converging to a point.
  bare <- .circ_opts(layout = "inward")
  tiled <- .circ_opts(
    layout = "inward",
    layers = list(list(aesthetic = "tile", field = "v", title = "Ward")),
    heatmaps = list(list(kind = "amr", cols = paste0("g", 1:5)))
  )

  expect_false(tree_plot$tree_annotations_drawn(tiled))
  expect_true(tree_plot$tree_annotations_drawn(.circ_opts()))
  # So they reserve nothing, and the tree keeps the whole radius.
  expect_identical(tree_plot$annotation_total(tiled), 0)
  expect_identical(
    tree_plot$annotation_total(tiled),
    tree_plot$annotation_total(bare)
  )
})

test_that("an inward tree draws a tree, not a blot", {
  # Its radius is a build argument, and it was being set twice — once through
  # ggtree and again as a scale limit, which clipped the reversed axis instead
  # of extending it. Every tip has to survive that.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layout <- "inward"
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  p <- .built_tree(f$tree, f$meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  # ggtree splits the tip labels across two layers, one per half of the circle,
  # so the count is their sum.
  tips <- which(vapply(
    p$layers, function(l) grepl("TextGGtree", class(l$geom)[1]), logical(1)
  ))

  expect_true(length(tips) > 0)
  expect_identical(sum(vapply(tips, function(i) nrow(b$data[[i]]), 0)), 16)
  # And the tile strip is not drawn into the middle of the disc.
  expect_false(any(vapply(
    p$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  )))
})

test_that("a radial tree hangs its headers off the edge the rings end at", {
  # The wedge has two edges. The rings stop against the leading one — a
  # straight radial cut a header can be aligned to — while the other is open
  # space, where a header floats with nothing to line up with.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  header_y <- function(layout) {
    o <- opts
    o$layout <- layout
    p <- .built_tree(f$tree, f$meta, o)
    b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
    txt <- which(vapply(
      p$layers,
      function(l) identical(class(l$geom)[1], "GeomText"),
      logical(1)
    ))
    b$data[[txt[[1]]]]$y
  }

  # Linear: above the last tip, where the strip ends.
  expect_gt(header_y("rectangular"), 16)
  # Radial: below the first, against the other side of the same opening.
  expect_lt(header_y("circular"), 1)
})

test_that("strip and matrix headers share a baseline, clear of the columns", {
  # gheatmap anchors its column names at `max(y) + 1` and nudges from there,
  # while a strip's header is placed at an absolute y — so the two sat a full
  # tip row apart. And both were anchored at the tip rather than past the
  # column's edge, which put every header inside its own top tile.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))
  # Drawn from the metadata columns, so the panel needs no call matrix to
  # exist — what is under test is where its column names land, not what they
  # say.
  opts$heatmaps <- list(list(
    kind = "amr", level = "class",
    cols = c("amr_Beta-lactam", "amr_Colistin"),
    palette = "Reds", title = "AMR classes"
  ))

  for (layout in c("rectangular", "circular")) {
    o <- opts
    o$layout <- layout
    p <- .built_tree(f$tree, f$meta, o)
    b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
    cls <- vapply(p$layers, function(l) class(l$geom)[1], character(1))

    heads <- unlist(lapply(
      which(cls == "GeomText"),
      function(i) unique(b$data[[i]]$y)
    ))
    tiles <- which(grepl("Tile", cls))
    edges <- unlist(lapply(
      tiles,
      function(i) c(b$data[[i]]$ymin, b$data[[i]]$ymax)
    ))

    # The class band sits under the tree, so only the headers above the
    # columns are in question here.
    heads <- if (identical(layout, "circular")) {
      heads[heads < min(edges, na.rm = TRUE)]
    } else {
      heads[heads > max(edges, na.rm = TRUE)]
    }

    expect_gt(length(heads), 1)
    # One baseline for both kinds ...
    expect_identical(length(unique(round(heads, 6))), 1L)
    # ... and it clears the columns rather than sitting inside them.
    gap <- if (identical(layout, "circular")) {
      min(edges, na.rm = TRUE) - heads[[1]]
    } else {
      heads[[1]] - max(edges, na.rm = TRUE)
    }
    expect_equal(gap, impl$TILE_HEADER_GAP, tolerance = 1e-6)
  }
})

# --- Exporting at another size ------------------------------------------------

test_that("the design scales with the page instead of being stretched", {
  # A finished ggplot cannot be rescaled: its type is in millimetres and the
  # reserves beside it are fractions, so printing the preview at another width
  # moves one and not the other. Exported small, the tip labels ran into the
  # annotation; exported large, they shrank into a gutter of dead space.
  md <- data.frame(isolate = strrep("A", 36), stringsAsFactors = FALSE)
  opts <- list(
    layout = "rectangular", tiplab_show = TRUE, tiplab = "isolate",
    tiplab_size = 2.3, branch_size = 3, tippoint_size = 3, legend_size = 9,
    width_in = 5.5, rootedge_show = FALSE,
    layers = list(list(aesthetic = "tile", field = "v", title = "Ward")),
    heatmaps = list(list(kind = "amr", cols = paste0("g", 1:8)))
  )

  for (k in c(0.6, 1.45, 2.32)) {
    big <- tree_plot$scale_tree_opts(opts, k)

    # Every physical length multiplied through ...
    expect_equal(big$width_in, opts$width_in * k)
    expect_equal(big$tiplab_size, opts$tiplab_size * k)
    expect_equal(big$legend_size, opts$legend_size * k)

    # ... and so every *fraction* left exactly where it was, which is what
    # makes the two figures similar rather than merely different sizes.
    expect_equal(
      impl$.tiplab_budget_frac(big, md),
      impl$.tiplab_budget_frac(opts, md)
    )
    expect_equal(
      tree_plot$annotation_total(big),
      tree_plot$annotation_total(opts)
    )
    # An annotation column keeps its share of the tree, and gains its inches.
    small_w <- tree_plot$tree_annotation_width(
      tree_plot$resolve_annotation_widths(opts, md)
    )
    big_w <- tree_plot$tree_annotation_width(
      tree_plot$resolve_annotation_widths(big, md)
    )
    expect_equal(big_w, small_w)
    expect_equal(impl$.tile_col_in(big), impl$.tile_col_in(opts) * k)
  }

  # A nonsense factor changes nothing rather than producing a nonsense plot.
  expect_identical(tree_plot$scale_tree_opts(opts, NA), opts)
  expect_identical(tree_plot$scale_tree_opts(opts, 0), opts)
})

test_that("a scaled build draws the same figure, larger", {
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))

  extent <- function(o) {
    p <- .built_tree(f$tree, f$meta, o)
    b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
    tile <- which(vapply(
      p$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
    ))[[1]]
    rng <- b$layout$panel_params[[1]]$x.range
    # Where the strip sits along the axis, as a fraction of it.
    (range(b$data[[tile]]$xmin, b$data[[tile]]$xmax) - rng[[1]]) / diff(rng)
  }

  expect_equal(
    extent(tree_plot$scale_tree_opts(opts, 2)),
    extent(opts),
    tolerance = 1e-6
  )
})

# --- Drawing many branches on one page ----------------------------------------

test_that("a negative branch length is drawn as zero, not backwards", {
  # Neighbour-joining estimates branch lengths independently of the topology,
  # so a few come out negative. Drawn literally they run backwards along their
  # own radius, and the crossing, doubled-back segments are what made a radial
  # NJ tree look broken.
  set.seed(31)
  tree <- ape::rtree(12)
  tree$tip.label <- sprintf("iso%02d", 1:12)
  tree$edge.length[c(2, 5)] <- c(-0.4, -0.01)
  meta <- data.frame(isolate = tree$tip.label, stringsAsFactors = FALSE)

  p <- .built_tree(tree, meta, .annot_opts())
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  # inherits, not an exact class name: ggtree 4 draws the branches with
  # ggiraph's GeomInteractiveSegment, which extends GeomSegment.
  seg <- which(vapply(
    p$layers, function(l) inherits(l$geom, "GeomSegment"), logical(1)
  ))[[1]]

  # Nothing is drawn to the left of the root.
  expect_gte(min(b$data[[seg]]$x, na.rm = TRUE), 0)
  expect_gte(min(b$data[[seg]]$xend, na.rm = TRUE), 0)
})

test_that("the branch stroke thins as the branches multiply", {
  # A tree has as many branches as tips and they all share one page, so past a
  # few dozen the stroke has to come down with them or the drawing fills in.
  widths <- vapply(
    c(20, 150, 500),
    function(n) {
      tree_plot$tree_auto_layout(n, 5.5, "circular", 20)$branch_width
    },
    numeric(1)
  )
  expect_true(all(diff(widths) < 0))
  expect_gte(min(widths), impl$BRANCH_WIDTH_MIN)
  expect_lte(max(widths), impl$BRANCH_WIDTH)
})

test_that("a built tree draws its branches at the fitted stroke, not the default", {
  # The fit thins the stroke with the tip count, but the view has no control
  # to carry that onto `opts`, so the builder applies it itself. Left to the
  # flat default a few hundred branches fill in solid, which is what a circle
  # of a thousand tips drew.
  f <- .annot_fixture(400)
  opts <- .annot_opts(400)
  opts$tiplab_show <- FALSE
  p <- .built_tree(f$tree, f$meta, opts)
  seg <- which(vapply(
    p$layers, function(l) inherits(l$geom, "GeomSegment"), logical(1)
  ))
  drawn <- unique(unlist(lapply(
    seg, function(i) p$layers[[i]]$aes_params$linewidth
  )))
  expect_true(length(drawn) > 0)
  expect_true(all(drawn < impl$BRANCH_WIDTH))
  expect_equal(max(drawn), tree_plot$tree_branch_width(400))
})

test_that("the leader lines are drawn at the tree's own stroke, never heavier", {
  # ggtree's own default is a flat 0.5 whatever the tree holds. The branches
  # come down with the tip count (`tree_branch_width()`), so at a few hundred
  # tips the one part of the drawing that was not fitted to the tip count was
  # the part there is most of: the leaders read as the drawing and the tree as
  # a sketch under it.
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "viridis"))
  for (n in c(20, 300, 900)) {
    o <- opts
    o$branch_width <- tree_plot$tree_auto_layout(n, 5.5)$branch_width
    lay <- impl$tree_tiplab_layer(o, .annot_fixture()$meta)
    expect_lte(lay$linesize, o$branch_width)
  }
  # And it scales with the figure, like every other physical length here.
  o <- opts
  o$branch_width <- 0.4
  plain <- impl$tree_tiplab_layer(o, .annot_fixture()$meta)$linesize
  o$scale <- 2
  expect_equal(
    impl$tree_tiplab_layer(o, .annot_fixture()$meta)$linesize,
    plain * 2
  )
})

test_that("leader lines come off once the rows are tighter than their dots", {
  # A dotted line's dots are as wide across as the line is thick and about three
  # times that apart along it, and no two neighbouring rows are in phase, so
  # below about a millimetre of pitch the whole band fills in: bars across a
  # linear tree, and — the same band wrapped round a circle — the rings a
  # thousand tips drew on a radial one.
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "viridis"))

  opts$row_mm <- impl$LEADER_MIN_PITCH_MM * 1.5
  expect_true(impl$.leaders_drawn(opts))
  opts$row_mm <- impl$LEADER_MIN_PITCH_MM / 2
  expect_false(impl$.leaders_drawn(opts))

  # The threshold is a physical length, so it moves with the figure: the same
  # drawing at twice the size has twice the pitch and is no more crowded.
  opts$scale <- 2
  opts$row_mm <- impl$LEADER_MIN_PITCH_MM * 1.5
  expect_false(impl$.leaders_drawn(opts))
  opts$row_mm <- impl$LEADER_MIN_PITCH_MM * 3
  expect_true(impl$.leaders_drawn(opts))

  # A pitch nobody has measured is not a reason to drop them.
  opts$scale <- 1
  opts$row_mm <- NULL
  expect_true(impl$.leaders_drawn(opts))
})

test_that("leader lines survive the labels being switched off", {
  # They are what makes a tree with ragged tip depths readable without labels:
  # the eye has to carry a row across an empty band to whatever is annotated
  # beside it. The inward layout drops them because there every line converges
  # on the root and they blot it out.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$tiplab_show <- FALSE
  opts$layers <- list(.tile_layer("L1", "ward", "viridis"))

  tiplab_layers <- function(layout, o = opts) {
    o$layout <- layout
    p <- .built_tree(f$tree, f$meta, o)
    sum(vapply(
      p$layers,
      function(l) grepl("TextGGtree", class(l$geom)[1]),
      logical(1)
    ))
  }
  expect_gt(tiplab_layers("rectangular"), 0)
  expect_gt(tiplab_layers("circular"), 0)
  expect_identical(tiplab_layers("inward"), 0L)

  # ...but only where there is something to lead to. With no labels and nothing
  # set beside the tree they lead nowhere, and a thousand of them drew as bars
  # across a linear tree and as rings on a radial one.
  bare <- opts
  bare$layers <- list()
  expect_identical(tiplab_layers("rectangular", bare), 0L)
  expect_identical(tiplab_layers("circular", bare), 0L)
})

# --- Following the aspect the user chose --------------------------------------

test_that("the header reserve grows when the rows get shorter", {
  # HEADER_CHAR_ROWS counts rows at the pitch the fit aims for. The aspect is
  # the user's to change, and a squatter plot has shorter rows — so the same
  # column name needs more of them. Measured against the nominal pitch, they
  # were clipped off the top the moment the aspect came down.
  opts <- list(
    layout = "rectangular", tiplab_show = TRUE, tiplab = "isolate",
    tiplab_size = 3, width_in = 5.5, layers = list(),
    heatmaps = list(list(
      kind = "amr", level = "gene", cols = paste0("g", 1:10),
      labels = rep("Amikacin/Kanamycin/Tobramycin", 10)
    ))
  )
  tall <- tree_plot$heatmap_header_frac(opts, 40, 1, 3, 5.5, 12)
  squat <- tree_plot$heatmap_header_frac(opts, 40, 1, 3, 5.5, 4)

  expect_gt(squat, tall)
})

test_that("a guide wraps its own keys rather than the box going sideways", {
  # Thrown sideways, the box spent the whole width on one row of guides and
  # looked worse than the clipping it was avoiding. Each guide wraps instead.
  many <- lapply(1:6, function(i) {
    list(field = paste0("v", i), title = paste("Var", i), n_levels = 9L)
  })

  tall <- tree_plot$tree_legend_max_rows(many, list(), 9, 40)
  squat <- tree_plot$tree_legend_max_rows(many, list(), 9, 5)

  # A short page gives each guide fewer rows, so its keys wrap into more
  # columns and the stack still fits.
  expect_lt(squat, tall)
  expect_gte(squat, 3L)
  expect_gt(tree_plot$tree_legend_ncol(9L, squat), 1L)
  expect_identical(tree_plot$tree_legend_ncol(9L, tall), 1L)
})

test_that("the distance axis is sized for a page, not for a tip row", {
  # It is a single row at the foot of the plot, so unlike a tip label it is not
  # competing with n-1 others for the height. Taking its size from the fitted
  # branch size shrank it to a smear on a tree of a few hundred tips.
  opts <- .annot_opts()
  opts$axis_show <- TRUE

  axis_size <- function(branch) {
    o <- opts
    o$branch_size <- branch
    layers <- impl$tree_axis_layer(o, 1, -1)
    sizes <- vapply(
      layers,
      function(l) l$aes_params$size %||% NA_real_,
      numeric(1)
    )
    sizes[!is.na(sizes)]
  }
  expect_identical(axis_size(0.6), axis_size(4))
})

# --- One control over every piece of type ------------------------------------

# A tree with something of every kind of type on it: tip labels, branch
# numbers, a distance axis, a scale bar, an annotation strip with a header and
# a legend beside it.
.type_fixture <- function(n = 16) {
  fx <- .annot_fixture(n)
  opts <- .annot_opts(n)
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))
  opts$branch_show <- TRUE
  opts$axis_show <- TRUE
  opts$treescale_show <- TRUE
  list(tree = fx$tree, meta = fx$meta, opts = opts)
}

# Every `size` a built plot's layers were given, in layer order.
.layer_sizes <- function(p) {
  sizes <- vapply(
    p$layers,
    function(l) l$aes_params$size %||% NA_real_,
    numeric(1)
  )
  sizes[!is.na(sizes)]
}

test_that("the text scale moves every kind of type and nothing else", {
  fx <- .type_fixture()
  small <- fx$opts
  small$text_scale <- 0.8
  large <- fx$opts
  large$text_scale <- 1.6

  # Type sizes: the tip labels, the branch numbers, the axis and the legend.
  expect_gt(impl$.tiplab_size(large, fx$meta), impl$.tiplab_size(small, fx$meta))
  expect_gt(impl$.branch_size(large), impl$.branch_size(small))
  expect_gt(tree_plot$tree_legend_size(large), tree_plot$tree_legend_size(small))
  expect_gt(
    impl$tree_axis_layer(large, 1, -1)[[3]]$aes_params$size,
    impl$tree_axis_layer(small, 1, -1)[[3]]$aes_params$size
  )

  # Geometry: an annotation column, a key square and a branch stroke are the
  # layout the type has to fit inside, so they do not move with it - except
  # where `tree_column_gain()` widens the columns for it (G1, tested below).
  expect_identical(impl$.heat_col_in(large), impl$.heat_col_in(small))
  expect_identical(impl$.tile_col_in(large), impl$.tile_col_in(small))
  expect_identical(impl$.scale_of(large), impl$.scale_of(small))
})

test_that("the text scale is bounded at both ends", {
  # Outside the range the control offers, and for anything that is not a
  # number at all, the plot falls back to its own fitted size rather than to
  # whatever arithmetic a bad value would produce.
  expect_equal(impl$.text_of(list(text_scale = 99)), viz_fit$TEXT_SCALE_MAX)
  expect_equal(impl$.text_of(list(text_scale = 0.01)), viz_fit$TEXT_SCALE_MIN)
  for (bad in list(NULL, NA, "big", c(1, 2), -1, Inf)) {
    expect_equal(
      impl$.text_of(list(text_scale = bad)),
      tree_plot$TEXT_SCALE_DEFAULT
    )
  }
})

test_that("type grows into the room it has and no further", {
  # "As big as possible": the reader can ask for more and gets it until the
  # label fills its slot, and asking for more again changes nothing.
  at <- function(fx, k) {
    o <- fx$opts
    o$text_scale <- k
    impl$.tiplab_size(o, fx$meta)
  }
  roomy <- .type_fixture(16)
  expect_gt(at(roomy, 1.2), at(roomy, 1))

  # Sixteen isolate names on a square panel have room to spare; forty do not,
  # and there the control runs out of effect rather than running the labels
  # into each other.
  tight <- .type_fixture(40)
  room <- impl$.tiplab_room(tight$opts, tight$meta)
  expect_lte(at(tight, 2), room + impl$TIPLAB_ROOM_SLACK_MM + 1e-9)
  expect_equal(at(tight, 2), at(tight, 1.9))
})

test_that("type shrinks to what can be read and no further", {
  # "As small as necessary": the floor is a floor, not a suggestion — a tree
  # with room to spare does not get illegible labels because the control was
  # wound down.
  fx <- .type_fixture(16)
  at <- function(k) {
    o <- fx$opts
    o$text_scale <- k
    impl$.tiplab_size(o, fx$meta)
  }
  expect_gte(at(viz_fit$TEXT_SCALE_MIN), impl$TIP_SIZE_FLOOR)
  expect_lt(at(viz_fit$TEXT_SCALE_MIN), at(1))
})

test_that("labels the rows cannot hold legibly are not drawn at all", {
  # The one way an element disappears: no size satisfies both rules, because
  # the room itself is under the floor.
  fx <- .type_fixture(16)
  crowded <- fx$opts
  crowded$aspect <- 0.05
  expect_false(tree_plot$tree_tiplab_drawn(crowded, fx$meta))
  expect_true(tree_plot$tree_tiplab_drawn(fx$opts, fx$meta))

  # And the reserve beside the tree goes with them, rather than holding a band
  # of empty page for labels that are not there.
  expect_lt(impl$.tiplab_frac(crowded, fx$meta), 0.01)
})

test_that("no tip label is set larger than the row the plot really draws", {
  # The rows are not `height / n_tip`: a heatmap's column names stand in a band
  # that is *taken out of* the height, so thirty names fitted to the nominal
  # pitch printed as one black bar. Measured off the finished plot's own y
  # range rather than off the engine's estimate of it.
  fx <- .annot_fixture(24)
  opts <- .annot_opts(24)
  opts$axis_show <- TRUE
  opts$heatmaps <- list(list(
    id = "H1", kind = "amr", level = "amr", title = "Resistance",
    cols = c("amr_Beta-lactam", "amr_Colistin", "amr_Quinolone"),
    show_gene_names = TRUE, show_class_names = FALSE,
    show_element_type = FALSE, cluster = FALSE, dend_depth = 0
  ))
  for (ts in c(0.6, 1, 1.5, 2)) {
    o <- opts
    o$text_scale <- ts
    o$aspect <- tree_plot$tree_fitted_aspect(0.5, o, 24)
    p <- .built_tree(fx$tree, fx$meta, o)
    b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
    pitch <- 25.4 * (o$width_in * o$aspect) /
      diff(b$layout$panel_params[[1]]$y.range)
    # ggtree's own text geom, which is what `geom_tiplab()` builds — not the
    # branch numbers or the column headers, which answer to their own room.
    tiplab <- Filter(
      function(l) grepl("GGtree", class(l$geom)[[1]], fixed = TRUE),
      p$layers
    )
    expect_gt(length(tiplab), 0L)
    for (l in tiplab) {
      expect_lte(l$aes_params$size %||% 0, pitch, label = paste("ts", ts))
    }
  }
})

test_that("a column too narrow for a legible name carries none", {
  # Clamped up to the floor and drawn anyway, thirty gene names over a
  # thirty-column matrix are a smear rather than a set of labels.
  wide <- tree_plot$tree_header_size(1, 4, 5.5)
  narrow <- tree_plot$tree_header_size(1, 400, 5.5)

  expect_true(tree_plot$tree_header_drawn(wide))
  expect_false(tree_plot$tree_header_drawn(narrow))
  # Returned below the floor rather than clamped up to it, which is what makes
  # the two cases distinguishable at all.
  expect_lt(narrow, wide)
})

test_that("a header grows with the text scale until it fills its column", {
  size <- function(text) tree_plot$tree_header_size(1, 10, 5.5, 1, text)
  expect_gt(size(1.5), size(1))
  # HEADER_FILL of the column is the ceiling: past it neighbouring names touch.
  expect_lte(size(4), 25.4 * 5.5 / 10 * impl$HEADER_FILL + 1e-9)
})

test_that("the guide box is cut back to the height it has beside the tree", {
  # ggplot2 draws the box at whatever its contents need and lets it run off the
  # bottom; `legend.box = "vertical"` means one column and there is no wrapping
  # to fall back on. Size is the only lever left.
  opts <- .annot_opts(20)
  opts$layers <- lapply(1:3, function(i) {
    list(field = paste0("v", i), title = paste("Variable", i), n_levels = 6L)
  })
  opts$legend_size <- 10
  opts$text_scale <- 2

  asked <- tree_plot$tree_legend_size(opts)
  fitted <- tree_plot$tree_legend_size(opts, height_in = 3)
  expect_lt(fitted, asked)
  # Never past a journal's own floor, whatever it would take to fit.
  expect_gte(tree_plot$tree_legend_size(opts, height_in = 0.2), tree_plot$MIN_PRINT_PT)
  # A plot with room to spare gets the size it asked for.
  expect_equal(tree_plot$tree_legend_size(opts, height_in = 40), asked)
})

test_that("the aspect fit grows for the band a heatmap's names stand in", {
  # `tree_auto_layout()` is handed a tip count and a width and knows nothing of
  # what is drawn beside the tree, so twelve isolates under a matrix of long
  # gene names came out with three quarters of a millimetre per row.
  bare <- .annot_opts(12)
  with_heat <- bare
  with_heat$heatmaps <- list(list(
    id = "H1", kind = "amr", level = "gene", title = "Resistance genes",
    cols = paste0("g", 1:20),
    labels = rep("aac(6')-Ie/aph(2'')-Ia", 20),
    classes = rep("Beta-lactam", 20),
    show_gene_names = TRUE, show_class_names = TRUE,
    show_element_type = TRUE, element_pos = "top",
    cluster = FALSE, dend_depth = 0
  ))

  expect_equal(tree_plot$tree_band_in(bare, 12), 0)
  expect_gt(tree_plot$tree_band_in(with_heat, 12), 1)
  expect_equal(tree_plot$tree_fitted_aspect(0.5, bare, 12), 0.5)
  expect_gt(tree_plot$tree_fitted_aspect(0.5, with_heat, 12), 0.5)

  # A radial panel is square and its annotations are rings, which grow it in
  # both directions at once — there is nothing to correct.
  radial <- with_heat
  radial$layout <- "circular"
  expect_equal(tree_plot$tree_band_in(radial, 12), 0)
})

test_that("the room a label has and the size the fit picks are one solve", {
  # They were separate arithmetic once, and drifted: the fit measured a label
  # against the ring it wanted while the drawing measured it against the ring
  # it got, so a radial tree hid labels that fitted and drew labels that did
  # not.
  for (layout in c("rectangular", "circular", "inward")) {
    for (n in c(8, 40, 200)) {
      fit <- tree_plot$tree_auto_layout(n, 5.5, layout, 20)
      room <- tree_plot$tree_tiplab_room(n, 5.5, layout, 20, fit$aspect)
      # The fit rounds both the aspect and the size it returns to one decimal,
      # and this asks for the room at the rounded aspect — so it may land two
      # roundings above.
      expect_lte(
        fit$tiplab_size,
        max(room, impl$TIP_SIZE_MIN) + 0.1,
        label = paste(layout, n)
      )
    }
  }
})

# --- Clade highlights ---------------------------------------------------------

.clade_opts <- function(...) {
  opts <- .annot_opts()
  extra <- list(...)
  for (f in names(extra)) {
    opts[[f]] <- extra[[f]]
  }
  opts
}

# Where each geom sits in the finished plot's layer stack, by class name.
# The geom of each layer, by its base name. ggtree 4 draws through ggiraph,
# whose geoms extend the plain ones under an "Interactive" name; the tests here
# are about which geom drew a layer, not which package's variant of it.
.geom_classes <- function(p) {
  unname(sub(
    "^GeomInteractive",
    "Geom",
    vapply(p$layers, function(l) class(l$geom)[1], character(1))
  ))
}

test_that("a highlight is drawn behind the branches it groups", {
  # The reported fault: a wash over the tree hides exactly the branches it is
  # meant to point at. ggtree() has already drawn the segments into the plot
  # these layers are added to, so being first in the layer list decides
  # nothing — only geom_hilight's own `to.bottom` does.
  f <- .annot_fixture()
  opts <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = ""))
  )

  classes <- .geom_classes(.built_tree(f$tree, f$meta, opts))
  expect_lt(
    which(classes == "GeomHilightRect")[[1]],
    min(which(classes == "GeomSegment"))
  )
})

test_that("each highlight keeps its own colour", {
  f <- .annot_fixture()
  opts <- .clade_opts(clades = list(
    list(node = 20, color = "#4E79A7", label = ""),
    list(node = 25, color = "#F28E2B", label = "")
  ))

  p <- .built_tree(f$tree, f$meta, opts)
  rects <- p$layers[which(.geom_classes(p) == "GeomHilightRect")]
  fills <- unname(vapply(rects, function(l) l$aes_params$fill, character(1)))
  expect_setequal(fills, c("#4E79A7", "#F28E2B"))
})

test_that("a later highlight draws over an earlier one", {
  # Each `to.bottom` rect goes in at the bottom as it is added, so applying
  # them in list order would bury a clade nested inside one added before it.
  f <- .annot_fixture()
  opts <- .clade_opts(clades = list(
    list(node = 20, color = "#4E79A7", label = ""),
    list(node = 25, color = "#F28E2B", label = "")
  ))

  p <- .built_tree(f$tree, f$meta, opts)
  rects <- p$layers[which(.geom_classes(p) == "GeomHilightRect")]
  fills <- unname(vapply(rects, function(l) l$aes_params$fill, character(1)))
  expect_identical(fills, c("#4E79A7", "#F28E2B"))
})

test_that("an uncaptioned highlight costs the figure nothing", {
  # The wash is inside the tree's own span. Only the caption is a column.
  f <- .annot_fixture()
  bare <- .clade_opts()
  washed <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = ""))
  )

  expect_identical(
    tree_plot$tree_panel_width_in(washed, f$meta, 5.5),
    tree_plot$tree_panel_width_in(bare, f$meta, 5.5)
  )
})

test_that("the canvas grows for a caption instead of the tree paying for it", {
  # A caption is text the reader typed, so it is a physical width rather than a
  # share of the tree's span — and taking it out of the axis alone would shrink
  # every label already fitted to the axis it had.
  f <- .annot_fixture()
  bare <- .clade_opts()
  named <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = "Outbreak A"))
  )

  grown <- tree_plot$tree_panel_width_in(named, f$meta, 5.5) -
    tree_plot$tree_panel_width_in(bare, f$meta, 5.5)
  expect_equal(grown, impl$.clade_edge_in(named), tolerance = 1e-9)
  expect_gt(grown, 0)
})

test_that("a caption is set past the heatmap, not over it", {
  f <- .annot_fixture()
  opts <- .clade_opts(
    heatmaps = list(list(
      kind = "amr",
      level = "class",
      cols = c("amr_Beta-lactam", "amr_Colistin", "amr_Quinolone"),
      palette = "Reds",
      title = "AMR classes"
    )),
    clades = list(list(node = 20, color = "#4E79A7", label = "Outbreak A"))
  )

  p <- .built_tree(f$tree, f$meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  classes <- .geom_classes(p)
  tiles <- max(unlist(lapply(
    which(grepl("Tile", classes)),
    function(i) b$data[[i]]$xmax
  )), na.rm = TRUE)
  bar <- b$data[[which(classes == "GeomSegment" & seq_along(classes) >
    max(which(grepl("GGtree", classes))))[[1]]]]
  expect_gt(min(bar$x), tiles)
})

test_that("the caption column ends inside the panel", {
  # No ggplot2 expansion on the right of a linear tree, so a caption that ran
  # past the limit would be clipped mid-glyph rather than merely tight.
  f <- .annot_fixture()
  opts <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = "Outbreak A"))
  )

  p <- .built_tree(f$tree, f$meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  i <- which(.geom_classes(p) == "GeomText")
  text_x <- b$data[[i]]$x[[1]]
  limit <- b$layout$panel_params[[1]]$x.range[[2]]
  size <- impl$.clade_label_size(opts)
  per_unit <- (limit - b$layout$panel_params[[1]]$x.range[[1]]) /
    (impl$tree_budget_in(opts) - impl$PLOT_MARGIN_IN + impl$.clade_edge_in(opts))
  width <- viz_fit$string_em("Outbreak A") * size / 25.4 * per_unit
  expect_lte(text_x + width, limit)
})

test_that("a caption is measured by what it sets, not by how long it is", {
  # The reported fault: an all-capital caption was drawn three letters past the
  # panel edge and clipped there. A mean advance is the right measure for a
  # reserve over labels nobody has typed yet; a caption is one known string, and
  # capitals set a fifth wider than the mean.
  caps <- viz_fit$string_em("LONGNAME")
  mixed <- viz_fit$string_em("longNAME")

  expect_gt(caps, mixed)
  expect_gt(caps, nchar("LONGNAME") * impl$TIP_CHAR_EM)

  # And the table is what the device really sets, within the slack the column
  # carries for it.
  grDevices::png(tempfile(), width = 6, height = 4, units = "in", res = 100)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(ps = 12)
  size_mm <- 3.2
  for (lab in c("LONGNAME", "longNAME", "Outbreak A", "ward-17", "mmmmmmmm")) {
    real <- graphics::strwidth(
      lab,
      units = "inches",
      cex = size_mm * (72.27 / 25.4) / 12
    ) *
      25.4 / size_mm
    expect_equal(viz_fit$string_em(lab), real, tolerance = 0.05)
  }
})

test_that("a clade wash reaches the line the tips are aligned to", {
  # The reported fault: a highlight stopped partway along the band it was
  # naming — at its own clade's deepest tip — while the tips it grouped were
  # all drawn out to the same edge by the leader lines, so the reader had to
  # carry the group across the gap the highlight was there to close.
  f <- .annot_fixture(24)
  opts <- .annot_opts()
  probe <- suppressWarnings(ggtree::ggtree(f$tree)$data)
  nodes <- probe$node[!probe$isTip]
  opts$clades <- list(
    list(node = nodes[[3]], color = "#4E79A7", label = ""),
    list(node = nodes[[9]], color = "#F28E2B", label = "")
  )
  p <- .built_tree(f$tree, f$meta, opts)
  rects <- Filter(
    function(l) grepl("HilightRect", class(l$geom)[1]),
    p$layers
  )
  expect_length(rects, 2L)

  edge <- max(p$data$x[p$data$isTip], na.rm = TRUE)
  lefts <- vapply(rects, function(l) l$data$xmin[[1]], numeric(1))
  for (l in rects) {
    expect_equal(l$data$xmax[[1]], edge)
  }
  # Only the tips move: each highlight keeps its own left edge, on its own root
  # branch, or two nested clades would be drawn as one block.
  expect_gt(diff(range(lefts)), 0)
  expect_true(all(lefts < edge))

  # An inward tree draws its tips where they fall — there is no alignment line
  # to reach — so it keeps ggtree's own corners.
  o <- opts
  o$layout <- "inward"
  inward <- Filter(
    function(l) grepl("HilightRect", class(l$geom)[1]),
    .built_tree(f$tree, f$meta, o)$layers
  )
  expect_true(any(vapply(
    inward,
    function(l) !isTRUE(all.equal(l$data$xmax[[1]], edge)),
    logical(1)
  )))
})

test_that("the circle opening reaches the drawing, panels or no panels", {
  # ggtree cuts the wedge by leaving room on the *y scale* past the last tip
  # (`ggtree:::open_tree`), and `gheatmap()` sets a y scale of its own whenever
  # it draws a matrix without column names — which replaced it. The reported
  # fault: 0 degrees and 90 drew the identical picture, the only difference
  # being that a clade caption came out rotated, because ggtree derives the
  # angle it is set at from a separate column.
  f <- .annot_fixture(24)
  opts <- .annot_opts()
  opts$layout <- "circular"
  opts$heatmaps <- list(list(
    id = "H1", kind = "amr", level = "class", cols = "amr_Colistin",
    title = "Resistance genes", cluster = FALSE, classes = NULL,
    show_gene_names = FALSE
  ))

  span <- function(angle) {
    o <- opts
    o$open_angle <- angle
    b <- suppressWarnings(suppressMessages(
      ggplot2::ggplot_build(.built_tree(f$tree, f$meta, o))
    ))
    diff(b$layout$panel_params[[1]]$theta.range)
  }
  closed <- span(0)
  expect_gt(span(90), closed * 1.2)
  expect_gt(span(90), span(30))
  expect_gt(span(30), closed)

  # And the arithmetic is ggtree's own, so a wedge of `a` degrees really is
  # `a` degrees of the circle.
  expect_equal(
    impl$.radial_y_limit(90, 90),
    90 * (1 + 90 / 270)
  )
  expect_equal(impl$.radial_y_limit(90, 0), 91)
})

test_that("a radial image is sized to the disc that is drawn, not the one asked for", {
  # `tree_panel_width_in()` is a request. Past the ceiling the panel that
  # arrives is smaller, and an image sized to the request keeps the height of a
  # disc it does not hold — blank bands above and below that grew every time
  # the reader raised the text size, because that is what grows the request.
  opts <- .annot_opts()
  opts$layout <- "circular"
  opts$layers <- list(.tile_layer("L1", "ward", "viridis"))

  full <- tree_plot$tree_image_height_in(opts, 20)
  opts$panel_squeeze <- 0.5
  squeezed <- tree_plot$tree_image_height_in(opts, 20)
  expect_lt(squeezed, full)

  # The width and the negative margin follow it, or the panel and the image
  # stop agreeing about where the disc's edge is.
  opts$panel_squeeze <- 1
  wide <- tree_plot$tree_image_width_in(opts, 20, 2)
  crop <- tree_plot$tree_plot_margin_in(opts, 20)[[1]]
  opts$panel_squeeze <- 0.5
  expect_lt(tree_plot$tree_image_width_in(opts, 20, 2), wide)
  expect_gt(tree_plot$tree_plot_margin_in(opts, 20)[[1]], crop)

  # A linear layout has no disc and is untouched by any of it.
  opts$layout <- "rectangular"
  expect_equal(tree_plot$tree_image_height_in(opts, 20), 20)
})

test_that("the drug-class strip stays a share of the figure", {
  # It was a flat 0.9 tip rows, which is a readable band on a tree of sixty and
  # a thousandth of the panel on one of a thousand — a coloured hairline nobody
  # could read a colour off. The dendrogram that hangs under it has always been
  # a percentage of the tip count; this is the same rule for the band above it.
  panel <- list(
    cluster = TRUE, show_class_strip = TRUE, classes = c("Beta-lactam"),
    dend_depth = 0
  )
  small <- impl$.cluster_band(60, panel, TRUE)
  big <- impl$.cluster_band(991, panel, TRUE)

  # A small tree keeps exactly what it drew before.
  expect_equal(small$strip_rows, impl$CLASS_STRIP_ROWS)
  expect_gt(big$strip_rows, small$strip_rows * 5)
  # Which is the point: the same share of the panel at either size.
  expect_equal(big$strip_rows / 991, impl$CLASS_STRIP_PCT / 100)

  # The reserve under the matrix follows, or the element label below it is
  # placed through the middle of the strip.
  o <- .annot_opts()
  o$heatmaps <- list(c(panel, list(id = "H1", cols = "amr_Colistin")))
  expect_gt(
    impl$.bottom_band_rows(o, 991),
    impl$.bottom_band_rows(o, 60)
  )
})

test_that("a clade caption has air after it, not just measurement slack", {
  # The column used to end exactly where the widest caption ended, so the only
  # thing between the last glyph and the paper was CLADE_TEXT_SLACK — a percent
  # of the text, which is a pixel or two. It fitted and it looked cut off.
  opts <- .annot_opts()
  opts$clades <- list(list(node = 30, color = "#4E79A7", label = "Node 993"))

  gaps <- impl$.clade_gaps_mm(opts)
  text_mm <- impl$.clade_ems(opts) *
    impl$.clade_label_size(opts) *
    impl$CLADE_TEXT_SLACK
  reserved <- impl$.clade_edge_in(opts) * 25.4

  expect_equal(reserved, gaps + text_mm)
  # The air after the text is a real gap, of the same order as the one before.
  expect_gte(impl$CLADE_TAIL_GAP_MM, impl$CLADE_TEXT_GAP_MM)
  expect_gt(reserved - text_mm - impl$CLADE_BAR_MM - impl$CLADE_BAR_GAP_MM,
            impl$CLADE_TEXT_GAP_MM)
})

test_that("an inward tree reserves no guide box for marks it never draws", {
  # It has no room past its tips (`tree_annotations_drawn()`), so its tile
  # strips and heatmap panels are left off — and a guide with no marks behind
  # it is left off too. Reserved anyway, the keys took a blank column nearly a
  # third of the image wide beside a disc with nothing to explain.
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "viridis"))
  opts$heatmaps <- list(list(
    id = "H1", kind = "amr", level = "class", cols = c("amr_Colistin"),
    title = "Resistance genes", cluster = FALSE, classes = NULL
  ))
  md <- data.frame(ward = factor(c("ICU", "ER")), amr_Colistin = c("mcr-1", ""))

  linear <- tree_plot$tree_guide_inputs(opts)
  expect_length(linear$layers, 1L)
  expect_length(linear$heatmaps, 1L)

  opts$layout <- "inward"
  inward <- tree_plot$tree_guide_inputs(opts)
  expect_length(inward$layers, 0L)
  expect_length(inward$heatmaps, 0L)
  expect_equal(
    tree_plot$tree_legend_width_in(
      inward$layers, md, 9, 5.5, inward$heatmaps, 5.5
    ),
    0
  )

  # A mapping on the tree's own marks is drawn there whatever the layout, so it
  # keeps its guide: this is not "an inward tree has no legend".
  opts$layers <- list(.tile_layer("L1", "ward", "viridis"))
  opts$layers[[1]]$aesthetic <- "tippoint_color"
  opts$tippoint_show <- TRUE
  expect_length(tree_plot$tree_guide_inputs(opts)$layers, 1L)
})

test_that("the aspect the fit asks for is one the image can be drawn at", {
  # The fit and the canvas used to stop at different numbers — a thousand tips
  # solved onto 27.5in of paper, the image cut to 14.3, every row half the
  # height its type was chosen for. Now the fit's ceiling is the slider's
  # (`TIP_ASPECT_MAX`), above the annotation-growth one, and the canvas draws
  # whatever aspect it is handed up to it.
  expect_gt(impl$TIP_ASPECT_MAX, tree_plot$TREE_CANVAS_MAX_FACTOR)
  for (n in c(500, 991, 5000)) {
    fit <- tree_plot$tree_auto_layout(n, 5.5, "rectangular", 36, labels = TRUE)
    expect_lte(fit$aspect, impl$TIP_ASPECT_MAX)
    drawn <- tree_plot$tree_canvas_height_in(
      list(
        width_in = 5.5, aspect = fit$aspect, layout = "rectangular",
        layers = list(), heatmaps = list(), legend_size = 9,
        tiplab_show = TRUE
      ),
      data.frame()
    )
    expect_equal(drawn, 5.5 * fit$aspect)
  }
})

test_that("the canvas height is the one every reserve inside it is measured against", {
  base <- list(
    width_in = 5.5, aspect = 2, layout = "rectangular", layers = list(),
    heatmaps = list(), legend_size = 9, tiplab_show = TRUE
  )
  expect_equal(tree_plot$tree_canvas_height_in(base, data.frame()), 11)

  # The reader's own control is drawn as set — the ceiling binds what the
  # engine asks for, and the fit never asks past it.
  tall <- base
  tall$aspect <- tree_plot$TREE_CANVAS_MAX_FACTOR
  expect_equal(
    tree_plot$tree_canvas_height_in(tall, data.frame()),
    5.5 * tree_plot$TREE_CANVAS_MAX_FACTOR
  )

  # And above that factor: the slider reaches TIP_ASPECT_MAX and the canvas is
  # drawn at exactly the height it names, not clipped back to the factor that
  # only bounds annotation growth.
  taller <- base
  taller$aspect <- impl$TIP_ASPECT_MAX
  expect_equal(
    tree_plot$tree_canvas_height_in(taller, data.frame()),
    5.5 * impl$TIP_ASPECT_MAX
  )

  # A guide box may grow the canvas, but only up to the ceiling: past it the
  # keys share what is left rather than the image growing without limit.
  many <- base
  many$aspect <- 0.4
  many$layers <- lapply(1:6, function(i) {
    l <- .tile_layer(paste0("L", i), "ward", "viridis")
    l$n_levels <- 24L
    l$field <- "ward"
    l$title <- paste("Variable", i)
    l
  })
  md <- data.frame(ward = factor(paste("level", 1:24)))
  expect_lte(
    tree_plot$tree_canvas_height_in(many, md),
    5.5 * tree_plot$TREE_CANVAS_MAX_FACTOR
  )
  expect_gt(tree_plot$tree_canvas_height_in(many, md), 5.5 * 0.4)
})

test_that("a caption stays inside a panel the ceiling has squeezed", {
  # `tree_panel_width_in()` is a request. Past `TREE_CANVAS_MAX_FACTOR` the
  # image stops growing and the panel that arrives is narrower than the one
  # every inch-measured reserve was solved against — so the caption column was
  # wider than the paper under it, and the caption was clipped mid-word.
  base <- list(width_in = 5.5)
  expect_equal(tree_plot$tree_panel_squeeze(base, 5.5, 0), 1)
  expect_equal(tree_plot$tree_panel_squeeze(base, 5.5 * 2, 0), 1)
  # The guide box is part of what fills the ceiling, so it counts.
  roomy <- tree_plot$tree_panel_squeeze(base, 5.5 * 2.6, 0)
  tight <- tree_plot$tree_panel_squeeze(base, 5.5 * 2.6, 1.4)
  expect_equal(roomy, 1)
  expect_lt(tight, 1)

  # And a squeezed panel gives the column a larger share of the axis, which is
  # what keeps the caption's millimetres inside it.
  f <- .annot_fixture()
  opts <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = "Outbreak A"))
  )
  squeezed <- opts
  squeezed$panel_squeeze <- 0.6
  td <- data.frame(x = c(0, 1), isTip = c(FALSE, TRUE))
  share <- function(o) {
    fit <- impl$.tiplab_xlim(o, f$meta, td, 1, tree_plot$annotation_total(o))
    (fit$limit - fit$clade$text_x) / fit$limit
  }

  expect_gt(share(squeezed), share(opts))
})

test_that("a caption too long for its column is set smaller, not clipped", {
  short <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = "A"))
  )
  long <- .clade_opts(clades = list(list(
    node = 20,
    color = "#4E79A7",
    label = strrep("outbreak-", 8)
  )))

  expect_lt(impl$.clade_label_size(long), impl$.clade_label_size(short))
  # Past the point where no size is both legible and inside the column, it is
  # elided rather than shrunk into a smudge.
  expect_match(
    impl$.clade_caption_text(long, long$clades[[1]]$label),
    "\u2026$"
  )
  # And the column it asks for stops at its ceiling rather than growing with
  # the text.
  expect_lte(
    impl$.clade_edge_in(long),
    impl$.clade_cap_in(long) + impl$.clade_gaps_mm(long) / 25.4
  )
})

test_that("captions grow with the reader's text size", {
  small <- .clade_opts(
    text_scale = 0.7,
    clades = list(list(node = 20, color = "#4E79A7", label = "ST239"))
  )
  large <- .clade_opts(
    text_scale = 1.6,
    clades = list(list(node = 20, color = "#4E79A7", label = "ST239"))
  )

  expect_lt(impl$.clade_label_size(small), impl$.clade_label_size(large))
  expect_lt(impl$.clade_edge_in(small), impl$.clade_edge_in(large))
})

# A circular tree with one captioned clade, as the view hands it to the engine.
.disc_caption <- function(f, node, ...) {
  opts <- .clade_opts(
    layout = "circular",
    tiplab_show = FALSE,
    open_angle = 50,
    layers = list(.tile_layer("L1", "ward", "Set1")),
    clades = list(list(
      node = node,
      color = "#4E79A7",
      label = "AmpC derepressed (n = 51)"
    )),
    ...
  )
  opts$clade_rows <- tree_plot$tree_clade_rows(opts, f$tree, f$meta)
  tree_plot$resolve_text_geometry(opts, f$meta)
}

test_that("a circular caption takes room only on the side it is set", {
  # PB-148: one caption on the left held the legend off the right of the disc.
  f <- .annot_fixture(60)
  none <- .clade_opts(
    layout = "circular",
    tiplab_show = FALSE,
    open_angle = 50,
    layers = list(.tile_layer("L1", "ward", "Set1"))
  )
  bare <- tree_plot$tree_canvas_in(
    tree_plot$resolve_text_geometry(none, f$meta),
    f$meta
  )

  sides <- character(0)
  for (node in 62:119) {
    opts <- .disc_caption(f, node)
    at <- opts$clade_rows$rows
    angle <- mean(c(at$lo, at$hi)) * 360 / impl$.radial_y_limit(60, 50)
    side <- if (abs(angle - 180) < 20) "left" else if (abs(angle - 90) < 20) "top"
    if (is.null(side) || at$hi - at$lo > 8) {
      next
    }
    sides <- c(sides, side)
    canvas <- tree_plot$tree_canvas_in(opts, f$meta)
    column <- impl$.clade_edge_in(opts)
    grown <- canvas$canvas_in - bare$canvas_in
    if (side == "left") {
      expect_lte(grown, column + 0.01)
    } else {
      expect_lt(grown, column / 2)
      expect_gt(canvas$height_in, bare$height_in + column)
    }
  }
  expect_setequal(unique(sides), c("left", "top"))
})

test_that("a circular caption is whole on the page wherever its clade is", {
  f <- .annot_fixture(40)
  text <- "AmpC derepressed (n = 51)"
  for (page in list(NULL, viz_fit$print_target(TRUE, 170, 0.5, 7))) {
    for (node in c(43, 50, 58, 66, 74)) {
      opts <- .disc_caption(f, node, print = page)
      if (!is.null(page)) {
        opts <- tree_plot$tree_print_opts(opts, f$meta)
      }
      canvas <- tree_plot$tree_canvas_in(opts, f$meta)
      p <- tree_plot$build_tree_ggtree(f$tree, f$meta, opts)
      marks <- page_marks(
        function() suppressWarnings(print(p)),
        canvas$canvas_in,
        canvas$height_in
      )
      expect_identical(marks$off, character(0), label = paste("node", node))
      expect_true(
        impl$.clade_caption_text(opts, text) %in% marks$shown ||
          !is.null(page)
      )
    }
  }
})

test_that("the rows a caption is placed by are the ones the tree draws", {
  f <- .annot_fixture(30)
  opts <- .disc_caption(f, 40, root = "isolate-07")
  tree <- impl$.rooted_tree(f$tree, f$meta, opts)
  drawn <- suppressMessages(ggtree::ggtree(tree, layout = "fan", open.angle = 50))
  y <- impl$.clade_tip_rows(drawn$data, 40)$y
  expect_equal(c(opts$clade_rows$rows$lo, opts$clade_rows$rows$hi), range(y))
  expect_equal(opts$clade_rows$n_tip, 30)

  # Nothing to place where nothing is captioned.
  opts$clades[[1]]$label <- ""
  expect_null(tree_plot$tree_clade_rows(opts, f$tree, f$meta))
})

test_that("an inward tree highlights without captioning", {
  # Nothing can be written past the tips of a tree that hangs from the rim —
  # the space there is the middle of the disc. The wash still reads.
  f <- .annot_fixture()
  opts <- .clade_opts(
    layout = "inward",
    clades = list(list(node = 20, color = "#4E79A7", label = "Outbreak A"))
  )

  expect_identical(impl$.clade_edge_in(opts), 0)
  classes <- .geom_classes(.built_tree(f$tree, f$meta, opts))
  expect_true("GeomHilightRect" %in% classes)
  expect_false("GeomText" %in% classes)
})

test_that("a highlight on a node this tree does not have is skipped", {
  # Reachable: a Generate on fewer isolates leaves fewer internal nodes than
  # the highlight was added against, and asking geom_hilight for one is an
  # error rather than an empty layer.
  f <- .annot_fixture()
  opts <- .clade_opts(clades = list(
    list(node = 20, color = "#4E79A7", label = "Kept"),
    list(node = 9999, color = "#F28E2B", label = "Gone")
  ))

  p <- .built_tree(f$tree, f$meta, opts)
  expect_identical(sum(.geom_classes(p) == "GeomHilightRect"), 1L)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  labels <- b$data[[which(.geom_classes(p) == "GeomText")]]$label
  expect_identical(labels, "Kept")
})

test_that("a tree saved before highlights had colours still draws them", {
  # The old shape: a list of nodes and one swatch shared by all of them.
  f <- .annot_fixture()
  opts <- .clade_opts(
    parentnodes = c("20", "25"),
    clade_color = "#D0F221"
  )

  p <- .built_tree(f$tree, f$meta, opts)
  rects <- p$layers[which(.geom_classes(p) == "GeomHilightRect")]
  expect_length(rects, 2L)
  expect_true(all(vapply(rects, function(l) l$aes_params$fill, "") ==
    "#D0F221"))
})

test_that("a bar spans exactly the clade's own tips", {
  f <- .annot_fixture()
  opts <- .clade_opts(
    clades = list(list(node = 20, color = "#4E79A7", label = "Outbreak A"))
  )

  p <- .built_tree(f$tree, f$meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  classes <- .geom_classes(p)
  bar <- b$data[[max(which(classes == "GeomSegment"))]]
  data <- suppressWarnings(ggtree::ggtree(f$tree)$data)
  ys <- impl$.clade_tip_rows(data, 20)$y
  expect_equal(bar$y[[1]], min(ys) - impl$CLADE_BAR_EXTEND)
  expect_equal(bar$yend[[1]], max(ys) + impl$CLADE_BAR_EXTEND)
})

# Four clades, each holding the next, as `opts$clades`.
.nested_clades <- function(tree) {
  sizes <- tree_plot$tree_node_sizes(tree, NULL, list())
  td <- as.data.frame(ggplot2::fortify(tree))
  node <- as.integer(names(sizes)[order(-sizes)][[2]])
  chain <- node
  repeat {
    kids <- td$node[td$parent == node & td$node != node & !td$isTip]
    if (!length(kids)) break
    node <- kids[[which.max(sizes[as.character(kids)])]]
    chain <- c(chain, node)
  }
  stopifnot(length(chain) >= 4L)
  lapply(1:4, function(i) {
    list(
      node = chain[[i]],
      color = tree_plot$CLADE_PALETTE[[i]],
      label = paste("Clade", i)
    )
  })
}

test_that("nested clades get a bar each, whatever order they were added in", {
  f <- .annot_fixture(40)
  nested <- .nested_clades(f$tree)
  for (layout in c("rectangular", "circular")) {
    drawn <- lapply(list(nested, rev(nested), nested[c(3, 1, 4, 2)]), function(cl) {
      p <- .built_tree(f$tree, f$meta, .clade_opts(layout = layout, clades = cl))
      b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
      classes <- .geom_classes(p)
      list(
        bar = b$data[[max(which(classes == "GeomSegment"))]],
        text = b$data[[max(which(classes == "GeomText"))]],
        fill = unname(vapply(
          p$layers[classes == "GeomHilightRect"],
          function(l) l$aes_params$fill,
          ""
        ))
      )
    })
    expect_equal(drawn[[2]], drawn[[1]])
    expect_equal(drawn[[3]], drawn[[1]])
    bar <- drawn[[1]]$bar
    # The outermost clade is the largest and stands furthest out.
    expect_length(unique(bar$x), 4L)
    expect_identical(order(bar$x), order(bar$yend - bar$y))
    expect_true(all(drawn[[1]]$text$x > max(bar$x)))
  }
})

test_that("clades that are apart share one bar column", {
  rows <- impl$.clade_table(
    data.frame(
      node = 1:7,
      parent = c(6, 6, 7, 7, 5, 5, 5),
      isTip = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
      y = c(1, 2, 3, 4, 2.5, 1.5, 3.5)
    ),
    lapply(c(7, 5, 6), function(n) list(node = n, color = "red", label = "x"))
  )
  expect_identical(rows$node, c(5, 6, 7))
  expect_identical(rows$col, c(2L, 1L, 1L))
})

test_that("a nested wash is the tint its colour has over the background", {
  f <- .annot_fixture(40)
  nested <- .nested_clades(f$tree)
  p <- .built_tree(f$tree, f$meta, .clade_opts(clades = nested))
  rects <- p$layers[.geom_classes(p) == "GeomHilightRect"]
  expect_identical(rects[[1]]$aes_params$fill, nested[[1]]$color)
  expect_equal(rects[[1]]$aes_params$alpha, impl$CLADE_ALPHA)
  # Opaque, so nothing of the clade around it mixes in.
  expect_equal(rects[[4]]$aes_params$alpha, 1)
  expect_identical(
    rects[[4]]$aes_params$fill,
    impl$.clade_tint(nested[[4]]$color, "#ffffff")
  )
  expect_identical(impl$.clade_tint("#000000", "transparent"), "#8C8C8C")
})

test_that("captions move only as far as keeps them apart", {
  rows <- impl$.clade_caption_rows
  # Nothing collides, nothing moves.
  expect_identical(rows(c(9, 2, 5), 3, 1, 10), c(9, 2, 5))
  expect_equal(rows(c(5, 5.5, 20), 3, 1, 30), c(3.75, 6.75, 20))
  # Held inside the tree, in their own order.
  expect_equal(rows(c(10, 9.5, 9), 2, 1, 10), c(10, 8, 6))
  # More than fits is spread over what there is.
  expect_equal(rows(c(1, 1, 1), 50, 1, 11), c(1, 6, 11))
  # On a disc the last row meets the first.
  round <- rows(c(0.5, 99.5), 4, 2, 98, 100)
  expect_gte(round[[1]] + 100 - round[[2]], 4)
})

test_that("four nested captions are whole on the page and clear of each other", {
  f <- .annot_fixture(60)
  nested <- .nested_clades(f$tree)
  for (layout in c("rectangular", "circular")) {
    opts <- .clade_opts(
      layout = layout, tiplab_show = FALSE, open_angle = 30, clades = nested,
      layers = list(.tile_layer("L1", "ward", "Set1"))
    )
    opts$clade_rows <- tree_plot$tree_clade_rows(opts, f$tree, f$meta)
    opts <- tree_plot$resolve_text_geometry(opts, f$meta)
    canvas <- tree_plot$tree_canvas_in(opts, f$meta)
    p <- tree_plot$build_tree_ggtree(f$tree, f$meta, opts)
    marks <- page_marks(
      function() suppressWarnings(print(p)),
      canvas$canvas_in,
      canvas$height_in
    )
    expect_identical(marks$off, character(0))
    expect_true(all(paste("Clade", 1:4) %in% marks$shown))

    b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(
      .built_tree(f$tree, f$meta, opts)
    )))
    text <- Filter(function(d) "Clade 1" %in% d$label, b$data)[[1]]
    row_mm <- if (layout == "rectangular") {
      canvas$height_in * 25.4 / 64
    } else {
      # At the rim of the tile strip, inside where the captions start.
      2 * pi * impl$.clade_rim_in(opts, canvas$height_in) * 25.4 /
        impl$.radial_y_limit(60, 30)
    }
    expect_gte(min(diff(sort(text$y))) * row_mm, impl$.clade_label_size(opts) * 0.9)
  }
})

# The node numbers as they come out on a page: where they stand, in mm.
.node_boxes <- function(nodes, width = 7, height = 9, turned = FALSE) {
  grDevices::pdf(NULL, width = width, height = height)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  g <- impl$.node_label_grob(
    nodes, impl$NODE_LABEL_SIZE, impl$NODE_LABEL_MIN, "black", turned
  )
  point <- g$children[[1]]
  text <- g$children[[2]]
  size <- text$gp$fontsize / viz_fit$PT_PER_MM
  w <- viz_fit$string_em(text$label) * size
  h <- rep(0.72 * size, length(w))
  list(
    x = as.numeric(text$x), y = as.numeric(text$y),
    w = if (turned) h else w, h = if (turned) w else h,
    label = text$label,
    px = as.numeric(point$x), py = as.numeric(point$y),
    size = size
  )
}

test_that("no two node numbers overlap, and the largest clades keep theirs", {
  set.seed(5)
  nodes <- data.frame(x = runif(250), y = runif(250), label = as.character(251:500))
  for (turned in c(FALSE, TRUE)) {
    b <- .node_boxes(nodes, turned = turned)
    pairs <- utils::combn(seq_along(b$x), 2)
    apart <- function(at, size) {
      abs(at[pairs[1, ]] - at[pairs[2, ]]) >=
        (size[pairs[1, ]] + size[pairs[2, ]]) / 2 - 1e-6
    }
    expect_true(all(apart(b$x, b$w) | apart(b$y, b$h)))
    expect_lt(length(b$label), 250)
    expect_identical(b$label[[1]], "251")
    expect_equal(b$size, impl$NODE_LABEL_MIN)
    # A node without a number still shows where it is.
    expect_length(b$px, 250L)
    # No number stands on a node, and the nearest node is the one it names.
    for (i in seq_along(b$label)) {
      dx <- abs(b$px - b$x[[i]])
      dy <- abs(b$py - b$y[[i]])
      expect_false(any(dx < b$w[[i]] / 2 & dy < b$h[[i]] / 2))
      expect_identical(nodes$label[[which.min(dx^2 + dy^2)]], b$label[[i]])
    }
  }
  roomy <- .node_boxes(data.frame(x = c(0, 0.5), y = c(0, 0.5), label = c("9", "10")))
  expect_length(roomy$label, 2L)
  expect_equal(roomy$size, impl$NODE_LABEL_SIZE)
  # A number at the edge of the panel stands on the side with room.
  expect_gte(min(roomy$x - roomy$w / 2), 0)
})

test_that("a small tree prints every node number in every layout", {
  f <- .annot_fixture(14)
  for (layout in c("rectangular", "circular", "inward")) {
    opts <- .clade_opts(layout = layout, tiplab_show = FALSE, nodelabel_show = TRUE)
    p <- tree_plot$build_tree_ggtree(f$tree, f$meta, opts)
    shown <- page_marks(function() suppressWarnings(print(p)), 7, 7)$shown
    expect_setequal(intersect(shown, 15:27), as.character(15:27))
  }
})

test_that("node sizes are counted on the tree as it is rooted", {
  tree <- ape::read.tree(text = "((a:1,b:1):1,c:1,(d:1,e:1):1);")
  meta <- data.frame(isolate = tree$tip.label)
  expect_identical(
    tree_plot$tree_node_sizes(tree, meta, list(root = "Automatic")),
    c(`6` = 5L, `7` = 2L, `8` = 2L)
  )
  # Rooting on an outgroup adds a node and renumbers the rest, as drawn.
  opts <- list(root = "a")
  rooted <- tree_plot$tree_node_sizes(tree, meta, opts)
  drawn <- as.data.frame(ggplot2::fortify(impl$.rooted_tree(tree, meta, opts)))
  expect_identical(names(rooted), as.character(sort(drawn$node[!drawn$isTip])))
  for (node in names(rooted)) {
    expect_identical(
      rooted[[node]],
      nrow(impl$.clade_tip_rows(drawn, as.integer(node)))
    )
  }
})

# --- L1: a legend folds, then shrinks, then trims -----------------------------

# Sixteen long category names on one guide and twelve short ones on another:
# more keys than a short page holds in one column at full size.
.long_legend <- function(n = 24) {
  st <- paste0("ST", 100 + seq_len(16), " Klebsiella")
  md <- data.frame(
    isolate = sprintf("isolate-%02d", seq_len(n)),
    st = factor(rep(st, length.out = n)),
    country = rep(sprintf("Country %02d", 1:12), length.out = n),
    stringsAsFactors = FALSE
  )
  opts <- .annot_opts(n)
  opts$legend_size <- 8.2
  opts$layers <- list(
    list(field = "st", title = "st", aesthetic = "tile", n_levels = 16L),
    list(field = "country", title = "country", aesthetic = "tile", n_levels = 12L)
  )
  list(md = md, opts = opts, height = 6)
}

test_that("a long legend folds its keys before its type shrinks or a key goes", {
  fx <- .long_legend()
  g <- tree_plot$tree_guide_inputs(fx$opts)
  plan <- function(fold_in) {
    tree_plot$tree_legend_plan(g$layers, list(), 8.2, fx$height, 1, fx$md, fold_in)
  }

  # Without width to claim, the shared planner trims at full size...
  trimmed <- plan(NULL)
  expect_true(any(trimmed$keys < trimmed$cap))
  # ...with it, every key stays and the long guide folds instead (L1).
  folded <- plan(3)
  expect_identical(unname(folded$keys), unname(folded$cap))
  expect_gt(max(folded$ncol), 1L)
  expect_lte(max(folded$ncol), impl$LEGEND_FOLD_MAX)
  expect_lte(folded$rows, folded$room)

  # And the type is left at the size asked for: folding came first.
  expect_equal(tree_plot$tree_legend_size(fx$opts, fx$height, fx$md), 8.2)
})

test_that("a legend with no width to fold into shrinks before it trims", {
  fx <- .long_legend()
  opts <- fx$opts
  opts$legend_fold_in <- 0
  g <- tree_plot$tree_guide_inputs(opts)

  size <- tree_plot$tree_legend_size(opts, fx$height, fx$md)
  expect_lt(size, 8.2)
  expect_gt(size, tree_plot$MIN_PRINT_PT)
  # At the size it shrank to, every key is listed.
  plan <- tree_plot$tree_legend_plan(g$layers, list(), size, fx$height, 1, fx$md, 0)
  expect_identical(unname(plan$keys), unname(plan$cap))
})

test_that("keys are trimmed only once the type is at the floor", {
  fx <- .long_legend()
  opts <- fx$opts
  opts$legend_fold_in <- 0
  g <- tree_plot$tree_guide_inputs(opts)

  size <- tree_plot$tree_legend_size(opts, 1.5, fx$md)
  expect_equal(size, tree_plot$MIN_PRINT_PT)
  plan <- tree_plot$tree_legend_plan(g$layers, list(), size, 1.5, 1, fx$md, 0)
  expect_true(any(plan$keys < plan$cap))
})

test_that("a folded guide box is reserved as wide as it is drawn", {
  # T9: the canvas grows by the reserve, and ggplot2 draws the folded guide at
  # its full width, so the two have to come from the same plan.
  fx <- .long_legend()
  g <- tree_plot$tree_guide_inputs(fx$opts)
  width <- function(fold_in) {
    tree_plot$tree_legend_width_in(
      g$layers, fx$md, 8.2, 5.5, list(), fx$height, 1, fold_in
    )
  }
  expect_gt(width(3), width(NULL))
  expect_lte(width(3), 3)
})

test_that("the fold room stays under the canvas ceiling and the box's own cap", {
  fx <- .long_legend()
  room <- tree_plot$tree_legend_fold_in(fx$opts, fx$md)
  expect_gt(room, 0)
  expect_lte(room, impl$LEGEND_MAX_FRAC * 5.5)
  panel <- tree_plot$tree_panel_width_in(fx$opts, fx$md, 5.5)
  expect_lte(panel + room, 5.5 * tree_plot$TREE_CANVAS_MAX_FACTOR + 1e-9)
  # A value already solved for this figure is the answer, so the view and the
  # builder read one number.
  fx$opts$legend_fold_in <- 1.25
  expect_identical(tree_plot$tree_legend_fold_in(fx$opts, fx$md), 1.25)
})

# --- G1: annotation columns follow the text size, by shape only ---------------

# A tall fitted page with a heatmap and a tile strip beside it.
.gain_fixture <- function(text = 2, aspect = 2) {
  fx <- .annot_fixture(40)
  opts <- .annot_opts(40)
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))
  opts$heatmaps <- list(list(
    id = "H1", kind = "amr", level = "class",
    cols = c("amr_Beta-lactam", "amr_Colistin", "amr_Quinolone"),
    palette = "Reds", title = "AMR classes"
  ))
  opts$aspect <- aspect
  opts$aspect_fitted <- TRUE
  opts$text_scale <- text
  list(meta = fx$meta, opts = opts)
}

test_that("annotation columns widen with the text size so headers reach their want", {
  fx <- .gain_fixture()
  gain <- tree_plot$tree_column_gain(fx$opts, fx$meta)
  expect_equal(unname(gain[["heat"]]), 2)
  opts <- tree_plot$resolve_text_geometry(fx$opts, fx$meta)
  expect_equal(impl$.heat_col_in(opts), 2 * tree_plot$HEATMAP_COL_IN)
  # A strip already holds a header at 160%, and widens only past that.
  expect_equal(impl$.tile_col_in(opts), 2 * tree_plot$HEATMAP_COL_IN)
  expect_equal(
    impl$.nominal_header_size(opts),
    impl$HEADER_SIZE_MAX * 2,
    tolerance = 1e-6
  )
  fx$opts$text_scale <- 1.5
  opts <- tree_plot$resolve_text_geometry(fx$opts, fx$meta)
  expect_equal(impl$.tile_col_in(opts), tree_plot$TILE_COL_IN)
})

test_that("the columns never widen where the page would not gain by it", {
  base <- tree_plot$HEATMAP_COL_IN
  heat_in <- function(opts) {
    impl$.heat_col_in(tree_plot$resolve_text_geometry(opts, .gain_fixture()$meta))
  }
  # Smaller text never narrows the page (k > 1 only).
  fx <- .gain_fixture(text = 0.8)
  expect_equal(heat_in(fx$opts), base)
  # A ratio the reader set holds, so the height would grow with the width (G4).
  fx <- .gain_fixture()
  fx$opts$aspect_fitted <- FALSE
  expect_equal(heat_in(fx$opts), base)
  # A page already flatter than the stage only gets smaller in the Full view.
  fx <- .gain_fixture(aspect = 0.5)
  expect_equal(heat_in(fx$opts), base)
  # A radial panel grows both ways alike, which changes nothing on screen.
  fx <- .gain_fixture()
  fx$opts$layout <- "circular"
  expect_equal(heat_in(fx$opts), base)
  # Gene names switched off have no header to grow for.
  fx <- .gain_fixture()
  fx$opts$layers <- list()
  fx$opts$heatmaps[[1]]$show_gene_names <- FALSE
  expect_equal(heat_in(fx$opts), base)
})

test_that("the columns widen only as far as the stage's shape", {
  # A page of moderate height: the columns may grow, but only until the page is
  # as flat as the stage, and never past the canvas ceiling (G1, G2).
  fx <- .gain_fixture(aspect = 1.1)
  opts <- tree_plot$resolve_text_geometry(fx$opts, fx$meta)
  gain <- opts$column_gain[["heat"]]
  expect_gt(gain, 1)
  expect_lt(gain, 2)
  height <- tree_plot$tree_canvas_height_in(opts, fx$meta)
  g <- tree_plot$tree_guide_inputs(opts)
  legend_in <- tree_plot$tree_legend_width_in(
    g$layers, fx$meta, tree_plot$tree_legend_size(opts, height, fx$meta), 5.5,
    g$heatmaps, height, 1, opts$legend_fold_in
  )
  width <- tree_plot$tree_panel_width_in(opts, fx$meta, 5.5) + legend_in
  expect_lte(width, height / viz_fit$STAGE_ASPECT + 1e-6)
  expect_lte(width, 5.5 * tree_plot$TREE_CANVAS_MAX_FACTOR + 1e-6)
})

test_that("the builder draws headers at the gain the canvas was sized for", {
  fx <- .gain_fixture()
  tree <- .annot_fixture(40)$tree
  p <- .built_tree(tree, fx$meta, fx$opts)
  sizes <- unlist(lapply(p$layers, function(l) {
    if (identical(l$aes_params$angle, 90)) l$aes_params$size
  }))
  expect_true(any(abs(sizes - impl$HEADER_SIZE_MAX * 2) < 1e-6))
})

# --- T3: a larger text size never sets the isolate names smaller --------------

# The size a built tree sets its isolate names at.
.tiplab_drawn_size <- function(tree, meta, opts) {
  p <- .built_tree(tree, meta, opts)
  geoms <- .geom_classes(p)
  p$layers[[which(geoms == "GeomTextGGtree")[[1]]]]$aes_params$size
}

test_that("headers grown for the text size never tighten the tip rows", {
  # The header band is taken out of the page's height. A fitted page grows by
  # what the band gains; a hand-set one keeps its height, so the band's type
  # grows only as far as the band fits its 100% depth (T3, G4).
  tree <- .annot_fixture(40)$tree
  for (fitted in c(TRUE, FALSE)) {
    for (aspect in c(1.2, 2)) {
      size <- function(k) {
        fx <- .gain_fixture(text = k, aspect = aspect)
        fx$opts$aspect_fitted <- fitted
        .tiplab_drawn_size(tree, fx$meta, fx$opts)
      }
      expect_gte(size(2), size(1) - 1e-9)
    }
  }
})

test_that("a fitted page buys its larger header band, a hand-set one caps it", {
  fx <- .gain_fixture()
  fitted <- tree_plot$resolve_text_geometry(fx$opts, fx$meta)
  expect_gt(fitted$band_extra_in, 0)
  expect_gt(
    tree_plot$tree_canvas_height_in(fitted, fx$meta),
    5.5 * fx$opts$aspect
  )
  fx$opts$aspect_fitted <- FALSE
  held <- tree_plot$resolve_text_geometry(fx$opts, fx$meta)
  expect_null(held$band_extra_in)
  expect_lt(held$header_text, 2)
  expect_equal(tree_plot$tree_canvas_height_in(held, fx$meta), 5.5 * fx$opts$aspect)
  # The fitted aspect is measured at 100%, so a re-fit at 200% does not count
  # the larger band a second time.
  expect_identical(
    tree_plot$tree_fitted_aspect(1, fx$opts, 40),
    tree_plot$tree_fitted_aspect(1, modifyList(fx$opts, list(text_scale = 1)), 40)
  )
})

test_that("a clustered panel of one drug class draws no class strip", {
  levels_of <- function(classes, ...) {
    impl$.class_guide_levels(list(cluster = TRUE, classes = classes, ...))
  }
  # One class tells no column from another, so neither strip nor legend (PB-149).
  expect_identical(levels_of(rep("Beta-lactam", 5)), character(0))
  expect_identical(levels_of(c("B", "A", "B")), c("A", "B"))
  # A column without a class is a difference the strip does show.
  expect_identical(levels_of(c("Beta-lactam", NA)), "Beta-lactam")
})

test_that("tile strips raise no warning, however narrow the console", {
  # cli wraps its warnings to the console width, and the line break got the
  # geom_tile width warning past the muffler on every redraw.
  f <- .annot_fixture()
  opts <- .annot_opts()
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))
  for (width in c(40, 60, 200)) {
    withr::with_options(
      list(cli.width = width, width = width),
      expect_no_warning(tree_plot$build_tree_ggtree(f$tree, f$meta, opts))
    )
  }
})

test_that("strips with one legend key share their colours and one guide", {
  f <- .annot_fixture(18)
  f$meta$a <- rep(c("R", "S", "I"), length.out = 18)
  f$meta$b <- rep(c("S", "I", "R", "R", ""), length.out = 18)
  opts <- .annot_opts()
  opts$layers <- lapply(c("a", "b"), function(x) {
    c(.tile_layer(x, x, "Set1"), legend_key = "G1")
  })
  guides <- tree_plot$tree_guide_inputs(opts)$layers
  expect_length(guides, 1L)
  expect_identical(guides[[1]]$title, "a, b")
  # The gaps are in the second strip only, and still get their key.
  expect_identical(
    levels(impl$.guide_values(guides[[1]], f$meta)),
    c("I", "R", "S", impl$MISSING_LABEL)
  )

  p <- .built_tree(f$tree, f$meta, opts)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  tiles <- which(vapply(
    p$layers, function(l) grepl("Tile", class(l$geom)[1]), logical(1)
  ))
  colour_of <- function(i, field, value) {
    d <- b$data[[tiles[[i]]]]
    fill <- d[[grep("^fill", names(d))[[1]]]]
    iso <- p$data$label[match(d$y, p$data$y)]
    unique(fill[f$meta[[field]][match(iso, f$meta$isolate)] == value])
  }
  for (v in c("R", "S", "I")) {
    expect_length(colour_of(1, "a", v), 1L)
    expect_identical(colour_of(1, "a", v), colour_of(2, "b", v))
  }

  # The legend as drawn: one guide, with a key for the gaps.
  # (Found by class: cowplot and ggplot2 name the boxes differently.)
  texts <- function(g) {
    c(
      if (inherits(g, "text")) as.character(g$label),
      unlist(lapply(c(unclass(g)$children, unclass(g)$grobs), texts))
    )
  }
  gt <- suppressWarnings(suppressMessages(ggplot2::ggplotGrob(p)))
  said <- texts(gt$grobs[[grep("guide-box-right", gt$layout$name)[[1]]]])
  expect_identical(sum(said == "R"), 1L)
  expect_identical(sum(said == impl$MISSING_LABEL), 1L)
  expect_true("a, b" %in% said)

  # Without the key they stay two guides.
  opts$layers <- lapply(opts$layers, function(l) { l$legend_key <- NULL; l })
  expect_length(tree_plot$tree_guide_inputs(opts)$layers, 2L)
})

.turned_opts <- function(f, ...) {
  opts <- .annot_opts()
  opts$aspect <- 2
  opts$turned <- TRUE
  opts$layers <- list(.tile_layer("L1", "ward", "Set1"))
  opts$axis_show <- TRUE
  utils::modifyList(opts, list(...))
}

test_that("a turned tree is drawn on a page as wide as its run of tips", {
  f <- .annot_fixture()
  opts <- .turned_opts(f)
  panel <- tree_plot$tree_panel_width_in(opts, f$meta, 5.5)
  # The tips still get the run the aspect ratio asks for; the page is as tall
  # as the tree and its annotations are deep.
  expect_equal(tree_plot$tree_canvas_height_in(opts, f$meta), 11)
  expect_equal(tree_plot$tree_turned_height_in(opts, f$meta, panel), panel)

  # A disc is the same disc turned.
  opts$layout <- "circular"
  expect_false(tree_plot$tree_turned(opts))
})

test_that("a turned tree keeps its guide box upright and draws in silence", {
  f <- .annot_fixture()
  opts <- .turned_opts(f)
  grDevices::pdf(NULL, width = 13, height = 8)
  on.exit(grDevices::dev.off())
  expect_no_warning(print(tree_plot$build_tree_ggtree(f$tree, f$meta, opts)))

  # Built lying on its side, which is what is handed to the turn.
  opts$turned <- FALSE
  turned <- impl$.turn_tree(.built_tree(f$tree, f$meta, opts), 7, 11)
  angles <- vapply(turned$children, function(g) g$vp$angle, numeric(1))
  expect_equal(unname(angles), c(-90, 0))
  has_ward <- function(g) {
    (inherits(g, "text") && any(g$label == "ward")) ||
      any(vapply(c(unclass(g)$children, unclass(g)$grobs), has_ward, logical(1)))
  }
  # The legend's title is in the upright half.
  expect_true(has_ward(turned$children[[2]]))
})

test_that("a long legend title is given the width it is set at", {
  layer <- .tile_layer("L1", "ward", "Set1")
  md <- .annot_fixture()$meta
  width <- function(title) {
    layer$title <- title
    tree_plot$tree_legend_width_in(list(layer), md, 9, 5.5)
  }
  expect_gt(width("Ast Piperacillin Tazobactam,"), width("Ast Piperacillin"))
})

test_that("a mapping's scale runs backwards, and takes the colours picked for it", {
  impl <- attr(tree_plot, "namespace")
  scale <- function(values, palette = "viridis", ...) {
    impl$tree_scale(values, palette, "fill", layer = list(...))
  }
  ends <- function(s) s$palette(c(0, 1))
  for (p in c("viridis", "Blues")) {
    expect_identical(ends(scale(1:9, p, reverse = TRUE)), rev(ends(scale(1:9, p))))
  }
  s <- scale(c("R", "S", "I", NA), "Set1", colors = list(R = "#D7191C"))
  cols <- s$palette(4)
  expect_identical(cols[["R"]], "#D7191C")
  expect_identical(cols[[tree_plot$MISSING_LABEL]], tree_plot$MISSING_COLOR)
})
