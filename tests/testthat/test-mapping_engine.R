box::use(
  rlang[`%||%`],
  testthat[
    expect_false,
    expect_identical,
    expect_length,
    expect_null,
    expect_no_warning,
    expect_true,
    test_that
  ],
)
box::use(
  app / logic / field_profile,
  app / logic / mapping_engine,
  app / logic / tree_plot,
)

# One profile row, built the way field_profiles() would, for a column with
# `levels` distinct values across `n` isolates.
prof <- function(levels, n = 40, type = "text", field = "v", continuous = NULL) {
  vals <- rep(sprintf("g%02d", seq_len(levels)), length.out = n)
  md <- data.frame(isolate = sprintf("i%03d", seq_len(n)), stringsAsFactors = FALSE)
  md[[field]] <- vals
  p <- field_profile$field_profiles(md, types = stats::setNames(type, field))
  row <- p[p$field == field, , drop = FALSE]
  if (!is.null(continuous)) {
    row$continuous <- continuous
  }
  row
}

layers_of <- function(...) {
  specs <- list(...)
  out <- list()
  for (i in seq_along(specs)) {
    l <- mapping_engine$assign_mapping_layer(specs[[i]], out, id = paste0("L", i))
    out <- c(out, list(l))
  }
  out
}

# --- Which aesthetic ---------------------------------------------------------

test_that("a narrow variable takes shape, the scarcest aesthetic", {
  # Shape has a hard ceiling of six, so a variable that can use it should,
  # leaving the unbounded colour aesthetics for variables that cannot.
  l <- mapping_engine$assign_mapping_layer(prof(4))
  expect_identical(l$aesthetic, "tippoint_shape")
})

test_that("a wide variable takes a tile strip, not a colour", {
  # The reported case: 46 countries. Forty-six coloured 2 mm characters is
  # noise; a band of shades beside the tree is a gradient a reader can follow.
  l <- mapping_engine$assign_mapping_layer(prof(46, n = 346))
  expect_identical(l$aesthetic, "tile")
  expect_identical(l$family, "Gradient")
})

test_that("a mid-width variable colours the label", {
  l <- mapping_engine$assign_mapping_layer(prof(8))
  expect_identical(l$aesthetic, "tiplab_color")
  expect_identical(l$family, "Qualitative")
})

test_that("a continuous variable never lands on shape", {
  l <- mapping_engine$assign_mapping_layer(prof(5, continuous = TRUE))
  expect_false(identical(l$aesthetic, "tippoint_shape"))
  expect_identical(l$family, "Gradient")
})

test_that("a variable unique to every isolate is offered no aesthetic at all", {
  expect_length(mapping_engine$eligible_aesthetics(prof(40, n = 40)), 0L)
  expect_null(mapping_engine$assign_mapping_layer(prof(40, n = 40)))
})

test_that("a constant variable still takes an aesthetic", {
  # It groups trivially into one bucket rather than being hidden outright —
  # useful to confirm a trait every isolate here shares.
  l <- mapping_engine$assign_mapping_layer(prof(1))
  expect_identical(l$aesthetic, "tippoint_shape")
})

test_that("each exclusive aesthetic is claimed at most once", {
  # A tip has one label, one point colour and one shape; those cannot repeat.
  ls <- layers_of(prof(3, field = "a"), prof(4, field = "b"),
    prof(5, field = "c"), prof(6, field = "d"))
  aes <- vapply(ls, function(l) l$aesthetic, character(1))
  excl <- aes[!aes %in% mapping_engine$REPEATABLE_AESTHETICS]
  expect_identical(length(unique(excl)), length(excl))
})

test_that("tile strips stack, up to their own limit", {
  # Several strips side by side is the normal way to read a few categorical
  # variables against a tree, so `tile` is the one aesthetic that repeats.
  n_wide <- mapping_engine$MAX_TILES + 2L
  wide <- lapply(
    seq_len(n_wide),
    function(i) prof(20, n = 300, field = paste0("t", i))
  )
  ls <- do.call(layers_of, wide)
  tiles <- Filter(function(l) identical(l$aesthetic, "tile"), ls)
  expect_identical(length(tiles), mapping_engine$MAX_TILES)
})

test_that("a layer past the ceiling has nowhere to go", {
  # Three exclusive aesthetics plus MAX_TILES strips, and then no more: every
  # strip widens the canvas, so the tree's share of the page shrinks with each.
  specs <- lapply(
    seq_len(mapping_engine$MAX_LAYERS),
    function(i) prof(if (i <= 3) i + 2 else 20, n = 300, field = paste0("f", i))
  )
  ls <- do.call(layers_of, specs)
  expect_identical(length(ls), mapping_engine$MAX_LAYERS)
  expect_null(mapping_engine$assign_mapping_layer(prof(3, field = "z"), ls))
})

# --- Which palette -----------------------------------------------------------

test_that("two colour layers never share a palette", {
  # Same family, so the ring is the only thing keeping them apart.
  ls <- layers_of(prof(8, field = "a"), prof(8, field = "b"))
  pals <- vapply(ls, function(l) l$palette %||% "", character(1))
  expect_identical(length(unique(pals)), 2L)

  # And again for the generated family.
  wide <- layers_of(prof(30, n = 300, field = "a"),
    prof(40, n = 300, field = "b"))
  wpals <- vapply(wide, function(l) l$palette %||% "", character(1))
  expect_identical(length(unique(wpals)), 2L)
})

test_that("a shape layer contributes no palette to collide with", {
  l <- mapping_engine$assign_mapping_layer(prof(4))
  expect_null(l$palette)
})

test_that("the palette family follows the level count", {
  expect_identical(mapping_engine$palette_family(prof(9)), "Qualitative")
  # Past the smallest brewer palette a tabulated scale runs out of colours.
  expect_identical(mapping_engine$palette_family(prof(10)), "Gradient")
})

# --- The reported bug, caught at the decision --------------------------------

test_that("no palette overflows, however many levels it is asked for", {
  # This is the exact console warning the user reported:
  #   "n too large, allowed maximum for palette Set1 is 9"
  # which left 37 of 46 countries grey.
  expect_no_warning(cols <- tree_plot$tree_discrete_colors("Set1", 46))
  expect_length(cols, 46L)
  expect_identical(length(unique(cols)), 46L)
})

test_that("a palette within capacity is unchanged", {
  # The fix must not repaint trees that were already correct.
  expect_identical(
    tree_plot$tree_discrete_colors("Set1", 5),
    RColorBrewer::brewer.pal(5, "Set1")
  )
})

# --- Rebalancing -------------------------------------------------------------

test_that("rebalancing leaves a layer the user edited exactly as it was", {
  ls <- layers_of(prof(4, field = "a"), prof(8, field = "b"))
  ls[[1]]$auto <- FALSE
  ls[[1]]$palette <- "Accent"
  ls[[1]]$aesthetic <- "tile"

  md <- data.frame(
    isolate = sprintf("i%03d", 1:40),
    a = rep(sprintf("g%d", 1:4), length.out = 40),
    b = rep(sprintf("h%d", 1:8), length.out = 40),
    stringsAsFactors = FALSE
  )
  out <- mapping_engine$rebalance_layers(ls, field_profile$field_profiles(md))

  expect_identical(out[[1]], ls[[1]])
  # And the automatic one moves off the aesthetic the pinned one now holds.
  expect_false(identical(out[[2]]$aesthetic, "tile"))
})

test_that("rebalancing never drops a layer", {
  ls <- layers_of(prof(3, field = "a"), prof(4, field = "b"))
  md <- data.frame(
    isolate = sprintf("i%03d", 1:40),
    a = rep(sprintf("g%d", 1:3), length.out = 40),
    b = rep(sprintf("h%d", 1:4), length.out = 40),
    stringsAsFactors = FALSE
  )
  out <- mapping_engine$rebalance_layers(ls, field_profile$field_profiles(md))
  expect_identical(length(out), 2L)
  expect_identical(vapply(out, function(l) l$field, character(1)), c("a", "b"))
})

# --- Explaining a refusal ----------------------------------------------------

test_that("an unavailable aesthetic says why", {
  # A dialog that silently omits the option leaves the user to guess, which is
  # the failure this rewrite exists to fix.
  msg <- mapping_engine$aesthetic_block_reason(prof(46, n = 346),
    "tippoint_shape")
  expect_true(grepl("46", msg))
  expect_null(mapping_engine$aesthetic_block_reason(prof(4), "tippoint_shape"))
})

# --- Grouping a date -----------------------------------------------------

# A date column spanning `days` at one isolate per step, profiled as a date.
date_prof <- function(n = 40, by = 9, field = "sample_collection_date") {
  vals <- as.character(
    seq(as.Date("2024-01-01"), by = paste(by, "days"), length.out = n)
  )
  md <- data.frame(isolate = sprintf("i%03d", seq_len(n)),
    stringsAsFactors = FALSE)
  md[[field]] <- vals
  p <- field_profile$field_profiles(md)
  list(profile = p[p$field == field, , drop = FALSE], values = vals, meta = md)
}

test_that("a raw collection date groups nothing, which is the reported bug", {
  d <- date_prof()
  # One distinct date per isolate, so every group is a singleton.
  expect_false(d$profile$groupable)
  expect_true(d$profile$continuous)
})

test_that("binning turns a date into the discrete variable it now is", {
  d <- date_prof()
  g <- mapping_engine$granularity_profile(d$profile, d$values, "month")

  expect_identical(g$levels, 12L)
  expect_false(g$continuous)
  expect_true(g$groupable)
  # Twelve months is past the six-shape ceiling.
  expect_false(g$shapeable)

  # A year collapses them far enough to take a shape.
  y <- mapping_engine$granularity_profile(d$profile, d$values, "year")
  expect_true(y$shapeable)
})

test_that("granularity_profile leaves a non-date, or an unbinned date, alone", {
  d <- date_prof()
  expect_identical(mapping_engine$granularity_profile(d$profile, d$values, NULL),
    d$profile)
  expect_identical(
    mapping_engine$granularity_profile(d$profile, d$values, "none"),
    d$profile
  )
  # A text column is not a date however it is labelled.
  expect_identical(mapping_engine$granularity_profile(prof(4), NULL, "month"),
    prof(4))
})

test_that("a date that groups but groups badly is binned too", {
  # The reported bug. The old rule only binned a date that grouped *nothing* —
  # one distinct value per isolate. 213 collection dates across 253 isolates
  # pass that test, so they arrived raw: a continuous scale whose legend is
  # three quantiles, over 213 near-identical colours.
  n <- 60
  set.seed(4)
  vals <- as.character(as.Date("2011-01-01") + sample(3650, 40))
  vals <- c(vals, vals[1:20])
  md <- data.frame(
    isolate = sprintf("i%03d", seq_len(n)),
    sample_collection_date = vals,
    stringsAsFactors = FALSE
  )
  p <- field_profile$field_profiles(md)
  p <- p[p$field == "sample_collection_date", , drop = FALSE]
  # It does group — that is the point — and still cannot be read raw.
  expect_true(p$groupable)
  expect_true(p$levels > 12L)

  l <- mapping_engine$assign_mapping_layer(p, values = vals)
  expect_identical(l$granularity, "year")
  expect_false(l$continuous)
  expect_true(l$n_levels <= 12L)
})

test_that("picking a date produces a mapping instead of a dead end", {
  # Without a granularity the raw column is refused outright, which is what
  # made every date variable unusable.
  d <- date_prof()
  expect_null(mapping_engine$assign_mapping_layer(d$profile))

  l <- mapping_engine$assign_mapping_layer(d$profile, values = d$values)
  expect_identical(l$granularity, "month")
  expect_identical(l$n_levels, 12L)
  expect_false(l$continuous)
  expect_identical(l$transform, "as_date")
})

test_that("changing the granularity re-derives what binning changes", {
  d <- date_prof()
  l <- mapping_engine$assign_mapping_layer(d$profile, values = d$values)

  y <- mapping_engine$set_layer_granularity(l, "year", d$values)
  expect_identical(y$granularity, "year")
  expect_identical(y$n_levels, 1L)
  expect_false(y$continuous)

  # Back to the exact date: continuous again, and no granularity recorded.
  none <- mapping_engine$set_layer_granularity(l, "none", d$values)
  expect_null(none$granularity)
  expect_true(none$continuous)
})

test_that("a palette follows the variable across the continuous boundary", {
  d <- date_prof()
  l <- mapping_engine$assign_mapping_layer(d$profile, values = d$values)
  l$aesthetic <- "tiplab_color"
  l$palette <- "viridis"
  l$family <- "Gradient"

  # A year is one level, which a qualitative palette can carry.
  y <- mapping_engine$set_layer_granularity(l, "year", d$values)
  expect_identical(y$family, "Qualitative")
  expect_true(y$palette %in% mapping_engine$PALETTE_RINGS$Qualitative)
})

test_that("set_layer_granularity ignores a variable that is not a date", {
  l <- mapping_engine$assign_mapping_layer(prof(4))
  expect_identical(mapping_engine$set_layer_granularity(l, "month", NULL), l)
})

test_that("a rebalance keeps the granularity the user chose", {
  # rebalance_layers() rebuilds automatic layers from the profile, and the
  # granularity is the one thing on them that the profile cannot supply.
  d <- date_prof()
  l <- mapping_engine$assign_mapping_layer(d$profile, values = d$values)
  p <- field_profile$field_profiles(d$meta)

  out <- mapping_engine$rebalance_layers(list(l), p, "tree", d$meta)
  expect_identical(out[[1]]$granularity, "month")
  expect_identical(out[[1]]$n_levels, 12L)
})

test_that("a refused date says how to make it work", {
  d <- date_prof()
  msg <- mapping_engine$aesthetic_block_reason(d$profile, "tippoint_shape")
  expect_true(grepl("month", msg))
})

# --- Too many tips for the per-tip channels ----------------------------------

test_that("a crowded tree maps onto the tile strip, not onto its tips", {
  # A tip point is a few pixels across and a tip label a couple of millimetres
  # tall, and both shrink as rows are added. Past TIP_MAPPING_MAX neither can
  # carry a variable, so the automatic choice is the one channel whose width
  # comes from the canvas rather than from the tip count.
  crowded <- mapping_engine$TIP_MAPPING_MAX + 1L

  # A four-level variable would otherwise take shape, the scarcest aesthetic.
  expect_identical(
    mapping_engine$assign_mapping_layer(prof(4), n_units = crowded)$aesthetic,
    "tile"
  )
  # An eight-level one would otherwise take the tip labels' colour.
  expect_identical(
    mapping_engine$assign_mapping_layer(prof(8), n_units = crowded)$aesthetic,
    "tile"
  )
  expect_identical(
    mapping_engine$assign_mapping_layer(
      prof(4), n_units = mapping_engine$TIP_MAPPING_MAX
    )$aesthetic,
    "tippoint_shape"
  )
  # Nothing said, nothing assumed: the count is the caller's to supply.
  expect_identical(
    mapping_engine$assign_mapping_layer(prof(4))$aesthetic,
    "tippoint_shape"
  )
})

test_that("a crowded tree still offers the per-tip channels to the user", {
  # Demoted, not withdrawn: the edit dialog lists all four, because mapping tip
  # colour on three hundred tips is a deliberate choice and this is a default.
  crowded <- mapping_engine$TIP_MAPPING_MAX + 1L
  free <- mapping_engine$eligible_aesthetics(
    prof(4), character(0), "tree", crowded
  )

  expect_identical(free[[1]], "tile")
  expect_true(all(mapping_engine$AESTHETIC_POOL %in% free))
})

test_that("more variables than tile strips fall back to the tip channels", {
  # The strips run out at MAX_TILES, and the one past it is better drawn badly
  # than not drawn at all.
  crowded <- mapping_engine$TIP_MAPPING_MAX + 1L
  over <- mapping_engine$MAX_TILES + 1L
  out <- list()
  for (i in seq_len(over)) {
    out <- c(out, list(mapping_engine$assign_mapping_layer(
      prof(4, field = paste0("v", i)),
      out,
      id = paste0("L", i),
      n_units = crowded
    )))
  }
  aes <- vapply(out, function(l) l$aesthetic, character(1))

  expect_identical(sum(aes == "tile"), mapping_engine$MAX_TILES)
  expect_identical(aes[[over]], "tippoint_shape")
})

test_that("a rebalance on a crowded tree moves automatic layers to the tiles", {
  # Deleting a layer re-derives the automatic ones, and the tip count is part
  # of that derivation — otherwise the rebuild would put them back on the tips.
  crowded <- mapping_engine$TIP_MAPPING_MAX + 1L
  md <- data.frame(
    isolate = sprintf("i%03d", seq_len(40)),
    v = rep(letters[1:4], length.out = 40),
    stringsAsFactors = FALSE
  )
  p <- field_profile$field_profiles(md)
  ls <- list(mapping_engine$assign_mapping_layer(prof(4)))
  expect_identical(ls[[1]]$aesthetic, "tippoint_shape")

  out <- mapping_engine$rebalance_layers(ls, p, "tree", md, crowded)
  expect_identical(out[[1]]$aesthetic, "tile")
})

# --- Channels the plot is not drawing ----------------------------------------

test_that("a channel the plot does not draw is never assigned", {
  # Tip labels switched off: a tip-label colour mapping would be drawn onto
  # nothing, and its scale would have no geom behind it.
  l <- mapping_engine$assign_mapping_layer(
    prof(8), off = "tiplab_color"
  )
  expect_false(identical(l$aesthetic, "tiplab_color"))
  expect_false(
    "tiplab_color" %in%
      mapping_engine$eligible_aesthetics(
        prof(8), character(0), "tree", NULL, "tiplab_color"
      )
  )
  # Withdrawn, not demoted: unlike the crowded-tree rule, this one is about
  # what the plot can draw at all.
  expect_true(
    "tiplab_color" %in% mapping_engine$eligible_aesthetics(prof(8))
  )
})

test_that("a mapping stranded on a withdrawn channel is moved, pinned or not", {
  # Switching the labels off after mapping onto them left the layer on a
  # channel the plot no longer draws: no marks, no legend, and a sidebar card
  # claiming otherwise.
  md <- data.frame(
    isolate = sprintf("i%03d", seq_len(40)),
    v = rep(letters[1:8], length.out = 40),
    stringsAsFactors = FALSE
  )
  p <- field_profile$field_profiles(md)
  l <- mapping_engine$assign_mapping_layer(prof(8))
  expect_identical(l$aesthetic, "tiplab_color")

  for (pinned in c(FALSE, TRUE)) {
    l$auto <- !pinned
    out <- mapping_engine$rebalance_layers(
      list(l), p, "tree", md, NULL, "tiplab_color"
    )
    expect_false(identical(out[[1]]$aesthetic, "tiplab_color"))
    # Handed back to the engine, so the channel can be re-picked if it returns.
    expect_true(out[[1]]$auto)
  }
})

# --- the AMR heatmap's medium -------------------------------------------------

test_that("the AMR medium offers one repeatable strip", {
  expect_identical(
    names(mapping_engine$aesthetic_labels("amr")),
    "annotation"
  )
  # Several strips side by side is the normal reading, so the channel is not
  # used up by the layer already on it.
  taken <- rep("annotation", 3L)
  expect_identical(
    mapping_engine$eligible_aesthetics(prof(4), taken, "amr"),
    "annotation"
  )
})

test_that("the AMR medium stops at its cap", {
  full <- rep("annotation", mapping_engine$max_layers("amr"))
  expect_length(
    mapping_engine$eligible_aesthetics(prof(4), full, "amr"),
    0L
  )
})

test_that("a variable that groups nothing gets no strip", {
  # One distinct value per isolate: it labels them, it cannot group them.
  unique_col <- prof(40, n = 40)
  expect_length(
    mapping_engine$eligible_aesthetics(unique_col, character(0), "amr"),
    0L
  )
  expect_null(
    mapping_engine$assign_mapping_layer(unique_col, list(), "L1", "amr")
  )
})

# --- the epi medium ----------------------------------------------------------

test_that("the epi medium offers one exclusive bar fill", {
  expect_identical(
    names(mapping_engine$aesthetic_labels("epi")),
    "bar_fill"
  )
  expect_identical(mapping_engine$max_layers("epi"), 1L)
  # A curve's bars are already a stack, so the fill does not stack again: once
  # a variable holds it there is nothing left to give a second one.
  expect_length(
    mapping_engine$eligible_aesthetics(prof(4), "bar_fill", "epi"),
    0L
  )
  expect_identical(
    mapping_engine$eligible_aesthetics(prof(4), character(0), "epi"),
    "bar_fill"
  )
})

test_that("an epi layer carries a palette of its own", {
  # The channel has to be in COLOR_AESTHETICS or the layer comes out with no
  # palette at all, which is what the AMR strips did.
  expect_true("bar_fill" %in% mapping_engine$COLOR_AESTHETICS)

  layer <- mapping_engine$assign_mapping_layer(prof(4), list(), "L1", "epi")
  expect_identical(layer$aesthetic, "bar_fill")
  expect_true(nzchar(layer$palette %||% ""))
  expect_identical(layer$family, "Qualitative")
})

test_that("every medium's colour channel carries a palette", {
  # Listed by hand, COLOR_AESTHETICS went stale the moment a medium was added.
  for (m in names(mapping_engine$MAPPING_MEDIA)) {
    expect_true(all(
      mapping_engine$MAPPING_MEDIA[[m]]$color %in%
        mapping_engine$COLOR_AESTHETICS
    ))
  }
})

test_that("a variable that groups nothing gets no bar fill", {
  unique_col <- prof(40, n = 40)
  expect_null(
    mapping_engine$assign_mapping_layer(unique_col, list(), "L1", "epi")
  )
})

test_that("a given granularity overrides the one the engine would choose", {
  # Rebuilding a saved layer: the grouping the plot was drawn with is a fact
  # about that plot. A date the automatic rule cannot group at all — six dates
  # across six isolates — is exactly the one a saved coarser grouping rescues,
  # and a layer refused up front cannot be corrected afterwards.
  values <- c(
    "2026-01-05", "2026-01-06", "2026-01-20",
    "2026-01-21", "2026-02-01", "2026-02-02"
  )
  md <- data.frame(
    isolate = sprintf("i%d", seq_along(values)),
    d = values,
    stringsAsFactors = FALSE
  )
  p <- field_profile$field_profiles(md, types = c(isolate = "text", d = "date"))
  row <- p[p$field == "d", , drop = FALSE]

  expect_null(
    mapping_engine$assign_mapping_layer(row, list(), "L1", "epi", values)
  )

  saved <- mapping_engine$assign_mapping_layer(
    row, list(), "L1", "epi", values, granularity = "month"
  )
  expect_identical(saved$granularity, "month")
  expect_identical(saved$n_levels, 2L)
  expect_false(saved$continuous)
})

test_that("a granularity given for a non-date is ignored", {
  layer <- mapping_engine$assign_mapping_layer(
    prof(4), list(), "L1", "epi", granularity = "month"
  )
  expect_null(layer$granularity)
})

# --- Batch selection (multi-select picker) ------------------------------------

# A profile frame of several fields, as the picker's choices would carry.
profs_of <- function(...) {
  specs <- list(...)
  do.call(rbind, lapply(names(specs), function(f) {
    s <- specs[[f]]
    prof(s$levels, field = f, continuous = s$continuous)
  }))
}

id_source <- function() {
  n <- 0L
  function() {
    n <<- n + 1L
    paste0("L", n)
  }
}

fields_of <- function(layers) vapply(layers, function(l) l$field, character(1))

test_that("capacity is the medium's ceiling less the channels switched off", {
  expect_identical(mapping_engine$mapping_capacity("tree"), 13L)
  expect_identical(mapping_engine$mapping_capacity("tree", "tiplab_color"), 12L)
  expect_identical(mapping_engine$mapping_capacity("amr"), 10L)
  expect_identical(mapping_engine$mapping_capacity("mst"), 1L)
})

test_that("a batch adds every ticked field, in order, with distinct palettes", {
  p <- profs_of(a = list(levels = 4), b = list(levels = 8), c = list(levels = 20))
  res <- mapping_engine$apply_mapping_selection(
    list(), c("a", "b", "c"), p, new_id = id_source()
  )
  expect_identical(fields_of(res$layers), c("a", "b", "c"))
  expect_length(res$skipped, 0)
  pals <- unlist(lapply(res$layers, function(l) l$palette))
  expect_identical(anyDuplicated(pals), 0L)
  expect_identical(res$layers[[1]]$aesthetic, "tippoint_shape")
})

test_that("an unchanged selection is a no-op, returning the same list", {
  p <- profs_of(a = list(levels = 4), b = list(levels = 8))
  first <- mapping_engine$apply_mapping_selection(
    list(), c("a", "b"), p, new_id = id_source()
  )$layers
  again <- mapping_engine$apply_mapping_selection(
    first, c("b", "a"), p, new_id = function() stop("no id should be minted")
  )
  expect_identical(again$layers, first)
})

test_that("unticking removes the layer, edits and all, and keeps the rest", {
  p <- profs_of(a = list(levels = 4), b = list(levels = 8))
  ls <- mapping_engine$apply_mapping_selection(
    list(), c("a", "b"), p, new_id = id_source()
  )$layers
  ls[[2]]$auto <- FALSE
  res <- mapping_engine$apply_mapping_selection(ls, "a", p, new_id = id_source())
  expect_identical(fields_of(res$layers), "a")
  res <- mapping_engine$apply_mapping_selection(ls, "b", p, new_id = id_source())
  expect_identical(res$layers[[1]], ls[[2]])
  expect_length(
    mapping_engine$apply_mapping_selection(ls, NULL, p, new_id = id_source())$layers,
    0
  )
})

test_that("past the cap, what fits is added and the rest is named", {
  specs <- stats::setNames(
    rep(list(list(levels = 20)), 12),
    sprintf("f%02d", 1:12)
  )
  p <- do.call(profs_of, specs)
  res <- mapping_engine$apply_mapping_selection(
    list(), p$field, p, medium = "amr", new_id = id_source()
  )
  expect_length(res$layers, 10)
  expect_identical(res$skipped, p$label[11:12])
})

test_that("an ungroupable field is skipped, not mapped", {
  p <- profs_of(a = list(levels = 4), u = list(levels = 40))
  res <- mapping_engine$apply_mapping_selection(
    list(), c("a", "u"), p, new_id = id_source()
  )
  expect_identical(fields_of(res$layers), "a")
  expect_identical(res$skipped, p$label[p$field == "u"])
})

test_that("channels switched off lower the ceiling", {
  # One narrow variable for shape; the rest only fit colour or a strip.
  specs <- stats::setNames(
    c(list(list(levels = 4)), rep(list(list(levels = 20)), 13)),
    sprintf("f%02d", 1:14)
  )
  p <- do.call(profs_of, specs)
  res <- mapping_engine$apply_mapping_selection(
    list(), p$field, p, off = "tiplab_color", new_id = id_source()
  )
  expect_length(res$layers, 12)
  expect_length(res$skipped, 2)
  expect_false(any(vapply(res$layers, function(l) l$aesthetic, "") == "tiplab_color"))
})

# --- Sharing one colour scale ------------------------------------------------

ast_md <- function(n = 24) {
  data.frame(
    isolate = sprintf("i%02d", seq_len(n)),
    a = rep(c("R", "S", "I"), length.out = n),
    b = rep(c("S", "I", "R", "R", ""), length.out = n),
    c = rep(c("I", "R", "S", "S"), length.out = n),
    other = rep(c("x", "y", "z"), length.out = n),
    stringsAsFactors = FALSE
  )
}

ast_layers <- function(md, fields = c("a", "b", "other", "c")) {
  i <- 0L
  mapping_engine$apply_mapping_selection(
    list(), fields, field_profile$field_profiles(md), "amr", md,
    new_id = function() {
      i <<- i + 1L
      paste0("L", i)
    }
  )$layers
}

palettes <- function(layers) vapply(layers, function(l) l$palette, character(1))
keyed <- function(layers, md) {
  vapply(
    mapping_engine$with_legend_keys(layers, md),
    function(l) !is.null(l$legend_key), logical(1)
  )
}

test_that("variables with the same values share a palette, others do not", {
  md <- ast_md()
  p <- palettes(ast_layers(md))
  expect_identical(p[c(2, 4)], p[c(1, 1)])
  expect_false(p[[3]] == p[[1]])
  expect_identical(keyed(ast_layers(md), md), c(TRUE, TRUE, FALSE, TRUE))

  # A subset is not a match.
  md$b[md$b == "I"] <- "S"
  expect_identical(keyed(ast_layers(md), md), c(TRUE, FALSE, FALSE, TRUE))
})

test_that("a palette picked for a sharing layer reaches its whole group", {
  md <- ast_md()
  before <- ast_layers(md)
  after <- before
  after[[2]]$palette <- "Accent"
  after[[2]]$auto <- FALSE
  out <- mapping_engine$settle_layer_sharing(before, after, "L2", TRUE, md)
  out <- mapping_engine$rebalance_layers(
    out, field_profile$field_profiles(md), "amr", md
  )
  expect_identical(palettes(out)[c(1, 2, 4)], rep("Accent", 3))
  expect_false(palettes(out)[[3]] == "Accent")
})

test_that("a layer can leave the shared scale and come back", {
  md <- ast_md()
  prof <- field_profile$field_profiles(md)
  before <- ast_layers(md)
  edit <- function(layers, share) {
    after <- layers
    after[[2]]$auto <- FALSE
    out <- mapping_engine$settle_layer_sharing(layers, after, "L2", share, md)
    mapping_engine$rebalance_layers(out, prof, "amr", md)
  }
  left <- edit(before, FALSE)
  expect_identical(keyed(left, md), c(TRUE, FALSE, FALSE, TRUE))
  expect_false(palettes(left)[[2]] %in% palettes(left)[-2])

  back <- edit(left, TRUE)
  expect_identical(keyed(back, md), c(TRUE, TRUE, FALSE, TRUE))
  expect_identical(palettes(back)[[2]], palettes(back)[[1]])
})

test_that("layers saved before sharing existed keep their own colours", {
  md <- ast_md()
  old <- lapply(ast_layers(md, c("a", "b", "c")), function(l) {
    l$share <- FALSE
    l$auto <- FALSE
    l
  })
  old[[2]]$palette <- "Dark2"
  old[[3]]$palette <- "Set2"
  prof <- field_profile$field_profiles(md)
  expect_identical(mapping_engine$rebalance_layers(old, prof, "amr", md), old)
  expect_false(any(keyed(old, md)))
  # One switch brings the whole set together.
  on <- mapping_engine$settle_layer_sharing(old, old, "L2", TRUE, md)
  expect_true(all(keyed(on, md)))
})

# --- Colours picked for single values, and the palette's direction -----------

SIR <- list(I = "#FDAE61", R = "#D7191C", S = "#2C7BB6")

test_that("a layer's own colours replace the palette's, never the missing level's", {
  cols <- c(I = "#111111", R = "#222222", S = "#333333", "Not recorded" = "#9E9E9E")
  style <- function(...) mapping_engine$styled_colors(cols, list(...), "Not recorded")
  expect_identical(style(), cols)
  expect_identical(
    style(reverse = TRUE),
    c(I = "#333333", R = "#222222", S = "#111111", "Not recorded" = "#9E9E9E")
  )
  # A level nobody picked a colour for keeps the palette's.
  expect_identical(
    style(colors = list(R = "#D7191C", "Not recorded" = "#000000")),
    c(I = "#111111", R = "#D7191C", S = "#333333", "Not recorded" = "#9E9E9E")
  )
})

test_that("picked colours and direction belong to the shared scale", {
  md <- ast_md()
  prof <- field_profile$field_profiles(md)
  before <- ast_layers(md)
  edit <- function(layers, share = TRUE, ...) {
    after <- layers
    after[[2]][names(list(...))] <- list(...)
    after[[2]]$auto <- FALSE
    out <- mapping_engine$settle_layer_sharing(layers, after, "L2", share, md)
    mapping_engine$rebalance_layers(out, prof, "amr", md)
  }
  picked <- edit(before, colors = SIR, reverse = TRUE)
  for (i in c(1, 2, 4)) {
    expect_identical(picked[[i]]$colors, SIR)
    expect_true(picked[[i]]$reverse)
  }
  expect_null(picked[[3]]$colors)
  expect_identical(keyed(picked, md), c(TRUE, TRUE, FALSE, TRUE))

  # Recoloured on its own, it no longer reads off the others' legend.
  own <- edit(picked, share = FALSE, colors = rev(stats::setNames(SIR, c("S", "R", "I"))))
  expect_identical(keyed(own, md), c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(own[[1]]$colors, SIR)
  # Back in the group without picking any, it takes the group's.
  expect_identical(edit(own)[[2]]$colors, SIR)
})

test_that("picked colours go with the grouping they were picked for", {
  d <- date_prof()
  l <- mapping_engine$assign_mapping_layer(d$profile, medium = "amr", values = d$values)
  l <- mapping_engine$set_layer_granularity(l, "year", d$values)
  l$colors <- list("2020" = "#112233")
  same <- mapping_engine$set_layer_granularity(l, "year", d$values)
  expect_identical(same$colors, l$colors)
  expect_null(mapping_engine$set_layer_granularity(l, "month", d$values)$colors)
})
