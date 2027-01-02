# app/logic/tree_plot.R
#
# Render phylogenetic trees as ggtree/ggplot objects integrated with visual controls.
# Tree computation occurs upstream; this module handles rendering and auto-layout logic.

box::use(
  ggtree[
    ggtree,
    `%<+%`,
    geom_tiplab,
    geom_tippoint,
    geom_treescale,
    geom_rootedge,
    geom_hilight,
    gheatmap,
    theme_tree,
  ],
  ggtreeExtra[geom_fruit],
  ggnewscale[new_scale_color, new_scale_fill],
  ggplotify[as.ggplot],
  cowplot[draw_grob, ggdraw],
  ggplot2[
    aes,
    draw_key_blank,
    fortify,
    Geom,
    geom_text,
    geom_tile,
    geom_rect,
    geom_segment,
    ggplotGrob,
    ggproto,
    ggsave,
    guide_colourbar,
    guide_legend,
    layer,
    theme,
    element_text,
    element_rect,
    margin,
    unit,
    labs,
    scale_color_gradientn,
    scale_color_distiller,
    scale_color_manual,
    scale_fill_gradientn,
    scale_fill_distiller,
    scale_fill_manual,
    scale_shape_manual,
    scale_x_continuous,
    scale_y_continuous,
    expansion,
  ],
  ape[node.depth, node.depth.edgelength, root],
  stats[dist, hclust, isoreg, median, quantile, setNames],
  utils[head],
  RColorBrewer[brewer.pal, brewer.pal.info],
  viridisLite[viridis],
  grDevices[col2rgb, colorRampPalette, rgb],
  grid[
    convertX,
    convertY,
    delayGrob,
    gpar,
    grobTree,
    nullGrob,
    pointsGrob,
    textGrob,
    viewport
  ],
  rlang[`%||%`],
)

box::use(
  app /
    logic /
    amr_plot[
      AMR_CLUSTER_DISTANCE_DEFAULT,
      AMR_CLUSTER_METHOD_DEFAULT,
      AMR_CONFIDENCE_STATES,
      AMR_ELEMENT_TYPES,
      amr_confidence_palette,
      amr_fit_scale,
      amr_palette
    ],
  app / logic / date_bins[bin_date_values],
  app / logic / field_labels[field_labels_for],
  app / logic / logging[or_log],
  app / logic / mapping_engine[crowded_tips, styled_colors],
  app / logic / viz_fit,
  app / logic / viz_legend,
)

.viridis_scales <- c(
  "viridis",
  "magma",
  "plasma",
  "inferno",
  "cividis",
  "turbo",
  "mako"
)

.circular_layouts <- c("circular", "inward")

# The six shapes a mapping may use, ordered by how easily they are told apart
# at tip size: filled circle, triangle, square, diamond, then the two outlined
# ones. ggplot2's own default palette stops at six as well — past that it draws
# no shape at all and the surplus tips vanish, which is why the mapping engine
# never sends a wider variable here.
#' @export
TREE_SHAPES <- c(16, 17, 15, 18, 1, 2)

# --- Layout & Geometry Constants ---------------------------------------------

# Vertical row geometry (in inches and ratios)
#
# TIP_ROW_IN is the calibration the whole linear fit hangs off: the aspect is
# this times the tip count, and the row pitch it produces is what every type
# size is fitted to. It came down from 0.228 because the plots it produced were
# taller than they needed to be — a page of tree that has to be scrolled reads
# worse than a slightly tighter one that does not.
TIP_ROW_IN <- 0.14 # Target inches of plot height per tip

# The row pitch a tree with no isolate labels is fitted to instead.
#
# TIP_ROW_IN buys a row deep enough to set a name in. A tree whose names cannot
# be set at any legible size (`tree_auto_layout()` decides that, and past
# `TIP_MAPPING_MAX` tips so does the view) is paying for room it will not use —
# 253 isolates came out at the aspect ceiling, five times as tall as it is
# wide, to hold labels that are never drawn. Without them the only thing a row
# has to do is keep its branch a separate line from its neighbours, which takes
# about a third of the depth: the same tree at 2.5 shows the same topology and
# reads far better.
TIP_ROW_BARE_IN <- 0.055
TIP_USABLE <- 0.9 # Share of plot height available excluding margins/title
TIP_ROW_FILL <- 0.77 # Fraction of row pitch occupied by tip label text box

# Horizontal label reservation geometry
TIP_CHAR_EM <- 0.6 # Character width estimate (em) for accession/isolate labels

# A caption is one known string typed by the reader, so it is measured
# character by character (`viz_fit$string_em()`, Helvetica's own advances)
# rather than at the `TIP_CHAR_EM` mean, which runs a fifth short of an
# all-capital word — three letters drawn past the edge of the panel.
TIP_LABEL_FRAC <- 0.35 # Maximum fraction of panel width reserved for tip labels

# Air between a tip point and the isolate label that starts beside it, in
# millimetres of the finished plot.
#
# `geom_tiplab` anchors the label at the tip, so with no nudge its first glyph
# is drawn over the tip point. The gap is set as a physical length — like every
# type size in this module — and scales with the point, because a larger mark
# needs a wider berth. Converted to x-axis units at the point it is applied
# (the builder) and to a budget fraction where the label reserve is solved
# (`.tiplab_frac`), so the strip past the labels clears the nudge too.
TIPLAB_POINT_GAP_MM <- 0.8
TIPLAB_POINT_GAP_PER_SIZE <- 0.28

# Millimetres the isolate label is shifted clear of its tip point.
#
# `opts$tippoint_size` is already at this plot's scale (scale_tree_opts scales
# it with the other type sizes), so only the constant base term is multiplied
# by `.scale_of()` — scaling both would put a `k^2` on the per-size term and
# break the "same figure at another size" invariant the reserve depends on.
.tiplab_point_gap_mm <- function(opts) {
  if (!isTRUE(opts$tiplab_show)) {
    return(0)
  }
  k <- .scale_of(opts)
  pt <- suppressWarnings(as.numeric(
    opts$tippoint_size %||% (TREE_FIT_DEFAULTS$tippoint_size * k)
  ))
  if (!is.finite(pt) || pt < 0) {
    pt <- TREE_FIT_DEFAULTS$tippoint_size * k
  }
  TIPLAB_POINT_GAP_MM * k + TIPLAB_POINT_GAP_PER_SIZE * pt
}

# Most of a circular tree's radius the label ring may take.
#
# The two constraints on a radial label pull against each other through this
# one number: the label runs *outward*, so a longer ring lets it be set larger,
# while the tips it annotates sit on the circle *inside* the ring, whose
# circumference — and so the room between two labels — shrinks as the ring
# grows. `tree_auto_layout()` solves for the split where the two agree, and
# this is the ceiling on that solve: past it the tree is a knot in the middle
# of a wheel of text.
#
# The same number caps the reserve `.tiplab_frac()` asks for, because the fit
# and the reserve have to mean the same thing. Capping one and not the other is
# how the labels came to be drawn longer than the room kept for them.
TIP_RING_FRAC_MAX <- 0.55

# An inward tree's labels run from their tips *toward* the centre, so unlike a
# circular tree's they converge as they go: the room between two of them is the
# arc at their inner ends, not at their tips. Left to reach the middle they
# meet at a point and pile into a blot, which is what an inward tree of any
# size used to look like.
#
# INWARD_CORE_FRAC is the disc kept clear at the centre — the labels stop
# there, and that is the radius their spacing is solved at. INWARD_TREE_MIN is
# what the tree keeps whatever the labels ask for.
INWARD_CORE_FRAC <- 0.28
INWARD_TREE_MIN <- 0.3

#' Default Layout Parameters for Dynamic Sizing Controls
#' @export
TREE_FIT_DEFAULTS <- list(
  aspect = 0.6,
  tiplab_size = 4,
  branch_size = 4,
  tippoint_size = 4,
  zoom = 1,
  h = 0,
  # A closed circle. What a radial tree actually needs depends on the rings
  # drawn on it, which the layout fit knows nothing about — `tree_open_angle()`
  # solves it from those, and the view applies that answer over this one.
  open_angle = 0
)

# Both layouts draw edge to edge: the axis reserves room for whatever sits
# outside the tree, rather than the finished picture being scaled down to hide
# an overflow. Kept as named constants because they are what the fit returns
# and what a Reset restores, and those two must not drift apart.
LINEAR_ZOOM <- 1
LINEAR_H <- 0

# Branch line width, in ggplot2 linewidth units, and the tip count it is drawn
# at. A tree's branch count is its tip count, and they all have to fit the same
# page — so past a few dozen the stroke has to come down with them or the
# drawing fills in solid, which is what a few hundred tips in a circle did.
BRANCH_WIDTH <- 0.5
# The thinnest the branches are allowed to get. The preview is drawn at
# PLOT_RES, where this is a fraction of a pixel and reads as a fine grey line;
# the vector exports (cairo PDF/SVG) draw it crisp at any size. Below it the
# on-screen line fades toward nothing, so a thousand tips sit here and the
# reader drops it further by hand if the export needs finer still.
BRANCH_WIDTH_MIN <- 0.05
BRANCH_WIDTH_TIPS <- 60
# How hard the stroke falls with the tip count: in step with it, because that
# is how the crowding grows. A square-root fall came down far too slowly — a
# radial tree of a few hundred tips still filled in solid.
BRANCH_WIDTH_FALL <- 1

# The leader line's stroke, as a share of the tree's own.
#
# A leader is a guide rather than data — it carries the eye from a tip across
# the empty band to whatever is set beside it — so it is drawn lighter than the
# branch it leaves. ggtree's own default is a flat 0.5 whatever the tree holds,
# which past a few hundred tips is six times the stroke the branches have
# already been thinned to (`tree_branch_width()`), and the leaders then read as
# the drawing with the tree as a sketch under it.
LEADER_WIDTH_FRAC <- 0.6

# Millimetres of row a leader line needs to read as a line of its own.
#
# A dotted line's dots are as wide across as the line is thick and about three
# times that apart along it. Each tip's dots start at its own depth, so no two
# neighbouring rows are in phase, and once the rows are tighter than the dots
# are long every vertical slice through the band lands on ink in most of them:
# the field fills in. On a linear tree that reads as bars across the plot; on a
# radial one, where the same band is wrapped around a circle, it reads as the
# rings a thousand tips drew. Past this the leaders are left off — a row the
# eye cannot pick out is a row no leader can lead it along.
LEADER_MIN_PITCH_MM <- 1

#' The stroke a dendrogram of `n_leaves` is drawn with.
#'
#' One rule for both dendrograms on the figure. The tree's branches take it
#' from the tip count (`tree_auto_layout()` puts the answer in the sidebar,
#' where it stays the reader's to override); a clustered heatmap panel's
#' column dendrogram takes the *tree's* stroke, so the two read as one drawing
#' rather than as a tree with a hairline sketch under it — thinning only where
#' its own leaves are packed tighter than the tips are, which is the same
#' crowding this answers for either of them.
#'
#' @param n_leaves Integer. Leaves the dendrogram draws.
#' @return Numeric ggplot2 linewidth.
#' @export
tree_branch_width <- function(n_leaves) {
  n <- max(as.integer(n_leaves %||% 1L), 1L)
  round(
    .clamp(
      BRANCH_WIDTH * (BRANCH_WIDTH_TIPS / n)^BRANCH_WIDTH_FALL,
      BRANCH_WIDTH_MIN,
      BRANCH_WIDTH
    ),
    2
  )
}

# Fitting limits
TIP_GROWTH <- 1.5 # Cap size scaling relative to default (150%)
TIP_ASPECT_MIN <- 0.5 # Minimum allowed aspect ratio

#' How far the image may grow past the tree's own budget, in either direction.
#'
#' `tree_panel_width_in()` is a request, not a promise: without a ceiling, four
#' wide legends and three heatmap panels ask for a canvas no screen can show
#' and no export can rasterise. Past this the annotations share what is left.
#'
#' Here rather than in the view because the axis solve needs it too. Every
#' reserve measured in inches — the axis overhang, the caption column — is
#' solved against the panel the annotations *asked* for, and once the ceiling
#' bites that panel is not the one being drawn on.
#'
#' The factor every fixed-canvas engine shares (see app/logic/viz_fit.R).
#' @export
TREE_CANVAS_MAX_FACTOR <- viz_fit$CANVAS_MAX_FACTOR

# The tallest aspect ratio the fit will ask for — the sidebar slider's own
# ceiling (`ASPECT_MAX` in the view), not TREE_CANVAS_MAX_FACTOR. That one
# bounds how far the *annotations* may grow the canvas, a separate question
# from how tall a bare tree of a thousand branches may be drawn. The two were
# one number, and at 2.6 the rows of a thousand-tip tree packed to a couple of
# pixels and the branches filled in; 8 gives each branch a row it can be told
# apart in.
#
# Raised safely only because `tree_canvas_height_in()` now draws whatever
# aspect it is handed up to this: the fit and the drawing used to agree on 2.6
# by both stopping there, and when they drifted the fit solved a thousand tips
# onto 27.5in of paper while the image was cut to 14.3 and every row arrived
# half the height its type was chosen for.
TIP_ASPECT_MAX <- viz_fit$ASPECT_MAX
TIP_SIZE_MIN <- 0.5 # Minimum size threshold
TIP_SIZE_FLOOR <- 1.2 # Minimum text size for legibility flag

.clamp <- viz_fit$clamp

# The smallest isolate, branch and caption label worth setting, in millimetres
# before the design scale: this module's own floor on screen, the print
# target's text size on paper (rule P1).
.tip_floor_mm <- function(print = NULL) {
  if (is.null(print)) TIP_SIZE_FLOOR else print$text_pt / viz_fit$PT_PER_MM
}
.tip_floor <- function(opts) .tip_floor_mm(opts$print) * .scale_of(opts)

# The same for the labels of the header band, before the design scale: the
# functions that fit them take the scale on its own.
.header_floor <- function(opts) {
  if (is.null(opts$print)) HEADER_SIZE_MIN else .tip_floor_mm(opts$print)
}

# Type that answers to no slot (the distance axis, the scale bar, the node
# numbers), held to the print target.
.furniture_size <- function(opts, size) {
  size <- size * .type_of(opts)
  if (is.null(opts$print)) size else max(size, .tip_floor(opts))
}

# A linewidth at this plot's scale, held to the print target's minimum.
.stroke <- function(opts, width) {
  viz_fit$stroke(width, opts$print) * .scale_of(opts)
}

# The tree's own stroke, as every dendrogram and mark on the figure draws it.
.branch_stroke <- function(opts, n_tip) {
  .stroke(opts, opts$branch_width %||% tree_branch_width(n_tip))
}

# The most inches the canvas may stand along the tree's depth, which is the
# page's width unless the tree is turned.
.depth_max_in <- function(opts) {
  if (is.null(opts$print)) {
    return((opts$width_in %||% 5.5) * TREE_CANVAS_MAX_FACTOR)
  }
  if (tree_turned(opts)) opts$print$height_in else opts$print$width_in
}

#' Largest tip label a layout can carry, in millimetres.
#'
#' The one solve behind both halves of the tip-label rule. `tree_auto_layout()`
#' calls it to *choose* a size; `.tiplab_room()` calls it to find out whether a
#' size that has already been chosen will fit. They were separate arithmetic
#' once, and drifted: the fit measured a label against the ring it wanted while
#' the drawing measured it against the ring it got, so a radial tree hid labels
#' that fitted and drew labels that did not.
#'
#' Three geometries, one rule — the size is the smaller of what a row can hold
#' and what a label's own length allows:
#'
#' - **Linear.** Rows are the panel height over the tip count; width is the
#'   share of the budget the labels may claim, spread over the longest label.
#' - **Circular.** Everything is measured along the radius, and the label ring
#'   takes its outer part. The two constraints move in opposite directions as
#'   that ring grows — a longer ring sets a larger label, while the tips it
#'   annotates sit on the smaller circle *inside* it — so the largest legible
#'   type is exactly where they cross, and that crossing has a closed form.
#'   `k` is the ratio of what the two ask for at ring = 1 and ring = 0; they
#'   cross at k / (1 + k). This replaced a fixed guess that the tips sat at
#'   0.35 of the panel whatever the tree held, which is why a radial tree drew
#'   the same type size at twenty tips as at eighty and ran it off the canvas
#'   at both.
#' - **Inward.** The labels run from the rim *toward* the centre and stop at
#'   INWARD_CORE_FRAC of the radius, so they converge rather than diverge: the
#'   room between two of them is the arc at their inner ends, which does not
#'   move with the ring. There is no crossing to find — the row constraint is
#'   fixed and the ring only widens until the width constraint stops binding.
#'
#' @param n_tip Integer. Number of tips.
#' @param width_in Numeric. Tree-and-labels budget, in inches.
#' @param layout Character. Tree layout mode.
#' @param label_chars Numeric. Characters in the longest label.
#' @param aspect Numeric. The plot's aspect ratio; linear layouts only.
#' @param label_frac Numeric. Share of the budget the labels may claim. The fit
#'   asks for TIP_LABEL_FRAC, which is a design choice; the drawing is bounded
#'   by TIP_LABEL_AXIS_MAX, which is the hard limit. The gap between them is
#'   headroom the text-size control can spend.
#' @param gap_mm Numeric. Millimetres already spoken for by the tip-point nudge.
#' @param row_only Logical. Return the row constraint alone, which is what the
#'   element sizes fitted to the pitch (branch labels, tip points) answer to.
#' @return Numeric millimetres.
#' @export
tree_tiplab_room <- function(
  n_tip,
  width_in = 5.5,
  layout = "rectangular",
  label_chars = 20,
  aspect = 1,
  label_frac = NULL,
  gap_mm = 0,
  row_only = FALSE
) {
  n <- max(as.integer(n_tip %||% 1L), 1L)
  w <- if (is.null(width_in) || !is.finite(width_in) || width_in <= 0) {
    5.5
  } else {
    width_in
  }
  chars <- max(as.numeric(label_chars %||% 1), 1)
  radius_in <- w * TREE_RADIAL_FRAC
  # Each layout has its own ceiling on the labels' share, and only the linear
  # one is ever asked for a different number (the fit's 0.35 against the
  # drawing's 0.45). The radial ceilings are what the crossing is solved
  # against, so overriding those would change the fit rather than bound it.
  frac <- label_frac %||%
    if (identical(layout, "inward")) {
      1 - INWARD_CORE_FRAC - INWARD_TREE_MIN
    } else if (layout %in% .circular_layouts) {
      TIP_RING_FRAC_MAX
    } else {
      TIP_LABEL_FRAC
    }
  # Millimetres of label a given ring (or width share) buys, net of the nudge
  # that holds the label off its tip point.
  along <- function(run_in) {
    max(25.4 * run_in - gap_mm, 0) / (TIP_CHAR_EM * chars)
  }

  if (identical(layout, "inward")) {
    by_row <- TIP_ROW_FILL * 25.4 * 2 * pi * radius_in * INWARD_CORE_FRAC / n
    ring <- min(by_row * TIP_CHAR_EM * chars / (25.4 * radius_in), frac)
    by_width <- along(radius_in * max(ring, 0))
  } else if (layout %in% .circular_layouts) {
    k <- TIP_ROW_FILL * 2 * pi * TIP_CHAR_EM * chars / n
    ring <- min(k / (1 + k), frac)
    by_row <- TIP_ROW_FILL * 25.4 * 2 * pi * radius_in * (1 - ring) / n
    by_width <- along(radius_in * ring)
  } else {
    a <- suppressWarnings(as.numeric(aspect %||% 1))
    if (length(a) != 1L || !isTRUE(is.finite(a)) || a <= 0) {
      a <- 1
    }
    by_row <- TIP_ROW_FILL * 25.4 * TIP_USABLE * a * w / n
    by_width <- along(frac * w)
  }
  if (isTRUE(row_only)) by_row else min(by_row, by_width)
}

#' Calculate Auto-Fitted Layout Parameters
#'
#' Derives optimal aspect ratios, font sizes, and element scaling based on
#' dataset dimensions (tip count) and target device geometry.
#'
#' @param n_tip Integer. Number of tips in the phylogenetic tree.
#' @param width_in Numeric. Device panel width in inches. Default 5.5.
#' @param layout Character. Tree layout mode (e.g., "rectangular", "circular").
#' @param label_chars Numeric. Max expected character length of tip labels.
#' @param labels Logical. Whether the isolate labels are to be drawn, which
#'   decides how much height a row is worth buying. `NA`, the default, lets the
#'   fit answer it from the room the labels would have.
#'
#' @param print List from `viz_fit$print_target()`, or NULL. The page's height
#'   and smallest type bound the fit.
#' @param band_in Numeric. Inches of a printed page's height already taken by
#'   the annotations' headers (`tree_band_in()`).
#' @param turned Logical. Whether the tips run across the page.
#' @return List of calculated display parameters and legibility flags.
#' @export
tree_auto_layout <- function(
  n_tip,
  width_in = 5.5,
  layout = "rectangular",
  label_chars = 20,
  labels = NA,
  print = NULL,
  band_in = 0,
  turned = FALSE
) {
  n <- max(as.integer(n_tip %||% 1L), 1L)
  w <- if (is.null(width_in) || !is.finite(width_in) || width_in <= 0) {
    5.5
  } else {
    width_in
  }
  chars <- max(as.numeric(label_chars %||% 1), 1)

  circular <- layout %in% .circular_layouts
  floor_mm <- .tip_floor_mm(print)
  # Inches the tips may run to: a printed page stops them, and the headers
  # stand in the same height.
  run_max <- if (is.null(print)) {
    Inf
  } else {
    max((if (turned) print$width_in else print$height_in) - band_in, 1)
  }
  linear_aspect <- function(row_in) {
    # Turned on paper, the tips take the page's width whatever their number.
    run <- if (is.null(print) || !turned) min(n * row_in, run_max) else run_max
    .clamp(run / w, TIP_ASPECT_MIN, TIP_ASPECT_MAX)
  }
  # A row deep enough for the smallest type allowed, which a print target may
  # raise past the pitch the screen fit is calibrated to.
  row_in <- max(TIP_ROW_IN, 1.05 * floor_mm / (25.4 * TIP_ROW_FILL * TIP_USABLE))
  # A circular panel is square: the tree is a disc, so its height is its width.
  aspect <- if (circular) 1 else linear_aspect(row_in)

  # On paper the labels may take all the axis can spare them rather than the
  # share that looks best, since the alternative is no labels.
  label_frac <- if (!is.null(print) && !circular) TIP_LABEL_AXIS_MAX
  size <- tree_tiplab_room(n, w, layout, chars, aspect, label_frac)
  # Whether the labels earn the height the pitch above was buying for them.
  # Both halves of the view's own rule, so the aspect it applies and the labels
  # it draws are decided by the same test (see `refit_layout()`) — unless the
  # caller has already settled it, which is a switch the reader set by hand.
  wanted <- if (is.na(labels)) {
    size >= floor_mm && !crowded_tips(n)
  } else {
    isTRUE(labels)
  }
  if (!circular && !wanted) {
    aspect <- linear_aspect(TIP_ROW_BARE_IN)
    size <- tree_tiplab_room(n, w, layout, chars, aspect, label_frac)
  }
  by_row <- tree_tiplab_room(n, w, layout, chars, aspect, row_only = TRUE)

  # Scale element sizes while clamping maximum growth
  fit_size <- function(field, value) {
    cap <- floor(10 * TIP_GROWTH * TREE_FIT_DEFAULTS[[field]]) / 10
    .clamp(round(value, 1), TIP_SIZE_MIN, cap)
  }

  list(
    aspect = round(aspect, 1),
    tiplab_size = fit_size("tiplab_size", size),
    branch_size = fit_size("branch_size", by_row),
    tippoint_size = fit_size("tippoint_size", by_row),
    # Both layouts are drawn edge to edge now. The 0.95 shrink and the -0.05
    # nudge were a radial tree's only defence against its own labels — there
    # was no reserve keeping them inside the panel, so the whole picture was
    # scaled down and shoved left in the hope they would fit. The reserve does
    # that job properly (see .tiplab_xlim), and scaling on top of it only wastes
    # canvas.
    zoom = LINEAR_ZOOM,
    h = LINEAR_H,
    # Solved against the annotations by tree_open_angle(), not here: this fit
    # sees only the tree.
    open_angle = TREE_FIT_DEFAULTS$open_angle,
    # Thinner as the branches multiply, so they stay separate lines rather
    # than filling in.
    branch_width = tree_branch_width(n),
    labels_legible = size >= floor_mm
  )
}

# --- Legend keys ---------------------------------------------------------------
#
# How many keys each guide lists in the height it has, which keys, the gap key
# where a list was cut and the count on its title: shared with the AMR heatmap's
# legend column, and planned in app/logic/viz_legend.R. The tree's own names
# stay, as this module's API.

#' Keys a guide lists when nothing has told it how much room it has.
#' @export
LEGEND_MAX_KEYS <- viz_legend$LEGEND_MAX_KEYS

LEGEND_MIN_KEYS <- viz_legend$LEGEND_MIN_KEYS

#' Keys any one guide lists, however much room the box has.
#' @export
LEGEND_FULL_MAX <- viz_legend$LEGEND_FULL_MAX

#' The blank key that stands where a run of levels was left out.
#' @export
LEGEND_GAP_KEY <- viz_legend$LEGEND_GAP_KEY

#' Keys one guide may list, given the rows it has been budgeted.
#' @export
tree_legend_max_keys <- viz_legend$legend_max_keys

#' Keys each guide may list, sharing the rows the box has between them.
#' @export
tree_legend_key_budget <- viz_legend$legend_key_budget

#' The keys one guide should list, and what to say about the rest.
#'
#' `viz_legend$legend_breaks()`, with "Not recorded" as the level that always
#' keeps its key.
#'
#' @param levels Character vector of the scale's levels, in draw order.
#' @param values The mapped column, for the frequency order. Optional.
#' @param max_keys Integer. Keys this guide has room for.
#' @return list(breaks = <character>, hidden = <integer>, total = <integer>).
#' @export
tree_legend_breaks <- function(
  levels,
  values = NULL,
  max_keys = LEGEND_MAX_KEYS
) {
  viz_legend$legend_breaks(levels, values, max_keys, missing = MISSING_LABEL)
}

.legend_values <- viz_legend$legend_values

.legend_limits <- viz_legend$legend_limits

#' A guide title that says how many values it is not showing.
#' @export
tree_legend_title <- viz_legend$legend_title

#' Columns one guide's keys fold into.
#' @export
tree_legend_ncol <- viz_legend$legend_ncol

#' Calculate Rounded Scale Bar Width
#'
#' Returns a clean 1/2/5 step rounded interval at or below `x`.
#'
#' @param x Numeric target distance.
#' @return Numeric scale bar step.
#' @export
tree_nice_width <- function(x) {
  if (!is.finite(x) || x <= 0) {
    return(1)
  }
  mag <- 10^floor(log10(x))
  step <- c(1, 2, 5, 10)
  step[max(which(step * mag <= x))] * mag
}

# --- Whole-tree distance axis -------------------------------------------------
#
# An alternative to the scale bar, not a replacement for it — the two answer
# different questions and stay independently switchable.
#
# The scale bar (geom_treescale, above) shows what one representative distance
# looks like; reading any other distance off it means eyeballing a multiple of
# that one segment. A phylogram's x position is already cumulative allelic
# distance from the root — that is the entire premise of drawing branch
# lengths to scale rather than as a cladogram — so a real axis, ticked and
# labelled from 0 to the tree's own depth, only makes explicit what the
# drawing already encodes. That holds only while every branch is to scale: past
# a broken branch a position is no longer cumulative distance, so a tree drawn
# with breaks, or as topology only, does not get one (`tree_distance_marks()`).
#
# It does not fix the legibility problem a very unequal tree has, either: the
# ticks are still spaced linearly, so a cluster of near-zero branches still
# collapses to a few pixels near the origin. It is a more precise read-out of
# the same geometry, not a cure for what the geometry does to unequal data —
# that is still the branch labels' job, on the few branches wide enough to
# hold one.

AXIS_TICK_LEN <- 0.4 # Tick length below the axis line, in tip rows.
AXIS_LABEL_GAP <- 0.6 # Label clearance below the tick, in tip rows.
AXIS_TARGET_TICKS <- 6L

# Type size for the distance axis and the scale bar, in millimetres.
#
# Fixed, not fitted: both are a single row at the foot of the plot, so unlike a
# tip label they are not competing with n-1 others for the height. Taking them
# from `branch_size` — which *is* fitted to the tip pitch — is what shrank the
# axis to a smear on a tree with a few hundred tips, next to a legend that had
# stayed readable.
AXIS_LABEL_SIZE <- 2.9

# Points a ggplot2 point `stroke` of 1 draws: an lwd of 96 / 25.4 / 2.
POINT_STROKE_PT <- 96 / 25.4 / 2 * viz_fit$PT_PER_LWD

# The stroke of the distance axis, the scale bar and the root edge: ggplot2's
# own default, named so a print target can thicken it.
AXIS_LINE_WIDTH <- 0.5

# Type sizes for the internal node numbers, in millimetres: what they are set at
# where there is room for all of them, and the least they shrink to before the
# ones that still collide are left off.
NODE_LABEL_SIZE <- 3.88
NODE_LABEL_MIN <- 2.1

# Opacity of the tree under the node numbers.
NODE_VIEW_ALPHA <- 0.5


#' Round tick positions for a whole-tree distance axis
#'
#' `pretty()` picks the same human-friendly steps R's own axes use. Its result
#' can overshoot `max_x` by up to half a step, which `tree_nice_width()`'s
#' single value never has to worry about — a tick past the tree's own depth
#' would sit in the label reserve rather than over anything drawn, so it is
#' dropped rather than clipped.
#'
#' @param max_x Numeric. The tree's maximum x (the root sits at 0).
#' @param n Integer. Target tick count.
#' @return Numeric vector of break positions, ascending, within `[0, max_x]`.
#' @export
tree_axis_breaks <- function(max_x, n = AXIS_TARGET_TICKS) {
  if (!isTRUE(is.finite(max_x) && max_x > 0)) {
    return(numeric(0))
  }
  breaks <- pretty(c(0, max_x), n = n)
  breaks[breaks >= 0 & breaks <= max_x * 1.001]
}

# The ticks an axis has room to label. On screen the tree is always wide enough
# for the full count; on a page (`opts$axis_span_in`, `tree_print_opts()`) the
# count comes down until the numbers stand clear of each other.
.axis_breaks <- function(opts, max_x) {
  breaks <- tree_axis_breaks(max_x)
  n <- AXIS_TARGET_TICKS
  while (!is.null(opts$axis_span_in) && n > 1L && length(breaks) > 1L) {
    chars <- max(nchar(tree_branch_format(breaks, tree_branch_digits(breaks[breaks > 0]))))
    need_in <- 1.2 * chars * TIP_CHAR_EM * .furniture_size(opts, AXIS_LABEL_SIZE) / 25.4
    if (breaks[[2L]] / max_x * opts$axis_span_in >= need_in) {
      break
    }
    n <- n - 1L
    breaks <- tree_axis_breaks(max_x, n)
  }
  breaks
}

#' A ticked, labelled axis under the tree, to the same scale as the branches
#'
#' @param opts List. Resolved tree options.
#' @param max_x Numeric. The tree's own maximum x.
#' @param y0 Numeric. Row position of the axis line.
#' @return A list of ggplot2 layers, or NULL when switched off or degenerate.
tree_axis_layer <- function(opts, max_x, y0) {
  if (!isTRUE(opts$axis_show)) {
    return(NULL)
  }
  breaks <- .axis_breaks(opts, max_x)
  if (!length(breaks)) {
    return(NULL)
  }

  digits <- tree_branch_digits(breaks[breaks > 0])
  tick_y <- y0 - AXIS_TICK_LEN
  label_y <- tick_y - AXIS_LABEL_GAP

  line <- data.frame(x = 0, xend = max_x, y = y0, yend = y0)
  ticks <- data.frame(x = breaks, xend = breaks, y = y0, yend = tick_y)
  labels <- data.frame(
    x = breaks,
    y = label_y,
    label = tree_branch_format(breaks, digits)
  )

  seg <- function(d) {
    geom_segment(
      data = d,
      mapping = aes(
        x = .data[["x"]],
        xend = .data[["xend"]],
        y = .data[["y"]],
        yend = .data[["yend"]]
      ),
      inherit.aes = FALSE,
      color = opts$line_color,
      linewidth = viz_fit$stroke(AXIS_LINE_WIDTH, opts$print)
    )
  }

  list(
    seg(line),
    seg(ticks),
    geom_text(
      data = labels,
      mapping = aes(
        x = .data[["x"]],
        y = .data[["y"]],
        label = .data[["label"]]
      ),
      inherit.aes = FALSE,
      size = .furniture_size(opts, AXIS_LABEL_SIZE),
      angle = if (tree_turned(opts)) 90 else 0,
      hjust = if (tree_turned(opts)) 1 else 0.5,
      vjust = if (tree_turned(opts)) 0.5 else 1,
      color = opts$line_color
    )
  )
}

# --- Branch labels -----------------------------------------------------------
#
# Which branches carry their allelic distance in writing.
#
# The label layer leaves the geometry alone. How the branches are drawn — to
# scale, with the few outlying ones broken, or as topology only — is settled
# before the tree is built (see "Branch lengths as drawn" below). A log axis is
# not among the choices: it destroys additivity outright (a path's drawn length
# stops being the sum of its parts, and the scale bar stops meaning anything).
# A broken branch prints its true value with its break, not from this layer.
#
# So the length disparity is not the label layer's to fix, and it is not what
# was wrong. What was wrong is that labels were picked by *rank*: the longest
# `BRANCH_LABEL_MAX` branches, whatever they measured. In a tree where one
# branch holds almost the whole span, the 2nd through 25th longest are all
# hairlines inside the same tight cluster, drawn at nearly the same x and y —
# so their numbers printed on top of each other in a blot while the branches
# they belonged to were invisible.
#
# Legibility is geometry, not rank. A label is a box of type on the drawn
# figure, set only where that box fits along its own branch and touches no other
# branch, no node's connector and no label already set — all measured in
# millimetres, so one rule serves forty tips or a thousand, a column or a disc
# (`tree_branch_keep()`). A row count stood in for that once, and a row is not a
# distance: on a dense tree it was a fraction of the type's height, and on a
# disc it shrinks toward the centre.
#
# The type is one size for the whole figure — a distance printed larger on one
# branch than another reads as a different quantity. It is the size fitted to
# the tip pitch, as large as that allows and never under the size worth reading
# (`.branch_label_size()`); where the tree is too dense for every branch to take
# a label at that size, fewer branches take one.

BRANCH_ABOVE_SHRINK <- 0.72
BRANCH_VJUST <- -0.35

# A bound on the work, not a taste: the collision test decides how many fit.
BRANCH_LABEL_MAX <- 200L

# Slack on the width test, so a label that only just fits still has air on
# either side of it rather than butting into the next branch's.
BRANCH_LABEL_PAD <- 1.2

# What a circular tree's x axis is worth as a fraction of the panel it is drawn
# on.
#
# Not a guess and not a taste: ggtree's circular layouts are `CoordPolar`, whose
# `r_rescale()` maps the radial axis onto `c(0, 0.4)` of a panel it forces
# square. So the whole axis — tree, labels, rings — is drawn across 0.4 of the
# panel's side, and every physical width below has to be measured against that
# rather than against the panel. Read as half, the fit sized type for a radius
# a quarter longer than the one it got, and the labels were clipped mid-word.
TREE_RADIAL_FRAC <- 0.4

# Whether a layout draws the x axis as a radius rather than as a width.
.is_circular <- function(opts) {
  isTRUE((opts$layout %||% "rectangular") %in% .circular_layouts)
}

#' Whether this layout can carry rings and strips beside the tips at all.
#'
#' Every layout but one. An inward tree hangs from the rim and its tips point
#' at the centre, so the space "past the tips" — where every annotation in this
#' module is placed — is the middle of the disc, where the arc a ring is drawn
#' along shrinks to nothing. A ring there is not a ring: it is a filled circle,
#' with the labels under it converging to a point.
#'
#' Mapped variables are not lost by it. The mapping engine is told the strips
#' are unavailable (`off` in `eligible_aesthetics()`), so on an inward tree a
#' variable is drawn onto the tips instead — the one place that layout has room
#' for it.
#'
#' @param opts List. Resolved tree options.
#' @return TRUE when strips and heatmap panels can be drawn.
#' @export
tree_annotations_drawn <- function(opts) {
  !identical(opts$layout %||% "rectangular", "inward")
}

#' Inches the x axis is drawn across on the finished panel.
#'
#' `tree_header_size()` turns a column's width in data units into millimetres
#' of type, and the conversion is how long the axis physically is. For a
#' circular tree that is the radius, not the panel — fitting a ring's header to
#' the whole panel makes it twice the size the ring can actually carry.
#'
#' @param opts List. Resolved tree options.
#' @param panel_in Numeric. Width of the finished panel, in inches.
#' @return Numeric inches.
#' @export
tree_axis_in <- function(opts, panel_in) {
  if (.is_circular(opts)) panel_in * TREE_RADIAL_FRAC else panel_in
}

#' Inches the tree-and-labels budget is drawn across.
#'
#' The panel's width for a linear tree; its *radius* for a circular one, which
#' is half of it. This is the one number that makes every width rule below
#' transfer between the two layouts unchanged: the label reserve, the
#' annotation columns and the header type sizes are all fractions of whatever
#' the x axis is drawn across, and for a circular tree that is the radius.
#'
#' @param opts List. Resolved tree options.
#' @return Numeric inches.
#' @export
tree_budget_in <- function(opts) {
  w <- opts$width_in
  if (is.null(w) || !is.finite(w) || w <= 0) {
    w <- 5.5
  }
  if (.is_circular(opts)) w * TREE_RADIAL_FRAC else w
}

#' Decimal places for a set of branch labels
#'
#' One choice for the whole figure rather than per label: allelic distances
#' printed as "1600.5" beside "3.78" read as different quantities.
#'
#' The two cases that actually arise get exact answers first. An allelic
#' distance matrix counts mismatched loci, so it is integral, and neighbour
#' joining halves it at most — so whole numbers print whole and halves print
#' with one decimal, rather than dragging "8.00" along behind a "12.50".
#' Anything else falls back to about three significant figures.
#'
#' @param x Numeric vector of branch lengths that may be labelled.
#' @return Integer, 0 to 2.
#' @export
tree_branch_digits <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (!length(x)) {
    return(0L)
  }
  resolves_at <- function(step) all(abs(x / step - round(x / step)) < 1e-6)
  if (resolves_at(1)) {
    return(0L)
  }
  if (resolves_at(0.5)) {
    return(1L)
  }
  as.integer(.clamp(3 - floor(log10(max(x))), 0, 2))
}

#' Format branch lengths for printing on a branch
#'
#' @param x Numeric vector of branch lengths.
#' @param digits Integer decimal places, from `tree_branch_digits()`.
#' @return Character vector.
#' @export
tree_branch_format <- function(x, digits) {
  formatC(round(x, digits), format = "f", digits = digits)
}

# Branch-label type size, in millimetres: fitted to the tip pitch and biased by
# the reader's text size, as large as that asks for and never under the floor
# the isolate labels answer to. Below the floor a label is not smaller, it is
# left off — the placement drops the ones the tree has no room for.
.branch_label_size <- function(opts) {
  max(
    .branch_size(opts) * BRANCH_ABOVE_SHRINK,
    .tip_floor(opts)
  )
}

#' The drawn geometry branch labels are placed against
#'
#' Every branch as a run `from`..`to` along the axis, in millimetres from the
#' root (a radius on a disc), at `across`: millimetres down the page on a linear
#' tree, radians round the disc on a radial one. `across_per_row` converts a tip
#' row into those units. The connector joining a node to its children sits at
#' `conn_at` along the axis and spans `conn_lo`..`conn_hi` across it.
#'
#' `at` is where the line actually passes the branch's midpoint, and `slope`
#' its rise there in `across` units per millimetre: the child's row and level
#' on a rectangular tree, but halfway up a slanted branch and wherever the curve
#' has got to on an ellipse or roundrect one (`.branch_anchor()`). Labels and
#' truncation marks sit on that point, not on the child's row. `line_slope` is
#' the slope of the whole line where it is straight (slanted only), and
#' `conn_of` each row's parent's connector, the one its own branch leaves from.
#'
#' @param tree_data Data frame. `ggtree()`'s plot data.
#' @param opts List. Resolved tree options (`layout`, `row_mm`).
#' @param span_x Numeric. The tree's x span, in tree units.
#' @param span_in Numeric. Inches that span is drawn across.
#' @param x_limit Numeric. An inward tree's build range end, which is its rim.
#' @param y_limit Numeric. A radial tree's y range, which is its whole turn.
#' @return A list, or NULL when the span is degenerate.
#' @export
tree_branch_geometry <- function(
  tree_data,
  opts,
  span_x,
  span_in,
  x_limit = NULL,
  y_limit = NULL
) {
  if (!isTRUE(is.finite(span_x) && span_x > 0 && is.finite(span_in) && span_in > 0)) {
    return(NULL)
  }
  mm <- 25.4 * span_in / span_x
  radial <- .is_circular(opts)
  per_row <- if (radial) {
    2 * pi / (y_limit %||% .radial_y_limit(sum(tree_data$isTip %||% TRUE), 0))
  } else {
    row_mm <- opts$row_mm
    if (isTRUE(is.finite(row_mm) && row_mm > 0)) row_mm else 25.4 * TIP_ROW_IN
  }
  across <- tree_data$y * per_row
  geom <- list(
    across = across,
    at = across,
    across_per_row = per_row,
    radial = radial,
    conn_at = numeric(0),
    conn_lo = numeric(0),
    conn_hi = numeric(0)
  )

  if (is.null(tree_data$parent) || is.null(tree_data$node) || is.null(tree_data$x)) {
    # A bare frame knows only each branch's midpoint and length.
    len <- .branch_distance(tree_data)
    geom$from <- (tree_data$branch - len / 2) * mm
    geom$to <- (tree_data$branch + len / 2) * mm
    return(geom)
  }

  x <- tree_data$x
  pos <- if (identical(opts$layout, "inward") && isTRUE(is.finite(x_limit))) {
    (x_limit - x) * mm
  } else {
    (x - min(x, na.rm = TRUE) + (opts$open_centre %||% 0)) * mm
  }
  parent <- match(tree_data$parent, tree_data$node)
  geom$from <- pmin(pos, pos[parent])
  geom$to <- pmax(pos, pos[parent])

  # A slanted tree runs each branch straight from its parent: no connectors.
  child <- which(tree_data$node != tree_data$parent)
  if (length(child) && !identical(opts$layout, "slanted")) {
    lo <- tapply(across[child], tree_data$parent[child], min)
    hi <- tapply(across[child], tree_data$parent[child], max)
    geom$conn_at <- unname(pos[match(as.numeric(names(lo)), tree_data$node)])
    geom$conn_lo <- unname(as.numeric(lo))
    geom$conn_hi <- unname(as.numeric(hi))
    geom$conn_of <- match(tree_data$parent, as.numeric(names(lo)))
  }
  if (!radial) {
    at <- .branch_anchor(opts$layout, pos, across, parent)
    geom$at <- at$across
    geom$slope <- at$slope
    if (identical(opts$layout, "slanted")) {
      geom$line_slope <- at$slope
    }
  }
  geom
}

#' Where a linear branch's line passes its midpoint
#'
#' A rectangular branch runs level along its child's row. A slanted one runs
#' straight from its parent, so its midpoint is halfway up too. Ellipse and
#' roundrect branches are grid's square `curveGrob()`s, as ggtree's
#' `StatTreeEllipse` sets them up: a curve off the parent as wide as the smaller
#' of the branch's two legs, then level along the child's row. A truncated
#' branch is drawn short, so its midpoint usually lies on that curve, well off
#' the child's row; there the curve is sampled.
#'
#' @param layout Character. Tree layout.
#' @param pos,across Numeric millimetres along and across, per row.
#' @param parent Integer row of each row's parent.
#' @return List of `across` at the midpoint and `slope` there (across per mm).
.branch_anchor <- function(layout, pos, across, parent) {
  layout <- layout %||% "rectangular"
  slope <- numeric(length(pos))
  dx <- pos - pos[parent]
  dy <- across - across[parent]
  ok <- is.finite(dx) & is.finite(dy) & dx > 0
  if (identical(layout, "slanted")) {
    slope[ok] <- dy[ok] / dx[ok]
    across[ok] <- across[ok] - dy[ok] / 2
  } else if (layout %in% c("ellipse", "roundrect")) {
    # The curve spans min(dx, |dy|) from the parent; past that it is level.
    for (i in which(ok & abs(dy) > dx / 2)) {
      descends <- dy[i] < 0
      pt <- .curve_point(
        pos[parent[i]], across[parent[i]], pos[i], across[i],
        curvature = (if (descends) 1 else -1) * (if (layout == "ellipse") 0.5 else 1),
        angle = if (layout == "roundrect") 90 else if (descends) 20 else 160
      )
      if (!is.null(pt)) {
        across[i] <- pt$y
        slope[i] <- pt$slope
      }
    }
  }
  list(across = across, slope = slope)
}

# A point on a ggtree curve branch at its midpoint along x, with the slope
# there, all in millimetres. grid draws the curve, so grid is asked for it, on
# an off-screen device that leaves whichever one is current alone.
# ponytail: one grob per curved branch; only branches whose midpoint is still
# on the curve get here, so a few hundred at most.
.curve_point <- function(x0, y0, x1, y1, curvature, angle) {
  old <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    if (old > 1) grDevices::dev.set(old)
  })
  g <- grid::curveGrob(
    x0, y0, x1, y1,
    default.units = "mm", curvature = curvature, angle = angle, ncp = 1,
    square = TRUE, squareShape = 1, inflect = FALSE, open = TRUE, shape = 0.5
  )
  sets <- unlist(grid::grobCoords(g, closed = FALSE), recursive = FALSE)
  x <- unlist(lapply(sets, `[[`, "x")) * 25.4
  y <- unlist(lapply(sets, `[[`, "y")) * 25.4
  keep <- !duplicated(x)
  if (sum(keep) < 2) {
    return(NULL)
  }
  x <- x[keep]
  y <- y[keep]
  mid <- (x0 + x1) / 2
  h <- (x1 - x0) / 20
  at <- stats::approx(x, y, xout = c(mid - h, mid, mid + h), rule = 2)$y
  list(y = at[2], slope = (at[3] - at[1]) / (2 * h))
}

#' Place the branch labels that can be read
#'
#' A label is its text centred on its branch's midpoint, lifted just clear of
#' the line. It is placed only when the branch is drawn at least as long as the
#' text (`need`, which carries `BRANCH_LABEL_PAD` for air) and its box crosses
#' no other branch, no connector and no label already placed.
#'
#' Candidates go highest `priority` first, so where two compete the more
#' important one wins. One allowed `below` may take the slot under its branch
#' when the one above is taken. On a disc the text turns with its branch and
#' flips to stay upright, so both sides of the branch are held for it.
#'
#' A branch that rises through its midpoint (`geom$slope`: slanted, or still on
#' an ellipse's curve) gets its label turned to run along it, lifted off it
#' square to the line; the box tested is what that turned label covers, and
#' other branches are tested along their own slope rather than as level runs.
#'
#' @param len Numeric distances; NA or non-positive ones are not candidates.
#' @param geom List from `tree_branch_geometry()`.
#' @param need Numeric millimetres of branch each label needs.
#' @param height Numeric millimetres of one line of label type.
#' @param priority Numeric, placed highest first. Defaults to `len`.
#' @param below Logical per candidate: may it go under its branch.
#' @param lift Numeric per candidate: extra clearance off the line, in `across`
#'   units (a truncation mark's strokes).
#' @param max_labels Integer bound on how many are placed.
#' @return Data frame of `i` (position in `len`), `side` (1 above, -1 below)
#'   and `offset`, in placement order. `offset` is how far off the line the
#'   label is anchored: on a linear tree in millimetres square to it, signed,
#'   to the edge facing it (drawn with `BRANCH_VJUST`); on a disc in radians,
#'   to the text's centre (drawn centred, since a turned label's own "up" need
#'   not point away from its branch).
#' @export
tree_branch_keep <- function(
  len,
  geom,
  need,
  height,
  priority = len,
  below = FALSE,
  lift = 0,
  max_labels = BRANCH_LABEL_MAX
) {
  none <- data.frame(i = integer(0), side = numeric(0), offset = numeric(0))
  n <- length(len)
  if (!n || is.null(geom) || !isTRUE(is.finite(height) && height > 0)) {
    return(none)
  }
  need <- rep_len(need, n)
  below <- rep_len(below, n)
  lift <- rep_len(lift, n)
  from <- geom$from
  to <- geom$to
  across <- geom$across
  at <- geom$at %||% across
  slope <- rep_len(geom$slope %||% 0, length(across))
  tilt <- rep_len(geom$line_slope %||% 0, length(across))
  candidates <- which(
    is.finite(len) & len > 0 & is.finite(from) & is.finite(to) &
      is.finite(at) & is.finite(need) & to - from >= need
  )
  if (!length(candidates)) {
    return(none)
  }

  mid <- (from + to) / 2
  half_text <- need / BRANCH_LABEL_PAD / 2
  gap <- -BRANCH_VJUST * height
  radial <- isTRUE(geom$radial)
  # Where the label is anchored, off its line (see @return).
  offset <- function(i, side) {
    if (radial) {
      lift[i] + (gap + height / 2) / max(mid[i], height)
    } else {
      side * lift[i]
    }
  }
  # The box a label covers: `a` along the axis, `b` across it. On a linear tree
  # the text runs along its line, its centre square off it, and the box is what
  # that turned text covers.
  box_of <- function(i, side) {
    if (radial) {
      # Across a disc is an angle, and a millimetre is worth more of one nearer
      # the centre, so the box is measured at its inner end, where it is widest.
      reach <- (gap + height) / max(mid[i] - half_text[i], height) + lift[i]
      return(list(
        a = mid[i] + c(-1, 1) * half_text[i],
        b = at[i] + c(-1, 1) * reach
      ))
    }
    k <- 1 / sqrt(1 + slope[i]^2)
    off <- side * (lift[i] + gap + height / 2)
    reach_a <- k * (half_text[i] + abs(slope[i]) * height / 2)
    reach_b <- k * (abs(slope[i]) * half_text[i] + height / 2)
    list(
      a = mid[i] - slope[i] * k * off + c(-1, 1) * reach_a,
      b = at[i] + k * off + c(-1, 1) * reach_b
    )
  }

  placed <- integer(0)
  sides <- numeric(0)
  offsets <- numeric(0)
  box <- list(a0 = numeric(0), a1 = numeric(0), b0 = numeric(0), b1 = numeric(0))
  free <- function(i, a, b) {
    # Each line across the stretch of it under the box: level along its child's
    # row, or straight from its parent on a slanted tree.
    lo <- across + tilt * (pmax(from, a[1]) - to)
    hi <- across + tilt * (pmin(to, a[2]) - to)
    lines <- from < a[2] & to > a[1] & pmin(lo, hi) < b[2] & pmax(lo, hi) > b[1]
    lines[i] <- FALSE
    if (any(lines, na.rm = TRUE)) {
      return(FALSE)
    }
    connectors <- geom$conn_at > a[1] & geom$conn_at < a[2] &
      geom$conn_hi > b[1] & geom$conn_lo < b[2]
    # Its own branch leaves that one: on a rectangular tree it never reaches the
    # label, and on a curved one it stands in for the very curve it sits on.
    own <- geom$conn_of[i]
    if (isTRUE(own <= length(connectors))) {
      connectors[own] <- FALSE
    }
    if (any(connectors, na.rm = TRUE)) {
      return(FALSE)
    }
    !any(box$a0 < a[2] & box$a1 > a[1] & box$b0 < b[2] & box$b1 > b[1])
  }

  for (i in candidates[order(priority[candidates], decreasing = TRUE)]) {
    slots <- if (isTRUE(below[i]) && !radial) c(1, -1) else 1
    for (side in slots) {
      bx <- box_of(i, side)
      a <- bx$a
      b <- bx$b
      if (free(i, a, b)) {
        placed <- c(placed, i)
        sides <- c(sides, side)
        offsets <- c(offsets, offset(i, side))
        box <- list(
          a0 = c(box$a0, a[1]),
          a1 = c(box$a1, a[2]),
          b0 = c(box$b0, b[1]),
          b1 = c(box$b1, b[2])
        )
        break
      }
    }
    if (length(placed) >= max_labels) {
      break
    }
  }
  data.frame(i = placed, side = sides, offset = offsets)
}

# --- Branch lengths as drawn -------------------------------------------------
#
# Allelic distance measures divergence faithfully only over a short range.
# Within a lineage it counts real differences; between lineages it saturates
# near the scheme's locus count. An S. aureus database on the 1861-target
# scheme holds pairs 30-70 apart and pairs 1600-1680 apart and almost nothing
# between, so its few lineage-joining branches hold most of the tree's depth
# while saying little beyond "another lineage", and every cluster the tree was
# drawn to show is squeezed into the first sliver of the width.
#
# A log scale is not the answer (see "Branch labels" above). The two remedies
# figures and tree viewers do use are offered, and each marks what it did:
#
#   scaled     A phylogram: every branch to scale, read off the distance axis.
#   shortened  A phylogram with its outliers truncated. Branches longer than
#              BRANCH_BREAK_FACTOR times the upper-quartile branch are cut,
#              marked "//" and labelled with their true distance — only when
#              that gives back BRANCH_BREAK_MIN_GAIN of the depth, so a tree
#              without real outliers stays to scale. The quartile rather than a
#              higher percentile because a small study of a few lineages has
#              more than a twentieth of its branches joining them. A cut branch
#              is drawn only as long as its mark and value need, which is what
#              hands the width back to the clusters; the scale bar measures
#              every branch left uncut.
#   cladogram  Topology only, tips aligned, no distance scale. Its branch labels
#              are always on, since they are the only place its distances are
#              written.

#' The ways the branches can be drawn, named as the sidebar lists them.
#' @export
BRANCH_MODES <- c(
  "Phylogram (to scale)" = "scaled",
  "Phylogram (long branches truncated)" = "shortened",
  "Cladogram (topology only)" = "cladogram"
)

BRANCH_BREAK_QUANTILE <- 0.75
BRANCH_BREAK_FACTOR <- 12
BRANCH_BREAK_MIN_GAIN <- 0.25
# Below this many measured branches a quartile is not a statistic.
BRANCH_BREAK_MIN_EDGES <- 10L

# The break glyph, in millimetres before the design scale: half the gap cut
# out of the branch, how far each stroke climbs above and below it, and the
# thinnest stroke that still reads beside hairline branches.
BREAK_HALF_GAP_MM <- 0.8
BREAK_RISE_MM <- 1.1
BREAK_STROKE_MIN <- 0.2
# How far a stroke leans, as a share of the half gap, and how much wider than
# the branch the strip that cuts the gap is.
BREAK_LEAN <- 0.6
BREAK_MASK_WIDTH <- 3
# Most of a row the strokes may climb, whatever the millimetres come to.
BREAK_RISE_ROWS <- 0.3
# ...but never flatter than this, or on a dense tree the strokes read as a dash.
BREAK_RISE_MIN_MM <- 0.45
# Clearance a truncation mark keeps from the nodes at either end of its branch.
BREAK_MARGIN_MM <- 0.6

# The branch mode an option set asks for. One that predates the control draws
# to scale, exactly as it always did.
.branch_mode <- function(opts) {
  mode <- opts$branch_mode
  if (length(mode) == 1L && mode %in% BRANCH_MODES) mode else "scaled"
}

#' Truncate the few branches that dwarf the rest of a tree
#'
#' A branch is cut when it is longer than `BRANCH_BREAK_FACTOR` times the
#' upper-quartile branch, and only if cutting it at that length shortens the
#' tree's depth by `BRANCH_BREAK_MIN_GAIN`: a long branch off to one side of a
#' deep tree takes nothing from the clusters, and a mark there would have
#' nothing to show for it.
#'
#' A cut branch is then drawn as short as its mark and value allow. `need` is
#' the share of the drawn depth that takes. With `a` a tip's uncut depth and `b`
#' the cut branches on its path, drawing each at `L` makes the depth
#' `max(a + b * L)`, and the mark fits wherever `L >= need * (a + b * L)`; the
#' shortest length that fits on every path is therefore
#' `max(need * a / (1 - need * b))`, one pass over the tips. Where no length
#' fits (`need * b >= 1`), or no `need` is given, it stays at the cut-off.
#'
#' @param tree An ape `phylo` object with non-negative edge lengths, rooted as
#'   it will be drawn.
#' @param need Numeric shares of the drawn depth one cut branch needs, tried in
#'   order until one fits (the mark with its value, then the mark alone), or
#'   NULL.
#' @return A list: `tree` with the drawn edge lengths, `broken` (logical, one
#'   per edge), `cap` (the cut-off) and `drawn` (the length a cut branch is
#'   drawn at); both NA when nothing is cut.
#' @export
tree_shorten_branches <- function(tree, need = NULL) {
  len <- tree$edge.length
  unchanged <- list(
    tree = tree,
    broken = logical(length(len)),
    cap = NA_real_,
    drawn = NA_real_
  )
  positive <- len[is.finite(len) & len > 0]
  if (length(positive) < BRANCH_BREAK_MIN_EDGES) {
    return(unchanged)
  }

  cap <- BRANCH_BREAK_FACTOR *
    quantile(positive, BRANCH_BREAK_QUANTILE, names = FALSE)
  broken <- is.finite(len) & len > cap
  if (!any(broken)) {
    return(unchanged)
  }

  tip_depth <- function(lengths) {
    drawn_tree <- tree
    drawn_tree$edge.length <- lengths
    node.depth.edgelength(drawn_tree)[seq_along(tree$tip.label)]
  }
  before <- max(tip_depth(len))
  after <- max(tip_depth(replace(len, broken, cap)))
  if (!isTRUE(before > 0 && 1 - after / before >= BRANCH_BREAK_MIN_GAIN)) {
    return(unchanged)
  }

  drawn <- cap
  need <- suppressWarnings(as.numeric(need))
  need <- need[is.finite(need) & need > 0]
  if (length(need)) {
    a <- tip_depth(replace(len, broken, 0))
    b <- tip_depth(as.numeric(broken))
    for (share in need) {
      if (all(share * b < 1)) {
        fits <- max(share * a / (1 - share * b))
        if (fits > 0) {
          drawn <- min(cap, fits)
        }
        break
      }
    }
  }

  short <- tree
  short$edge.length <- replace(len, broken, drawn)
  list(tree = short, broken = broken, cap = cap, drawn = drawn)
}

#' Whether a tree has any branch worth truncating
#'
#' The same cut-off `tree_shorten_branches()` decides its `broken` flags from —
#' `need` only settles how short a cut branch is drawn, never which ones are
#' cut — asked without also solving that length, for a caller that only needs
#' to know whether the truncated mode applies at all. The sidebar uses it to
#' decide whether "Phylogram (long branches truncated)" is worth offering: a
#' mode that would cut nothing is not a choice, it is a synonym for "to scale"
#' that only reads as a live option.
#'
#' @param tree An ape `phylo` object.
#' @return TRUE when at least one branch would be cut.
#' @export
tree_has_long_branches <- function(tree) {
  isTRUE(any(tree_shorten_branches(tree)$broken))
}

#' The distance read-outs each branch mode carries
#'
#' One per mode, chosen for what its geometry can honestly support: a phylogram
#' to scale is read off a distance axis; a truncated one off a scale bar, since
#' past a cut a position is no longer cumulative distance while every uncut
#' branch still measures true; a cladogram has no scale at all, so its branch
#' labels are switched on — they are the only place its distances are written.
#' An option set without a mode keeps whatever it asked for.
#'
#' @param opts List. Resolved tree options.
#' @return `opts`, with `axis_show`, `treescale_show` and, for a cladogram,
#'   `branch_show` resolved.
#' @export
tree_distance_marks <- function(opts) {
  mode <- opts$branch_mode
  if (length(mode) != 1L || !isTRUE(mode %in% BRANCH_MODES)) {
    return(opts)
  }
  opts$axis_show <- identical(mode, "scaled")
  opts$treescale_show <- identical(mode, "shortened")
  if (identical(mode, "cladogram")) {
    opts$branch_show <- TRUE
  }
  opts
}

#' The layout and branch mode a tree's own shape asks for
#'
#' Rectangular reads most clearly, and circular carries more tips before it
#' clutters, so the usual advice is to start rectangular and go circular once
#' the tree is crowded. Crowded here is the fit's own test: rectangular while
#' the isolate names can be set legibly down the page (`tree_auto_layout()`,
#' `crowded_tips()`), circular past it — but only for a tree whose tips reach
#' out toward the rim. A disc gives its room to the outer tips, so one whose
#' tips mostly sit near the root leaves most of the disc empty and its isolates
#' in a ring near the centre; that tree stays rectangular, where every tip gets
#' the same row whatever its depth. Balance is the median tip's share of the
#' deepest tip's depth, as drawn after truncation.
#'
#' Branches are truncated when the tree has outliers worth truncating
#' (`tree_shorten_branches()`), drawn as a cladogram when it has no length to
#' draw at all, and to scale otherwise. A cladogram is never chosen over real
#' lengths: dropping them is the reader's call, not the data's.
#'
#' @param tree An ape `phylo` object.
#' @param width_in Numeric. Tree-and-labels budget, in inches.
#' @param label_chars Numeric. Characters in the longest isolate label.
#' @param print List from `viz_fit$print_target()`, or NULL.
#' @return List of `layout` and `branch_mode`.
#' @export
tree_auto_choices <- function(tree, width_in = 5.5, label_chars = 20, print = NULL) {
  n <- length(tree$tip.label)
  w <- if (isTRUE(is.finite(width_in) && width_in > 0)) width_in else 5.5
  linear <- tree_auto_layout(n, w, "rectangular", label_chars, print = print)

  len <- tree$edge.length
  drawn <- tree
  branch_mode <- if (is.null(len) || !any(is.finite(len) & len > 0)) {
    "cladogram"
  } else {
    # The marks charged as a linear tree of this width would charge them: close
    # enough to judge the tree's shape, which is all this is for.
    cut <- tree_shorten_branches(
      tree,
      .break_need_in(list(branch_size = linear$branch_size), 6) / w
    )
    drawn <- cut$tree
    if (any(cut$broken)) "shortened" else "scaled"
  }

  crowded <- !isTRUE(linear$labels_legible) || crowded_tips(n)
  balanced <- .tip_balance(drawn, branch_mode) >= AUTO_RADIAL_BALANCE
  list(
    layout = if (crowded && balanced) "circular" else "rectangular",
    branch_mode = branch_mode
  )
}

# The median tip's share of the deepest tip's depth: how far out toward a disc's
# rim the typical isolate would sit. Calibrated on the test databases: a diverse
# E. coli collection sits at 0.85 and P. aeruginosa at 0.39, where a disc earns
# its room; S. aureus across lineages at 0.05, and its subsets at 0.1 to 0.2.
AUTO_RADIAL_BALANCE <- 0.35

# A cladogram's tips all sit on the rim, so it is balanced by construction.
.tip_balance <- function(tree, branch_mode) {
  if (identical(branch_mode, "cladogram")) {
    return(1)
  }
  depth <- node.depth.edgelength(tree)[seq_along(tree$tip.label)]
  if (!isTRUE(max(depth) > 0)) 1 else median(depth) / max(depth)
}

# The radius fraction a radial phylogram's median tip is moved out to, and the
# most of the tree's depth the centre may take to get it there.
OPEN_CENTRE_TIP_RADIUS <- 0.3
OPEN_CENTRE_MAX <- 0.5

#' How far to open the centre of a radial phylogram
#'
#' A disc has almost no circumference near its middle. A tree whose tips mostly
#' sit near the root — one deep lineage beside many shallow ones, which is what
#' a collection spanning lineages looks like even truncated — draws most of its
#' isolates as a blot there while the outer disc stays empty. Starting the root
#' on a small circle instead of the centre (the long-root trick the ggtree book
#' recommends for circular readability) gives those tips a ring to spread along.
#'
#' Opened just far enough that the median tip sits at `OPEN_CENTRE_TIP_RADIUS`
#' of the radius: with `m` the median and `M` the deepest tip, that is
#' `(r * M - m) / (1 - r)`, never more than `OPEN_CENTRE_MAX * M`, and nothing
#' at all for a tree whose tips are already spread outward, or a cladogram,
#' whose tips all sit on the rim.
#'
#' @param tip_x Numeric. Each tip's distance from the root, as drawn.
#' @return Numeric radius to leave open, in the same units.
#' @export
tree_open_centre <- function(tip_x) {
  tip_x <- tip_x[is.finite(tip_x)]
  if (!length(tip_x) || !isTRUE(max(tip_x) > 0)) {
    return(0)
  }
  deepest <- max(tip_x)
  open <- (OPEN_CENTRE_TIP_RADIUS * deepest - median(tip_x)) /
    (1 - OPEN_CENTRE_TIP_RADIUS)
  .clamp(open, 0, OPEN_CENTRE_MAX * deepest)
}

# The allelic distance each row's branch stands for. The builder carries it in
# its own column because `branch.length` is the drawn length once a tree has
# been shortened.
.branch_distance <- function(tree_data) {
  tree_data$distance %||% tree_data$branch.length
}

# Whether each row's branch is drawn broken.
.branch_broken <- function(tree_data) {
  broken <- tree_data$broken
  if (is.null(broken)) rep(FALSE, NROW(tree_data)) else broken %in% TRUE
}

# How far a truncation mark's strokes climb off the branch, in rows: a physical
# length, capped to a share of the row so they stay out of the next one.
.break_rise_rows <- function(opts) {
  row_mm <- opts$row_mm
  if (!isTRUE(is.finite(row_mm) && row_mm > 0)) {
    row_mm <- 25.4 * TIP_ROW_IN
  }
  scale <- .scale_of(opts)
  min(
    BREAK_RISE_MM * scale / row_mm,
    max(BREAK_RISE_ROWS, BREAK_RISE_MIN_MM * scale / row_mm)
  )
}

# The same rise in millimetres. On a disc a row is an angle, worth less the
# nearer the centre, so the rise is set there in millimetres at the mark's own
# radius; set in rows, the strokes shrank to nothing on the inner branches.
.break_rise_mm <- function(opts) {
  row_mm <- opts$row_mm
  if (!isTRUE(is.finite(row_mm) && row_mm > 0)) {
    row_mm <- 25.4 * TIP_ROW_IN
  }
  .break_rise_rows(opts) * row_mm
}

# Inches of branch a truncated branch needs for its mark and its value: the
# wider of the two, with a margin either side so the mark keeps clear of the
# nodes it joins.
.break_need_in <- function(opts, chars) {
  scale <- .scale_of(opts)
  text_mm <- BRANCH_LABEL_PAD * chars * TIP_CHAR_EM * .branch_label_size(opts)
  mark_mm <- 2 * BREAK_HALF_GAP_MM * (1 + BREAK_LEAN) * scale
  (max(text_mm, mark_mm) + 2 * BREAK_MARGIN_MM * scale) / 25.4
}

# --- Annotation widths -------------------------------------------------------
#
# Every annotation drawn beside the tips — a tile strip, a heatmap column — is
# sized by what it has to show rather than by dividing a fixed budget between
# them. Widths are fractions of the tree's own span.
#
# A fixed budget was the wrong model, and produced both reported faults: one
# tile strip took the whole 0.45 and left the heatmap the 0.1 floor (a 15-column
# matrix in a tenth of the tree's width, illegible), and the strip itself was
# thin because 0.45 of the tree span is only about a fifth of the panel once the
# labels and the axis expansion are counted.
#
# Sizing by content is only safe because the canvas now grows to fit
# (annotation_total feeds tree_panel_width_in): asking for more room adds
# canvas rather than taking it off the tree.

# --- Annotation header type -------------------------------------------------

# Most of the panel's height the header reserve may take. Past this the headers
# are longer than the tree is tall, and clipping one or two of them is the
# better trade.
HEADER_FRAC_MAX <- 0.45

# Annotation headers are set vertically over their own column, so the column's
# *width* is what limits the type size — the same constraint the tip labels
# answer to, applied to the other axis. A fixed size is what let thirty gene
# names overprint each other into a smear.
HEADER_SIZE_MAX <- 2.8
HEADER_SIZE_MIN <- 0.9

# --- Drawing the same figure at another size ---------------------------------
#
# Every type size in this module is a physical one — millimetres of glyph — and
# every reserve beside them is a *fraction* of an axis. That pairing only holds
# at the size the plot was fitted for: printed smaller, the labels keep their
# millimetres while the reserve shrinks under them and they collide; printed
# larger, they shrink into a gutter of their own dead space, beside a scale bar
# that did scale because it is drawn in data units.
#
# `scale` keeps the two in step. It multiplies every physical length below —
# type sizes, annotation column widths, legend geometry — so a plot built at
# `scale = k` on a canvas k times as wide is *geometrically similar* to the one
# on screen rather than the same drawing stretched.
#
# Ratios do not take it. HEADER_CHAR_ROWS is millimetres of type over inches of
# row pitch and both sides scale together, so it is the same number at any
# size; so are TIP_CHAR_EM, HEADER_FILL and every `*_ROWS` and `*_FRAC`.
#' Smallest type a printed figure should carry, in points.
#'
#' The floor every engine shares; see app/logic/viz_fit.R for where it comes
#' from.
#' @export
MIN_PRINT_PT <- viz_fit$MIN_PRINT_PT

# ggplot2 sizes geom text in millimetres of font height and theme text in
# points, so the two have to be converted before they can be compared.
.MM_TO_PT <- 72 / 25.4

#' Legend type size, in points.
#'
#' The legend is furniture, like the distance axis, and it is the only text on
#' the figure that competes with nothing: the tip labels are fitted to the row
#' pitch, the column names to the column width, and both shrink as the data
#' grows, while a guide box has its own column and stays wherever it was put.
#' At ggplot2's own 10pt it ended up half again the size of the axis it sits
#' beside and several times the size of the names it explains. Setting it to
#' the axis's size is what makes the two read as one figure; the reader's text
#' scale still moves both together.
#'
#' Points rather than millimetres because that is what `theme()` takes.
#' @export
LEGEND_SIZE_PT <- round(AXIS_LABEL_SIZE * .MM_TO_PT, 1)

#' Smallest type this plot will print at, in points.
#'
#' Scaling the whole design keeps a figure *proportioned* at any size, which is
#' what makes an export faithful — but proportion says nothing about legibility.
#' A dense tree squeezed onto a journal column is correctly drawn and still too
#' small to read, and the only honest thing to do about that is say so: silently
#' enlarging the type would change the layout it was fitted to and put the
#' labels back on top of each other.
#'
#' @param opts List. Resolved tree options, at the size they will be drawn.
#' @param md Data frame. Per-tip metadata.
#' @param panel_in Numeric. Width of the finished panel, in inches.
#' @return Numeric points.
#' @export
tree_min_type_pt <- function(opts, md, panel_in = NULL) {
  opts <- resolve_annotation_widths(resolve_text_geometry(opts, md), md)
  panel_in <- panel_in %||%
    tree_panel_width_in(
      opts,
      md,
      opts$width_in %||% 5.5
    )
  axis_in <- tree_axis_in(opts, panel_in)
  scale <- .scale_of(opts)
  want <- HEADER_SIZE_MAX * .header_type_of(opts)

  # An annotation header is the smallest type the plot sets, because it is
  # fitted to a column rather than to a row. Only the ones that will actually
  # be drawn count: a header the columns cannot hold legibly is left off the
  # figure (`.header_drawn()`), so it says nothing about how small the figure
  # prints.
  mm <- numeric(0)
  if (annotation_total(opts) > 0) {
    header <- function(col_in) {
      size <- .fitted_type(
        want,
        col_in * 25.4 * HEADER_FILL,
        scale,
        .header_floor(opts)
      )
      if (.header_drawn(size, scale, .header_floor(opts))) size else numeric(0)
    }
    if (.n_tiles(opts) > 0) {
      mm <- c(mm, header(.tile_col_in(opts)))
    }
    if (
      length(Filter(function(h) length(h$cols) > 0L, opts$heatmaps %||% list()))
    ) {
      mm <- c(mm, header(.heat_col_in(opts)))
    }
  }
  if (tree_tiplab_drawn(opts, md)) {
    mm <- c(mm, .tiplab_size(opts, md))
  }
  pt <- c(mm * .MM_TO_PT, tree_legend_size(opts))
  min(pt[is.finite(pt) & pt > 0], Inf)
}

#' The same plot, designed for a canvas `k` times as wide.
#'
#' Exporting is not rescaling. A finished ggplot printed at another size keeps
#' every glyph at the millimetres it was given while the reserves around them
#' move, so the figure that comes out is not the one that was designed: too
#' small and the tip labels run into the annotation beside them, too large and
#' they shrink into a gutter next to a scale bar that scaled without them.
#'
#' This returns the option set to *rebuild* from instead — every physical
#' length multiplied through, so the export is the preview at another size
#' rather than the preview stretched.
#'
#' @param opts List. Resolved tree options.
#' @param k Numeric. Target canvas width over the designed one.
#' @return `opts`, scaled.
#' @export
scale_tree_opts <- function(opts, k) {
  k <- suppressWarnings(as.numeric(k))
  if (length(k) != 1L || is.na(k) || !is.finite(k) || k <= 0) {
    return(opts)
  }
  opts$scale <- .scale_of(opts) * k
  opts$width_in <- (opts$width_in %||% 5.5) * k
  # The type sizes the user set, at the new size. Their *relative* choices are
  # what they chose; the millimetres were only ever right for one page.
  for (f in c("tiplab_size", "branch_size", "tippoint_size", "legend_size")) {
    if (!is.null(opts[[f]])) {
      opts[[f]] <- opts[[f]] * k
    }
  }
  # Resolved against the old width, so no longer true of this one.
  opts$tile_span <- NULL
  opts$heat_span <- NULL
  opts
}

.scale_of <- function(opts) {
  k <- suppressWarnings(as.numeric(opts$scale %||% 1))
  if (length(k) != 1L || is.na(k) || !is.finite(k) || k <= 0) 1 else k
}

# --- The reader's own text size ----------------------------------------------
#
# One control over every piece of type on the figure, and over nothing else.
#
# It is a *bias*, not a size. The engine already solves each label's size from
# the room it has — a tip label from the row pitch, a column header from the
# column under it, a legend key from the height beside the tree — and those
# solves are what keep a figure legible as the data changes shape. This
# multiplies what each of them asks for, and every one of them still ends
# inside the same two rules:
#
#   as big as possible   — a label never grows past the room it has, so
#                          turning the control up fills the gaps and then
#                          stops. It cannot make two labels overlap.
#   as small as necessary — a label never shrinks past what can be read, so
#                          turning the control down reaches the legibility
#                          floor and then stops.
#
# When the room itself cannot hold legible type — three hundred tips at half
# an inch of pitch, a hundred gene columns across five inches — there is no
# size that satisfies both, and the label is not drawn at all. That is the
# only way an element disappears, and it is why the control cannot produce an
# unreadable figure at either end of its range.
#
# Deliberately *not* folded into `opts$scale`. That one is the whole design's
# physical scale: it moves the annotation columns, the key squares and the
# branch strokes along with the type, which is what makes an export at another
# width the same figure (see scale_tree_opts). Text size has to move the type
# and leave the layout where it is, or "does this still fit?" has no answer.
# The one exception is rule G1: the annotation columns widen for it, solved
# once per figure by `tree_column_gain()` and carried on `opts`.
#' Text size the plot is drawn at when the reader has not said otherwise.
#' @export
TEXT_SCALE_DEFAULT <- viz_fit$TEXT_SCALE_DEFAULT

# The reader's bias, cleaned and held to the range every engine shares.
.text_of <- function(opts) viz_fit$text_scale(opts$text_scale)

# The scale a piece of *type* is set at: the design's physical scale times the
# reader's bias. Geometry takes `.scale_of()` alone.
.type_of <- function(opts) .scale_of(opts) * .text_of(opts)

# The reader's bias on the header band's type (column headers, element-type
# labels, class names), held to `opts$header_text` where the band may not grow
# past the room it had at 100% (`tree_header_text()`, rules T3 and G4).
.header_text_of <- function(opts) {
  cap <- suppressWarnings(as.numeric(opts$header_text %||% NA_real_))
  k <- .text_of(opts)
  if (length(cap) != 1L || !isTRUE(is.finite(cap) && cap >= 1)) k else min(k, cap)
}

# The scale a header-band label is set at: `.type_of()` under that cap.
.header_type_of <- function(opts) .scale_of(opts) * .header_text_of(opts)

# Type size for a label fitted to a slot, under the two rules above.
#
# `want` is what the design asks for at this text scale, `room` the largest
# size the slot can hold, and HEADER_SIZE_MIN * scale the smallest worth
# reading. When `room` falls under that floor the result is `room` itself —
# below the floor, which is exactly what `.header_drawn()` tests for.
.fitted_type <- function(want, room, scale, floor = HEADER_SIZE_MIN) {
  lo <- floor * scale
  if (!is.finite(room)) {
    return(lo)
  }
  .clamp(want, lo, room)
}

# Whether a slot-fitted label is worth drawing at the size it came out at.
.header_drawn <- function(size, scale, floor = HEADER_SIZE_MIN) {
  # The tolerance matters only on a print target, whose columns are made just
  # wide enough for the floor.
  isTRUE(is.finite(size) && size >= floor * scale - 1e-6)
}

#' The mappings and heatmap panels this layout will actually draw a guide for.
#'
#' An inward tree has no room past its tips for anything (`tree_annotations_
#' drawn()`), so its tile strips and heatmap panels are not drawn — and a guide
#' with no marks behind it is not drawn either. Reserved anyway, they left a
#' fifth of the image blank beside a disc with nothing to explain.
#'
#' Mappings on the tree's *own* marks survive, because those are drawn on the
#' tree rather than beside it: a tip label's colour, a tip point's colour or
#' shape. So this is not "an inward tree has no legend" — it is the same rule
#' the builder draws by, said once where the canvas is measured.
#'
#' Layers that share one colour scale count once, as the one guide they draw.
#'
#' @param opts List. Resolved tree options.
#' @return List with `layers` and `heatmaps`, each possibly empty.
#' @export
tree_guide_inputs <- function(opts) {
  list(
    layers = .merge_shared_guides(Filter(
      function(l) tree_aesthetic_drawn(opts, l$aesthetic %||% NA_character_),
      opts$layers %||% list()
    )),
    heatmaps = if (tree_annotations_drawn(opts)) {
      opts$heatmaps %||% list()
    } else {
      list()
    }
  )
}

# One record per guide: the layers carrying the same `legend_key` become the
# first of them, titled with all their names and listing their columns in
# `guide_fields`.
.merge_shared_guides <- function(layers) {
  keys <- vapply(layers, function(l) l$legend_key %||% NA_character_, character(1))
  for (k in unique(keys[!is.na(keys) & duplicated(keys)])) {
    group <- layers[which(keys == k)]
    i <- which(keys == k)[[1]]
    layers[[i]]$guide_fields <- vapply(group, function(l) l$field, character(1))
    layers[[i]]$title <- viz_legend$shared_title(
      vapply(group, function(l) l$title %||% l$field, character(1)),
      LEGEND_LABEL_WRAP
    )
  }
  layers[is.na(keys) | !duplicated(keys)]
}

# The values one guide keys: its column, or those of every layer it stands for.
# Pooled because one of them may have gaps the others do not, and "Not recorded"
# then needs its key.
.guide_values <- function(guide, md) {
  fields <- intersect(guide$guide_fields, names(md))
  if (length(fields) < 2L) {
    return(md[[guide$field %||% ""]])
  }
  vals <- lapply(fields, function(f) mapped_values(md[[f]]))
  lv <- unique(unlist(lapply(vals, levels)))
  factor(
    unlist(lapply(vals, as.character)),
    levels = c(setdiff(lv, MISSING_LABEL), intersect(lv, MISSING_LABEL))
  )
}

# The guide a layer is keyed by: the one it shares, or its own.
.guide_of <- function(layer, guides) {
  Find(function(g) layer$field %in% g$guide_fields, guides) %||% layer
}

# The colour scale one mapping layer is drawn in. Layers sharing a scale are
# all coloured from the same pooled levels, and only one draws the guide: the
# first that holds every level, since ggplot2 leaves out the key of a level the
# layer drawing the guide does not have.
.layer_scale <- function(layer, md, aesthetic, opts, plan, max_rows) {
  guide <- .guide_of(layer, tree_guide_inputs(opts)$layers)
  id <- legend_guide_id("layer", guide)
  values <- .guide_values(guide, md)
  drawn_by <- Find(
    function(f) all(levels(values) %in% levels(mapped_values(md[[f]]))),
    guide$guide_fields
  ) %||%
    guide$field
  out <- tree_scale(
    values,
    layer$palette,
    aesthetic,
    name = guide$title,
    max_rows = max_rows,
    max_keys = .plan_keys(plan, id),
    order = .plan_order(plan, id),
    ncol = .plan_ncol(plan, id),
    layer = layer
  )
  if (!identical(layer$field, drawn_by)) {
    out$guide <- "none"
  }
  out
}

#' Legend type size, at the reader's text scale and inside the plot's height.
#'
#' ggplot2 stacks the guides in one column (`legend.box = "vertical"`) and clips
#' whatever runs off the bottom of the figure, so a legend stays on the page by
#' three means, taken in the order rule L1 (docs/figure-text-rules.md) puts
#' them: a long guide first folds its keys into further columns, within the
#' width the guide box may claim (`tree_legend_fold_in()`); then the type
#' shrinks towards the print floor; and only where not even the floor holds
#' every key does the key budget trim them, with a gap key and "n of N shown"
#' on the title (T7). Folding first takes nothing from the drawing: the canvas
#' grows beside the tree for the guide box, under the same ceiling (G2).
#'
#' Solved by `viz_legend$legend_fit()`, which bisects between the floor and the
#' size asked for, because the row count is itself a function of the size: a
#' smaller row lets more keys stand in the same height.
#'
#' Exported because the canvas budget is solved in the view and has to reserve
#' the guide box at the size it will really be drawn at (see
#' `tree_legend_width_in()`), not at the size the control was declared with.
#' The view and the builder pass the same height, so they agree.
#'
#' @param opts List. Resolved tree options.
#' @param height_in Numeric. Height the plot is drawn at, in inches. Without
#'   it the requested size is returned unchecked.
#' @param md Data frame or NULL. Tip metadata, for the level counts and the
#'   key labels' widths.
#' @return Numeric points.
#' @export
tree_legend_size <- function(opts, height_in = NULL, md = NULL) {
  size <- (opts$legend_size %||% 10) * .text_of(opts)
  floor_pt <- viz_fit$text_floor(opts$print) * .scale_of(opts)
  if (!is.null(opts$print)) {
    size <- max(size, floor_pt)
  }
  if (!isTRUE(is.finite(height_in) && height_in > 0)) {
    return(size)
  }
  scale <- .scale_of(opts)
  guides <- tree_guide_inputs(opts)
  fold_in <- tree_legend_fold_in(opts, md)
  # The plan at one size: every key in one column, else folded within
  # `fold_in`, else trimmed (`tree_legend_plan()`).
  plan_at <- function(pt) {
    tree_legend_plan(
      guides$layers,
      guides$heatmaps,
      pt,
      height_in,
      scale,
      md,
      fold_in
    )
  }
  viz_legend$legend_fit(size, floor_pt, plan_at)$size
}

#' Inches of height the guide box will stand in.
#'
#' The counterpart of `tree_legend_width_in()`, and there for the same reason:
#' the guide box is drawn beside the tree at whatever size it needs, and where
#' the figure is not tall enough for it ggplot2 clips it — the last guide
#' simply is not there, with nothing to say it was. Past a point the type
#' cannot be shrunk any further (`MIN_PRINT_PT`), and then the only honest
#' answer left is a taller canvas.
#'
#' Measured at the size `tree_legend_size()` settles on for the height it is
#' given, so the two agree, and inclusive of the plot margin the box sits
#' inside.
#'
#' @param opts List. Resolved tree options.
#' @param height_in Numeric. Height the plot would otherwise be drawn at.
#' @return Numeric inches.
#' @export
tree_legend_height_in <- function(opts, height_in = NULL, md = NULL) {
  size <- tree_legend_size(opts, height_in, md)
  scale <- .scale_of(opts)
  guides <- tree_guide_inputs(opts)
  plan <- tree_legend_plan(
    guides$layers,
    guides$heatmaps,
    size,
    height_in,
    scale,
    md,
    tree_legend_fold_in(opts, md)
  )
  if (!plan$rows) {
    return(0)
  }
  plan$rows *
    .legend_row_in(size, scale) *
    LEGEND_HEIGHT_SAFETY +
    PLOT_MARGIN_IN * scale
}

# Whether the guides list every key they are allowed at the smallest type, on a
# page `height_in` tall.
.legend_whole <- function(opts, md, height_in) .legend_whole_at(opts, md)(height_in)

# The same as a function of the height alone, for a search over heights: only
# the whole rows a height has room for matter, so each count is planned once.
.legend_whole_at <- function(opts, md) {
  guides <- tree_guide_inputs(opts)
  scale <- .scale_of(opts)
  size <- viz_fit$text_floor(opts$print) * scale
  fold_in <- tree_legend_fold_in(opts, md)
  known <- logical(0)
  function(height_in) {
    room <- as.character(tree_legend_room(size, height_in, scale))
    if (is.na(known[room])) {
      plan <- tree_legend_plan(
        guides$layers,
        guides$heatmaps,
        size,
        height_in,
        scale,
        md,
        fold_in
      )
      known[[room]] <<- all(plan$keys >= plan$cap) && plan$rows <= plan$room
    }
    known[[room]]
  }
}

# Share of a square panel that a radial layout's drawing actually covers.
#
# ggplot2's CoordPolar rescales the radius into the first four tenths of the
# panel and draws the disc about its centre, so a full circle covers four
# fifths of the panel however tightly the axis is fitted to it. The remaining
# fifth is a blank ring no axis setting reaches — and on a figure sized to the
# panel it is the band of white a reader ends up cropping off by hand.
#
# The fit already works in these terms: `tree_budget_in()` hands a radial
# layout `TREE_RADIAL_FRAC` (0.4) of the width, which is this same number as a
# radius. This is the diameter, used where the *image* is being sized rather
# than the drawing inside it.
COORD_POLAR_FRAC <- 0.8

#' Whether a linear tree is drawn turned by 90 degrees: root at the top, tips
#' along the bottom, annotations as rows under them.
#'
#' Only the finished drawing is turned (`.turn_tree()`). Everything before that
#' is solved for the tree lying on its side, so "width" goes on meaning the
#' depth of the tree and its annotations, and "height" the run of its tips.
#' A disc has no side to lie on, so a radial layout ignores the setting.
#'
#' @param opts List. Resolved tree options.
#' @return TRUE or FALSE.
#' @export
tree_turned <- function(opts) {
  isTRUE(opts$turned) && !.is_circular(opts)
}

#' Height of a turned tree's page, in inches.
#'
#' The depth of the panel, or the guide box beside it where that stands taller,
#' under the ceiling the width of an unturned page has.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata.
#' @param panel_in Numeric. The panel's depth, from `tree_panel_width_in()`.
#' @return Numeric inches.
#' @export
tree_turned_height_in <- function(opts, md, panel_in) {
  cap <- .depth_max_in(opts)
  depth <- min(panel_in, cap)
  if (!is.null(opts$print)) {
    return(viz_legend$legend_page_height(
      depth,
      cap,
      .legend_whole_at(opts, md)
    ))
  }
  max(depth, min(tree_legend_height_in(opts, depth, md), cap))
}

# Inches the guide box takes of a turned tree's page.
.turned_legend_in <- function(opts, md) {
  base <- opts$width_in %||% 5.5
  depth <- tree_turned_height_in(opts, md, tree_panel_width_in(opts, md, base))
  tree_guide_box_in(opts, md, depth)
}

#' Inches of page width the guide box takes beside a drawing.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata.
#' @param height_in Numeric. Height the box stands in.
#' @return Numeric inches.
#' @export
tree_guide_box_in <- function(opts, md, height_in) {
  guides <- tree_guide_inputs(opts)
  tree_legend_width_in(
    guides$layers,
    md,
    tree_legend_size(opts, height_in, md),
    .legend_base_in(opts),
    guides$heatmaps,
    height_in,
    .scale_of(opts),
    tree_legend_fold_in(opts, md)
  )
}

# The finished plot turned a quarter clockwise, its guide box left upright
# beside it. `depth_in` and `run_in` are the panel's width and height as built.
.turn_tree <- function(p, depth_in, run_in) {
  g <- ggplotGrob(p)
  # A device cannot clip to a turned panel, and warns when asked to. Nothing is
  # lost: the x limits already drop whatever lies outside the panel.
  g$layout$clip <- "off"
  for (i in grep("^panel", g$layout$name)) {
    if (!is.null(g$grobs[[i]]$vp)) {
      g$grobs[[i]]$vp$clip <- FALSE
    }
  }
  box <- nullGrob()
  i <- grep("guide-box-right", g$layout$name, fixed = TRUE)
  if (length(i)) {
    box <- g$grobs[[i]]
    g$grobs[[i]] <- nullGrob()
    # The box's column and the spacing before it go with it.
    at <- g$layout$l[[i]]
    g$widths[c(at - 1L, at)] <- unit(0, "pt")
  }
  inches <- function(x) unit(x, "in")
  grobTree(
    grobTree(g, vp = viewport(
      x = inches(run_in / 2),
      y = unit(1, "npc") - inches(depth_in / 2),
      width = inches(depth_in),
      height = inches(run_in),
      angle = -90
    )),
    grobTree(box, vp = viewport(
      x = inches(run_in),
      width = unit(1, "npc") - inches(run_in),
      just = "left"
    ))
  )
}

# Whether this plot draws a guide box beside the tree at all.
#
# The margin and the image width are solved from it in two places — the builder
# draws the margin, the view sizes the canvas — and they have to reach the same
# answer or the box is cropped off the edge of a figure that reserved room for
# it.
.has_guides <- function(opts) {
  guides <- tree_guide_inputs(opts)
  length(guides$layers) > 0L ||
    length(Filter(function(h) length(h$cols) > 0L, guides$heatmaps)) > 0L
}

#' How tall a linear tree's panel is drawn, in inches.
#'
#' The aspect ratio says how tall the tree wants to be and the guide box says
#' how tall it has to be to hold the keys; the ceiling says what the image can
#' actually be. All three have to be settled in one place, because the answer
#' is both the canvas the view reserves *and* the height every reserve inside
#' the drawing is measured against — a header band in rows, the axis numbers'
#' depth, the tip pitch the labels are fitted to. Solved twice, they drifted:
#' the view capped the image and the builder did not, so at a thousand tips the
#' figure was designed for 27.5 inches and printed on 14.3.
#'
#' The ceiling binds what the *engine* asks for, not what the reader does. A
#' guide box may grow the canvas up to it and no further; the aspect ratio is
#' the reader's own control and is drawn as set, and the fit never asks for
#' more than the ceiling anyway (`TIP_ASPECT_MAX`).
#'
#' Radial layouts have no aspect ratio — their panel is square and its side is
#' `tree_panel_width_in()` — so this is for linear ones only.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata, for the guide box's height.
#' @return Numeric inches.
#' @export
tree_canvas_height_in <- function(opts, md = NULL) {
  base <- opts$width_in %||% 5.5
  if (!isTRUE(is.finite(base) && base > 0)) {
    base <- 5.5
  }
  aspect <- suppressWarnings(as.numeric(opts$aspect %||% 1))
  if (length(aspect) != 1L || !is.finite(aspect) || aspect <= 0) {
    aspect <- 1
  }
  # A fitted page grows by what its header band gains over 100% (T3,
  # `tree_band_extra_in()`); a hand-set one holds its height (G4).
  extra <- suppressWarnings(as.numeric(opts$band_extra_in %||% 0))
  if (length(extra) != 1L || !isTRUE(is.finite(extra) && extra > 0)) {
    extra <- 0
  }
  want <- base * aspect + extra
  # Turned, the guide box stands against the tree's depth, not its tips
  # (`tree_turned_height_in()`).
  if (tree_turned(opts)) {
    if (is.null(opts$print)) {
      return(want)
    }
    # On paper the tips take what the guide box leaves of the page's width.
    return(max(opts$print$width_in - .turned_legend_in(opts, md), 1))
  }
  # A printed page grows for its keys up to its height and no further.
  if (!is.null(opts$print)) {
    return(viz_legend$legend_page_height(
      min(want, opts$print$height_in),
      opts$print$height_in,
      .legend_whole_at(opts, md)
    ))
  }
  max(want, min(tree_legend_height_in(opts, want, md), base * TREE_CANVAS_MAX_FACTOR))
}

#' Height the image stands at, for a panel of a given side.
#'
#' The two are the same thing on a linear tree and are not on a radial one: a
#' disc covers `COORD_POLAR_FRAC` of the square it is drawn in, so an image
#' sized to the square carries a tenth of its height in blank ring above the
#' drawing and another tenth below. The image is sized to the *disc* instead,
#' and the panel is allowed to overflow it — what leaves the page is ring.
#'
#' `tree_plot_margin_in()` is the other half of the same arrangement and has to
#' be read with it: the panel only reaches its full side because the margin is
#' pulled in by exactly what this leaves out.
#'
#' @param opts List. Resolved tree options.
#' @param panel_in Numeric. The panel's side, in inches.
#' @return Numeric inches.
#' @export
tree_image_height_in <- function(opts, panel_in) {
  if (!.is_circular(opts)) {
    return(panel_in)
  }
  .disc_in(opts, panel_in) - sum(.clade_trim_in(opts, panel_in)[c("top", "bottom")])
}

# Side of the square a radial drawing fits in, margin included, before the sides
# no caption reaches are trimmed.
.disc_in <- function(opts, panel_in) {
  .drawn_panel_in(opts, panel_in) * COORD_POLAR_FRAC +
    PLOT_MARGIN_IN * .scale_of(opts)
}

# Height of the page a disc is drawn on: the disc's own on screen. A printed page
# grows past it for the keys beside it, as a linear tree's does, and for the
# variable names, which hang from the disc's middle.
.radial_page_in <- function(opts, md, disc_in) {
  if (is.null(opts$print) || !.is_circular(opts) || !.has_guides(opts)) {
    return(disc_in)
  }
  most_in <- max(opts$print$height_in, disc_in)
  size <- .header_type_most(opts)
  names_in <- 2 * (.header_stack_mm(opts, size) + size / 2) / 25.4
  viz_legend$legend_page_height(
    min(max(disc_in, names_in), most_in),
    most_in,
    .legend_whole_at(opts, md)
  )
}

#' Width the image stands at, for a panel of a given side.
#'
#' A radial figure with no guides is its disc, so the image is square. With
#' guides it is the disc, the guide box, and — between them — the one piece of
#' ring that cannot be cropped: the box is a gtable column outside the panel,
#' so the panel's own right-hand ring stands between the drawing and the first
#' key whatever the margin does.
#'
#' Less what a clade caption reserved on the sides it does not reach
#' (`.clade_trim_in()`), with or without guides.
#'
#' @param opts List. Resolved tree options.
#' @param panel_in Numeric. The panel's side, in inches.
#' @param legend_in Numeric. Width the guide box was reserved, in inches.
#' @return Numeric inches.
#' @export
tree_image_width_in <- function(opts, panel_in, legend_in = 0) {
  if (!.is_circular(opts)) {
    return(panel_in + legend_in)
  }
  disc <- .disc_in(opts, panel_in) -
    sum(.clade_trim_in(opts, panel_in)[c("left", "right")])
  if (!.has_guides(opts)) {
    return(disc)
  }
  disc +
    (1 - COORD_POLAR_FRAC) / 2 * .drawn_panel_in(opts, panel_in) +
    legend_in
}

#' The margin drawn around the plot, in inches, clockwise from the top.
#'
#' Negative on a radial layout, which is not a mistake: the image is sized to
#' the disc (`tree_image_height_in()`), so the square panel the disc is drawn
#' in is larger than the image and has to hang over its edges to be drawn at
#' full size. Only blank ring hangs over — the drawing is bounded by the disc,
#' and the ordinary margin is still there between the disc and the paper.
#'
#' The right edge is the exception, and only when there are guides: a negative
#' margin there does not crop the ring, it pushes the guide box that many
#' inches past the edge of the paper. So that side keeps its ordinary margin
#' and the ring under the box stays, which `tree_image_width_in()` counts. What
#' a caption leaves blank there is taken out of the space before the box
#' instead (`legend.box.spacing` in the builder).
#'
#' @param opts List. Resolved tree options.
#' @param panel_in Numeric. The panel's side, in inches.
#' @return Numeric vector of four inches: top, right, bottom, left.
#' @export
tree_plot_margin_in <- function(opts, panel_in) {
  edge <- PLOT_MARGIN_PT * .scale_of(opts) / 72
  if (!.is_circular(opts) || !isTRUE(is.finite(panel_in) && panel_in > 0)) {
    return(rep(edge, 4L))
  }
  crop <- edge -
    (1 - COORD_POLAR_FRAC) / 2 * .drawn_panel_in(opts, panel_in)
  out <- crop - .clade_trim_in(opts, panel_in)
  if (.has_guides(opts)) {
    out[["right"]] <- edge
  }
  unname(out)
}

# Branch-label type size, at the reader's text scale. Which branches can hold
# a number at that size is then `tree_branch_keep()`'s decision, so growing the
# type thins the labelling rather than overprinting it.
.branch_size <- function(opts) {
  (opts$branch_size %||% TREE_FIT_DEFAULTS$branch_size) * .text_of(opts)
}
# Share of a column a header may fill across its width, leaving the rest as the
# gap that keeps neighbouring headers apart.
HEADER_FILL <- 0.78

# Share of that room a column on a page may fall short by and still be named. It
# is made just wide enough for the page's smallest type (`.col_floor_in()`), and
# the root's stub and the margins take a few percent of it back.
HEADER_KEEP <- 0.9

# The reserve is expansion on the axis it is measured in, so adding it pushes
# the rows closer together — this is that compression, and doubles as the gap
# that keeps the topmost header off the panel edge.
HEADER_ROW_PACK <- 1.15

# --- The class band under a heatmap ------------------------------------------
#
# A gene symbol does not say which drug class it belongs to, and a matrix of
# thirty of them is the one place that grouping matters most. The columns are
# already ordered by class (the catalogue files them that way and the view
# keeps that order), so each class is a contiguous run — and a run can be
# bracketed and named.
#
# Below the matrix rather than above it: the space above is spoken for by the
# column names, and a class name over a gene name reads as a second gene. The
# tree's scale bar and axis also sit below, but under the *tree*, so the two
# never meet horizontally.

# Rows of tip pitch between the matrix and the bracket under it.
CLASS_GAP_ROWS <- 0.5
# Height of the tick turned up at each end of a bracket.
CLASS_TICK_ROWS <- 0.35
# And between the bracket and the name hanging under it.
CLASS_LABEL_GAP_ROWS <- 0.45
# Share of a run's width a bracket spans, leaving the rest as the gap that
# tells one run from the next.
CLASS_BRACKET_FILL <- 0.86
# The stroke ggplot2 borders a tile with.
CELL_BORDER_WIDTH <- 0.2
# The stroke the brackets are drawn with.
CLASS_BRACKET_WIDTH <- 0.3
# Most of the panel's height the whole band may take, brackets and names
# together. The class names are shrunk to keep the band inside this
# (`.class_name_size()`), rather than the band being clamped and the names
# clipped at their far end; matched to HEADER_FRAC_MAX, the same ceiling the
# column headers above the matrix answer to.
CLASS_FRAC_MAX <- 0.45

# What a *clustered* panel puts in that same band instead of the brackets.
#
# Clustering orders the columns by call pattern, so the classes are scattered
# and a bracket over them would claim a grouping the matrix does not have (see
# heatmap_class_runs). A colour strip says the same thing without claiming
# contiguity — one tile per column, keyed in the guide — which is the swap the
# AMR-plot engine makes for the same reason under "Cluster All".
#
# Under it hangs the dendrogram the ordering came from, leaves up against the
# strip. Outward from the matrix that reads matrix / annotation / tree, the
# same order ComplexHeatmap stacks a column dendrogram and its annotations in
# on the AMR tab, mirrored because the room here is below rather than above —
# above is spoken for by the gene names.
CLASS_STRIP_GAP_ROWS <- 0.4
CLASS_STRIP_ROWS <- 0.9
DEND_GAP_ROWS <- 0.5

# What that band is worth as a share of the figure, in percent of the tip count.
#
# The three constants above are tip rows, which is the right unit for a band
# beside a matrix whose cells are tip rows — until there are a thousand of
# them. A tenth of a percent of the panel is not a strip, it is a line: the
# drug classes under a heatmap of 991 isolates were a coloured hairline nobody
# could read a colour off.
#
# The dendrogram that hangs under the same strip has always been a percentage
# of the tip count (`.dend_rows()`), so that it stays the same share of the
# figure whatever the tree's height. This is that rule applied to the band
# above it — the whole group scaled together, so the composition the constants
# describe is preserved and only its size follows the figure.
#
# A share *or* the rows, whichever is larger: a small tree keeps exactly what
# it drew before, and the strip only starts growing where a fixed row stops
# being visible (around ninety tips).
CLASS_STRIP_PCT <- 1

# How much of a clustered panel's band is scaled up for the tip count.
.class_band_scale <- function(n_tip) {
  n <- max(as.numeric(n_tip %||% 1), 1)
  max(n * CLASS_STRIP_PCT / 100 / CLASS_STRIP_ROWS, 1)
}

# --- The element-type label over (or under) a panel --------------------------
#
# "Resistance" / "Virulence" / "Stress" — which screen the panel's columns came
# out of. Two panels side by side are otherwise told apart only by their guide
# titles, which sit off to the side of the figure and pair with a matrix by
# colour rather than by position.
#
# Set horizontally and centred on the panel's own run of columns, unlike every
# other annotation here, which is vertical. It is one short word over a run
# several columns wide, so it reads across; and horizontal is what keeps it to a
# single row of pitch whatever it says, which is the whole reason the reserve it
# costs can be a constant rather than a measurement.
#
# Which end it goes to is the reader's (`element_pos`): over the gene names, or
# under whatever the band below already holds.
ELEMENT_LABEL_GAP_ROWS <- 0.55

# Default end for that label, when a panel names none.
#' @export
ELEMENT_POS_DEFAULT <- "top"

# Rows of tip pitch one horizontal line of type at `size` mm claims. The
# vertical headers' own measure with a single character's worth of height, which
# is exactly what a horizontal line is.
.element_label_rows <- function(size) {
  HEADER_CHAR_ROWS * size / HEADER_SIZE_MAX
}

# Millimetres of tip pitch the plot is actually drawn at.
#
# Not `height_in / n_tip`. The reserves above and below the tips are *expansion*
# on the y scale, so booking them compresses the rows into what is left — a tall
# stack of gene names and a deep class band together can take a third of the
# panel, and the rows then come out a third shorter than the nominal pitch.
#
# Every other annotation here is placed in rows and rides that compression
# without noticing, because it is measured in rows too. The element label is the
# exception: it has to clear a stack of *rotated text*, whose height is fixed in
# millimetres however the rows move under it. Converting that height at the
# nominal pitch is what drew it through the middle of the gene names.
#
# One pass, not a fixed point: the label's own row is already in the reserves
# this reads, so re-solving would move the pitch by less than the gap absorbs.
.drawn_row_mm <- function(height_in, span_rows, top_frac, bottom_frac) {
  if (
    is.null(height_in) ||
      !is.finite(height_in) ||
      height_in <= 0 ||
      !is.finite(span_rows) ||
      span_rows <= 0
  ) {
    return(25.4 * TIP_ROW_IN)
  }
  25.4 * height_in / (span_rows * (1 + top_frac + bottom_frac))
}

# Type size the element label is set at: fitted so the whole word fits across
# the run of columns it names, and never larger than a column header.
#
# The floor is that panel's *own* header size, not HEADER_SIZE_MIN — a title
# set smaller than the names it titles reads as a footnote, and a three-column
# panel fitted honestly to "Virulence" lands far below legible. A word too wide
# for its panel at that floor overhangs into the gutter beside it instead, which
# is the one place on the figure there is room to lend: the panels are held
# apart by HEATMAP_GAP and the outermost one has the legend's own margin past
# it.
.element_label_size <- function(
  label,
  run_units,
  axis_units,
  panel_in,
  scale,
  floor_size = HEADER_SIZE_MIN * scale,
  text = 1,
  floor = 0
) {
  lo <- max(floor_size, floor * scale)
  hi <- max(HEADER_SIZE_MAX * scale * text, lo)
  chars <- suppressWarnings(max(nchar(label %||% ""), 1L))
  if (
    !is.finite(run_units) ||
      !is.finite(axis_units) ||
      axis_units <= 0 ||
      !is.finite(chars)
  ) {
    return(lo)
  }
  run_mm <- 25.4 * panel_in * run_units / axis_units
  .clamp(run_mm * HEADER_FILL / (chars * TIP_CHAR_EM), lo, hi)
}

# Whether a panel draws its element-type label at all. Gene-level panels only:
# the dormant presence/absence branch has no element type to name.
.element_label_drawn <- function(panel) {
  isTRUE(panel$show_element_type) &&
    identical(panel$level, "gene") &&
    nzchar(.element_label_text(panel))
}

# What that label says. The panel's own title minus the " genes" the view
# appends to it, so the label is the element type itself rather than a second
# copy of the guide's heading.
.element_label_text <- function(panel) {
  txt <- as.character(panel$title %||% "")
  if (!length(txt) || is.na(txt[[1]])) {
    return("")
  }
  trimws(sub("\\s+genes$", "", txt[[1]]))
}

# Which end a panel's element label goes to, defaulted and validated — an
# unrecognised value reads as the default rather than drawing nothing.
.element_pos <- function(panel) {
  pos <- panel$element_pos %||% ELEMENT_POS_DEFAULT
  if (identical(pos, "bottom")) "bottom" else "top"
}

# Depth of the dendrogram, as a percentage of the tip count — so it stays the
# same share of the figure whatever the tree's height, the way the AMR tab's
# dendrogram keeps the centimetres it was given. The panel carries its own
# (`dend_depth`, the edit modal's slider); this is what a panel that carries
# none falls back to. Zero — the default — keeps the clustered column order but
# draws no tree, which is what a reader who wants the blocks but not the
# dendrogram gets without touching the slider.
#' @export
DEND_DEPTH_DEFAULT <- 0

# The floor under that share, for the small trees a percentage would leave
# invisible. Not applied at zero, which is a deliberate "no dendrogram".
DEND_MIN_ROWS <- 2.5

.dend_rows <- function(n_tip, panel) {
  pct <- suppressWarnings(as.numeric(panel$dend_depth %||% DEND_DEPTH_DEFAULT))
  if (!is.finite(pct) || pct <= 0) {
    return(0)
  }
  max(as.numeric(n_tip) * pct / 100, DEND_MIN_ROWS)
}

# The class strip's default palette. visualization_amr.R's own
# CLASS_SCALE_DEFAULT, so a drug class starts the same colour on both engines'
# heatmaps. A panel may override it with its own `strip_scale`.
#' @export
CLASS_STRIP_SCALE <- "Set2"

#' One qualitative family per element type for the class strips.
#'
#' Two panels' strips on the same palette read as one scale: the reader takes
#' the aminoglycoside green under the resistance matrix and the mercury green
#' under the stress one for the same class, which they are not — they are not
#' even drawn from the same vocabulary. A family per element type is what makes
#' the two strips visibly separate keys. Fitted to the class count before it is
#' used (`amr_fit_scale()`), so a panel with more classes than its family has
#' colours falls through to one that can carry them.
#' @export
CLASS_STRIP_SCALES <- c(
  Resistance = "Set2",
  Virulence = "Dark2",
  Stress = "Accent",
  Unclassified = "Pastel1"
)

# What a panel's element type is called on the figure. The record carries the
# database's own code ("AMR", "STRESS"); `AMR_ELEMENT_TYPES` names it.
.element_label <- function(panel) {
  el <- as.character(panel$element %||% "")
  if (length(el) != 1L || is.na(el) || !nzchar(el)) {
    return("")
  }
  hit <- names(AMR_ELEMENT_TYPES)[match(el, AMR_ELEMENT_TYPES)]
  if (is.na(hit)) el else hit
}

# The palette one panel's class strip draws under: the reader's own pick where
# the Colors tab has made one, else the family its element type owns.
.class_strip_scale <- function(panel) {
  pick <- panel$strip_scale
  if (!is.null(pick) && length(pick) == 1L && !is.na(pick) && nzchar(pick)) {
    return(as.character(pick))
  }
  el <- .element_label(panel)
  if (el %in% names(CLASS_STRIP_SCALES)) {
    CLASS_STRIP_SCALES[[el]]
  } else {
    CLASS_STRIP_SCALE
  }
}

# Title over the class strip's guide.
CLASS_STRIP_TITLE <- "Drug class"

# The same, said of one panel: "Resistance drug class", not a second "Drug
# class" the reader has to work out the owner of from where it sits in the box.
.class_guide_title <- function(panel) {
  el <- .element_label(panel)
  if (!nzchar(el)) {
    return(CLASS_STRIP_TITLE)
  }
  paste(el, tolower(CLASS_STRIP_TITLE))
}

# Rows of tip pitch one header character claims when set vertically, at
# HEADER_SIZE_MAX; heatmap_header_frac() scales it down with the fitted size.
#
# Derived rather than measured: ggplot2's text `size` is the type height in
# millimetres and a character's vertical advance is TIP_CHAR_EM of it, so a
# header is `chars * TIP_CHAR_EM * size` mm tall, against a tip row of
# TIP_ROW_IN. It was a flat 0.62 — near twice this — which reserved a third of
# the page for headers that needed an eighth of it.
HEADER_CHAR_ROWS <- HEADER_ROW_PACK *
  TIP_CHAR_EM *
  HEADER_SIZE_MAX /
  (25.4 * TIP_ROW_IN)

# Widths are *physical*, in inches, and converted to tree spans where they are
# drawn (see `resolve_annotation_widths()`). What an annotation column has to
# fit is a header set in real type, and how many inches a tree span is worth
# changes with every plot — so a width in tree spans is a width in the wrong
# unit, and it is why a thirty-column matrix came out with headers at the
# minimum size while a three-column one had room to spare.

# Width of one heatmap column.
#
# HEADER_SIZE_MAX millimetres of type across HEADER_FILL of the column is
# exactly the width at which a header reaches its ceiling size — so this is the
# narrowest a column can be and still carry a full-size label. Narrower and the
# headers shrink with it; wider and the page grows for nothing.
#' @export
HEATMAP_COL_IN <- HEADER_SIZE_MAX / HEADER_FILL / 25.4

# The column widths at this plot's scale. They are derived from the header size
# a column has to carry, so they follow it: the design scale always, and the
# reader's text size as far as `tree_column_gain()` lets the page widen (G1).
# A tile strip is already wide enough for a header at 160% and widens only
# past that.
.heat_col_in <- function(opts) {
  max(HEATMAP_COL_IN * .column_gain(opts, "heat"), .col_floor_in(opts)) *
    .scale_of(opts)
}
.tile_col_in <- function(opts) {
  max(
    TILE_COL_IN,
    HEATMAP_COL_IN * .column_gain(opts, "tile"),
    .col_floor_in(opts)
  ) *
    .scale_of(opts)
}

# The narrowest column that carries a header at the print target's text size.
.col_floor_in <- function(opts) {
  if (is.null(opts$print)) 0 else .header_floor(opts) / HEADER_FILL / 25.4
}

# The text-size gain one kind of column is drawn at, from `tree_column_gain()`
# as carried on `opts`; 1 where none was solved.
.column_gain <- function(opts, kind) {
  g <- suppressWarnings(as.numeric((opts$column_gain %||% c())[kind]))
  if (length(g) != 1L || !isTRUE(is.finite(g) && g > 1)) 1 else g
}

# Width of one tile strip. Wider than a heatmap column and for a reason: a
# strip carries one variable rather than a run of them, and its header is a
# variable *name*, several times longer than a gene symbol. Not much wider —
# the strip is read as a band of colour beside the tips, and past this it is
# only a bigger band.
#' @export
TILE_COL_IN <- 1.6 * HEATMAP_COL_IN

# The tree span, in inches, assumed by a caller that has not resolved the
# widths against a metadata table — the budget less a typical label reserve.
# Every path that draws resolves properly; this keeps the width functions
# answerable on their own for the callers that only compare them.
NOMINAL_TREE_IN <- 3.5

# Ceiling on all annotations together, as a multiple of the tree span. The
# canvas grows for them, but the tree must stay the larger part of the picture;
# past this the columns share what is left.
#
# Set against the canvas cap rather than by taste: at this much annotation the
# panel comes out at `TREE_PANEL_IN * CANVAS_MAX_FACTOR`, which is as wide as
# the view module will draw. Past it the columns are squeezed and their headers
# shrink — the graceful end of "one column per gene", at around fifty columns.
ANNOTATION_SPAN_MAX <- 1.9

# The same ceiling for a circular tree, and much tighter, because a ring is not
# a column. A column's share of the picture is its width; a ring's is its
# *area*, which grows with the radius it sits at — so an annotation run as wide
# as the tree's own radius already covers three quarters of the disc. Matching
# the linear ceiling here left the tree a knot at the centre of a dartboard.
ANNOTATION_SPAN_MAX_CIRC <- 1.0

# The ceiling this layout answers to.
.annotation_span_max <- function(opts) {
  if (.is_circular(opts)) ANNOTATION_SPAN_MAX_CIRC else ANNOTATION_SPAN_MAX
}

# Room past the outermost annotation, in tree spans.
#
# The strips and panels are placed to fill their reserve exactly, so without
# this the far edge of the last one lands *on* the x limit — and `xlim()`
# censors rather than clips, so the whole outer column was dropped from the
# plot with only its header and its legend left behind. That is the fault
# where a single tile strip drew no tiles until a second strip was added
# beside it, and where the last heatmap column went missing.
ANNOTATION_SLACK <- 0.02

# The gain each kind of column takes at text gain `t`: only columns with a
# header to grow for.
.gained_columns <- function(opts, t) {
  shown <- tree_annotations_drawn(opts)
  tiles <- shown && .n_tiles(opts) > 0L
  c(
    heat = if (shown && .heat_named(opts)) t else 1,
    tile = if (tiles) t else 1
  )
}

# Whether any heatmap panel is asked to name its columns.
.heat_named <- function(opts) {
  any(vapply(
    opts$heatmaps %||% list(),
    function(h) length(h$cols) > 0L && !isFALSE(h$show_gene_names),
    logical(1)
  ))
}

#' How far the annotation columns widen for the reader's text size.
#'
#' A column header is set on its side across the column, so a text size over
#' 100% can only enlarge it by widening the column (rule G1): a heatmap
#' column reaches the header's want at `k` times its width, a tile strip once
#' `k` passes 1.6. The canvas grows by that width, and the Full view scales the
#' page into its stage, so a page that only gets wider shows every label
#' smaller. The columns therefore widen only while the page stays at least as
#' tall as the stage's shape (`viz_fit$STAGE_ASPECT`): up to the width
#' `height / STAGE_ASPECT`, and never past the canvas ceiling (G2; the Tree's
#' ceiling does not scale with `k`).
#'
#' Only where it can pay: `k > 1` (smaller text never narrows the page), a
#' linear layout (rings grow a radial panel in both directions alike), an
#' aspect that is the fit's rather than the reader's (`opts$aspect_fitted`,
#' G4, since a held ratio would grow the height with the width), and headers
#' that are wanted. On a print target the bound is the page instead of the
#' stage, and a held aspect no longer matters (P1): the tree's own width has
#' already been solved to leave the columns this room (`tree_print_opts()`).
#' Heatmap columns whose gene names are switched off keep their width.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata.
#' @return Named numeric, `c(heat = , tile = )`, each from 1 to `k`.
#' @export
tree_column_gain <- function(opts, md = NULL) {
  k <- .text_of(opts)
  gain_at <- function(t) .gained_columns(opts, t)
  if (
    k <= 1 ||
      .is_circular(opts) ||
      # A held aspect grows the height with the width, except on a print target,
      # where the page's height is its own.
      !(isTRUE(opts$aspect_fitted) || !is.null(opts$print)) ||
      all(gain_at(k) == 1)
  ) {
    return(gain_at(1))
  }
  base <- suppressWarnings(as.numeric(opts$width_in %||% 5.5))
  if (length(base) != 1L || !isTRUE(is.finite(base) && base > 0)) {
    base <- 5.5
  }
  opts$column_gain <- NULL
  opts$panel_squeeze <- NULL
  height_in <- tree_canvas_height_in(opts, md)
  guides <- tree_guide_inputs(opts)
  legend_in <- tree_legend_width_in(
    guides$layers,
    md,
    tree_legend_size(opts, height_in, md),
    .legend_base_in(opts),
    guides$heatmaps,
    height_in,
    .scale_of(opts),
    tree_legend_fold_in(opts, md)
  )
  # The page's width with the columns at one gain: the panel they grow, and the
  # guide box beside it, which does not move with them.
  width_at <- function(t) {
    opts$column_gain <- gain_at(t)
    tree_panel_width_in(opts, md, base) + legend_in
  }
  # Turned, that width is the page's height, and the guide box is not in it.
  turned <- tree_turned(opts)
  if (turned) {
    legend_in <- 0
  }
  limit <- min(
    .depth_max_in(opts),
    max(
      width_at(1),
      if (!turned) {
        viz_fit$page_width_in(height_in, opts$print)
      } else if (is.null(opts$print)) {
        height_in * viz_fit$STAGE_ASPECT
      } else {
        opts$print$height_in
      }
    )
  )
  gain_at(viz_fit$largest_fitting(k, function(t) width_at(t) <= limit, floor = 1))
}

#' The two layout answers the view and the builder have to share.
#'
#' The width the guide box may fold into (`tree_legend_fold_in()`) and the
#' annotation columns' text-size gain (`tree_column_gain()`) both measure the
#' whole page, so both are solved once from the options and metadata the view
#' sizes the canvas from, and carried on `opts` so the builder draws into the
#' same canvas (M2).
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata.
#' @return `opts`, with `legend_fold_in` and `column_gain` set.
#' @export
resolve_text_geometry <- function(opts, md = NULL) {
  opts$legend_fold_in <- NULL
  opts$column_gain <- NULL
  opts$header_text <- NULL
  opts$band_extra_in <- NULL
  opts$legend_fold_in <- tree_legend_fold_in(opts, md)
  opts$column_gain <- tree_column_gain(opts, md)
  extra <- if (isTRUE(opts$aspect_fitted)) tree_band_extra_in(opts, md)
  # A printed page has only so much height to add.
  spare <- if (is.null(opts$print)) {
    Inf
  } else {
    opts$print$height_in - (opts$width_in %||% 5.5) * (opts$aspect %||% 1)
  }
  if (!is.null(extra) && extra <= max(spare, 0)) {
    opts$band_extra_in <- extra
  } else {
    opts$header_text <- tree_header_text(opts, md)
  }
  opts
}

# Inches the header band takes at text size `text`, with the columns at the
# gain `opts` carries (none at 100%).
.band_in_at <- function(opts, md, text) {
  opts$text_scale <- text
  if (text <= 1) {
    opts$column_gain <- NULL
    opts$header_text <- NULL
  }
  n <- if (is.null(md)) 1L else max(nrow(md), 1L)
  tree_band_in(resolve_annotation_widths(opts, md), n)
}

#' Height the header band grows by over its 100% depth, on a fitted aspect.
#'
#' The band over the tips is taken out of the page's height, so headers set
#' larger for the reader's text size would take their room from the tip rows
#' and set every isolate name smaller than at 100%, which rule T3 forbids.
#' Where the aspect is the fit's, the page grows by the difference instead:
#' the fitted aspect is measured at 100% (`tree_fitted_aspect()`), and this
#' is added to the height it gives (`tree_canvas_height_in()`), so the tip
#' pitch stays what it was.
#'
#' @param opts List. Resolved tree options, with `column_gain` set.
#' @param md Data frame or NULL. Tip metadata.
#' @return Numeric inches, at least 0.
#' @export
tree_band_extra_in <- function(opts, md = NULL) {
  k <- .text_of(opts)
  if (k <= 1 || .is_circular(opts)) {
    return(0)
  }
  max(.band_in_at(opts, md, k) - .band_in_at(opts, md, 1), 0)
}

#' The text size the header band may be set at under an aspect the reader set.
#'
#' A hand-set aspect holds the page's height (G4), so a header band that grew
#' with the text size would take its room from the tip rows and set the
#' isolate names smaller than at 100% (T3). The band's type therefore grows
#' only as far as the band still fits the depth it had at 100%. Slack in the
#' tip rows is not counted: what the rows can spare depends on the drawn
#' pitch, which only the builder knows.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata.
#' @return Numeric multiplier, from 1 to the text size.
#' @export
tree_header_text <- function(opts, md = NULL) {
  k <- .text_of(opts)
  if (k <= 1 || .is_circular(opts)) {
    return(k)
  }
  room <- .band_in_at(opts, md, 1) + 1e-9
  # Whether the band, set at header text `h`, still fits its 100% depth.
  fits <- function(h) {
    opts$header_text <- h
    .band_in_at(opts, md, k) <= room
  }
  viz_fit$largest_fitting(k, fits, floor = 1)
}

#' Resolve what one annotation column is worth, in tree spans.
#'
#' `geom_fruit` and `gheatmap` both measure in multiples of the tree's own span,
#' and the header sizes below are in millimetres — so somewhere the two have to
#' meet. They meet here, once, against the one thing that fixes the exchange
#' rate: how many inches the tree's span is drawn across, which is the budget
#' less whatever the tip labels took.
#'
#' Writes `tile_span` and `heat_span` onto `opts`, where every width function
#' below reads them. Called from the two entry points that hold a metadata
#' table — the builder and `tree_panel_width_in()` — so that the plot and the
#' canvas it is drawn on are solved from the same numbers.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame. Per-tip metadata.
#' @return `opts`, with the two spans set.
#' @export
resolve_annotation_widths <- function(opts, md) {
  tree_in <- tree_budget_in(opts) * (1 - .tiplab_budget_frac(opts, md))
  if (!is.finite(tree_in) || tree_in <= 0) {
    tree_in <- NOMINAL_TREE_IN * .scale_of(opts)
  }
  opts$tile_span <- .tile_col_in(opts) / tree_in
  opts$heat_span <- .heat_col_in(opts) / tree_in
  opts
}

# The resolved spans, or what they come to on a nominal tree.
.tile_span <- function(opts) opts$tile_span %||% (TILE_COL_IN / NOMINAL_TREE_IN)
.heat_span <- function(opts) {
  opts$heat_span %||% (HEATMAP_COL_IN / NOMINAL_TREE_IN)
}

#' Width of one tile strip, in tree spans.
#' @param opts List. Resolved tree options.
#' @return Numeric fraction of the tree span.
#' @export
tree_annotation_width <- function(opts) {
  .tile_span(opts)
}

# Number of tile strips in a layer set.
.n_tiles <- function(opts) {
  sum(vapply(
    opts$layers %||% list(),
    function(l) identical(l$aesthetic, "tile"),
    logical(1)
  ))
}

#' Width of the tile strips together, gaps included, in tree spans.
#' @export
tile_total <- function(opts) {
  n <- if (tree_annotations_drawn(opts)) .n_tiles(opts) else 0L
  if (!n) {
    return(0)
  }
  n * (.tile_span(opts) + TILE_GAP)
}

#' Width of the heatmap panels together, gaps included, in tree spans.
#' @export
heatmap_total <- function(opts) {
  hs <- if (tree_annotations_drawn(opts)) opts$heatmaps %||% list() else list()
  # A panel with no columns draws nothing, and the builder drops it — so it must
  # not reserve a gap here either.
  hs <- Filter(function(h) length(h$cols) > 0L, hs)
  if (!length(hs)) {
    return(0)
  }
  n_cols <- sum(vapply(hs, function(h) length(h$cols), integer(1)))
  n_cols * .heat_span(opts) + HEATMAP_GAP * length(hs)
}

# The scale factor that brings the annotations back under ANNOTATION_SPAN_MAX.
.annotation_squeeze <- function(opts) {
  ceiling <- .annotation_span_max(opts)
  want <- tile_total(opts) + heatmap_total(opts)
  if (want <= ceiling || want <= 0) {
    return(1)
  }
  ceiling / want
}

# Most of a linear tree's axis the tip labels may claim. The circular ceiling
# is TIP_RING_FRAC_MAX, which the radial fit is solved against.
TIP_LABEL_AXIS_MAX <- 0.45

# --- What one tip row can hold -----------------------------------------------
#
# The vertical half of the tip-label rule. `.tiplab_frac()` below books the
# room the labels need *across* the panel and the canvas grows for it; nothing
# grows for the room they need *down* it, because that room is one tip row and
# the row pitch is fixed by the tip count and the aspect ratio. So this is the
# one dimension a label can be asked for more of than exists — which is what
# turns three hundred isolate names into a black band, and what the text-size
# control would do to any tree if it were only a multiplier.

# Millimetres of type the labels have room for, for this plot's actual shape.
#
# `tree_tiplab_room()` solved against the reserve's own ceiling rather than the
# fit's share, so the answer is what will fit rather than what looks best — the
# gap between the two is the headroom the text-size control spends. Long
# isolate names (a 36-character assembly accession is ordinary) are what make
# the width half the binding constraint on a small tree; the tip count makes
# the row half bind on a large one.
.tiplab_room <- function(opts, md) {
  n <- if (is.null(md)) 0L else nrow(md)
  if (!isTRUE(is.finite(n)) || n < 1L) {
    return(Inf)
  }
  room <- tree_tiplab_room(
    n,
    opts$width_in %||% 5.5,
    opts$layout %||% "rectangular",
    .tiplab_chars(opts, md),
    opts$aspect %||% 1,
    # The hard limit rather than the fit's own share: what is being asked here
    # is what will fit, not what looks best.
    .tiplab_cap(opts),
    .tiplab_point_gap_mm(opts)
  )
  # The rows the labels are really set on, once the builder has solved the
  # reserves that compress them (see `row_mm` there). Without it the labels are
  # fitted to a pitch the plot does not have: the header band over a heatmap
  # can take more than half the height, and thirty isolate names sized for the
  # nominal pitch then print as one black bar. Linear only — a radial tree's
  # rows are arcs and no y-scale expansion touches them.
  if (!.is_circular(opts) && isTRUE(is.finite(opts$row_mm %||% NA))) {
    room <- min(room, TIP_ROW_FILL * opts$row_mm)
  }
  room
}

# Most of the tree-and-labels budget the labels may claim, by layout.
.tiplab_cap <- function(opts) {
  if (identical(opts$layout, "inward")) {
    1 - INWARD_CORE_FRAC - INWARD_TREE_MIN
  } else if (.is_circular(opts)) {
    TIP_RING_FRAC_MAX
  } else {
    TIP_LABEL_AXIS_MAX
  }
}

# Characters in the longest label this plot will set.
#
# The label source is a control the server resolves from the loaded database,
# so it is legitimately unset — or naming a column a since-replaced database no
# longer has — every time something asks about the labels before a plot exists.
# The builder validates it against the frame before it draws; everything
# upstream of that reaches here, and a missing column is one character rather
# than an error.
.tiplab_chars <- function(opts, md) {
  field <- opts$tiplab
  known <- length(field) == 1L &&
    !is.na(field) &&
    isTRUE(field %in% names(md))
  if (!known) {
    return(1L)
  }
  chars <- suppressWarnings(max(nchar(as.character(md[[field]])), 1L))
  if (!is.finite(chars) || chars < 1L) 1L else chars
}

# The size the reader has asked for, before the row it has to fit in is
# considered.
.tiplab_want <- function(opts) {
  (opts$tiplab_size %||% TREE_FIT_DEFAULTS$tiplab_size) * .text_of(opts)
}

# The size the labels are actually set at: what was asked for, never larger
# than the row can hold and never smaller than legible.
#
# TIPLAB_ROOM_SLACK_MM keeps the cap off `tree_auto_layout()`'s own answer.
# That fit lands the size on the room and then rounds it to one decimal, so a
# bare `min()` would shave a rounded-up fit on every draw — invisible on the
# page, but enough to make "the fit is what the room holds" false in a test.
# Absolute, not proportional, because that is what rounding to one decimal is:
# a fraction would be far too generous at the sizes a crowded tree sets.
TIPLAB_ROOM_SLACK_MM <- 0.05

.tiplab_size <- function(opts, md) {
  room <- .tiplab_room(opts, md) + TIPLAB_ROOM_SLACK_MM
  floor_mm <- .tip_floor(opts)
  # Never past the room, never under what can be read. Where the room itself is
  # under the floor the two rules cannot both hold and the labels are left off
  # instead (`tree_tiplab_drawn()`), so the floor wins here without consequence.
  .clamp(.tiplab_want(opts), floor_mm, max(room, floor_mm))
}

#' Whether the isolate labels can be drawn legibly at all.
#'
#' False when a tip row cannot hold type at the smallest size worth reading,
#' whatever the reader has asked for. The labels are then not drawn — shrinking
#' them further would produce a black band rather than a list of names, and
#' drawing them at a legible size would produce the same band with the names on
#' top of each other.
#'
#' Exported because the view has to say so in the sidebar: labels vanishing
#' with no explanation reads as a bug.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame. Per-tip metadata.
#' @return TRUE when the labels are drawn.
#' @export
tree_tiplab_drawn <- function(opts, md) {
  if (!isTRUE(opts$tiplab_show)) {
    return(FALSE)
  }
  room <- .tiplab_room(opts, md) + TIPLAB_ROOM_SLACK_MM
  isTRUE(!is.finite(room) || room >= .tip_floor(opts))
}

.tiplab_frac <- function(opts, md) {
  if (!tree_tiplab_drawn(opts, md)) {
    # No label, so nothing to reserve — just a hair of clearance so the first
    # strip does not butt straight onto the leader-line dots and the tip
    # points. Kept small on purpose: with the labels off the reader wants the
    # strip up against the tree, not floated off it.
    return(0.008)
  }
  .tiplab_frac_at(opts, md, .tiplab_size(opts, md))
}

# The reserve for a stated label size. Split out from `.tiplab_frac()` because
# the circular row solve needs it before the size is capped (see
# `.tiplab_room()`), and running it at the capped size there would be circular.
.tiplab_frac_at <- function(opts, md, size_mm) {
  w <- opts$width_in
  if (is.null(w) || !is.finite(w) || w <= 0) {
    return(0.375)
  }
  cap <- .tiplab_cap(opts)

  # Inches of label text — a mean-advance estimate. `TIP_CHAR_EM` was checked
  # against the real grid text path (`grobWidth`) for an accession at tip size
  # and lands within ~2%, so measuring per render buys nothing and would only
  # make the reserve depend on device and font state.
  label_in <- .tiplab_chars(opts, md) * TIP_CHAR_EM * size_mm / 25.4

  # Plus the nudge that holds the label off its tip point: the label starts
  # there, so the reserve — and the strip placed past it — has to account for
  # it. X_EXPANSION covers only the residual after this: the finished panel
  # coming out a shade narrower than its budget.
  label_in <- label_in + .tiplab_point_gap_mm(opts) / 25.4

  # Against the inches the *panel* gets, not the inches the figure is. The plot
  # margin is outside the panel, so a reserve taken as a fraction of the full
  # width buys fewer inches than it asked for — three tenths of a percent short
  # at an accession's length, which is a clipped final glyph.
  margin_in <- PLOT_MARGIN_IN * .scale_of(opts)
  min(cap, label_in / max(tree_budget_in(opts) - margin_in, 0.5))
}

# Safety factor on the tip-label reserve.
#
# `.tiplab_frac()` now measures the real rendered width of the widest label
# rather than estimating it, so this no longer has to cover a biased estimate —
# it is a small margin for the two things measurement still cannot see: the
# finished ggplot panel coming out a little narrower than `opts$width_in` once
# its gtable has taken a column for the legend, and the tip-point nudge the
# label carries (`.tiplab_point_gap_mm`). It was 1.28 back when it also had to
# absorb a `chars * 0.6 * size` estimate that ran ~15% long for an accession;
# with the measurement in place that slack became a visible band of dead space
# between the labels and the strip.
#
# It is not the gutter between the labels and the first annotation: that is
# ANNOTATION_LEAD. This only stops the labels from crossing into it.
X_EXPANSION <- 1.06

# The plot margin, in inches: `plot.margin` in the builder's theme, both sides,
# at scale 1. Outside the panel, so it is width the tip-label reserve never
# receives — and it moves with `opts$scale` like every other physical length
# here, or a figure drawn twice the size would not be the same figure.
PLOT_MARGIN_PT <- 6
PLOT_MARGIN_IN <- 2 * PLOT_MARGIN_PT / 72

# The labels' share of the tree-and-labels budget — of `opts$width_in`, not of
# the panel. The panel grows for the annotations and the budget does not, so
# the two are different fractions of different things, and the one place that
# mattered is `.tiplab_axis_frac()` below.
.tiplab_budget_frac <- function(opts, md) {
  .clamp(.tiplab_frac(opts, md) * X_EXPANSION, 0, 0.8)
}

# How much wider than the tree-and-labels budget the panel has to be.
#
# The annotations are a multiple of the *tree's* span, and the tree is what is
# left of the budget once the labels have taken their share — so a plot with
# long labels needs less extra canvas for the same annotations than one with
# short labels, not the same amount.
.panel_growth <- function(opts, md, heat = annotation_total(opts)) {
  1 + heat * (1 - .tiplab_budget_frac(opts, md))
}

# The labels' share of the whole x axis, which is what `xlim()` is solved in.
#
# The labels need a fixed number of inches; the axis spans the *grown* panel.
# Spending the budget fraction of the grown axis on them is how a thirty-column
# heatmap came to reserve three inches for labels that needed two, leaving a
# band of dead space between the tips and the first strip — and taking the inch
# it wasted off the tree.
.tiplab_axis_frac <- function(opts, md, heat) {
  .tiplab_budget_frac(opts, md) / .panel_growth(opts, md, heat)
}

# HEATMAP_CLEARANCE is gone. It padded the tip-label reserve by a further 30%
# so an annotation matrix placed at exactly `reserve` would not touch the
# labels. The annotations now carry their own gap (HEATMAP_GAP, TILE_GAP) and
# are placed past it, so the padding had nothing left to do except leave a band
# of dead space between the labels and the matrix as wide as the labels
# themselves.

# How much larger a guide's title is set than its keys.
LEGEND_TITLE_RATIO <- 1.1

# Legend geometry, in inches at legend_size 10.
LEGEND_KEY_IN <- 0.16 # key square plus its gap
LEGEND_PAD_IN <- 0.12 # box padding either side
# A sanity ceiling on one guide column's estimated width, not a budget the
# legend is squeezed into. ggplot2 draws the guide box at whatever its widest
# (wrapped) label needs and takes the room from the panel if the canvas is too
# narrow — so an estimate clamped below what will actually be drawn does not
# shrink the legend, it silently steals from the tip labels. It was 0.35, which
# a wrapped-but-unbreakable taxon name ("pneumoniae/variicola/quasipneumoniae")
# blew straight past; the real backstop is CANVAS_MAX_FACTOR in the view.
LEGEND_MAX_FRAC <- 0.6
# One key row, title line or inter-guide gap, in inches.
#
# Two terms because the drawn row is two things: the key square, which follows
# the type size (`legend.key.size` is set from it), and the spacing ggplot2 puts
# between keys, which does not. Measured off real guide boxes at 6.5, 10 and 20
# pt — a single proportional term fitted the largest of those and ran 18% short
# at the smallest, which is exactly where it matters, since shrinking the type
# is how a tall legend is made to fit at all. It stopped shrinking one step too
# early and the last guide ran off the bottom.
LEGEND_ROW_PAD_IN <- 0.040
LEGEND_ROW_PT_IN <- 0.017
LEGEND_MAX_COLS <- 3L # past this the guides are wider than the tree
LEGEND_MAX_ROWS <- viz_legend$LEGEND_MAX_ROWS

.legend_row_in <- function(legend_size = 10, scale = 1) {
  size <- suppressWarnings(as.numeric(legend_size %||% 10))
  if (length(size) != 1L || !is.finite(size) || size <= 0) {
    size <- 10
  }
  (LEGEND_ROW_PAD_IN + LEGEND_ROW_PT_IN * size) * scale
}
# Rounding-up factor on the finished legend-width estimate — `guide_in` counts
# a few percent short against real title and key spacing. Applied in
# tree_legend_width_in(); see the note there.
LEGEND_SAFETY <- 1.03

# Rounding-up factor on the guide box's estimated *height*, used only by
# `tree_legend_size()`. `.legend_row_in()` is measured against plain guide
# boxes; a title that wraps onto a second line, or a guide whose keys wrap into
# a second column, runs taller than the row count says. Across the test
# databases the worst of those — nine guides on a squat figure, half of them
# wrapped — came out a quarter over the row count, so this covers it. It only
# bites where the box has to be shrunk or the canvas grown at all: a legend
# that already fits is left at the size it asked for.
LEGEND_HEIGHT_SAFETY <- 1.3

# Key columns one guide may fold into before its type shrinks instead (rule
# L1). The shared planner folds a guide only past its share of the height and
# at most twice (`viz_legend$LEGEND_KEY_COLS`); this is the further fold the
# Tree takes to keep every key at full size, and the same three columns the
# AMR legend wraps into (`AMR_LEGEND_WRAP_MAX`).
LEGEND_FOLD_MAX <- 3L

# Keys one mapping layer's guide would list if nothing trimmed it.
#
# Not the layer's own `n_levels`, which counts the values the column *holds*.
# The guide lists the scale's levels, and those are two different numbers
# whenever the column has gaps in it — "Not recorded" is a level with a swatch
# and no value behind it. Budgeting for the smaller of the two is what listed
# a four-level scale as "2 of 4 shown" beside a figure with room for forty.
.layer_demand <- function(layer, md = NULL) {
  # Counted once by `tree_print_opts()`, which asks for it at every size it tries.
  if (!is.null(layer$demand)) {
    return(layer$demand)
  }
  field <- layer$field %||% NA_character_
  if (
    !is.null(md) &&
      length(field) == 1L &&
      !is.na(field) &&
      field %in% names(md)
  ) {
    v <- mapped_values(.guide_values(layer, md))
    if (is.factor(v)) {
      return(max(length(levels(v)), 1L))
    }
  }
  max(as.integer(layer$n_levels %||% 1L), 1L)
}

#' The guide box's plan: which guides it holds, how many keys each may list,
#' and the order they stack in.
#'
#' One solve for the whole box, because the questions are not separable: what a
#' guide may list depends on what the others need, and what order they stack in
#' is the difference between a heatmap's two guides reading as a pair and them
#' being scattered through the mapped variables.
#'
#' The order is the reading order of the figure itself — the mapped variables,
#' which are drawn against the tips, then each heatmap panel's own two guides
#' (its confidence tiers, then the drug classes under it) in the order the
#' panels are drawn left to right.
#'
#' Where the shared plan cannot list every key in the height, and the guide
#' box has width to claim (`fold_in`), the long guides fold their keys into up
#' to `LEGEND_FOLD_MAX` columns instead of losing them (rule L1). Only where no
#' fold fits that width does the plan trim keys; `tree_legend_size()` asks
#' for that only once the type is at the floor.
#'
#' @param layers List of mapping layer records.
#' @param heatmaps List of heatmap panel records.
#' @param legend_size Numeric. Legend text size in points.
#' @param height_in Numeric. Height the plot is drawn at, in inches.
#' @param scale Numeric. This plot's physical scale.
#' @param md Data frame. The metadata the scales are built from, for the level
#'   counts. Optional; without it the layers' recorded counts are used.
#' @param fold_in Numeric or NULL. Inches the guide box may be wide when its
#'   guides fold, from `tree_legend_fold_in()`; NULL folds only as the shared
#'   planner does.
#' @return list(ids, demand, cap, keys, ncol, order, max_rows, room, rows), the
#'   per-guide entries named by id.
#' @export
tree_legend_plan <- function(
  layers,
  heatmaps = list(),
  legend_size = 10,
  height_in = NULL,
  scale = 1,
  md = NULL,
  fold_in = NULL
) {
  ls <- layers %||% list()
  drawn <- Filter(function(h) length(h$cols) > 0L, heatmaps %||% list())
  ids <- character(0)
  demand <- integer(0)
  add <- function(id, n) {
    ids <<- c(ids, id)
    demand <<- c(demand, max(as.integer(n), 1L))
  }
  for (l in ls) {
    add(legend_guide_id("layer", l), .layer_demand(l, md))
  }
  for (i in seq_along(drawn)) {
    h <- drawn[[i]]
    add(legend_guide_id("heat", h, i), length(.tier_guide_levels(h)))
    n <- length(.class_guide_levels(h))
    if (n) {
      add(legend_guide_id("class", h, i), n)
    }
  }
  names(demand) <- ids
  # A shared guide's title runs to several lines. They are taken off the room
  # the keys are planned in, and counted in the finished plan's rows.
  extra <- viz_legend$extra_title_lines(
    vapply(
      Filter(function(l) length(l$guide_fields), ls),
      function(l) l$title,
      character(1)
    )
  )
  with_titles <- function(p) {
    p$rows <- p$rows + extra
    p$room <- p$room + extra
    p
  }
  room <- tree_legend_room(legend_size, height_in, scale) - extra
  plan <- viz_legend$legend_plan(demand, room)
  if (isTRUE(fold_in < 0)) {
    # One column a guide, with every key: a page too short for it has too many
    # rows and is not whole.
    plan$keys <- plan$cap
    plan$ncol[] <- 1L
    plan$rows <- as.integer(sum(
      viz_legend$legend_guide_rows(plan$cap, plan$demand, plan$ncol)
    ))
    return(with_titles(plan))
  }
  if (
    !isTRUE(is.finite(fold_in) && fold_in > 0) ||
      (all(plan$keys >= plan$cap) && plan$rows <= plan$room)
  ) {
    return(with_titles(plan))
  }
  col_in <- .guide_col_in(ls, drawn, md, legend_size, scale, plan$cap)
  with_titles(.fold_plan(plan, col_in, fold_in, scale) %||% plan)
}

# The plan that lists every guide whole by folding its keys, or NULL where no
# fold fits.
#
# Starts every guide at one column and folds the one that gives back the most
# rows, one column at a time, until the box fits its height (T7's wrap step,
# taken first for a legend under L1). A fold is refused where it would make the
# box wider than `fold_in`, measured the way `tree_legend_width_in()` reserves
# it, so the box drawn and the width reserved agree (T9).
.fold_plan <- function(plan, col_in, fold_in, scale) {
  ids <- plan$ids
  cap <- as.integer(plan$cap)
  demand <- as.integer(plan$demand)
  ncol <- rep(1L, length(ids))
  # Rows the box stands in with every key listed in `nc` key columns.
  rows <- function(nc) sum(viz_legend$legend_guide_rows(cap, demand, nc))
  # Inches the box is reserved at in `nc` key columns.
  box_in <- function(nc) {
    (max(col_in[ids] * nc) + LEGEND_PAD_IN * scale) * LEGEND_SAFETY
  }
  while (rows(ncol) > plan$room) {
    gain <- ceiling(cap / ncol) - ceiling(cap / (ncol + 1L))
    ok <- ncol < LEGEND_FOLD_MAX &
      gain > 0L &
      vapply(
        seq_along(ids),
        function(i) {
          nc <- ncol
          nc[[i]] <- nc[[i]] + 1L
          box_in(nc) <= fold_in
        },
        logical(1)
      )
    if (!any(ok)) {
      return(NULL)
    }
    i <- which(ok)[which.max(gain[ok])]
    ncol[[i]] <- ncol[[i]] + 1L
  }
  plan$keys <- setNames(cap, ids)
  plan$ncol <- setNames(ncol, ids)
  plan$rows <- as.integer(rows(ncol))
  plan
}

#' The name one guide is filed under in a `tree_legend_plan()`.
#'
#' The plan is solved before the layers are assembled and read back as each
#' scale is built, so the two have to agree on what a guide is called without
#' passing an index around. A mapping layer is named by what it maps; a panel
#' by its own id, falling back to its position for a record old enough not to
#' carry one.
#'
#' @param kind One of "layer", "heat", "class".
#' @param x The layer or panel record.
#' @param i Integer. Its position, for a panel with no id.
#' @return Character.
#' @export
legend_guide_id <- function(kind, x, i = 0L) {
  if (identical(kind, "layer")) {
    return(paste0("layer:", x$aesthetic %||% "", ":", x$field %||% ""))
  }
  id <- x$id %||% NA_character_
  if (length(id) != 1L || is.na(id) || !nzchar(id)) {
    id <- as.character(i)
  }
  paste0(kind, ":", id)
}

# Keys and stacking order for one guide, from the plan the builder solved.
# A guide the plan did not see — nothing should reach here, but a scale built
# outside the loop would — takes the floor and stacks last.
.plan_keys <- function(plan, id) {
  k <- (plan$keys %||% integer(0))[id]
  if (length(k) != 1L || is.na(k)) LEGEND_MIN_KEYS else as.integer(k)
}

.plan_order <- function(plan, id) {
  o <- (plan$order %||% integer(0))[id]
  if (length(o) != 1L || is.na(o)) 99L else as.integer(o)
}

.plan_ncol <- function(plan, id) {
  n <- (plan$ncol %||% integer(0))[id]
  if (length(n) != 1L || is.na(n)) 1L else as.integer(n)
}

#' Rows one guide box has room for, at the height the plot is drawn.
#'
#' The same inches, and the same rounding-up on them, that `tree_legend_size()`
#' tests the finished box against — the plot margin the box sits inside is
#' taken off, and each row is costed at `LEGEND_HEIGHT_SAFETY`. Measured any
#' other way the two disagree, and they disagree in the worst direction: the
#' budget hands out keys until the raw height is full, the fit then finds the
#' box too tall and shrinks the type to the print floor to hold what the budget
#' had already promised.
#'
#' @param legend_size Numeric. Legend text size in points.
#' @param height_in Numeric. Height the plot is drawn at, in inches.
#' @param scale Numeric. This plot's physical scale.
#' @return Integer row budget, at least 1.
#' @export
tree_legend_room <- function(legend_size = 10, height_in = NULL, scale = 1) {
  if (is.null(height_in) || !is.finite(height_in) || height_in <= 0) {
    return(LEGEND_MAX_ROWS)
  }
  row_in <- .legend_row_in(legend_size, scale) * LEGEND_HEIGHT_SAFETY
  usable <- height_in - PLOT_MARGIN_IN * scale
  max(as.integer(floor(usable / row_in)), 1L)
}

#' Rows one guide may run to before its keys wrap into another column.
#'
#' ggplot2 stacks guides in a single column and clips whatever runs past the
#' panel, which is how a legend simply stopped halfway down. The fix is not to
#' throw the whole box sideways — that spent the full width on one row of
#' guides and looked worse than the problem. It is to let each *guide* wrap its
#' own keys into two or three columns, which is what the row budget below
#' decides: share the height the plot has between the guides it has to show,
#' and that is how tall each one may be.
#'
#' @param layers List of mapping layer records.
#' @param heatmaps List of heatmap panel records.
#' @param legend_size Numeric. Legend text size in points.
#' @param height_in Numeric. Height the plot is drawn at, in inches.
#' @param scale Numeric. This plot's physical scale.
#' @return Integer rows per guide, at least 3.
#' @export
tree_legend_max_rows <- function(
  layers,
  heatmaps = list(),
  legend_size = 10,
  height_in = NULL,
  scale = 1
) {
  drawn <- Filter(function(h) length(h$cols) > 0L, heatmaps %||% list())
  # A clustered panel shows two guides, its tiers and its drug-class strip.
  guides <- length(layers %||% list()) +
    length(drawn) +
    sum(vapply(drawn, function(h) length(.class_guide_levels(h)) > 0L, logical(1)))
  viz_legend$legend_max_rows(
    guides,
    tree_legend_room(legend_size, height_in, scale)
  )
}

#' Columns the guide box needs so that no guide is cut off.
#'
#' Kept for the canvas budget: once each guide has wrapped its keys, the box is
#' still this many columns wide and the canvas has to grow for it.
#'
#' @param layers List of mapping layer records.
#' @param heatmaps List of heatmap panel records.
#' @param legend_size Numeric. Legend text size in points.
#' @param height_in Numeric. Height the plot is drawn at, in inches.
#' @param scale Numeric. This plot's physical scale.
#' @param md Data frame or NULL. Tip metadata, for the level counts.
#' @param fold_in Numeric or NULL. Width the guides may fold into (see
#'   `tree_legend_plan()`).
#' @return Integer, at least 1.
#' @export
tree_legend_cols <- function(
  layers,
  heatmaps = list(),
  legend_size = 10,
  height_in = NULL,
  scale = 1,
  md = NULL,
  fold_in = NULL
) {
  rows <- tree_legend_plan(
    layers,
    heatmaps,
    legend_size,
    height_in,
    scale,
    md,
    fold_in
  )$rows
  room <- tree_legend_room(legend_size, height_in, scale)
  as.integer(min(max(ceiling(rows / room), 1), LEGEND_MAX_COLS))
}

# Longest line a legend string draws as, after the same wrapping the guide
# itself renders under (`.wrap_legend_labels`). The width estimate has to count
# what ggplot2 will actually set, not the raw string: a taxon name like
# "Klebsiella pneumoniae/variicola/quasipneumoniae" wraps to a ~35-character
# line, and measuring the un-wrapped 47 was half the reason the estimate came
# in low and the panel — and the tip-label reserve with it — got squeezed.
.legend_text_cols <- function(x) {
  wrapped <- .wrap_legend_labels(as.character(x %||% ""))
  lines <- unlist(strsplit(wrapped, "\n", fixed = TRUE))
  suppressWarnings(max(nchar(lines), 0L))
}

#' Inches the guide box will take beside the tree.
#'
#' ggplot2 sizes the box itself, but `.tiplab_frac()` measures the tip labels
#' against `opts$width_in` — the whole canvas. With a right-hand legend the
#' panel is narrower than that by this much, so without the correction the
#' label reserve is understated and the labels clip at the panel edge again.
#' `LINEAR_ZOOM` is 1, so a linear tree is drawn edge to edge and has no spare
#' margin for the legend to live in: this is load-bearing, not cosmetic.
#'
#' The estimate uses the same mean character advance the tip-label reserve is
#' built on, applied to the legend's own text — after the same wrapping the
#' guide renders under, so a long category name is measured as the line it
#' becomes and not as the string it started as. A vertical box stacks its
#' guides, so it is as wide as its widest guide, not as wide as their sum.
#'
#' @param layers List of mapping layer records.
#' @param md Data frame. Per-tip metadata.
#' @param legend_size Numeric. Legend text size in points.
#' @param width_in Numeric. Canvas width in inches.
#' @param heatmaps List. The heatmap panels, each of which draws a guide of its
#'   own — a panel with no mapping layer beside it still needs room for it.
#' @param height_in Numeric. Height the plot is drawn at, for deciding how many
#'   columns the guides have to flow into so that none is cut off.
#' @param scale Numeric. This plot's physical scale.
#' @param fold_in Numeric or NULL. Width the guides may fold into (see
#'   `tree_legend_plan()`), so the box is reserved as wide as it is drawn.
#' @return Numeric width in inches; 0 when the plot draws no guide at all.
#' @export
tree_legend_width_in <- function(
  layers,
  md,
  legend_size,
  width_in,
  heatmaps = list(),
  height_in = NULL,
  scale = 1,
  fold_in = NULL
) {
  layers <- layers %||% list()
  # A panel with no columns draws nothing and so carries no guide either.
  heatmaps <- Filter(function(h) length(h$cols) > 0L, heatmaps %||% list())
  if (!length(layers) && !length(heatmaps)) {
    return(0)
  }
  w <- if (is.null(width_in) || !is.finite(width_in) || width_in <= 0) {
    5.5
  } else {
    width_in
  }
  size <- legend_size %||% 10
  # The same plan the renderer draws each guide from, keys and key columns
  # alike. Estimating every guide at one key column while the render folded a
  # nine-key scale into two is how the legend came out wider than budgeted and
  # squeezed the tip labels.
  plan <- tree_legend_plan(layers, heatmaps, size, height_in, scale, md, fold_in)
  col_in <- .guide_col_in(layers, heatmaps, md, size, scale, plan$keys)
  ncol <- vapply(names(col_in), function(id) .plan_ncol(plan, id), integer(1))
  widest <- max(c(col_in * ncol, 0))
  if (widest <= 0) {
    return(0)
  }
  # A box that has to flow into several columns is that many times as wide.
  cols <- tree_legend_cols(layers, heatmaps, size, height_in, scale, md, fold_in)
  box <- cols * min(widest + LEGEND_PAD_IN * scale, LEGEND_MAX_FRAC * w)
  # LEGEND_SAFETY rounds the estimate up: one key column counts a few percent
  # short against a real guide's title and key spacing, and this estimate has
  # one job — keep the canvas wide enough that the panel gets its whole budget
  # and the tip-label reserve holds. Over is free (the canvas grows, the tree
  # does not shrink); under is the band of squeezed labels this path exists to
  # stop.
  box * LEGEND_SAFETY
}

# The width `tree_legend_width_in()` caps its estimate against: the tree's own on
# screen. A page is narrower than the box may be, so there the box is counted
# whole and the tree solved beside it.
.legend_base_in <- function(opts) {
  if (is.null(opts$print)) {
    return(opts$width_in %||% 5.5)
  }
  opts$print$width_in / LEGEND_MAX_FRAC
}

# Inches one key column of each guide takes, named by guide id.
#
# The estimate uses the same mean character advance the tip-label reserve is
# built on, applied to the keys the guide will list (`keys`, by id; all of them
# where absent) and its title, after the same wrapping the guide renders under.
# A folded guide is this times its key columns (`tree_legend_width_in()`).
.guide_col_in <- function(layers, heatmaps, md, size, scale, keys = NULL) {
  # Keys guide `id` lists, out of the `n` it has.
  n_keys <- function(id, n) {
    k <- (keys %||% integer(0))[id]
    if (length(k) != 1L || is.na(k)) n else as.integer(k)
  }
  # Inches a guide's title runs to. Measured as it is set: a title is not
  # wrapped like a key is, and is a shade larger.
  title_in <- function(title) {
    lines <- unlist(strsplit(title %||% "", "\n", fixed = TRUE))
    max(nchar(lines), 0L) * TIP_CHAR_EM * size * LEGEND_TITLE_RATIO / 72
  }
  # One key column set with the longest of `labels`.
  col_in <- function(labels) {
    chars <- suppressWarnings(max(
      vapply(as.character(labels), .legend_text_cols, integer(1)),
      1L
    ))
    if (!is.finite(chars)) {
      chars <- 1L
    }
    LEGEND_KEY_IN * scale + chars * TIP_CHAR_EM * size / 72
  }
  out <- numeric(0)
  for (l in layers %||% list()) {
    id <- legend_guide_id("layer", l)
    vals <- if (is.null(md)) character(0) else .guide_values(l, md)
    labs <- unique(as.character(vals))
    out[[id]] <- max(
      col_in(head(labs, n_keys(id, length(labs)))),
      title_in(l$title)
    )
  }
  for (i in seq_along(heatmaps)) {
    h <- heatmaps[[i]]
    # Each panel's key labels are the fixed AMR states, whatever it is showing:
    # the *values* in the matrix never reach the legend.
    states <- .tier_guide_levels(h, AMR_CONFIDENCE_STATES)
    out[[legend_guide_id("heat", h, i)]] <- col_in(c(states, h$title %||% ""))
    # A clustered panel's second guide names drug classes, which run far longer
    # than a tier does.
    id <- legend_guide_id("class", h, i)
    lvls <- .class_guide_levels(h)
    if (length(lvls)) {
      out[[id]] <- col_in(c(head(lvls, n_keys(id, length(lvls))), .class_guide_title(h)))
    }
  }
  out
}

#' Inches the guide box may be wide when its guides fold their keys.
#'
#' Rule L1 has a legend fold before its type shrinks, and on the Tree the
#' canvas grows beside the drawing for the guide box, so a fold is paid for in
#' page width. It is bounded twice: by what the canvas ceiling leaves beside
#' the drawing (G2, `TREE_CANVAS_MAX_FACTOR`), so a fold never squeezes the
#' panel, and by `LEGEND_MAX_FRAC` of the tree's own budget, past which the
#' box estimate is clamped and would no longer match the box drawn (T9).
#'
#' Measured at the annotation columns' 100% width (`opts$column_gain` is
#' dropped), because the columns' own growth for the text size is solved
#' against the legend's width (`tree_column_gain()`).
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame or NULL. Tip metadata.
#' @return Numeric inches, at least 0.
#' @export
tree_legend_fold_in <- function(opts, md = NULL) {
  held <- suppressWarnings(as.numeric(opts$legend_fold_in %||% NA_real_))
  if (length(held) == 1L && isTRUE(is.finite(held))) {
    return(held)
  }
  # Below 0: one column a guide, whatever height that takes (`tree_print_opts()`).
  if (isFALSE(opts$legend_folds)) {
    return(-1)
  }
  base <- suppressWarnings(as.numeric(opts$width_in %||% 5.5))
  if (length(base) != 1L || !isTRUE(is.finite(base) && base > 0)) {
    base <- 5.5
  }
  # A turned tree's guide box stands past its last tip, where the annotations
  # take no room from it.
  if (tree_turned(opts)) {
    return(LEGEND_MAX_FRAC * base)
  }
  opts$column_gain <- NULL
  opts$panel_squeeze <- NULL
  panel_in <- tree_panel_width_in(opts, md, base)
  beside <- .depth_max_in(opts) - tree_image_width_in(opts, panel_in, 0)
  max(min(beside, LEGEND_MAX_FRAC * base), 0)
}

# The inward layout's radius is solved by the same axis split every other
# layout uses (`.tiplab_xlim`), which is what `tree_inward_xlim()` used to do on
# its own — worse, because it knew about the tip labels and nothing else, so an
# inward tree with a tile strip reserved no room for it.

HEATMAP_GAP <- 0.02

# Gutter between the tip labels and the first annotation, in tree spans.
#
# Wider than the gap *between* annotations, and there for a different reason:
# that one separates two blocks of colour, this one separates colour from text
# whose reserve is an estimate — `.tiplab_frac()` measures a mean character
# advance, not the glyphs it will actually set. Left at the inter-annotation
# gap, the last character of every tip label sits against the first strip.
ANNOTATION_LEAD <- 0.01

# Two-colour fill for the presence/absence branch of `.heatmap_frame()` — the
# renderer's general "draw these metadata columns as a matrix" path. No tree
# control now produces it, but a caller may still pass one and it has to render.
AMR_PRESENT <- "Detected"
AMR_ABSENT <- "Absent"

AMR_PRESENCE_FILL <- c(
  Detected = "#B2182B",
  Absent = "#EDEDED"
)

# The one tier a gene panel's guide lists only when the screen reached it.
#
# "Putative" is an HMM-only call: real, but rare enough that most screens never
# produce one, and a key for a tier nothing on the figure carries is a category
# the reader goes looking for and cannot find.
AMR_TIER_RARE <- "Putative"

#' The confidence tiers one panel's guide lists.
#'
#' Fixed rather than taken from the data. A gene panel is a *scale*, and a
#' scale that lists two tiers on one panel and four on the next beside it says
#' the two were measured differently — they were not; the stress panel simply
#' had no partial call in it. Absent is the case the reader most needs the key
#' for, and it is precisely the one an all-positive panel would drop.
#'
#' @param panel List. A heatmap panel record.
#' @param seen Character. Tiers the panel's own data reached, for the rare one.
#' @return Character vector of levels, weakest first.
.tier_guide_levels <- function(panel, seen = character(0)) {
  if (!identical(panel$level, "gene")) {
    return(c(AMR_PRESENT, AMR_ABSENT))
  }
  keep <- AMR_CONFIDENCE_STATES != AMR_TIER_RARE |
    AMR_CONFIDENCE_STATES %in% as.character(seen)
  AMR_CONFIDENCE_STATES[keep]
}

#' The four colours a gene heatmap's confidence scale is built from.
#'
#' The AMR-plot engine's own gene-heatmap defaults (visualization_amr.R's
#' ABSENT / PARTIAL / STRONG / PRESENT pickers), so a panel left on its defaults
#' reads at the same tier *and* the same colour in either engine. Putative is
#' not among them: `amr_confidence_palette()` blends it out of absent and
#' partial (see its own note on why it has no picker).
#'
#' A heatmap panel carries these four as `color_absent` / `color_partial` /
#' `color_strong` / `color_present`; this is what it starts on and what
#' `.heatmap_fill()` falls back to.
#' @export
AMR_CONFIDENCE_COLORS <- c(
  absent = "#EFEFEF",
  partial = "#E5C494",
  strong = "#8C6E3D",
  present = "#000000"
)

#' Fills for the gene heatmap's confidence tiers, on the shared defaults.
#'
#' `AMR_CONFIDENCE_STATES` runs weakest-first; the legend lists it reversed, as
#' a scale.
#' @export
AMR_CONFIDENCE_FILL <- amr_confidence_palette(
  AMR_CONFIDENCE_COLORS[["absent"]],
  AMR_CONFIDENCE_COLORS[["partial"]],
  AMR_CONFIDENCE_COLORS[["strong"]],
  AMR_CONFIDENCE_COLORS[["present"]]
)

#' The sequential palette a panel in "scale" colour mode falls back to.
#'
#' Light-to-dark is what makes a sequential family readable as a confidence
#' ladder at all — Absent takes the palette's lightest stop and Perfect its
#' darkest, the same direction the four hand-picked tiers run in.
#' @export
HEAT_SCALE_DEFAULT <- "Greys"

# The five tier fills a sequential palette gives, weakest stop to strongest.
#
# No `amr_fit_scale()` in front of it, unlike the class strip's: that fitter
# only drops *qualitative* families too small for the level count, and every
# sequential family carries at least five stops natively — so for five tiers it
# is a no-op, and nothing here is interpolated.
.heat_scale_fill <- function(scale) {
  amr_palette(AMR_CONFIDENCE_STATES, scale %||% HEAT_SCALE_DEFAULT)
}

# The fill scale one panel draws under. A gene panel carries its own four
# confidence colours (the Heatmap tab's colour modal), so two panels on one tree
# can be told apart by more than their headers; a panel that carries none — a
# restored Analysis saved before they existed — falls back to the shared
# defaults and looks exactly as it did. The presence/absence branch has no
# tiers to colour and keeps its fixed two-colour key.
#
# `color_mode` picks which of the two the modal's segmented control left live:
# the four pickers ("tiers", the default) or one sequential ramp ("scale")
# spread across the same five tiers.
.heatmap_fill <- function(panel) {
  if (!identical(panel$level, "gene")) {
    return(AMR_PRESENCE_FILL)
  }
  if (identical(panel$color_mode, "scale")) {
    return(.heat_scale_fill(panel$heat_scale))
  }
  pick <- function(key) {
    v <- panel[[paste0("color_", key)]]
    if (is.null(v) || !length(v) || is.na(v[[1]]) || !nzchar(v[[1]])) {
      AMR_CONFIDENCE_COLORS[[key]]
    } else {
      as.character(v[[1]])
    }
  }
  amr_confidence_palette(
    pick("absent"),
    pick("partial"),
    pick("strong"),
    pick("present")
  )
}

#' Inches of canvas the panel needs so the tree and its labels still get
#' `panel_in` of it once the annotations have taken their share.
#'
#' `.tiplab_xlim()` divides the x axis three ways — the tree, the label reserve,
#' and the annotations — and the annotations' share is expressed against the
#' *tree's span*, not against the panel. So growing the canvas by
#' `panel_in * annotation_total()` overshoots: it hands the annotations less
#' physical width than it charged for and leaves the difference as dead space
#' between the labels and the matrix. This solves the axis split for the canvas
#' that makes the tree-plus-labels come out at exactly `panel_in`, which is the
#' only reason the two agree.
#'
#' Lives here, beside the solve it has to match, rather than in the view module
#' that calls it.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame. Per-tip metadata.
#' @param panel_in Numeric. Inches the tree and its labels are to keep.
#' @return Numeric panel width in inches, never less than `panel_in`.
#' @export
tree_panel_width_in <- function(opts, md, panel_in) {
  opts <- resolve_annotation_widths(opts, md)
  heat <- annotation_total(opts)
  # A clade caption is a physical width rather than a share of the tree's span,
  # so it is added to the canvas rather than solved into the split above.
  #
  # A circular tree needs more canvas than the caption is wide: its disc is
  # drawn across `TREE_RADIAL_FRAC` of the panel's side, so a square that grew
  # by the caption's own inches would hand the *radius* only a fraction of them
  # and take the rest out of the disc. Every other annotation escapes this by
  # being a multiple of the tree's span, which grows with the panel.
  clade_in <- .clade_edge_in(opts)
  if (.is_circular(opts) && clade_in > 0) {
    clade_in <- clade_in / TREE_RADIAL_FRAC
  }
  if (!isTRUE(heat > 0)) {
    return(panel_in + clade_in)
  }
  growth <- .panel_growth(opts, md, heat)
  if (!is.finite(growth) || growth <= 0) {
    return(panel_in + clade_in)
  }
  max(panel_in * growth, panel_in) + clade_in
}

#' How much of the panel it asked for the figure is actually drawn at.
#'
#' One below the ceiling and less than one above it. A fraction of the tree's
#' span rides a squeeze out untouched — it is a fraction of whatever the panel
#' turns out to be — but a physical width does not, and a caption is a physical
#' width whose type was already set in millimetres against the panel it was
#' promised. Off by a sixth, that is three letters drawn past the panel edge
#' and clipped there, which is exactly how it was reported.
#'
#' @param opts List. Resolved tree options.
#' @param panel_in Numeric. Inches `tree_panel_width_in()` asked for.
#' @param legend_in Numeric. Inches the guide box takes beside it.
#' @return Numeric factor in (0, 1].
#' @export
tree_panel_squeeze <- function(opts, panel_in, legend_in = 0) {
  leg <- suppressWarnings(as.numeric(legend_in %||% 0))
  if (length(leg) != 1L || !is.finite(leg) || leg < 0) {
    leg <- 0
  }
  # Turned, the guide box is beside the tips and costs the panel nothing.
  room <- .depth_max_in(opts) - if (tree_turned(opts)) 0 else leg
  # A disc costs less width than its panel: the image is sized to the drawing
  # rather than to the square it is drawn in, so an inch of panel buys
  # `COORD_POLAR_FRAC` of an inch of image, plus the half-ring the guides need
  # beside it (`tree_image_width_in()`). Dividing by that is what turns "inches
  # of image left over" into "inches of panel they will pay for" — without it
  # the disc was squeezed by a tenth more than the ceiling actually asked, and
  # the image kept the height of the panel it did not get.
  if (.is_circular(opts)) {
    per_in <- COORD_POLAR_FRAC +
      if (.has_guides(opts)) (1 - COORD_POLAR_FRAC) / 2 else 0
    room <- (room - PLOT_MARGIN_IN * .scale_of(opts)) / per_in
  }
  if (!isTRUE(is.finite(panel_in) && panel_in > 0) || !isTRUE(room > 0)) {
    return(1)
  }
  k <- .clamp(room / panel_in, 0.2, 1)
  if (k < 1 && .is_circular(opts)) {
    # The sides no caption reaches are trimmed off the image, which leaves the
    # disc that much more. Measured on the smaller panel, where least is trimmed.
    opts$panel_squeeze <- k
    trim <- .clade_trim_in(opts, panel_in)[c("left", "right")]
    k <- .clamp((room + sum(trim) / per_in) / panel_in, 0.2, 1)
  }
  k
}

# The panel a radial figure is really drawn on, which is not the one the
# annotations asked for once the ceiling bites (`tree_panel_squeeze()`).
#
# Every piece of the radial image's geometry is measured from it — the image's
# height, its width, and the negative margin that lets the panel overflow both
# — so they are all read through here. Measured from the requested panel
# instead, the image kept the height of a disc a tenth larger than the one
# drawn in it, and the difference came out as blank bands above and below.
.drawn_panel_in <- function(opts, panel_in) {
  k <- suppressWarnings(as.numeric(opts$panel_squeeze %||% 1))
  if (length(k) != 1L || !is.finite(k) || k <= 0) {
    k <- 1
  }
  panel_in * k
}

#' Total width of every annotation drawn to the right of the tip labels, as a
#' fraction of the tree's own span.
#'
#' Tile strips and heatmap panels both sit beyond the labels, and the x axis
#' has to be solved for all of them at once: `xlim()` is what stops the labels
#' clipping, and anything it does not know about is drawn outside the panel and
#' silently disappears. Leaving the tile strips out of this is precisely how a
#' mapped tile strip rendered as nothing at all.
#'
#' @param opts List. Resolved tree options.
#' @return Numeric fraction of the tree span.
#' @export
annotation_total <- function(opts) {
  want <- (tile_total(opts) + heatmap_total(opts)) * .annotation_squeeze(opts)
  if (want <= 0) {
    return(0)
  }
  # The lead is a gutter, not a column, so the squeeze leaves it alone: an
  # annotation run wide enough to be squeezed still has to clear the labels.
  want + ANNOTATION_LEAD + ANNOTATION_SLACK
}

#' Widths and offsets for the heatmap panels, in x-axis data units.
#'
#' `gheatmap`'s `width` is a multiple of the tree's own span and `offset` is in
#' the same units, so the panels have to be solved together: each starts where
#' the last one ended, and the run as a whole shares the annotation budget with
#' the tile strips so the tree stays the larger part of the picture.
#'
#' `offset` here is where the panel's *near edge* goes. gheatmap's own is not:
#' it centres column k at `offset + k * cell`, so the matrix it draws sits half
#' a column further out than it was asked for. The builder takes that half
#' column off again — it is the one place the real column count is known — so
#' every offset in this list means the same thing as `tile_centres`'.
#'
#' @param opts List. Resolved tree options.
#' @param tree_span Numeric. Width of the tree in x-axis units.
#' @param label_reserve Numeric. Room already given to the tip labels.
#' @return list(panels = <list>, total = <numeric fraction>).
#' @export
heatmap_panels <- function(opts, tree_span, label_reserve = 0) {
  hs <- opts$heatmaps %||% list()
  if (!length(hs)) {
    return(list(panels = list(), total = 0))
  }
  squeeze <- .annotation_squeeze(opts)

  # Each panel is as wide as it has columns. Sharing a fixed budget is what left
  # a 15-column matrix in a tenth of the tree's width once a tile strip had
  # taken the rest.
  n_cols <- vapply(hs, function(h) length(h$cols), integer(1))
  widths <- n_cols * .heat_span(opts) * squeeze
  gaps <- HEATMAP_GAP * squeeze

  # The first panel starts past the tip labels *and* past the tile strips.
  # gheatmap's offset is absolute from the tree's edge, unlike geom_fruit's,
  # which is relative to the annotation before it — so the tiles are invisible
  # to this calculation unless counted here. Not counting them is what drew the
  # heatmap straight over the tile strip.
  base <- label_reserve +
    (ANNOTATION_LEAD + tile_total(opts) * squeeze) * tree_span
  starts <- cumsum(c(0, head(widths, -1)))

  panels <- Map(
    function(h, w, s, i) {
      c(h, list(width = w, offset = base + (s + gaps * i) * tree_span))
    },
    hs,
    widths,
    starts,
    seq_along(hs)
  )
  list(panels = panels, total = sum(widths) + gaps * length(hs))
}

#' Fraction of the panel height to keep clear above the tree for the heatmap
#' column headers.
#'
#' The headers are set vertically, so a drug-class name is as tall as it is
#' long — and the y axis ends at the last tip, which clips anything drawn above
#' it. This is the vertical counterpart of the tip-label reserve: room measured
#' from the text that will actually go in it.
#'
#' Measured from the type size each header is *actually* set at, not from the
#' ceiling. A fifteen-column matrix fits about a millimetre of type per column,
#' and reserving for `HEADER_SIZE_MAX` there bought a band of empty page a
#' third the height of the plot — which also carried the legend, top-aligned to
#' the plot, that far up away from the tree.
#'
#' @param opts List. Resolved tree options.
#' @param n_tip Integer. Number of tips.
#' @param tree_span Numeric. Width of the tree in x-axis units.
#' @param axis_units Numeric. Full width of the x axis, same units.
#' @param panel_in Numeric. Physical width of the panel, in inches.
#' @return Numeric multiplicative expansion for the top of the y scale.
#' @export
heatmap_header_frac <- function(
  opts,
  n_tip,
  tree_span = NULL,
  axis_units = NA_real_,
  panel_in = NULL,
  height_in = NULL
) {
  hs <- opts$heatmaps %||% list()
  tiles <- Filter(
    function(l) identical(l$aesthetic, "tile"),
    opts$layers %||% list()
  )
  if (!length(hs) && !length(tiles)) {
    return(0.02)
  }

  # On a page an element label stands clear above every other name, as data: the
  # scale already reaches it, and only its own line is left to reserve.
  if (
    !is.null(opts$print) &&
      .element_label_above(opts) &&
      isTRUE(is.finite(height_in) && height_in > 0)
  ) {
    line_mm <- 1.2 * .header_type_most(opts)
    return(.clamp(line_mm / max(25.4 * height_in - line_mm, line_mm), 0.02, HEADER_FRAC_MAX))
  }

  squeeze <- .annotation_squeeze(opts)
  width_in <- tree_axis_in(opts, panel_in %||% opts$width_in %||% 5.5)
  # Without one, the names take the inches they measure, as the class names below
  # do (`heatmap_class_frac()`): the fit has added both to the height.
  if (!is.null(opts$print) && isTRUE(is.finite(height_in) && height_in > 0)) {
    spans <- c(
      if (length(tiles)) .tile_span(opts),
      if (.heat_named(opts)) .heat_span(opts)
    )
    size <- if (!length(spans)) {
      0
    } else if (is.null(tree_span) || !is.finite(axis_units)) {
      .header_type_most(opts)
    } else {
      tree_header_size(
        max(spans) * squeeze * tree_span,
        axis_units,
        width_in,
        .scale_of(opts),
        .header_text_of(opts),
        .header_floor(opts)
      )
    }
    n <- max(as.integer(n_tip %||% 1L), 1L)
    runs <- .class_band_runs(opts)
    opts$header_frac <- 0
    below <- heatmap_class_frac(opts, n, runs, size, height_in)
    below <- below / (1 + below)
    axis <- .axis_frac(opts, n, runs, size, height_in)
    # Half a line of air over the longest name.
    need_mm <- .header_stack_mm(opts, size) + size / 2
    above <- .clamp(need_mm / (25.4 * height_in), 0, 0.8 - below)
    return(max(above * (1 + axis * (1 - below)) / (1 - below - above), 0.02))
  }
  # Rows one header character claims, at the size that header is drawn. Without
  # a solved axis — a circular layout — the headers take the cap, so the
  # reserve does too.
  rows_per_char <- function(col_span) {
    size <- if (is.null(tree_span) || !is.finite(axis_units)) {
      HEADER_SIZE_MAX * .header_type_of(opts)
    } else {
      tree_header_size(
        col_span * squeeze * tree_span,
        axis_units,
        width_in,
        .scale_of(opts),
        .header_text_of(opts),
        .header_floor(opts)
      )
    }
    HEADER_CHAR_ROWS * size / (HEADER_SIZE_MAX * .scale_of(opts))
  }

  # Both kinds of annotation carry a vertical header, so both claim room — and
  # a tile strip's header is its variable's *name*, which is far longer than a
  # gene symbol, over a column several times as wide. Sizing this from the
  # heatmap alone is what clipped the strip headers off the top of the panel.
  # The element-type label a panel puts *above* its gene names, at the size it
  # will actually be set at — the same solve the drawing runs, so the reserve
  # and the label cannot disagree about how deep it is. Its gap is charged even
  # when the names below it are off, because the label still has to clear the
  # matrix edge.
  element_rows <- function(h) {
    if (!.element_label_drawn(h) || !identical(.element_pos(h), "top")) {
      return(0)
    }
    size <- if (is.null(tree_span) || !is.finite(axis_units)) {
      HEADER_SIZE_MAX * .header_type_of(opts)
    } else {
      .element_label_size(
        .element_label_text(h),
        length(h$cols) * .heat_span(opts) * squeeze * tree_span,
        axis_units,
        width_in,
        .scale_of(opts),
        # Never smaller than the gene names it titles — the same floor the
        # drawing uses, so the reserve matches what goes in it.
        floor_size = tree_header_size(
          .heat_span(opts) * squeeze * tree_span,
          axis_units,
          width_in,
          .scale_of(opts),
          .header_text_of(opts),
          .header_floor(opts)
        ),
        text = .header_text_of(opts),
        floor = if (is.null(opts$print)) 0 else .header_floor(opts)
      )
    }
    ELEMENT_LABEL_GAP_ROWS + .element_label_rows(size)
  }

  heat_rows <- vapply(
    hs,
    function(h) {
      # A panel drawn without its gene names needs no room above it for them —
      # but may still have an element label up there, which then sits where the
      # names would have.
      if (isFALSE(h$show_gene_names)) {
        return(0)
      }
      labs <- if (identical(h$level, "gene")) {
        h$labels %||% h$cols
      } else {
        field_labels_for(h$cols)
      }
      suppressWarnings(max(nchar(labs), 1L)) * rows_per_char(.heat_span(opts))
    },
    numeric(1)
  )

  # A strip whose header will not be drawn (`tree_tile_layers()` drops the ones
  # the column cannot carry legibly) reserves nothing for it.
  tile_header <- tree_header_size(
    .tile_span(opts) * squeeze * tree_span,
    axis_units,
    width_in,
    .scale_of(opts),
    .header_text_of(opts),
    .header_floor(opts)
  )
  tile_rows <- if (
    !is.null(tree_span) &&
      is.finite(axis_units) &&
      !tree_header_drawn(tile_header, .scale_of(opts), .header_floor(opts))
  ) {
    numeric(0)
  } else {
    vapply(
      tiles,
      function(l) {
        suppressWarnings(max(nchar(l$title %||% l$field), 1L)) *
          rows_per_char(.tile_span(opts))
      },
      numeric(1)
    )
  }

  rows <- suppressWarnings(max(c(heat_rows, tile_rows), 1))
  if (!is.finite(rows)) {
    rows <- 1
  }
  # The element labels sit on one line clear of the *tallest* set of headers on
  # the figure, not each above its own panel's — so they are added once, on top
  # of that maximum, which is exactly where the drawing puts them.
  rows <- rows +
    suppressWarnings(max(c(vapply(hs, element_rows, numeric(1)), 0)))
  # Plus the gap the headers are held off the columns by, which is room above
  # the last tip just as much as the text is.
  rows <- rows + TILE_HEADER_OFFSET
  n <- max(as.integer(n_tip %||% 1L), 1L)
  # HEADER_CHAR_ROWS counts rows at TIP_ROW_IN, the pitch the fit *aims* for.
  # The aspect ratio is the user's to change, and a squatter plot has shorter
  # rows — so the same header needs more of them. Measured against the pitch
  # the plot is actually drawn at, which is the only one it will be read at:
  # without this, lowering the aspect clipped the column names off the top.
  if (!is.null(height_in) && is.finite(height_in) && height_in > 0) {
    rows <- rows * TIP_ROW_IN / (height_in / n)
  }
  .clamp(rows / .y_span_rows(opts, n), 0.04, HEADER_FRAC_MAX)
}

#' The runs of columns one panel's drug classes occupy.
#'
#' Columns arrive grouped by class, so each class is one contiguous run — but
#' only the columns actually drawn count, and `.heatmap_frame()` may draw fewer
#' than the record names when the call matrix has moved on.
#'
#' @param panel One heatmap panel record.
#' @param drawn Character vector of the column labels the panel drew, in order.
#' @return Data frame with `class`, `from` and `to` (1-based column indices);
#'   zero rows when the panel carries no classes.
#' @export
heatmap_class_runs <- function(panel, drawn) {
  classes <- panel$classes
  labels <- panel$labels %||% panel$cols
  if (is.null(classes) || !length(classes) || !length(drawn)) {
    return(.empty_class_runs())
  }
  # A clustered panel is ordered by call pattern, not by class, so its classes
  # are no longer contiguous — the same reason an unknown class breaks a run
  # below, one step further: a bracket over what is left would claim a grouping
  # the drawn order does not have. (The AMR plot draws no class split under
  # "Cluster All" either.) It gets a colour strip instead.
  if (isTRUE(panel$cluster) || isFALSE(panel$show_class_names)) {
    return(.empty_class_runs())
  }
  hit <- match(drawn, labels)
  cls <- classes[hit]
  # A column whose class is unknown breaks the run rather than joining it: the
  # alternative is a bracket that claims a grouping the data does not have.
  cls[is.na(cls) | !nzchar(trimws(cls))] <- NA_character_
  if (all(is.na(cls))) {
    return(.empty_class_runs())
  }
  # A sentinel no drug class can collide with, so runs either side of an
  # unknown column stay separate instead of being joined across it.
  gap <- "\u2400 none"
  r <- rle(ifelse(is.na(cls), gap, cls))
  ends <- cumsum(r$lengths)
  keep <- r$values != gap
  if (!any(keep)) {
    return(.empty_class_runs())
  }
  data.frame(
    class = r$values[keep],
    from = (ends - r$lengths + 1L)[keep],
    to = ends[keep],
    stringsAsFactors = FALSE
  )
}

.empty_class_runs <- function() {
  data.frame(
    class = character(0),
    from = integer(0),
    to = integer(0),
    stringsAsFactors = FALSE
  )
}

# --- How far a circular tree has to open --------------------------------------

# Most of the circle the wedge may take. Past a quarter turn the tree is a
# horseshoe, and the headers would be better set somewhere else entirely.
OPEN_ANGLE_MAX <- 90
# Slack on the solved wedge, so a header sits *in* the gap rather than exactly
# filling it.
OPEN_ANGLE_PAD <- 1.25

# The y limit a radial tree's scale has to carry, for a wedge of `angle` degrees.
#
# ggtree cuts the wedge by leaving room on the y scale past the last tip and
# mapping the whole scale onto the circle (`ggtree:::open_tree`), so this is its
# arithmetic, written out because we have to restore the scale after gheatmap
# replaces it. `n + 1` is the closed case: a whole tip row of slack, which is
# what a full circle already has between the last tip and the first.
.radial_y_limit <- function(n_tip, angle) {
  n <- max(as.numeric(n_tip %||% 1), 1)
  a <- suppressWarnings(as.numeric(angle %||% 0))
  if (length(a) != 1L || !is.finite(a) || a <= 0) {
    return(n + 1)
  }
  a <- .clamp(a, 0, OPEN_ANGLE_MAX)
  max(n * (1 + a / (360 - a)), n + 1)
}

#' Degrees of the circle a radial tree has to leave open for its headers.
#'
#' Every ring's header is set in the wedge between the last tip and the first,
#' reading across it — so what has to fit there is the header's *length*, as an
#' arc at the radius its own ring sits at. An inner ring's is the tight one:
#' the same words over a shorter arc.
#'
#' With no wedge at all ggtree draws them all at one angle, on top of each
#' other, which is what a circular tree with a tile strip and a heatmap came
#' out looking like.
#'
#' @param opts List. Resolved tree options.
#' @param md Data frame. Per-tip metadata.
#' @param panel_in Numeric. Width of the finished panel, in inches.
#' @return Degrees, 0 when nothing needs the room.
#' @export
tree_open_angle <- function(opts, md, panel_in = NULL) {
  if (!.is_circular(opts)) {
    return(0)
  }
  heat <- annotation_total(opts)
  if (!isTRUE(heat > 0)) {
    return(0)
  }
  f <- .tiplab_budget_frac(opts, md)
  # The axis, and everything on it, in multiples of the tree's own span.
  axis <- (1 + heat) / (1 - f)
  label_frac <- f * axis
  axis_in <- tree_axis_in(opts, panel_in %||% opts$width_in %||% 5.5)
  squeeze <- .annotation_squeeze(opts)

  # One entry per header: how long it is, against how far out it sits.
  want <- function(chars, col_span, radius) {
    size <- tree_header_size(
      col_span,
      axis,
      axis_in,
      .scale_of(opts),
      .header_text_of(opts),
      .header_floor(opts)
    )
    arc <- max(chars, 1L) * TIP_CHAR_EM * size / 25.4
    r_in <- axis_in * radius / axis
    if (!is.finite(r_in) || r_in <= 0) 0 else arc / r_in
  }

  tiles <- Filter(
    function(l) identical(l$aesthetic, "tile"),
    opts$layers %||% list()
  )
  frac <- .tile_span(opts) * squeeze
  gap <- TILE_GAP * squeeze
  needed <- numeric(0)
  for (i in seq_along(tiles)) {
    centre <- 1 +
      label_frac +
      ANNOTATION_LEAD +
      gap +
      frac / 2 +
      (i - 1L) * (frac + gap)
    needed <- c(
      needed,
      want(
        nchar(tiles[[i]]$title %||% tiles[[i]]$field),
        frac,
        centre
      )
    )
  }

  # A panel's columns share a header row, and its innermost column has the
  # shortest arc — so that is where the whole row has to fit.
  cell <- .heat_span(opts) * squeeze
  hs <- Filter(function(h) length(h$cols) > 0L, opts$heatmaps %||% list())
  start <- 1 + label_frac + ANNOTATION_LEAD + tile_total(opts) * squeeze
  for (h in hs) {
    start <- start + HEATMAP_GAP * squeeze
    labs <- h$labels %||% h$cols
    needed <- c(
      needed,
      want(
        suppressWarnings(max(nchar(labs), 1L)),
        cell,
        start + cell / 2
      )
    )
    start <- start + length(h$cols) * cell
  }

  wedge <- if (length(needed)) max(needed) * OPEN_ANGLE_PAD * 180 / pi else 0

  # And the band under the first tip — a bracketed panel's class names, a
  # clustered one's colour strip and dendrogram. On a linear tree that band is
  # a y expansion; here it is degrees, because it is measured in tip rows and a
  # tip row is an angle. The two ends of the wedge are the same wedge, so the
  # deeper of the two claims it rather than the two adding up.
  n_tip <- max(nrow(md %||% data.frame()), 1L)
  band <- .bottom_band_rows(
    opts,
    n_tip,
    .class_band_runs(opts),
    .nominal_header_size(opts)
  ) *
    360 /
    n_tip

  .clamp(round(max(wedge, band)), 0, OPEN_ANGLE_MAX)
}

# Rows of tip pitch the band under the matrices already holds, before any
# element-type label is hung below it — the deeper of what a bracketed panel
# and a clustered one put there.
#
# One function rather than two copies because the reserve
# (`heatmap_class_frac()`) and the drawing both have to place the element label
# under exactly this, and a second copy is how they would come to disagree.
.bottom_band_rows <- function(opts, n_tip, runs = list(), size = NULL) {
  n <- max(as.integer(n_tip %||% 1L), 1L)

  # A clustered panel spends the band on a colour strip and the dendrogram
  # under it instead of on brackets and vertical names, so its reserve is
  # geometry rather than text — and the two kinds of panel can be on the same
  # tree, in which case the band has to hold whichever is deeper.
  clustered <- Filter(
    function(h) isTRUE(h$cluster) && length(h$cols),
    opts$heatmaps %||% list()
  )
  cluster_band <- suppressWarnings(max(
    vapply(
      clustered,
      function(h) .cluster_band(n, h, .strip_drawn(h))$rows,
      numeric(1)
    ),
    0
  ))

  runs <- Filter(function(r) nrow(r) > 0L, runs %||% list())
  bracket_band <- if (!length(runs)) {
    0
  } else {
    chars <- suppressWarnings(max(
      vapply(
        runs,
        function(r) suppressWarnings(max(nchar(r$class), 1L)),
        numeric(1)
      ),
      1
    ))
    if (!is.finite(chars)) {
      chars <- 1
    }
    rows_per_char <- HEADER_CHAR_ROWS *
      (size %||% HEADER_SIZE_MAX) /
      HEADER_SIZE_MAX
    CLASS_GAP_ROWS +
      CLASS_TICK_ROWS +
      CLASS_LABEL_GAP_ROWS +
      chars * rows_per_char
  }

  max(bracket_band, cluster_band)
}

# How much of that band the layers put on the y scale themselves.
#
# A strip tile, a dendrogram segment and a class name's anchor are all data:
# ggplot trains the scale on them, so the range already reaches down past them
# before a single row is reserved. Only the ink it cannot see needs reserving —
# a class name's extent below the anchor, an element label's below its own.
.bottom_band_drawn <- function(opts, n_tip, runs = list(), size = NULL) {
  n <- max(as.integer(n_tip %||% 1L), 1L)

  clustered <- Filter(
    function(h) isTRUE(h$cluster) && length(h$cols),
    opts$heatmaps %||% list()
  )
  cluster_drawn <- suppressWarnings(max(
    vapply(
      clustered,
      function(h) .cluster_band(n, h, .strip_drawn(h))$rows,
      numeric(1)
    ),
    0
  ))

  # Down to the class names' anchor, no further: the text hanging off it is
  # exactly the part ggplot has no measure of.
  runs <- Filter(function(r) nrow(r) > 0L, runs %||% list())
  bracket_drawn <- if (length(runs)) {
    CLASS_GAP_ROWS + CLASS_LABEL_GAP_ROWS
  } else {
    0
  }

  drawn <- max(bracket_drawn, cluster_drawn)
  # An element label sent below hangs under the whole band, class names and
  # all, so its own anchor — not the geometry above it — is the lowest thing
  # ggplot sees. Only the half of the word below that anchor is left to reserve.
  if (.element_label_below(opts)) {
    drawn <- max(
      drawn,
      .bottom_band_rows(opts, n, runs, size) + ELEMENT_LABEL_GAP_ROWS
    )
  }
  drawn
}

# Rows the distance axis and the scale bar hang below the first tip.
#
# They are data — ggplot trains the y scale on them — so they are part of the
# range every expansion below is a fraction of, and part of the height the tip
# rows have to share. Left out, a tree with an axis under it came out with its
# rows a tenth shorter than they were fitted for.
.axis_rows <- function(opts) {
  if (.is_circular(opts)) {
    return(0)
  }
  axis <- isTRUE(opts$axis_show)
  bar <- isTRUE(opts$treescale_show)
  if (!axis && !bar) {
    return(0)
  }
  # Where the axis line sits (one row down, two when the scale bar has the
  # first), plus its ticks and the gap under them. The row of numbers itself is
  # not counted here: it hangs below the anchor ggplot trained on, so it is an
  # expansion rather than part of the range (`.axis_frac()`).
  if (axis) {
    (if (bar) 2 else 1) + AXIS_TICK_LEN + AXIS_LABEL_GAP
  } else {
    2
  }
}

# Most of the y range the axis numbers' own depth may claim. A backstop only:
# one line of type is a fraction of a plot, never a third of it.
AXIS_FRAC_MAX <- 0.2

# Millimetres of type that hang *below* everything the y scale was trained on.
#
# The axis numbers are anchored at their top (`vjust = 1`) and so is the scale
# bar's, so ggplot2 trains the range on the anchor and the glyphs fall outside
# it — cut in half by the panel edge, which is exactly how they were drawn. The
# row of numbers `.axis_rows()` counts is the same line; that count sizes the
# rows, this reserves the space.
.axis_text_mm <- function(opts) {
  if (.is_circular(opts)) {
    return(0)
  }
  if (!isTRUE(opts$axis_show) && !isTRUE(opts$treescale_show)) {
    return(0)
  }
  # Turned, the numbers are set upright and reach out by their length instead.
  lines <- if (tree_turned(opts)) AXIS_TURNED_CHARS * TIP_CHAR_EM else 1
  .furniture_size(opts, AXIS_LABEL_SIZE) * lines
}

# Characters the axis numbers of a turned tree are given room for.
AXIS_TURNED_CHARS <- 5

# That depth as the bottom expansion the y scale needs, alongside whatever the
# class band is already asking for. Pitch-corrected the same way the header and
# class reserves are: the type is a physical height, so a shorter row is more
# rows of it.
.axis_frac <- function(
  opts,
  n_tip,
  runs = list(),
  size = NULL,
  height_in = NULL
) {
  mm <- .axis_text_mm(opts)
  if (mm <= 0) {
    return(0)
  }
  n <- max(as.integer(n_tip %||% 1L), 1L)
  row_mm <- if (isTRUE(is.finite(height_in) && height_in > 0)) {
    25.4 * height_in / n
  } else {
    25.4 * TIP_ROW_IN
  }
  .clamp(mm / row_mm / .y_span_rows(opts, n, runs, size), 0, AXIS_FRAC_MAX)
}

# Room the top expansion must also hold for a truncated branch's own label.
# `tree_branch_layer()` lifts it `.break_rise_rows()` rows clear of the break
# mark, and its glyphs reach further still on the `vjust` side `BRANCH_VJUST`
# anchors from (negative, so the text hangs above that point) — neither of
# which the header/flat reserve above knows about. Nothing about NJ/UPGMA's
# row order keeps the longest branch, the one likeliest to be drawn truncated,
# off the first or last row, so a bare tree (no header reserve at all) or a
# header reserve sized only for column names could both come up short and
# clip the value off the top edge.
.branch_break_top_frac <- function(opts, tree_data, n_tip, height_in = NULL) {
  # On a page an element label above the gene names is already higher than both.
  if (!is.null(opts$print) && .element_label_above(opts)) {
    return(0)
  }
  # On a few isolates an unbroken branch's number reaches past the flat reserve
  # too, and a printed page may not lose it.
  broken <- any(.branch_broken(tree_data))
  if (!broken && (is.null(opts$print) || !isTRUE(opts$branch_show))) {
    return(0)
  }
  row_mm <- opts$row_mm
  if (!isTRUE(is.finite(row_mm) && row_mm > 0)) {
    row_mm <- 25.4 * TIP_ROW_IN
  }
  reach_rows <- (if (broken) .break_rise_rows(opts) else 0) +
    (1 - BRANCH_VJUST) * .branch_label_size(opts) / row_mm
  n <- max(as.integer(n_tip %||% 1L), 1L)
  .clamp(reach_rows / .y_span_rows(opts, n), 0, AXIS_FRAC_MAX)
}

# The class-name band's depth, from the panels alone.
#
# `heatmap_class_runs()` needs the columns a panel actually drew, which is not
# known until the panel loop — but the band is only ever as deep as its longest
# class *name*, and every panel carries its own classes. Standing in for the
# real runs lets the row pitch be solved before the tip labels are set, which
# is the one place it is needed early.
.class_band_runs <- function(opts) {
  named <- Filter(
    function(h) {
      length(h$cols) > 0L &&
        !isTRUE(h$cluster) &&
        !isFALSE(h$show_class_names) &&
        length(h$classes)
    },
    opts$heatmaps %||% list()
  )
  lapply(named, function(h) {
    data.frame(
      class = unique(as.character(h$classes)),
      stringsAsFactors = FALSE
    )
  })
}

# Millimetres of the column-name stack over the tallest panel that draws one.
#
# The same measure the builder takes as it draws (`header_mm_max`), taken
# early: the stack is what an element-type label above it has to clear, and
# where that label lands is part of the y range the tip rows have to share.
.header_stack_mm <- function(opts, size, tiles = FALSE) {
  drawn <- Filter(
    function(h) length(h$cols) > 0L && !isFALSE(h$show_gene_names),
    opts$heatmaps %||% list()
  )
  chars <- vapply(
    drawn,
    function(h) suppressWarnings(max(nchar(h$labels %||% h$cols), 1L)),
    numeric(1)
  )
  # A tile strip's header is a variable *name*, several times longer than a
  # gene symbol, and it stands in the same band. Counted only where the caller
  # is measuring the whole band rather than what an element label must clear.
  if (isTRUE(tiles)) {
    chars <- c(
      chars,
      vapply(
        Filter(
          function(l) identical(l$aesthetic, "tile"),
          opts$layers %||% list()
        ),
        function(l) suppressWarnings(max(nchar(l$title %||% l$field), 1L)),
        numeric(1)
      )
    )
  }
  # A page has no inches to spare on names shorter than their letters' count, and
  # its element label clears the variable names as well.
  if (!is.null(opts$print) && isTRUE(is.finite(size))) {
    tile <- Filter(function(l) identical(l$aesthetic, "tile"), opts$layers %||% list())
    names <- c(
      unlist(lapply(drawn, function(h) h$labels %||% h$cols)),
      vapply(tile, function(l) as.character(l$title %||% l$field), character(1))
    )
    return(72 * viz_fit$text_width_in(names, size))
  }
  chars <- suppressWarnings(max(chars))
  if (!isTRUE(is.finite(size)) || !is.finite(chars) || chars <= 0) {
    return(0)
  }
  HEADER_ROW_PACK * chars * TIP_CHAR_EM * size
}

# The type size an annotation header comes out at, before the axis is solved.
#
# `tree_header_size()` fits a header to its column in *data* units, which only
# exist once there is a tree to measure them against. The same answer in
# physical units: the column's own width, squeezed if the annotation run is
# wider than the tree can carry, against the design ceiling.
.nominal_header_size <- function(opts) {
  squeeze <- .annotation_squeeze(opts)
  col_in <- max(
    if (length(Filter(
      function(h) length(h$cols) > 0L,
      opts$heatmaps %||% list()
    ))) {
      .heat_col_in(opts)
    } else {
      0
    },
    if (.n_tiles(opts) > 0) .tile_col_in(opts) else 0
  )
  if (col_in <= 0) {
    return(0)
  }
  .fitted_type(
    HEADER_SIZE_MAX * .header_type_of(opts),
    col_in * squeeze * 25.4 * HEADER_FILL,
    .scale_of(opts),
    .header_floor(opts)
  )
}

#' Inches of plot height the annotations take from the tip rows.
#'
#' A heatmap's column names are set vertically, so a twenty-two character gene
#' symbol is a band nearly two inches deep — and that band is *taken out of*
#' the plot's height rather than added to it, because a y-scale expansion
#' compresses the rows already there. Twelve isolates fitted to a 2.75 inch
#' page therefore ended up with three quarters of a millimetre per row and no
#' labels the engine would agree to draw.
#'
#' `tree_auto_layout()` cannot see any of this — it is handed a tip count and a
#' width, and knows nothing of what is drawn beside the tree. So the aspect
#' ratio it returns is corrected by this, the same way the circle-opening angle
#' it returns is corrected by `tree_open_angle()`.
#'
#' Zero for a radial layout, whose panel is square and whose annotations are
#' rings that grow it in both directions at once.
#'
#' @param opts List. Resolved tree options.
#' @param n_tip Integer. Number of tips.
#' @return Numeric inches.
#' @export
tree_band_in <- function(opts, n_tip) {
  # Radial panels are square and their annotations are rings; a plain tree's
  # own furniture — its margins, its distance axis — is what TIP_USABLE already
  # holds back, so counting it again here would make every tree taller for
  # nothing.
  if (.is_circular(opts) || annotation_total(opts) <= 0) {
    return(0)
  }
  n <- max(as.integer(n_tip %||% 1L), 1L)
  size <- .nominal_header_size(opts)
  mm <- .header_stack_mm(opts, size, tiles = TRUE)
  if (.element_label_above(opts)) {
    mm <- mm + ELEMENT_LABEL_GAP_ROWS * 25.4 * TIP_ROW_IN + size
  }
  # The class names hang below at the size the drawing caps them to, so the
  # band is measured from that rather than from the header size above it.
  mm <- mm +
    .bottom_band_rows(
      opts,
      n,
      .class_band_runs(opts),
      .class_name_size(
        size,
        n,
        .class_band_runs(opts),
        .scale_of(opts),
        opts$print
      )
    ) *
      25.4 *
      TIP_ROW_IN
  mm / 25.4
}

#' The aspect ratio a fitted tree needs once its annotations are counted.
#'
#' @param aspect Numeric. `tree_auto_layout()`'s answer.
#' @param opts List. Resolved tree options.
#' @param n_tip Integer. Number of tips.
#' @return Numeric aspect ratio, within the fit's own limits.
#' @export
tree_fitted_aspect <- function(aspect, opts, n_tip) {
  a <- suppressWarnings(as.numeric(aspect))
  if (length(a) != 1L || !isTRUE(is.finite(a)) || a <= 0) {
    return(aspect)
  }
  w <- opts$width_in
  if (is.null(w) || !is.finite(w) || w <= 0) {
    w <- 5.5
  }
  # Measured at 100%: a larger text size buys its own band height on top of
  # this (`tree_band_extra_in()`), so a re-fit at 200% does not count it twice.
  opts$text_scale <- 1
  opts$column_gain <- NULL
  opts$header_text <- NULL
  a <- a + tree_band_in(opts, n_tip) / w
  if (!is.null(opts$print) && !tree_turned(opts)) {
    # Rounded up to the slider's step where the page's height is what stops it,
    # so the canvas is cut to the page rather than left short of it.
    page <- opts$print$height_in / w
    if (a >= page - 0.05) {
      return(.clamp(ceiling(page * 10) / 10, TIP_ASPECT_MIN, TIP_ASPECT_MAX))
    }
  }
  round(.clamp(a, TIP_ASPECT_MIN, TIP_ASPECT_MAX), 1)
}

# --- The page ----------------------------------------------------------------

#' The finished image's size, in inches.
#'
#' The tree keeps its own budget (`opts$width_in`) and the annotations and the
#' guide box are added around it, up to the canvas ceiling (G2) or the printed
#' page (P1).
#'
#' @param opts List. Tree options through `resolve_text_geometry()`.
#' @param md Data frame. Tip metadata.
#' @return list(canvas_in, height_in, want_in), `want_in` being the width asked
#'   for before the ceiling.
#' @export
tree_canvas_in <- function(opts, md) {
  base <- opts$width_in %||% 5.5
  panel_in <- tree_panel_width_in(opts, md, base)
  circular <- .is_circular(opts)
  # A circular tree is a disc, so its panel is square, and the annotation rings
  # grow it in both directions. The image is sized to the disc rather than to
  # the square it is drawn in (`tree_image_height_in()`); a linear tree's
  # height also holds the guide box.
  #
  # Provisional on a radial tree, as in the builder: the disc is the *squeezed*
  # panel, and how far the ceiling squeezes it depends on the guide box.
  height_in <- if (circular) {
    .radial_page_in(opts, md, tree_image_height_in(opts, panel_in))
  } else {
    tree_canvas_height_in(opts, md)
  }
  # Turned, the tips run along the page's width and the guide box stands
  # against the tree's depth.
  turned <- tree_turned(opts)
  run_in <- height_in
  if (turned) {
    height_in <- tree_turned_height_in(opts, md, panel_in)
  }
  # After the height, because how many columns the guides need depends on it,
  # and so does the width they claim.
  legend_in <- tree_guide_box_in(opts, md, height_in)
  width_in <- function() {
    if (turned) run_in + legend_in else tree_image_width_in(opts, panel_in, legend_in)
  }
  opts$panel_squeeze <- NULL
  want_in <- width_in()
  # How much of the panel the annotations asked for the image can hold; the
  # builder stashes the same number on `opts` for the axis solve.
  opts$panel_squeeze <- tree_panel_squeeze(opts, panel_in, legend_in)
  if (circular) {
    height_in <- .radial_page_in(opts, md, tree_image_height_in(opts, panel_in))
  }
  list(
    canvas_in = if (!is.null(opts$print)) {
      opts$print$width_in
    } else if (turned) {
      # The run of tips is set by the reader's aspect ratio and no ceiling
      # holds it, as for the height of an unturned tree.
      width_in()
    } else {
      min(width_in(), .depth_max_in(opts))
    },
    height_in = height_in,
    want_in = want_in
  )
}

# Least of the page's width a printed tree and its labels are drawn across.
# Under it the annotations are squeezed instead, and the figure says so.
PRINT_TREE_MIN <- 0.2

# Share of the page's width under which the branches alone are too narrow to read.
PRINT_TREE_CRUSHED <- 0.1

# Share of the page's width a tree should keep beside a guide box of several
# columns. Under it the keys stand in one column on a taller page instead.
PRINT_TREE_SHARE <- 0.5

#' Options for a tree drawn to a print target.
#'
#' On screen the tree keeps a fixed budget and the canvas grows around it. On
#' paper the canvas is fixed, so the budget is what is solved: the widest the
#' tree and its labels can be while the annotations, at the width their headers
#' need, and the guide box still fit the page beside them. Where that leaves the
#' tree little of the width, the keys are stacked rather than folded: the page's
#' height gives before the tree does.
#'
#' @param opts List. Resolved tree options, with `opts$print` set or NULL.
#' @param md Data frame. Tip metadata.
#' @return `opts`, with `width_in` solved; unchanged without a print target.
#' @export
tree_print_opts <- function(opts, md) {
  page <- opts$print
  if (is.null(page)) {
    return(opts)
  }
  # Inches of the page's width the tips or the tree and its labels have, less
  # what the rest runs over it by.
  across <- function(o) {
    if (tree_turned(o)) {
      return(tree_canvas_height_in(o, md))
    }
    o$width_in - max(tree_canvas_in(o, md)$want_in - page$width_in, 0)
  }
  # Counted over the whole guide: a layer sharing one may hold fewer of its
  # levels than the others.
  guides <- tree_guide_inputs(opts)$layers
  opts$layers <- lapply(opts$layers, function(l) {
    l$demand <- .layer_demand(.guide_of(l, guides), md)
    l
  })
  out <- .print_width(opts, md)
  if (.has_guides(opts) && across(out) < PRINT_TREE_SHARE * page$width_in) {
    opts$legend_folds <- FALSE
    stacked <- .print_width(opts, md)
    if (
      across(stacked) > across(out) &&
        .legend_whole(stacked, md, tree_canvas_in(stacked, md)$height_in)
    ) {
      out <- stacked
    }
  }
  if (!tree_turned(out)) {
    out$axis_span_in <- .tree_span_in(
      resolve_annotation_widths(resolve_text_geometry(out, md), md),
      md
    )
  }
  # Class names set side by side under a panel need a line of type each.
  if (!.is_circular(out)) {
    col_mm <- 25.4 * .heat_col_drawn_in(out, md)
    for (i in seq_along(out$heatmaps)) {
      h <- out$heatmaps[[i]]
      runs <- heatmap_class_runs(h, h$labels %||% h$cols)
      pitch <- diff((runs$from + runs$to) / 2)
      if (length(pitch) && min(pitch) * col_mm < .tip_floor_mm(page)) {
        out$heatmaps[[i]]$show_class_names <- FALSE
        out$class_names_off <- TRUE
      }
    }
    out$row_mm <- .page_row_mm(out, md)
  }
  out
}

# Millimetres each row of a linear tree gets on its page. Settled here, before
# anything is drawn, so that whether the isolate labels fit has one answer for
# the fit, the drawing and the status.
.page_row_mm <- function(opts, md) {
  opts$row_mm <- NULL
  opts <- resolve_annotation_widths(resolve_text_geometry(opts, md), md)
  n <- nrow(md)
  run_in <- tree_canvas_height_in(opts, md)
  panel_in <- tree_panel_width_in(opts, md, opts$width_in)
  axis_in <- tree_axis_in(opts, panel_in)
  span_in <- opts$width_in * (1 - .tiplab_budget_frac(opts, md))
  runs <- .class_band_runs(opts)
  size <- tree_header_size(
    .heat_span(opts) * .annotation_squeeze(opts) * span_in,
    axis_in,
    axis_in,
    .scale_of(opts),
    .header_text_of(opts),
    .header_floor(opts)
  )
  opts$header_frac <- heatmap_header_frac(opts, n, span_in, axis_in, panel_in, run_in)
  .drawn_tip_pitch(
    opts,
    n,
    run_in,
    opts$header_frac,
    heatmap_class_frac(opts, n, runs, size, run_in),
    runs,
    size,
    .header_stack_mm(opts, size)
  )
}

# Inches one heatmap column of a linear tree is drawn across on a page.
.heat_col_drawn_in <- function(opts, md) {
  opts <- resolve_annotation_widths(resolve_text_geometry(opts, md), md)
  .heat_span(opts) * .annotation_squeeze(opts) * .tree_span_in(opts, md)
}

# `opts` with the widest tree the page holds beside everything else on it.
.print_width <- function(opts, md) {
  page <- opts$print
  turned <- tree_turned(opts)
  depth_max <- .depth_max_in(opts)
  k <- .text_of(opts)
  fits <- function(w) {
    opts$width_in <- w
    opts$legend_fold_in <- tree_legend_fold_in(opts, md)
    # The columns at the whole text-size gain: what they need is taken from the
    # tree's span, which is the trade a fixed page leaves.
    if (k > 1 && !.is_circular(opts)) {
      opts$column_gain <- .gained_columns(opts, k)
    }
    if (turned) {
      return(tree_panel_width_in(opts, md, w) <= depth_max)
    }
    canvas <- tree_canvas_in(opts, md)
    canvas$want_in <= page$width_in &&
      (!.is_circular(opts) || canvas$height_in <= page$height_in)
  }
  widest <- if (turned) {
    # A turned tree's depth is the page's height: as deep as the aspect ratio
    # makes it, never past the page.
    min(page$width_in / max(opts$aspect %||% 1, 0.1), depth_max)
  } else if (.is_circular(opts)) {
    page$width_in / COORD_POLAR_FRAC
  } else {
    page$width_in
  }
  opts$width_in <- viz_fit$largest_fitting(
    widest,
    fits,
    floor = min(PRINT_TREE_MIN * page$width_in, widest),
    # Half a millimetre of a full page's width.
    steps = 8L
  )
  # Still too wide with the tree at its narrowest: a long caption is cut before
  # the annotation columns lose their names.
  over_in <- if (turned) {
    tree_panel_width_in(opts, md, opts$width_in) - depth_max
  } else {
    (tree_canvas_in(opts, md)$want_in - page$width_in) *
      if (.is_circular(opts)) TREE_RADIAL_FRAC else 1
  }
  clade_in <- .clade_edge_in(opts)
  if (is.null(opts$clade_cap_in) && clade_in > 0 && over_in > 0) {
    text_mm <- CLADE_KEEP_EM * .tip_floor(opts) * CLADE_TEXT_SLACK
    keep_in <- (.clade_gaps_mm(opts) + text_mm) / 25.4
    opts$clade_cap_in <- max(clade_in - over_in, min(keep_in, clade_in))
    return(.print_width(opts, md))
  }
  opts
}

# Inches one tree span is drawn across on the page: what the axis the builder
# solves (`.tiplab_xlim()`) leaves it of the panel the page has room for. The
# guide box and a highlight's caption are set in points and keep their width, so
# what a page is short of comes out of this.
.tree_span_in <- function(opts, md) {
  panel_in <- tree_panel_width_in(opts, md, opts$width_in)
  opts$panel_squeeze <- tree_panel_squeeze(
    opts,
    panel_in,
    tree_guide_box_in(opts, md, tree_canvas_in(opts, md)$height_in)
  )
  one <- data.frame(x = c(0, 1))
  limit <- .tiplab_xlim(opts, md, one, 1, annotation_total(opts))$limit
  tree_axis_in(opts, panel_in) * opts$panel_squeeze / limit
}

#' The layout fitted to the data, the annotations and the page together.
#'
#' `tree_auto_layout()` with its aspect corrected for the header band
#' (`tree_fitted_aspect()`). On a print target the tree's width and its height
#' depend on each other through the guide box, so the two are settled in turn.
#'
#' @param n_tip Integer. Number of tips.
#' @param opts List. Tree options, before `tree_print_opts()`.
#' @param md Data frame. Tip metadata.
#' @param label_chars Numeric. Characters in the longest isolate label.
#' @param labels Logical, as for `tree_auto_layout()`.
#' @return `tree_auto_layout()`'s list.
#' @export
tree_fit <- function(n_tip, opts, md, label_chars = 20, labels = NA) {
  turned <- tree_turned(opts)
  solve <- function(width_in) {
    opts$width_in <- width_in
    fit <- tree_auto_layout(
      n_tip,
      width_in,
      opts$layout %||% "rectangular",
      label_chars,
      labels,
      opts$print,
      if (is.null(opts$print)) 0 else tree_band_in(opts, n_tip),
      turned
    )
    fit$aspect <- tree_fitted_aspect(fit$aspect, opts, n_tip)
    fit
  }
  fit <- solve(opts$width_in)
  # A turned tree keeps the depth it has on screen: its tips, not its depth,
  # are what the page's width is for.
  if (!is.null(opts$print) && !turned) {
    for (pass in 1:2) {
      opts$aspect <- fit$aspect
      opts$tiplab_show <- if (is.na(labels)) fit$labels_legible else labels
      fit <- solve(tree_print_opts(opts, md)$width_in)
    }
  }
  if (is.null(opts$print)) {
    return(fit)
  }
  wanted <- if (is.na(labels)) fit$labels_legible && !crowded_tips(n_tip) else labels
  if (!isTRUE(wanted)) {
    return(fit)
  }
  opts$tiplab_show <- TRUE
  if (!turned && !.is_circular(opts)) {
    # The headers over the annotations can leave the rows a little short of a
    # label's height, and the page's height gives before the labels do.
    for (pass in 1:4) {
      opts$aspect <- fit$aspect
      out <- tree_print_opts(opts, md)
      if (
        tree_tiplab_drawn(out, md) ||
          tree_canvas_in(out, md)$height_in >= opts$print$height_in - 0.05
      ) {
        break
      }
      short <- .tip_floor(out) / (TIP_ROW_FILL * out$row_mm)
      fit$aspect <- .clamp(
        ceiling(10 * fit$aspect * max(short, 1)) / 10 + 0.1,
        TIP_ASPECT_MIN,
        TIP_ASPECT_MAX
      )
    }
  }
  if (!is.na(labels)) {
    return(fit)
  }
  # Isolate names nobody asked for are the first thing a page does without: a
  # mapped variable's name, its keys and the tree itself come before them.
  issues <- function(f, show) {
    opts$aspect <- f$aspect
    opts$tiplab_show <- show
    tree_print_issues(tree_print_opts(opts, md), md)
  }
  short <- issues(fit, TRUE)
  if (length(short)) {
    bare <- tree_fit(n_tip, opts, md, label_chars, labels = FALSE)
    bare$labels_legible <- FALSE
    if (length(setdiff(short, issues(bare, FALSE)))) {
      return(bare)
    }
  }
  fit
}

#' What a print target's limits leave off the figure.
#'
#' @param opts List. Options from `tree_print_opts()`.
#' @param md Data frame. Tip metadata.
#' @return Character vector in the reader's words; empty when everything asked
#'   for is drawn within the limits, or without a target.
#' @export
tree_print_issues <- function(opts, md) {
  page <- opts$print
  if (is.null(page) || !isTRUE(nrow(md) > 0L)) {
    return(character(0))
  }
  opts <- resolve_annotation_widths(resolve_text_geometry(opts, md), md)
  canvas <- tree_canvas_in(opts, md)
  n <- nrow(md)
  size <- sprintf("at %g pt", page$text_pt)
  tree_in <- .tree_span_in(opts, md)
  # Millimetres of page each tip is left, along the rows or round the rim.
  row_mm <- if (.is_circular(opts)) 25.4 * 2 * pi * tree_in / n else opts$row_mm
  # Whether the branches themselves are left next to none of the page's width.
  crushed <- if (.is_circular(opts)) {
    canvas$want_in > page$width_in + 1e-3
  } else {
    span_in <- if (tree_turned(opts)) {
      tree_canvas_height_in(opts, md) - tree_band_in(opts, n)
    } else {
      opts$axis_span_in %||% Inf
    }
    span_in < PRINT_TREE_CRUSHED * page$width_in
  }
  drawn <- tree_annotations_drawn(opts)
  # The narrowest column with a name over it, as the page leaves it.
  header_in <- min(
    if (drawn && .n_tiles(opts) > 0L) .tile_span(opts),
    if (drawn && .heat_named(opts)) .heat_span(opts),
    Inf
  ) *
    .annotation_squeeze(opts) *
    tree_in
  c(
    if (isTRUE(opts$tiplab_show) && !tree_tiplab_drawn(opts, md)) {
      paste("there is no room for the isolate labels", size)
    },
    if (
      is.finite(header_in) &&
        !.header_drawn(
          tree_header_size(
            header_in,
            1,
            1,
            .scale_of(opts),
            floor = .header_floor(opts)
          ),
          .scale_of(opts),
          .header_floor(opts)
        )
    ) {
      paste("the annotation columns are too narrow for their names", size)
    },
    if (crushed) {
      paste("the annotations and the legend leave the tree no room", size)
    },
    if (any(vapply(
      .clade_captions(opts),
      function(x) .clade_caption_text(opts, x$label) != x$label,
      logical(1)
    ))) {
      paste("a highlight's caption is too long for the page", size)
    },
    if (isTRUE(opts$class_names_off)) {
      paste("the drug classes under the heatmap are too close for their names", size)
    },
    if (.has_guides(opts) && !.legend_whole(opts, md, canvas$height_in)) {
      paste("the legend cannot list every key", size)
    },
    # Two lines of the minimum width, with as much paper between them.
    if (row_mm / 25.4 * 72 < 2 * page$line_pt) {
      sprintf("branches of %g pt run into each other", page$line_pt)
    }
  )
}

# Millimetres of tip pitch the finished panel is really drawn at.
#
# Not `height_in / n_tip`, and not `.drawn_row_mm()` on the tip count either:
# a panel's element-type label is placed as *data*, one clear line above the
# tallest stack of column names on the figure, so the y range ggplot trains on
# reaches that far and the rows are squeezed into what is left of the height.
# How far that is depends on the pitch, and the pitch depends on it — so it is
# solved once and once only. Iterating to a fixed point would be *wrong*, not
# merely slow: the drawing places that label with a single pass too, so a
# converged answer here would describe a figure nobody draws.
.drawn_tip_pitch <- function(
  opts,
  n_tip,
  height_in,
  top_frac,
  bottom_frac,
  runs = list(),
  size = NULL,
  header_mm = 0
) {
  span <- .y_span_rows(opts, n_tip, runs, size) + .axis_rows(opts)
  # The axis numbers' own depth is an expansion, not part of the range (see
  # `.axis_frac()`), so it is charged where the scale charges it — adding it to
  # the span as well would book the same line of type twice.
  bottom_frac <- bottom_frac + .axis_frac(opts, n_tip, runs, size, height_in)
  row_mm <- .drawn_row_mm(height_in, span, top_frac, bottom_frac)
  if (!isTRUE(header_mm > 0) || !.element_label_above(opts)) {
    return(row_mm)
  }
  # The stack, the clear line over it, and the label's own line — all three sit
  # above the last tip in the range ggplot trains on.
  lift_mm <- header_mm + .element_label_lift_mm(opts)
  # A page's type does not shrink with its rows, and a few isolates under long
  # gene names put that one pass far enough out to set the label on the names.
  # The rows are whatever those inches leave of the height; the label's own line
  # is the expansion above them (`heatmap_header_frac()`).
  if (!is.null(opts$print)) {
    panel_mm <- .drawn_row_mm(height_in, 1, top_frac, bottom_frac)
    return(max(panel_mm - lift_mm, 0.1 * panel_mm) / span)
  }
  extra <- (lift_mm + (size %||% HEADER_SIZE_MAX)) / row_mm
  .drawn_row_mm(height_in, span + extra, top_frac, bottom_frac)
}

# Millimetres between two neighbouring tips on a radial tree.
#
# The counterpart of `.drawn_tip_pitch()` for a disc. Rows there are arcs
# rather than bands, and the tightest they ever are is on the circle the tips
# themselves stand on: a leader line runs outward from there, so that is where
# two of them are closest. The fan's opening is circumference the tips are not
# spread over, so it comes off first.
#
# @param panel_in Numeric. Side of the square panel, in inches.
# @param tip_frac Numeric. Share of the radius the tip circle stands at.
.radial_tip_pitch_mm <- function(opts, panel_in, tip_frac, n_tip) {
  n <- max(as.integer(n_tip %||% 1L), 1L)
  frac <- suppressWarnings(as.numeric(tip_frac))
  if (length(frac) != 1L || !is.finite(frac)) {
    return(NA_real_)
  }
  r_in <- tree_axis_in(opts, panel_in) * .clamp(frac, 0, 1)
  open <- suppressWarnings(as.numeric(opts$open_angle %||% 0))
  if (length(open) != 1L || !is.finite(open)) {
    open <- 0
  }
  25.4 * 2 * pi * r_in * (1 - .clamp(open, 0, 359) / 360) / n
}

# Millimetres an element-type label's middle stands over the names below it. On
# a page that includes half its own height, which outgrows the gap there.
.element_label_lift_mm <- function(opts) {
  ELEMENT_LABEL_GAP_ROWS * 25.4 * TIP_ROW_IN +
    if (is.null(opts$print)) 0 else 0.55 * .header_type_most(opts)
}

# The largest a header is set at on a page, in millimetres.
.header_type_most <- function(opts) {
  max(HEADER_SIZE_MAX * .header_text_of(opts), .header_floor(opts)) * .scale_of(opts)
}

# Whether any panel puts its element-type label above its column names.
.element_label_above <- function(opts) {
  any(vapply(
    opts$heatmaps %||% list(),
    function(h) .element_label_drawn(h) && identical(.element_pos(h), "top"),
    logical(1)
  ))
}

# The y range ggplot will train the scale on, in rows of tip pitch.
#
# `expansion(mult = )` is a fraction of *this*, not of the tip count — so a
# reserve divided by the tip count is charged again for every drawn row under
# the matrix. That is what put a page of white under a deep dendrogram: the
# segments stretched the range by their own depth, and the same depth came back
# a second time as expansion measured against it.
.y_span_rows <- function(opts, n_tip, runs = list(), size = NULL) {
  n <- max(as.integer(n_tip %||% 1L), 1L)
  n + TILE_HEADER_OFFSET + .bottom_band_drawn(opts, n, runs, size)
}

# Whether any panel hangs its element-type label under that band.
.element_label_below <- function(opts) {
  any(vapply(
    opts$heatmaps %||% list(),
    function(h) .element_label_drawn(h) && identical(.element_pos(h), "bottom"),
    logical(1)
  ))
}

#' Fraction of the panel to keep clear below the tree for the class band.
#'
#' The vertical counterpart of `heatmap_header_frac()`, and measured the same
#' way: from the longest name that will actually go in it, at the size it will
#' be set at — plus the element-type label, when one hangs below the band.
#'
#' Less whatever the band draws for itself. A strip tile and a dendrogram
#' segment are data, so the scale has already been trained on them; reserving
#' their depth on top of that is how a deep dendrogram used to hang a page of
#' white under the figure.
#'
#' @param opts List. Resolved tree options.
#' @param n_tip Integer. Number of tips.
#' @param runs List of class-run frames, one per drawn panel.
#' @param size Numeric. Type size the class names are set at.
#' @param height_in Numeric. Height the plot is drawn at, in inches. Without it
#'   the band is measured at the pitch the fit aims for rather than the pitch
#'   the plot has, which under-reserves on a squat figure exactly as it did
#'   over the headers — the last class name was clipped off the bottom edge.
#' @return Numeric multiplicative expansion for the bottom of the y scale.
#' @export
heatmap_class_frac <- function(
  opts,
  n_tip,
  runs = list(),
  size = NULL,
  height_in = NULL
) {
  n <- max(as.integer(n_tip %||% 1L), 1L)
  band <- .bottom_band_rows(opts, n, runs, size)

  # An element-type label sent to the bottom hangs under whichever of the two
  # bands is deeper, so every panel's label sits on one line rather than each
  # under its own. Reserved at the size the band names are set at, which is the
  # size the drawing caps it to — so the reserve is never the smaller of the two.
  if (.element_label_below(opts)) {
    band <- band +
      ELEMENT_LABEL_GAP_ROWS +
      .element_label_rows(size %||% HEADER_SIZE_MAX)
  }

  drawn <- .bottom_band_drawn(opts, n, runs, size)
  if (band <= drawn) {
    return(0.02)
  }
  rows <- band - drawn
  # On a page the names stop shrinking at its minimum, so the band takes the
  # inches they need: the fit has added them to the height (`tree_band_in()`).
  # A share of the finished page rather than of the nominal pitch, which a band
  # this deep makes shallower, beside the share the headers above take.
  if (!is.null(opts$print) && isTRUE(is.finite(height_in) && height_in > 0)) {
    share <- .clamp(rows * TIP_ROW_IN / height_in, 0, 0.6)
    return(max((1 + (opts$header_frac %||% HEADER_FRAC_MAX)) * share / (1 - share), 0.02))
  }
  # The same pitch correction the header reserve makes: these rows are a
  # physical depth of type, and a shorter row means more of them.
  if (isTRUE(is.finite(height_in) && height_in > 0)) {
    rows <- rows * TIP_ROW_IN / (height_in / n)
  }
  .clamp(rows / .y_span_rows(opts, n, runs, size), 0.02, CLASS_FRAC_MAX)
}

#' The type size the class names under a bracketed panel are set at.
#'
#' They would otherwise take the column-header size, and a long class name at
#' that size wants a band deeper than `CLASS_FRAC_MAX` of the plot — which
#' `heatmap_class_frac()` then clamps, leaving the name clipped at its far end.
#' Shrink the size until the band it needs fits the cap, with the same floor the
#' headers have: below `HEADER_SIZE_MIN` a name is not worth reading, and the
#' reserve carries whatever still hangs past the cap.
#'
#' @param size Numeric. The size the names would be set at (the header size).
#' @param n_tip Integer. Number of tips.
#' @param runs List of class-run frames, one per drawn panel.
#' @param scale Numeric. The plot's design scale, for the floor.
#' @param print List from `viz_fit$print_target()`, or NULL.
#' @return Numeric type size, never larger than `size`.
#' @export
.class_name_size <- function(size, n_tip, runs, scale = 1, print = NULL) {
  if (!is.null(print)) {
    # Never under the print target: a band too shallow for its names there
    # overhangs, where on screen they would shrink.
    size <- max(size, .tip_floor_mm(print) * scale)
  }
  runs <- Filter(function(r) nrow(r) > 0L, runs %||% list())
  if (!length(runs) || !is.finite(size) || size <= 0) {
    return(size)
  }
  chars <- suppressWarnings(max(
    vapply(
      runs,
      function(r) suppressWarnings(max(nchar(r$class), 1L)),
      numeric(1)
    ),
    1
  ))
  n <- max(as.integer(n_tip %||% 1L), 1L)
  gaps <- CLASS_GAP_ROWS + CLASS_TICK_ROWS + CLASS_LABEL_GAP_ROWS
  budget <- CLASS_FRAC_MAX * n - gaps
  floor_size <- (if (is.null(print)) HEADER_SIZE_MIN else .tip_floor_mm(print)) *
    scale
  if (budget <= 0 || !is.finite(chars) || chars <= 0) {
    return(min(size, floor_size))
  }
  fit <- budget * HEADER_SIZE_MAX / (chars * HEADER_CHAR_ROWS)
  min(size, max(fit, floor_size))
}

# The element-type labels, one per panel that asked for one, at a single y.
#
# `specs` are the per-panel records the panel loop collected: what the label
# says, where its run of columns is centred, and the size it fits that run at.
# They are emitted together and after the loop because the y they share is only
# known once every panel has reported — the top one clears the tallest set of
# gene names on the figure, and the bottom one clears the deepest band under it.
# Drawn at one y and, at the bottom, one size, so a row of them reads as one
# annotation rather than as a caption per matrix.
.element_label_layers <- function(specs, y, colour, cap = NULL) {
  if (!length(specs)) {
    return(NULL)
  }
  # One layer per panel, each at its own fitted size — not one size for the
  # whole row. A three-column panel beside a thirty-column one is honestly
  # constrained, and shrinking the wide panel's title to match the narrow one's
  # cost both of them their legibility to buy a consistency the reader was not
  # going to notice: the two sit over visibly different widths.
  #
  # Separate layers rather than one with `size` mapped, because a mapped size
  # needs a size *scale*, and this plot already spends that scale on a mapped
  # tip-point aesthetic. At most three panels, so at most three layers.
  lapply(specs, function(s) {
    size <- if (!is.null(cap) && is.finite(cap)) min(s$size, cap) else s$size
    geom_text(
      data = data.frame(
        x = s$x,
        y = y,
        label = s$label,
        stringsAsFactors = FALSE
      ),
      mapping = aes(
        x = .data[["x"]],
        y = .data[["y"]],
        label = .data[["label"]]
      ),
      inherit.aes = FALSE,
      hjust = 0.5,
      vjust = 0.5,
      size = size,
      colour = colour
    )
  })
}

# The bracket-and-name layers for one panel's class runs.
#
# `centres` are the drawn columns' x positions, so a run's bracket spans from
# the first column's centre to the last's — widened by half a column either
# side so it reads as covering them rather than as joining them.
.heatmap_class_layers <- function(
  runs,
  centres,
  cell,
  size,
  colour,
  linewidth = CLASS_BRACKET_WIDTH
) {
  if (!nrow(runs) || !length(centres)) {
    return(NULL)
  }
  half <- cell * CLASS_BRACKET_FILL / 2
  x0 <- centres[runs$from] - half
  x1 <- centres[runs$to] + half
  y_bar <- 0.5 - CLASS_GAP_ROWS
  y_tick <- y_bar + CLASS_TICK_ROWS
  y_lab <- y_bar - CLASS_LABEL_GAP_ROWS

  bar <- data.frame(x = x0, xend = x1, y = y_bar, yend = y_bar)
  ticks <- data.frame(
    x = c(x0, x1),
    xend = c(x0, x1),
    y = y_bar,
    yend = y_tick
  )
  labs <- data.frame(
    x = (x0 + x1) / 2,
    y = y_lab,
    label = runs$class,
    stringsAsFactors = FALSE
  )

  seg <- function(d) {
    geom_segment(
      data = d,
      mapping = aes(
        x = .data[["x"]],
        xend = .data[["xend"]],
        y = .data[["y"]],
        yend = .data[["yend"]]
      ),
      inherit.aes = FALSE,
      colour = colour,
      linewidth = linewidth
    )
  }
  out <- list(
    seg(bar),
    seg(ticks),
    geom_text(
      data = labs,
      mapping = aes(
        x = .data[["x"]],
        y = .data[["y"]],
        label = .data[["label"]]
      ),
      inherit.aes = FALSE,
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = size,
      colour = colour
    )
  )
  out
}

#' Type size for an annotation header, fitted to the column it sits over.
#'
#' HEADER_FILL of the column is the room: the rest is the gap that keeps
#' neighbouring headers apart, so a name set to the full column width would
#' touch the one beside it. The design size is the ceiling at text scale 1 and
#' the reader can ask past it, up to that room and no further.
#'
#' A result below `HEADER_SIZE_MIN * scale` means the column cannot carry a
#' legible name at all. It is returned rather than clamped up, so
#' `.header_drawn()` can tell that case from a merely small header and leave
#' the names off — printed anyway, they are a smear over the matrix rather
#' than a set of labels.
#'
#' @param col_units Numeric. Width of one column, in x-axis data units.
#' @param axis_units Numeric. Full width of the x axis, same units.
#' @param panel_in Numeric. Physical width of the panel, in inches.
#' @param scale Numeric. The plot's design scale.
#' @param text Numeric. The reader's text-size bias.
#' @param floor Numeric. Smallest size worth setting, before `scale`.
#' @return Numeric ggplot2 text size.
#' @export
tree_header_size <- function(
  col_units,
  axis_units,
  panel_in,
  scale = 1,
  text = 1,
  floor = HEADER_SIZE_MIN
) {
  if (!is.finite(col_units) || !is.finite(axis_units) || axis_units <= 0) {
    return(floor * scale)
  }
  col_mm <- 25.4 * panel_in * col_units / axis_units
  room <- col_mm * HEADER_FILL
  # Any floor but the screen's is a page's.
  if (floor != HEADER_SIZE_MIN && room >= HEADER_KEEP * floor * scale) {
    room <- max(room, floor * scale)
  }
  .fitted_type(HEADER_SIZE_MAX * scale * text, room, scale, floor)
}

#' Whether an annotation header is worth drawing at the size it fits at.
#'
#' @param size Numeric. A `tree_header_size()` result.
#' @param scale Numeric. The plot's design scale.
#' @param floor Numeric. Smallest size worth setting, before `scale`.
#' @return TRUE when the header is drawn.
#' @export
tree_header_drawn <- function(size, scale = 1, floor = HEADER_SIZE_MIN) {
  .header_drawn(size, scale, floor)
}

# Panels whose columns cannot carry a legible gene name lose the names.
#
# Decided once and written back into the panel records, because three things
# downstream have to agree about it: the band reserved above the tree
# (`heatmap_header_frac()`), the matrix that is actually drawn (gheatmap's
# `colnames`), and the element-type label that has to clear whatever the names
# left behind. Taken independently they disagreed, and the reserve was the one
# that showed — a strip of empty page over a matrix with no names on it.
#
# The reader's own "Gene names" switch still wins where it says no; this can
# only take names away, never put them back.
.resolve_header_visibility <- function(opts, axis_units, axis_in, tree_span) {
  squeeze <- .annotation_squeeze(opts)
  scale <- .scale_of(opts)
  col_span <- .heat_span(opts) * squeeze * tree_span
  size <- tree_header_size(
    col_span,
    axis_units,
    axis_in,
    scale,
    .header_text_of(opts),
    .header_floor(opts)
  )
  drawn <- tree_header_drawn(size, scale, .header_floor(opts))
  lapply(opts$heatmaps %||% list(), function(h) {
    h$show_gene_names <- !isFALSE(h$show_gene_names) && drawn
    h
  })
}

# Gene columns reordered so that genes carried by the same isolates sit
# together, the way the AMR-plot engine's own gene axis is ordered — same
# distance and same linkage (amr_plot's AMR_CLUSTER_DISTANCES /
# AMR_CLUSTER_METHODS), so a pair that clusters together there clusters
# together here.
#
# Only the gene axis. The AMR plot clusters both, but this heatmap's rows are
# the tree's tips in the tree's own order, and reordering them is the one thing
# a tree panel cannot do — the tree *is* the row order. So there is no isolate
# dendrogram to offer and none is implied.
#
# Clustered on presence, not on the drawn tier: the default distance is
# Jaccard, which `dist()` only defines against 0/1, and presence is what the
# AMR plot clusters on too (.column_dist_fn there closes over the presence
# matrix for exactly this reason). Non-finite distances — two genes with
# identical all-absent columns under Jaccard — become 0 rather than aborting
# the render, and a linkage that fails leaves the catalogue order in place.
.cluster_heat_cols <- function(heat, distance, method) {
  if (ncol(heat) < 3L || !nrow(heat)) {
    return(heat)
  }
  mat <- matrix(
    unlist(lapply(heat, function(v) as.integer(as.integer(v) > 1L))),
    nrow = nrow(heat),
    dimnames = list(NULL, names(heat))
  )
  d <- dist(t(mat), method = distance)
  d[!is.finite(d)] <- 0
  hc <- tryCatch(hclust(d, method = method), error = or_log("Clustering the heatmap columns"))
  if (is.null(hc)) {
    return(heat)
  }
  out <- heat[, hc$order, drop = FALSE]
  # Carried on the frame rather than recomputed where the dendrogram is drawn:
  # it is the same tree, and clustering the matrix twice would be the one way
  # for the drawn dendrogram and the drawn column order to disagree.
  attr(out, "hclust") <- hc
  out
}

# The clustering as segments, hung from `top` and running `depth` rows down.
#
# hclust's own coordinates, read the way every dendrogram plot reads them:
# leaves sit where `$order` puts them (so leaf k is at drawn position
# `order(hc$order)[k]`), an internal node sits at its merge height and midway
# between its children, and each merge draws two uprights and the crossbar
# between them. Heights are normalised to the tallest merge, so the depth is
# the reader's to size rather than the distance metric's.
.dendrogram_segments <- function(hc, centres, top, depth) {
  n <- if (is.null(hc$merge)) 0L else nrow(hc$merge)
  if (n < 1L || length(centres) != n + 1L) {
    return(NULL)
  }
  at <- order(hc$order)
  tallest <- suppressWarnings(max(hc$height))
  if (!is.finite(tallest) || tallest <= 0) {
    tallest <- 1
  }
  node_x <- numeric(n)
  node_y <- numeric(n)
  seg <- vector("list", n)
  for (k in seq_len(n)) {
    kids <- hc$merge[k, ]
    kx <- numeric(2)
    ky <- numeric(2)
    for (s in 1:2) {
      if (kids[[s]] < 0) {
        kx[[s]] <- centres[[at[[-kids[[s]]]]]]
        ky[[s]] <- top
      } else {
        kx[[s]] <- node_x[[kids[[s]]]]
        ky[[s]] <- node_y[[kids[[s]]]]
      }
    }
    y <- top - hc$height[[k]] / tallest * depth
    node_x[[k]] <- mean(kx)
    node_y[[k]] <- y
    seg[[k]] <- data.frame(
      x = c(kx[[1]], kx[[2]], kx[[1]]),
      xend = c(kx[[1]], kx[[2]], kx[[2]]),
      y = c(ky[[1]], ky[[2]], y),
      yend = c(y, y, y)
    )
  }
  do.call(rbind, seg)
}

# Which drug classes a clustered panel's guide lists — nothing for a panel that
# is not clustered, whose columns carry no class, or whose columns are all of
# one class: a strip in a single colour tells no column from another. The legend solves are
# sized from this, so it is the one place that decides whether the strip earns
# a guide.
.class_guide_levels <- function(panel) {
  # `!isFALSE` rather than `isTRUE` for the switch, here and for the other
  # show_* flags, so a snapshot saved before these switches existed restores
  # with them on — which is how it was drawn when it was saved.
  if (!isTRUE(panel$cluster) || isFALSE(panel$show_class_strip)) {
    return(character(0))
  }
  cls <- as.character(panel$classes %||% character(0))
  classed <- !is.na(cls) & nzchar(trimws(cls))
  out <- sort(unique(cls[classed]))
  if (length(out) == 1L && all(classed)) character(0) else out
}

# Where a clustered panel's annotations sit under the matrix, and how deep the
# band is altogether — solved in one place so the reserve
# (`heatmap_class_frac()`) and the drawing cannot disagree about it.
#
# `has_strip` is false for a panel whose genes carry no drug class at all: the
# strip and the gap under it collapse, and the dendrogram moves up into the
# room they were holding rather than hanging below an empty band.
.cluster_band <- function(n_tip, panel, has_strip) {
  k <- .class_band_scale(n_tip)
  strip_rows <- CLASS_STRIP_ROWS * k
  strip_top <- 0.5 - CLASS_STRIP_GAP_ROWS * k
  strip_bottom <- if (has_strip) strip_top - strip_rows else strip_top
  depth <- .dend_rows(n_tip, panel)
  dend_top <- if (has_strip && depth > 0) {
    strip_bottom - DEND_GAP_ROWS * k
  } else {
    strip_bottom
  }
  list(
    strip_y = (strip_top + strip_bottom) / 2,
    strip_rows = strip_rows,
    dend_top = dend_top,
    depth = depth,
    rows = 0.5 - (dend_top - depth)
  )
}

# Whether a clustered panel draws its drug-class strip — which is exactly
# whether its guide has classes to list.
.strip_drawn <- function(panel) {
  length(.class_guide_levels(panel)) > 0L
}

# The colour strip and the dendrogram one clustered panel draws under its
# matrix, with the fill scale the strip is keyed by.
#
# `classes` runs alongside `centres`: one drug class per drawn column, NA where
# the column has none. Those columns get no tile rather than a grey one — a
# gap in the strip says "not classified" where a swatch would have to be
# explained in the guide.
.heatmap_cluster_layers <- function(
  panel,
  classes,
  centres,
  cell,
  hc,
  n_tip,
  colour,
  levels,
  max_keys = LEGEND_MAX_KEYS,
  order = 99L,
  ncol = 1L,
  linewidth = BRANCH_WIDTH
) {
  if (!length(centres)) {
    return(NULL)
  }
  band <- .cluster_band(n_tip, panel, length(levels) > 0L)
  out <- list()

  if (length(levels)) {
    keep <- !is.na(classes) & nzchar(trimws(as.character(classes)))
    # The strip's guide answers to the same budget every other guide does, and
    # its keys go to the classes that actually colour the most columns.
    strip_keys <- tree_legend_breaks(levels, classes[keep], max_keys)
    fills <- amr_palette(
      levels,
      amr_fit_scale(.class_strip_scale(panel), length(levels))
    )
    tiles <- data.frame(
      x = centres[keep],
      y = band$strip_y,
      class = factor(as.character(classes)[keep], levels = levels),
      stringsAsFactors = FALSE
    )
    out <- list(
      new_scale_fill(),
      geom_tile(
        data = tiles,
        mapping = aes(
          x = .data[["x"]],
          y = .data[["y"]],
          fill = .data[["class"]]
        ),
        inherit.aes = FALSE,
        width = cell,
        height = band$strip_rows
      ),
      scale_fill_manual(
        values = .legend_values(fills, strip_keys$breaks),
        limits = .legend_limits(levels, strip_keys$breaks),
        breaks = strip_keys$breaks,
        name = tree_legend_title(
          .class_guide_title(panel),
          strip_keys$hidden,
          strip_keys$total
        ),
        guide = guide_legend(ncol = ncol, order = order),
        drop = FALSE
      )
    )
  }

  segs <- if (band$depth > 0) {
    .dendrogram_segments(hc, centres, band$dend_top, band$depth)
  }
  if (!is.null(segs)) {
    out <- c(
      out,
      list(geom_segment(
        data = segs,
        mapping = aes(
          x = .data[["x"]],
          xend = .data[["xend"]],
          y = .data[["y"]],
          yend = .data[["yend"]]
        ),
        inherit.aes = FALSE,
        colour = colour,
        linewidth = linewidth
      ))
    )
  }
  out
}

# The frame one panel draws, with its rows keyed the way gheatmap matches them.
#
# At gene level the source is `amr_matrix` — the wide confidence frame the view
# builds from `amr_plot$amr_confidence_frame()`, one factor column per gene in
# `AMR_CONFIDENCE_STATES` (Absent .. Perfect). Same table (`amr_results`) and
# same method ranking as the AMR-plot engine's own gene heatmap, so a gene
# reads at the identical tier in both. Both tree panels draw it — resistance
# and virulence/stress — differing only in which genes they carry.
#
# The other branch takes a set of metadata columns and reads them as
# presence/absence, one colour for "there is something here" and one for
# "there is not". A shared categorical scale over the raw values would give one
# colour per distinct *combination* of genes instead — dozens of them, none
# comparable. The tree no longer offers this: a drug-class column is positive
# exactly when one of its gene columns is, so a class panel beside a gene panel
# said the same thing twice. It stays because it is the renderer's general
# answer to "draw these columns as a matrix", not because a control produces
# it.
.heatmap_frame <- function(panel, md, amr_matrix = NULL) {
  if (identical(panel$level, "gene")) {
    if (is.null(amr_matrix)) {
      return(NULL)
    }
    cols <- intersect(panel$cols, names(amr_matrix))
    if (!length(cols)) {
      return(NULL)
    }
    labels <- panel$labels %||% cols
    if (length(labels) == length(panel$cols)) {
      labels <- labels[match(cols, panel$cols)]
    }
    # abritamr rolls one gene up under every drug class it acts on, so a single
    # symbol can arrive as two positional matrix columns — aac(6')-Ib under both
    # aminoglycoside and quinolone, say — carrying the same per-isolate calls
    # under different classes. gheatmap gathers the frame by column name and
    # rejects duplicates, so the repeat is dropped here rather than aborting the
    # whole render; the first occurrence keeps the gene in its leading class run.
    keep <- !duplicated(labels)
    cols <- cols[keep]
    labels <- labels[keep]
    idx <- match(md$isolate, amr_matrix$isolate)
    heat <- amr_matrix[idx, cols, drop = FALSE]
    heat[] <- lapply(heat, function(v) {
      v <- as.character(v)
      v[is.na(v)] <- AMR_ABSENT
      factor(v, levels = AMR_CONFIDENCE_STATES)
    })
    names(heat) <- labels
    rownames(heat) <- md$label
    if (isTRUE(panel$cluster)) {
      heat <- .cluster_heat_cols(
        heat,
        panel$cluster_distance %||% AMR_CLUSTER_DISTANCE_DEFAULT,
        panel$cluster_method %||% AMR_CLUSTER_METHOD_DEFAULT
      )
    }
    return(heat)
  }

  cols <- intersect(panel$cols, names(md))
  if (!length(cols)) {
    return(NULL)
  }
  heat <- md[, cols, drop = FALSE]
  heat[] <- lapply(heat, function(v) {
    present <- !is.na(v) & nzchar(trimws(as.character(v)))
    factor(
      ifelse(present, AMR_PRESENT, AMR_ABSENT),
      levels = c(AMR_PRESENT, AMR_ABSENT)
    )
  })
  names(heat) <- field_labels_for(cols)
  rownames(heat) <- md$label
  heat
}

# Inches of the last axis number that hang past the tree's own maximum.
#
# The numbers are centred on their tick (`hjust` 0.5) and `pretty()` can put
# the last tick on the tree's depth itself, so half that glyph is drawn beyond
# everything the x range was solved for — the right edge cut "30" down its
# middle. Half a number, not a whole one: only the overhang is unaccounted for.
#
# This is the same region the tip labels reserve, so it is a floor on that
# reserve rather than an addition to it: a tree with labels already keeps far
# more room than a two-digit number needs, and a bare one kept none.
.axis_edge_in <- function(opts, max_x) {
  if (.is_circular(opts) || !isTRUE(opts$axis_show)) {
    return(0)
  }
  breaks <- .axis_breaks(opts, max_x)
  if (!length(breaks)) {
    return(0)
  }
  label <- tree_branch_format(
    breaks[[length(breaks)]],
    tree_branch_digits(breaks[breaks > 0])
  )
  0.5 * nchar(label) * TIP_CHAR_EM * .furniture_size(opts, AXIS_LABEL_SIZE) / 25.4
}

# Solves x-axis plot range ensuring tip labels and heatmaps fit without clipping
.tiplab_xlim <- function(opts, md, tree_data, max_x, heat = 0) {
  frac <- .tiplab_axis_frac(opts, md, heat)
  tree_min <- suppressWarnings(min(tree_data$x, na.rm = TRUE))
  if (!is.finite(tree_min)) {
    tree_min <- 0
  }
  # Room inside the root: a root edge's stub, and a radial tree's open centre
  # (`tree_open_centre()`) past it. The centre is not tree, so the annotations,
  # which are multiples of the tree's span, do not grow with it.
  stub <- if (isTRUE(opts$rootedge_show)) max_x * 0.05 else 0
  centre <- max((opts$open_centre %||% 0) - stub, 0)
  x_min <- tree_min - stub - centre
  span <- (max_x - tree_min + stub) * (1 + heat) + centre
  range <- span / (1 - frac)

  # The overhang is a fixed number of inches and the axis it has to be
  # expressed in is the one being solved, so it is solved with it rather than
  # converted through the range it is about to change: the panel is `panel_in`
  # inches wide and `limit - x_min` units, and the number needs `edge_in` of
  # those inches past `max_x`.
  # The caption column past the annotations is physical width too, and the
  # canvas has already been grown for it (`tree_panel_width_in`), so it is part
  # of the panel these overhangs are solved against.
  clade_in <- .clade_edge_in(opts)
  # Times the squeeze, because these inches have to be the ones the figure will
  # really be drawn across. Where the annotations asked for more canvas than the
  # ceiling allows (`tree_panel_squeeze`), solving against the request reserves
  # a column wider than the panel that arrives, and the caption inside it is
  # drawn off the edge.
  panel_in <- (max(
    tree_budget_in(opts) - PLOT_MARGIN_IN * .scale_of(opts),
    0.5
  ) *
    .panel_growth(opts, md, heat) +
    clade_in) *
    (opts$panel_squeeze %||% 1)

  edge_in <- .axis_edge_in(opts, max_x)
  limit <- x_min + range
  if (edge_in > 0) {
    k <- .clamp(edge_in / panel_in, 0, 0.5)
    limit <- max(limit, (max_x - k * x_min) / (1 - k))
  }

  # Same solve again for the captions, from the edge everything else ended at:
  # the column needs `clade_in` of the panel's inches past it, and enlarging the
  # axis by exactly that fraction leaves every width already placed at the size
  # it was placed for.
  clade <- NULL
  if (clade_in > 0) {
    k <- .clamp(clade_in / panel_in, 0, 0.5)
    grown <- (limit - k * x_min) / (1 - k)
    per_in <- (grown - x_min) / panel_in
    scale <- .scale_of(opts)
    bar_x <- limit + CLADE_BAR_GAP_MM * scale / 25.4 * per_in
    clade <- list(
      x = bar_x,
      step = CLADE_BAR_STEP_MM * scale / 25.4 * per_in,
      text_x = bar_x +
        (CLADE_BAR_MM + .clade_steps_mm(opts) + CLADE_TEXT_GAP_MM) *
          scale / 25.4 * per_in
    )
    limit <- grown
  }
  list(
    limit = limit,
    reserve = range * frac,
    clade = clade
  )
}

#' Prepare Tip Metadata Dataframe for ggtree
#'
#' @param tree phylo Object.
#' @param metadata data.frame containing metadata with an `isolate` column.
#' @return Structured data.frame with key matching tip labels.
#' @export
tree_tip_metadata <- function(tree, metadata) {
  data.frame(
    label = metadata$isolate,
    metadata,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

#' Discrete colours from a ColorBrewer palette, at any level count.
#'
#' RColorBrewer's palettes are tabulated, not generated: Set1 and Pastel1 stop
#' at 9 entries and Set2/Dark2/Accent at 8. Asked for more, `brewer.pal()`
#' warns ("n too large, allowed maximum for palette Set1 is 9") and returns a
#' short vector, and ggplot2 draws every level past the end in grey — which is
#' what took the colour off 37 of this database's 46 countries and made the
#' plot look broken.
#'
#' At or below capacity this is the tabulated palette unchanged, so nothing
#' that worked before changes. Above it, the palette is interpolated through
#' its own hues instead of truncated.
#'
#' @param palette Name of a ColorBrewer palette.
#' @param n Integer. Number of levels to colour.
#' @return Character vector of `n` hex colours.
#' @export
tree_discrete_colors <- function(palette, n) {
  n <- max(as.integer(n), 1L)
  info <- brewer.pal.info
  if (!palette %in% rownames(info)) {
    return(colorRampPalette(brewer.pal(8, "Dark2"))(n))
  }
  max_n <- info[palette, "maxcolors"]
  # brewer.pal() rejects n < 3 outright, so always ask for at least that.
  base <- brewer.pal(min(max(n, 3L), max_n), palette)
  if (n <= max_n) base[seq_len(n)] else colorRampPalette(base)(n)
}

#' Label and colour for values the database does not have.
#'
#' A blank string and NA mean the same thing to a reader — nobody recorded it —
#' but to ggplot2 `""` is an ordinary level, which is why an unlabelled swatch
#' appeared in the legend beside the real categories. Naming the case makes the
#' plot say what it means, and pinning it to a neutral grey keeps it from
#' competing with the values that do carry information.
#' @export
MISSING_LABEL <- "Not recorded"

# Characters a legend key label may run to before it wraps onto another line.
#
# ggplot2 sizes the guide box from its widest label, and nothing caps it — so
# "Antimicrobial resistance surveillance" alone claimed nearly half a 5.5in
# canvas, twice over for two mappings, and left the tree a hairline. Wrapping
# bounds the width without truncating: the reader still gets the whole category
# name, on two lines instead of one. It also makes tree_legend_width_in()'s
# estimate an upper bound it can actually rely on.
#' @export
LEGEND_LABEL_WRAP <- 22L

# Wrap legend key labels at LEGEND_LABEL_WRAP characters.
.wrap_legend_labels <- function(x) {
  vapply(
    as.character(x),
    function(s) {
      if (is.na(s)) {
        return(MISSING_LABEL)
      }
      # A short, tidy label wraps to itself. The fits ask for every label many
      # times over, and strwrap() is most of what that costs.
      if (nchar(s) < LEGEND_LABEL_WRAP - 1L && !grepl("^ | $|  |[\t\n]", s)) {
        return(s)
      }
      paste(strwrap(s, width = LEGEND_LABEL_WRAP), collapse = "\n")
    },
    character(1),
    USE.NAMES = FALSE
  )
}
# Steps the generated viridis ramp is built from. ggplot2's own continuous
# viridis scale uses the same resolution; past this a gradient is smooth to the
# eye and the extra colours are only work.
GRADIENT_STEPS <- 256L

#' A mid grey, not a pale one: this colour has to work as tip-label *text* as
#' well as a heatmap swatch, and anything lighter reads as invisible rather than
#' as de-emphasised.
#' @export
MISSING_COLOR <- "#9E9E9E"

# The shape reserved for the missing level, outside TREE_SHAPES so a mapping of
# six real values plus "not recorded" still has somewhere to put it.
TREE_MISSING_SHAPE <- 4

# A plain `sort()` on text orders "1, 10, 11, ..., 2, 20" — correct for names,
# wrong for a category whose levels happen to be numbers (patient or ward
# IDs). Levels that parse as a number are ordered by value and come first
# (a ward numbered 1-25 alongside a literal "ER" is the case this is for);
# whatever is left is ordered lexically after them.
.level_order <- function(x) {
  num <- suppressWarnings(as.numeric(x))
  is_num <- !is.na(num)
  c(x[is_num][order(num[is_num])], sort(x[!is_num]))
}

#' Normalise a mapped column: one explicit level for "not recorded", last.
#'
#' Also the fix for a crash. `field_levels()` counts distinct values *excluding*
#' blanks, but the scale it sized was handed the raw column, where `""` counts —
#' so a 7-category variable with some blanks asked a 7-colour scale to cover 8
#' levels and errored with "Insufficient values in manual scale". Levels are
#' decided here, once, and the scale is built from them.
#' @export
mapped_values <- function(v) {
  if (is.numeric(v) || inherits(v, "Date")) {
    return(v)
  }
  # Already normalised. `.normalize_mapped_columns()` writes its result back
  # into `md` and the scales are built from the frame afterwards, so this runs
  # twice over the same column; a second sort would file "Not recorded" among
  # the real values and leave the legend disagreeing with the strip.
  #
  # `droplevels` because a column can arrive carrying levels nothing in it
  # uses — an AMR gene call is a factor of every state the caller can report,
  # and a screen that found the gene outright holds two of them. A key for a
  # level with no mark on the figure is a colour the reader goes looking for
  # and cannot find, and it costs the guide a key that a real level wanted.
  # A no-op on the second pass, which is why it can live on this branch.
  if (is.factor(v) && !anyNA(v) && all(nzchar(trimws(levels(v))))) {
    return(droplevels(v))
  }
  ch <- trimws(as.character(v))
  ch[!nzchar(ch)] <- NA_character_
  present <- .level_order(unique(ch[!is.na(ch)]))
  if (!anyNA(ch)) {
    return(factor(ch, levels = present))
  }
  ch[is.na(ch)] <- MISSING_LABEL
  factor(ch, levels = c(present, MISSING_LABEL))
}

#' Colours for a discrete scale's levels, as a named vector.
#'
#' Built explicitly rather than left to `scale_*_viridis_d`/`_brewer` because
#' the missing level has to be pinned to grey wherever it appears, and only a
#' manual scale can say which level gets which colour.
#' @export
tree_level_colors <- function(levels, palette) {
  real <- setdiff(levels, MISSING_LABEL)
  n <- max(length(real), 1L)
  cols <- if (is.null(palette) || palette %in% .viridis_scales) {
    viridis(n, option = if (is.null(palette)) "viridis" else palette)
  } else {
    tree_discrete_colors(palette, n)
  }
  out <- setNames(cols[seq_along(real)], real)
  if (MISSING_LABEL %in% levels) {
    out[[MISSING_LABEL]] <- MISSING_COLOR
  }
  out
}

tree_scale <- function(
  values,
  palette,
  aesthetic,
  name = NULL,
  max_rows = LEGEND_MAX_ROWS,
  max_keys = tree_legend_max_keys(max_rows),
  order = 99L,
  ncol = NULL,
  layer = NULL
) {
  numeric <- is.numeric(values) || inherits(values, "Date")
  reverse <- isTRUE(layer$reverse)
  viridis_pal <- is.null(palette) || palette %in% .viridis_scales
  opt <- if (is.null(palette) || !viridis_pal) "viridis" else palette

  if (numeric) {
    # A Date reaches a continuous scale as days since the epoch, so a scale not
    # told what it is holding labels its keys 17250, 18000, 18500 — which is
    # what a collection date left at "Exact date" drew, and a reader cannot
    # guess their way back to a calendar from that. `transform = "date"` is
    # what turns them into dates; `scale_*_viridis_c()` has nowhere to take it,
    # so the viridis ramp is laid out by hand through gradientn instead.
    transform <- if (inherits(values, "Date")) "date" else "identity"
    fill <- identical(aesthetic, "fill")
    bar <- guide_colourbar(order = order)
    return(
      if (viridis_pal) {
        ramp <- viridis(
          GRADIENT_STEPS,
          option = opt,
          direction = if (reverse) -1 else 1
        )
        if (fill) {
          scale_fill_gradientn(
            colours = ramp,
            transform = transform,
            name = name,
            guide = bar,
            na.value = MISSING_COLOR
          )
        } else {
          scale_color_gradientn(
            colours = ramp,
            transform = transform,
            name = name,
            guide = bar,
            na.value = MISSING_COLOR
          )
        }
      } else if (fill) {
        scale_fill_distiller(
          palette = palette,
          direction = if (reverse) 1 else -1,
          transform = transform,
          name = name,
          guide = bar,
          na.value = MISSING_COLOR
        )
      } else {
        scale_color_distiller(
          palette = palette,
          direction = if (reverse) 1 else -1,
          transform = transform,
          name = name,
          guide = bar,
          na.value = MISSING_COLOR
        )
      }
    )
  }

  values <- mapped_values(values)
  cols <- styled_colors(
    tree_level_colors(levels(values), palette),
    layer,
    MISSING_LABEL
  )
  keys <- tree_legend_breaks(names(cols), values, max_keys)
  guide <- guide_legend(
    ncol = ncol %||% tree_legend_ncol(length(keys$breaks), max_rows),
    order = order
  )
  title <- tree_legend_title(name, keys$hidden, keys$total)
  fills <- .legend_values(cols, keys$breaks)
  limits <- .legend_limits(names(cols), keys$breaks)

  if (identical(aesthetic, "fill")) {
    scale_fill_manual(
      values = fills,
      limits = limits,
      breaks = keys$breaks,
      guide = guide,
      name = title,
      labels = .wrap_legend_labels,
      na.value = MISSING_COLOR
    )
  } else {
    scale_color_manual(
      values = fills,
      limits = limits,
      breaks = keys$breaks,
      guide = guide,
      name = title,
      labels = .wrap_legend_labels,
      na.value = MISSING_COLOR
    )
  }
}

#' The mapping layer driving one aesthetic, or NULL.
#'
#' @param opts List. Resolved tree options.
#' @param aesthetic Character. Aesthetic name.
#' @return A layer record, or NULL.
#' @export
layer_for <- function(opts, aesthetic) {
  hit <- Filter(
    function(l) identical(l$aesthetic, aesthetic),
    opts$layers %||% list()
  )
  if (length(hit)) hit[[1]] else NULL
}

# The column a layer maps, parsed if its declared type says so. A date arrives
# from SQLite as character, and a discrete scale over 300 distinct dates is 300
# unordered colours — this is the one place a declared type changes the draw.
# With a granularity set, the date comes back as an ordered factor of interval
# labels instead, which every discrete path below then handles unchanged.
#
# Takes the *raw* column, never the frame: the result is written back into `md`,
# and re-running it over its own output asked `as.Date()` to parse "2021" — NA
# for every tip, a scale with nothing but the missing level in it, and so a
# grouped collection date drawn as one grey strip with no legend at all.
.layer_values <- function(layer, values) {
  if (!identical(layer$transform, "as_date")) {
    return(mapped_values(values))
  }
  # Through mapped_values() as well, so a date with gaps in it names its
  # missing level the same way every other variable does.
  mapped_values(bin_date_values(values, layer$granularity))
}

# The mapped column as the plot must see it. The aes() references md[[field]]
# directly, so the normalisation has to be written back into the frame — a
# scale built from normalised levels over raw data is exactly the mismatch that
# errored.
.normalize_mapped_columns <- function(opts, md) {
  fields <- unique(vapply(
    opts$layers %||% list(),
    function(l) l$field,
    character(1)
  ))
  for (f in fields) {
    layer <- layer_for_field(opts, f)
    md[[f]] <- .layer_values(layer, md[[f]])
  }
  md
}

layer_for_field <- function(opts, field) {
  hit <- Filter(function(l) identical(l$field, field), opts$layers %||% list())
  if (length(hit)) hit[[1]] else NULL
}

# Whether the leader lines are worth drawing.
#
# Three ways they are not. An inward tree's leaders all converge on the root,
# where they pile into a blot over it. A tree with nothing set beside it — no
# labels, no tile strips, no heatmap — has leaders that lead nowhere, which is
# ink for its own sake. And past `LEADER_MIN_PITCH_MM` the rows are tighter
# than the dots are long, so the band of leaders fills in solid and hides the
# tree instead of pointing into it.
#
# `opts$row_mm` is the pitch the panel is really drawn at, written by the
# builder before the layers are assembled; without it — a caller building the
# layer on its own — the pitch is unknown and the leaders are drawn, which is
# what they did before there was a rule at all.
.leaders_drawn <- function(opts) {
  if (identical(opts$layout, "inward")) {
    return(FALSE)
  }
  if (!isTRUE(opts$tiplab_show) && annotation_total(opts) <= 0) {
    return(FALSE)
  }
  pitch <- suppressWarnings(as.numeric(opts$row_mm %||% NA))
  if (length(pitch) != 1L || !is.finite(pitch)) {
    return(TRUE)
  }
  pitch >= LEADER_MIN_PITCH_MM * .scale_of(opts)
}

tree_tiplab_layer <- function(opts, md, layer = NULL, offset = 0) {
  # Labels off still draws the leader lines where there is something for them
  # to lead to. They are what makes a tree with ragged tip depths readable
  # without labels: without them the eye has to carry a row across an empty
  # band to whatever is annotated beside it. The label itself becomes a single
  # space — an empty string makes ggtree drop the layer, and with it the lines.
  hidden <- !isTRUE(opts$tiplab_show)
  align <- .leaders_drawn(opts)
  if (hidden && !align) {
    return(NULL)
  }

  mapped <- !is.null(layer) && !hidden
  mapping <- if (mapped) {
    aes(label = .data[[opts$tiplab]], color = .data[[layer$field]])
  } else if (hidden) {
    aes(label = " ")
  } else {
    aes(label = .data[[opts$tiplab]])
  }

  inward <- identical(opts$layout, "inward")

  params <- list(
    mapping = mapping,
    size = .tiplab_size(opts, md),
    # Aligning draws a leader line from each tip out to the axis limit
    # (`.leaders_drawn()` decides whether that is worth doing).
    align = align,
    # At the tree's own stroke, lightened. ggtree's default is a constant, so
    # the one part of the drawing that is not fitted to the tip count was the
    # part there is most of.
    linesize = .stroke(
      opts,
      (opts$branch_width %||% tree_branch_width(nrow(md))) * LEADER_WIDTH_FRAC
    ),
    geom = "text"
  )

  # An inward tree grows from the outside in, so its x axis is reversed and a
  # label left-anchored at its tip would run off the canvas instead of toward
  # the centre. Right-anchoring is the layout's own convention.
  if (inward) {
    params$hjust <- 1
  }

  # Nudge the label clear of its tip point. The offset is in x-axis units and
  # solved by the caller (it needs the tree's span), so an empty tip point and
  # a fat one leave the same visible gap. Skipped for an inward tree, whose
  # labels run toward a reversed axis where a positive offset would push them
  # the wrong way.
  if (!inward && !hidden && isTRUE(is.finite(offset) && offset > 0)) {
    params$offset <- offset
  }

  # Fixed color is assigned only when no aesthetic color mapping is active
  if (!mapped) {
    params$color <- opts$tiplab_color
  }

  do.call(geom_tiplab, params)
}

#' Whether a mapping's aesthetic is drawn at all on this plot.
#'
#' A scale with no geom behind it is not harmless: ggplot2 finds no data values
#' matching its keys and says so ("No shared levels found ..."), on every draw,
#' for every such mapping. Tip labels switched off with a tip-label colour
#' mapping still on is the ordinary way to get there.
#'
#' @param opts List. Resolved tree options.
#' @param aesthetic Character. Aesthetic name, or NULL.
#' @return TRUE when the layer that carries it is drawn.
#' @export
tree_aesthetic_drawn <- function(opts, aesthetic) {
  if (is.null(aesthetic) || !length(aesthetic)) {
    return(FALSE)
  }
  if (identical(aesthetic, "tiplab_color")) {
    return(isTRUE(opts$tiplab_show))
  }
  if (aesthetic %in% c("tippoint_color", "tippoint_shape")) {
    return(isTRUE(opts$tippoint_show))
  }
  # A tile strip stands past the tips, and an inward tree has nowhere past its
  # tips to put one (`tree_annotations_drawn()`). The marks are already left
  # off there; without this the scale behind them was not, which is both the
  # warning above and a guide column reserved on the canvas for keys nothing
  # was drawn in.
  if (identical(aesthetic, "tile")) {
    return(tree_annotations_drawn(opts))
  }
  TRUE
}

#' Allelic distances written on the branches that can hold them
#'
#' The branch-label switch asks for every branch's distance. A truncated branch
#' carries its own whatever the switch says — its value is the only record of
#' how long it really is — and is placed first, above its mark or, where that
#' slot is taken, below it. Which labels are drawn is `tree_branch_keep()`'s
#' decision against the drawn geometry, so an unchosen branch contributes
#' nothing to the layer at all.
#'
#' On a disc each number turns to run along its branch, flipped on the left
#' half so it never reads upside down.
#'
#' @param opts List. Resolved tree options.
#' @param tree_data Data frame. `ggtree()`'s plot data.
#' @param span_x Numeric. The tree's x span, in tree units.
#' @param span_in Numeric. Inches that span is drawn across.
#' @param geom List from `tree_branch_geometry()`; built from the rest if NULL.
#' @return A ggplot2 layer, or NULL when nothing can be labelled legibly.
tree_branch_layer <- function(opts, tree_data, span_x, span_in, geom = NULL) {
  broken <- .branch_broken(tree_data)
  if (!isTRUE(opts$branch_show) && !any(broken)) {
    return(NULL)
  }
  len <- .branch_distance(tree_data)
  if (is.null(len) || !any(is.finite(len) & len > 0)) {
    return(NULL)
  }
  geom <- geom %||% tree_branch_geometry(tree_data, opts, span_x, span_in)
  if (is.null(geom)) {
    return(NULL)
  }

  size <- .branch_label_size(opts)
  text <- tree_branch_format(len, tree_branch_digits(len))
  # Clear of the mark's strokes: millimetres square to a linear branch, the
  # angle they make at the label's radius on a disc.
  rise <- .break_rise_mm(opts)
  if (isTRUE(geom$radial)) {
    rise <- rise / pmax((geom$from + geom$to) / 2, size)
  }
  placed <- tree_branch_keep(
    if (isTRUE(opts$branch_show)) len else replace(len, !broken, NA_real_),
    geom,
    need = BRANCH_LABEL_PAD * nchar(text) * TIP_CHAR_EM * size,
    height = size,
    priority = len + ifelse(broken, max(len, na.rm = TRUE) + 1, 0),
    below = broken,
    lift = ifelse(broken, rise, 0)
  )
  if (!nrow(placed)) {
    return(NULL)
  }

  i <- placed$i
  per_row <- geom$across_per_row
  if (isTRUE(geom$radial)) {
    deg <- (geom$across[i] * 180 / pi) %% 360
    labels <- data.frame(
      x = tree_data$branch[i],
      y = (geom$at[i] + placed$offset) / per_row,
      vjust = 0.5,
      angle = ifelse(deg > 90 & deg < 270, deg + 180, deg)
    )
  } else {
    # Along the line where it passes the midpoint, lifted square off it.
    slope <- geom$slope[i] %||% 0
    k <- 1 / sqrt(1 + slope^2)
    labels <- data.frame(
      x = tree_data$branch[i] - placed$offset * slope * k * span_x / (25.4 * span_in),
      y = (geom$at[i] + placed$offset * k) / per_row,
      vjust = ifelse(placed$side > 0, BRANCH_VJUST, 1 - BRANCH_VJUST),
      angle = atan(slope) * 180 / pi
    )
  }
  labels$label <- text[i]

  geom_text(
    data = labels,
    mapping = aes(
      x = .data[["x"]],
      y = .data[["y"]],
      label = .data[["label"]],
      vjust = .data[["vjust"]],
      angle = .data[["angle"]]
    ),
    inherit.aes = FALSE,
    size = size,
    color = opts$branch_color %||% opts$line_color %||% "#000000"
  )
}

#' The mark on a truncated branch
#'
#' A short gap cut at the branch's midpoint, bridged by two slanted strokes —
#' the "//" a figure uses for an axis it has cut. The distance the branch stands
#' for is written by `tree_branch_layer()`, which places it with every other
#' label.
#'
#' @param opts List. Resolved tree options.
#' @param tree_data Data frame. `ggtree()`'s plot data, with the builder's
#'   `broken` column.
#' @param span_x Numeric. The tree's x span, in tree units.
#' @param span_in Numeric. Inches that span is drawn across.
#' @param geom List from `tree_branch_geometry()`; built from the rest if NULL.
#' @return A list of ggplot2 layers, or NULL when no branch is truncated.
tree_branch_break_layers <- function(opts, tree_data, span_x, span_in, geom = NULL) {
  rows <- which(.branch_broken(tree_data))
  if (!length(rows)) {
    return(NULL)
  }
  if (!isTRUE(is.finite(span_x) && span_x > 0 && is.finite(span_in) && span_in > 0)) {
    return(NULL)
  }

  scale <- .scale_of(opts)
  half_gap <- BREAK_HALF_GAP_MM * scale

  x <- tree_data$branch[rows]
  y <- tree_data$y[rows]
  # The mark is set on the line where it passes the midpoint, which is off the
  # child's row on a slanted or curved branch (`tree_branch_geometry()`), and is
  # built in that line's own frame: the gap cut along it, the strokes standing
  # across it. Level, that is the plain "//"; a cut made level on a steep line
  # would leave the line showing through it, and strokes leaning the same way as
  # the line would vanish into it. Millimetres per x unit and per row; on a
  # disc a row is an arc, as long as the mark's radius makes it, and the mark
  # is level.
  mm_x <- 25.4 * span_in / span_x
  s <- 0
  geom <- geom %||% tree_branch_geometry(tree_data, opts, span_x, span_in)
  if (is.null(geom)) {
    return(NULL)
  }
  mm_y <- geom$across_per_row
  if (isTRUE(geom$radial)) {
    mm_y <- mm_y * pmax((geom$from[rows] + geom$to[rows]) / 2, 1e-6)
  } else {
    y <- geom$at[rows] / mm_y
    s <- geom$slope[rows] %||% 0
  }
  k <- 1 / sqrt(1 + s^2)
  # Unit steps along the line and across it, in data units per millimetre.
  ux <- k / mm_x
  uy <- s * k / mm_y
  nx <- -s * k / mm_x
  ny <- k / mm_y
  rise_mm <- .break_rise_mm(opts)

  branch_lw <- .branch_stroke(opts, sum(tree_data$isTip))
  end_x <- c(x - half_gap * ux, x + half_gap * ux)
  end_y <- c(y - half_gap * uy, y + half_gap * uy)
  stroke_x <- rep(rise_mm * nx + half_gap * BREAK_LEAN * ux, length.out = length(x))
  stroke_y <- rep(rise_mm * ny + half_gap * BREAK_LEAN * uy, length.out = length(x))

  segments <- function(d, colour, linewidth) {
    geom_segment(
      data = d,
      mapping = aes(
        x = .data[["x"]],
        xend = .data[["xend"]],
        y = .data[["y"]],
        yend = .data[["yend"]]
      ),
      inherit.aes = FALSE,
      color = colour,
      linewidth = linewidth
    )
  }

  list(
    segments(
      data.frame(
        x = x - half_gap * ux,
        xend = x + half_gap * ux,
        y = y - half_gap * uy,
        yend = y + half_gap * uy
      ),
      opts$bg %||% "#ffffff",
      branch_lw * BREAK_MASK_WIDTH
    ),
    segments(
      data.frame(
        x = end_x - stroke_x,
        xend = end_x + stroke_x,
        y = end_y - stroke_y,
        yend = end_y + stroke_y
      ),
      opts$line_color %||% "#000000",
      max(branch_lw, BREAK_STROKE_MIN * scale)
    )
  )
}

tree_tippoint_layer <- function(opts, color_layer = NULL, shape_layer = NULL) {
  if (!isTRUE(opts$tippoint_show)) {
    return(NULL)
  }

  aes_list <- list()
  if (!is.null(color_layer)) {
    aes_list$color <- as.name(color_layer$field)
  }
  if (!is.null(shape_layer)) {
    aes_list$shape <- as.name(shape_layer$field)
  }

  params <- list(
    alpha = opts$tippoint_alpha,
    size = opts$tippoint_size
  )
  # An open shape is drawn with a line.
  if (!is.null(opts$print)) {
    params$stroke <- viz_fit$stroke(0.5, opts$print, POINT_STROKE_PT)
  }
  if (length(aes_list)) {
    params$mapping <- do.call(aes, aes_list)
  }
  if (is.null(aes_list$color)) {
    params$color <- opts$tippoint_color
  }
  if (is.null(aes_list$shape)) {
    params$shape <- opts$tippoint_shape
  }

  do.call(geom_tippoint, params)
}

# --- Clade highlights ---------------------------------------------------------
#
# A highlight names a group of tips: a wash behind the clade, optionally with a
# bar and a caption beside it. The reader adds them one node at a time and each
# carries its own colour and its own text, so everything about one highlight
# lives on its record rather than in a control shared by all of them.

# Behind the tree rather than over it, so the branches a highlight groups stay
# readable through it. `to.bottom` in tree_clade_layers() is the other half of
# that; the alpha alone is not enough at these saturations.
CLADE_ALPHA <- 0.45

# Type size a caption is set at, in mm at scale 1 before the reader's text bias.
# A shade over the axis numbers: a caption names a group rather than being read
# off one.
CLADE_LABEL_SIZE <- 3.2

# The caption column in mm at scale 1: the bar's thickness, the gutter between
# the last annotation and the bar, the gap from the bar to its text, and the
# air after the text.
#
# That last one is not symmetry for its own sake. Without it the column ends
# exactly where the widest caption ends, and the only thing between the last
# glyph and the paper's edge is `CLADE_TEXT_SLACK` — a percent, which is a
# pixel or two. The caption fitted, and looked cut off, which is how it was
# reported; a column is read by its air as much as by its width.
CLADE_BAR_MM <- 1.1
CLADE_BAR_GAP_MM <- 2.4
CLADE_TEXT_GAP_MM <- 1.4
CLADE_TAIL_GAP_MM <- 1.4

# From one bar column to the next, where clades are nested.
CLADE_BAR_STEP_MM <- 2.2

# Height a caption takes of the column, in multiples of its type size, and the
# linewidth of the connector from a caption to its bar.
CLADE_LINE_EM <- 1.15
CLADE_LEADER_WIDTH <- 0.35

# Millimetres one ggplot2 `linewidth` draws, so a stroke that has to match a
# width booked in millimetres can be asked for in the units it was booked in.
LINEWIDTH_MM <- 72.27 / 96

# How far past its outermost tips a bar runs, in tip rows. A tile reaches half a
# row past the last tip (TILE_TOP_ROWS), so a bar that stopped at the tip itself
# would read as falling short of the clade it brackets.
CLADE_BAR_EXTEND <- 0.5

# Most of the figure's width the caption column may claim. The canvas grows for
# it (`tree_panel_width_in()`), so this is not the tree paying for the captions
# — it is the ceiling past which a long caption is set smaller, and then elided,
# instead of the figure growing wider without end.
CLADE_LABEL_CAP <- 0.3

# Ems of a caption a printed page always keeps, about ten characters. What is
# longer gives way to the annotation columns (`.print_width()`).
CLADE_KEEP_EM <- 5

# Safety factor on the caption column, for the same reason X_EXPANSION is one
# on the tip-label reserve: the right of the axis carries no ggplot2 expansion
# to absorb a caption that runs a little long, so without it the last glyph of
# the widest caption sits exactly on the panel edge — a clipped glyph rather
# than a tight fit. `CHAR_EM` is within about a percent of what the export
# devices set, and this covers the percent.
CLADE_TEXT_SLACK <- 1.06

#' Colours a clade highlight is given as the reader adds one.
#'
#' Cycled by the view so no two highlights open in the same colour — telling
#' them apart is the whole reason a reader adds a second one. Mid-tone
#' throughout: each has to survive being washed to `CLADE_ALPHA` behind the tree
#' *and* read as a solid bar beside it, which rules out the pastels at one end
#' and the near-blacks at the other.
#' @export
CLADE_PALETTE <- c(
  "#4E79A7",
  "#F28E2B",
  "#59A14F",
  "#E15759",
  "#B07AA1",
  "#76B7B2",
  "#FF9DA7",
  "#9C755F"
)

# The highlights as records, whatever shape the caller had them in.
#
# A tree saved before highlights carried their own colour holds a list of nodes
# and one shared colour instead. Rebuilding those here is what stops a saved
# Analysis losing its highlights the first time it is reopened.
.clade_records <- function(opts) {
  given <- opts$clades %||% list()
  if (!length(given)) {
    nodes <- suppressWarnings(as.integer(opts$parentnodes %||% integer(0)))
    nodes <- nodes[!is.na(nodes)]
    if (!length(nodes)) {
      return(list())
    }
    fill <- opts$clade_color %||% CLADE_PALETTE[[1]]
    return(lapply(nodes, function(n) list(node = n, color = fill, label = "")))
  }
  out <- lapply(given, function(x) {
    n <- suppressWarnings(as.integer(x$node %||% NA))
    if (is.na(n)) {
      return(NULL)
    }
    list(
      node = n,
      color = x$color %||% CLADE_PALETTE[[1]],
      label = trimws(as.character(x$label %||% ""))
    )
  })
  Filter(Negate(is.null), out)
}

# The highlights that carry a caption. A blank caption is the ordinary case —
# the wash is the annotation — so an uncaptioned highlight reserves nothing.
#
# An inward tree has no room past its tips for any annotation
# (`tree_annotations_drawn()`); its highlights still draw, but nothing is
# written beside them.
.clade_captions <- function(opts) {
  if (!tree_annotations_drawn(opts)) {
    return(list())
  }
  Filter(function(x) nzchar(x$label), .clade_records(opts))
}

# Ems the widest caption sets in, as it will be set.
#
# Measured rather than counted (`CHAR_EM`): the widest caption is not always
# the longest one, and the column has to hold whichever it is.
.clade_ems <- function(opts) {
  caps <- .clade_captions(opts)
  if (!length(caps)) {
    return(0)
  }
  set <- vapply(caps, function(x) .clade_caption_text(opts, x$label), "")
  max(viz_fit$string_em(set), 0)
}

# The part of the caption column that is not text.
.clade_gaps_mm <- function(opts) {
  (CLADE_BAR_MM + CLADE_BAR_GAP_MM + CLADE_TEXT_GAP_MM + CLADE_TAIL_GAP_MM +
     .clade_steps_mm(opts)) *
    .scale_of(opts)
}

# Millimetres the bar columns past the first take, at scale 1.
.clade_steps_mm <- function(opts) {
  (max(opts$clade_rows$rows$col, 1L) - 1L) * CLADE_BAR_STEP_MM
}

# Inches the caption column may claim.
#
# Against the figure's own width, not `tree_budget_in()`. That one is the
# *radius* on a circular tree, and a caption set along the outside of the disc
# is on the page rather than on the radius — capping it against a radius left
# every circular caption at the legibility floor. On a print target the figure
# is the page: the budget there is only what the annotations leave the tree, and
# a share of that cut a four-letter caption to its first letter.
.clade_cap_in <- function(opts) {
  if (!is.null(opts$print)) {
    return(opts$clade_cap_in %||% (CLADE_LABEL_CAP * .depth_max_in(opts)))
  }
  budget <- tree_budget_in(opts)
  if (.is_circular(opts)) {
    budget <- budget / TREE_RADIAL_FRAC
  }
  CLADE_LABEL_CAP * budget
}

# Ems the column holds at the smallest size worth reading.
#
# A caption is the one piece of type on this figure the engine did not choose
# the content of, so it is the one place the two fitting rules can genuinely
# fail to meet: past this width there is no size that is both inside the column
# and legible. Elided rather than shrunk into a smudge, and rather than
# widening the figure for a caption nobody could read at the end of it.
.clade_max_em <- function(opts) {
  room_mm <- max(.clade_cap_in(opts) * 25.4 - .clade_gaps_mm(opts), 0)
  floor_mm <- .tip_floor(opts)
  max(room_mm / (floor_mm * CLADE_TEXT_SLACK), 1)
}

# One caption as it will actually be set.
#
# Cut by width rather than by character count, since that is what runs out —
# eight capitals set wider than eleven lowercase letters.
.clade_caption_text <- function(opts, label) {
  label <- as.character(label %||% "")
  limit <- .clade_max_em(opts)
  if (viz_fit$string_em(label) <= limit) {
    return(label)
  }
  ch <- strsplit(label, "", fixed = TRUE)[[1]]
  room <- limit - viz_fit$string_em("\u2026")
  used <- 0
  keep <- 0L
  for (i in seq_along(ch)) {
    used <- used + viz_fit$string_em(ch[[i]])
    if (used > room) {
      break
    }
    keep <- i
  }
  paste0(substr(label, 1L, max(keep, 1L)), "\u2026")
}

# Type size the captions are set at, under the same two rules as every other
# label on the figure: what the reader's text bias asks for, never wider than
# the column may claim, never under what can be read.
.clade_label_size <- function(opts) {
  want <- CLADE_LABEL_SIZE * .type_of(opts)
  ems <- .clade_ems(opts)
  if (!ems) {
    return(want)
  }
  floor_mm <- .tip_floor(opts)
  room_mm <- max(.clade_cap_in(opts) * 25.4 - .clade_gaps_mm(opts), 0)
  fits <- room_mm / (ems * CLADE_TEXT_SLACK)
  .clamp(want, floor_mm, max(fits, floor_mm))
}

# Inches of canvas the caption column needs, past every other annotation.
#
# Unlike a tile strip or a heatmap panel this is a physical width rather than a
# multiple of the tree's span: a caption is text the reader typed, and text does
# not grow with the tree. So it is booked the way the axis overhang is
# (`.axis_edge_in`) — solved into the axis by `.tiplab_xlim()`, with the canvas
# grown to match in `tree_panel_width_in()` so the column is not taken off the
# tree and its labels.
.clade_edge_in <- function(opts) {
  ems <- .clade_ems(opts)
  if (!ems) {
    return(0)
  }
  text_mm <- ems * .clade_label_size(opts) * CLADE_TEXT_SLACK
  (.clade_gaps_mm(opts) + text_mm) / 25.4
}

#' The tip rows and the bar column of each captioned highlight.
#'
#' How many bar columns the captions need depends on how the clades nest, and on
#' a circular tree which sides of the disc they reach depends on where the tree
#' puts them. The canvas is sized without the tree, so the rows are found once
#' and carried on the options as `opts$clade_rows`, for the canvas and the
#' builder alike.
#'
#' @param opts List. Tree options.
#' @param tree phylo Object, as passed to the builder, or NULL.
#' @param metadata Data frame or NULL. As passed to the builder.
#' @return list(n_tip, rows), `rows` as `.clade_table()` returns them. NULL where
#'   nothing is captioned.
#' @export
tree_clade_rows <- function(opts, tree, metadata) {
  if (!length(.clade_captions(opts)) || is.null(tree)) {
    return(NULL)
  }
  td <- as.data.frame(fortify(.rooted_tree(tree, metadata, opts)))
  rows <- .clade_table(td, .clade_captions(opts))
  if (is.null(rows)) {
    return(NULL)
  }
  list(n_tip = sum(td$isTip), rows = rows)
}

# One row per highlight the tree holds, largest clade first, so nothing drawn
# from it depends on the order they were added in: `node`, `label`, `color`, the
# tip rows `lo` to `hi`, and the bar column `col`. Clades of one tree are either
# nested or apart, so a clade goes one column outside the clades within it.
.clade_table <- function(tree_data, clades) {
  rows <- lapply(clades, function(cl) {
    y <- if (cl$node %in% tree_data$node) {
      .clade_tip_rows(tree_data, cl$node)$y
    }
    y <- y[is.finite(y)]
    if (!length(y)) {
      return(NULL)
    }
    data.frame(
      node = cl$node,
      label = cl$label,
      color = cl$color,
      lo = min(y),
      hi = max(y),
      col = 1L,
      stringsAsFactors = FALSE
    )
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows)) {
    return(NULL)
  }
  rows <- rows[order(rows$lo - rows$hi, rows$node), , drop = FALSE]
  rownames(rows) <- NULL
  for (i in rev(seq_len(nrow(rows)))) {
    after <- seq_len(nrow(rows)) > i
    inside <- after & rows$lo >= rows$lo[[i]] & rows$hi <= rows$hi[[i]]
    rows$col[[i]] <- 1L + max(rows$col[inside], 0L)
  }
  rows
}

# Rows the captions are set at: each in the middle of its clade, moved by as
# little as keeps neighbours `sep` rows apart between `lo` and `hi`. `turn` is
# the whole circle in rows on a radial tree, where the last meets the first.
.clade_caption_rows <- function(mid, sep, lo, hi, turn = Inf) {
  n <- length(mid)
  o <- order(mid)
  at <- mid[o]
  if (n < 2L || min(diff(at), at[[1]] + turn - at[[n]]) >= sep) {
    return(mid)
  }
  step <- seq_len(n) * min(sep, (hi - lo) / (n - 1))
  # Least squares under a minimum spacing is a monotone fit of what is left once
  # the spacing is taken off.
  fit <- isoreg(at - step)$yf
  mid[o] <- pmin(pmax(fit, lo - step[[1]]), hi - step[[n]]) + step
  mid
}

# Inches from the centre of a disc to where its caption column starts.
.clade_rim_in <- function(opts, panel_in) {
  max(
    .drawn_panel_in(opts, panel_in) * TREE_RADIAL_FRAC - .clade_edge_in(opts),
    0
  )
}

# The same solve for a disc, whose rows are as tall as the arc they take where
# the captions start.
.clade_ring_rows <- function(opts, rows, n_tip, open_angle, panel_in) {
  mid <- (rows$lo + rows$hi) / 2
  turn <- .radial_y_limit(n_tip, open_angle)
  text_mm <- .clade_rim_in(opts, panel_in) * 25.4 +
    (CLADE_BAR_GAP_MM + CLADE_BAR_MM + .clade_steps_mm(opts) +
       CLADE_TEXT_GAP_MM) * .scale_of(opts)
  sep <- CLADE_LINE_EM * .clade_label_size(opts) * turn / (2 * pi * text_mm)
  .clade_caption_rows(mid, sep, sep / 2, turn - sep / 2, turn)
}

# Largest cosine between a direction and any angle of an arc, in degrees.
.arc_cos <- function(from, to, towards) {
  if (to - from >= 360 || (towards - from) %% 360 <= to - from) {
    return(1)
  }
  max(cos((c(from, to) - towards) * pi / 180))
}

# Inches of the caption column that stay blank on each side of the disc.
#
# The column is a ring, because the axis it is solved into is a radius, but a
# caption fills only the piece of it beside its own clade. The rest used to be
# paper: one caption on the left of the disc held the legend off its right by
# the caption's whole length (PB-148).
#
# Top and bottom are trimmed alike, because the guide box is centred on the disc
# and sized to the height of the image.
.clade_trim_in <- function(opts, panel_in) {
  none <- c(top = 0, right = 0, bottom = 0, left = 0)
  at <- opts$clade_rows
  open <- suppressWarnings(as.numeric(opts$open_angle %||% NA_real_))
  if (is.null(at) || length(open) != 1L || is.na(open) || !.is_circular(opts)) {
    return(none)
  }
  ring_in <- .clade_edge_in(opts)
  if (!ring_in) {
    return(none)
  }
  mm <- .scale_of(opts) / 25.4
  size <- .clade_label_size(opts)
  # Where the column starts, and how far past it the bar and each caption reach.
  rim <- .clade_rim_in(opts, panel_in)
  bar <- rim +
    (CLADE_BAR_GAP_MM + CLADE_BAR_MM + (at$rows$col - 1) * CLADE_BAR_STEP_MM) *
      mm
  ems <- viz_fit$string_em(
    vapply(at$rows$label, function(x) .clade_caption_text(opts, x), "")
  )
  end <- max(bar) + CLADE_TEXT_GAP_MM * mm + ems * size * CLADE_TEXT_SLACK / 25.4
  # ggtree turns a caption by its rank among the nodes and places it by its row,
  # which differ by up to two rows.
  row <- 360 / .radial_y_limit(at$n_tip, open)
  lo <- at$rows$lo * row
  hi <- at$rows$hi * row
  mid <- .clade_ring_rows(opts, at$rows, at$n_tip, open, panel_in) * row

  reach <- vapply(c(top = 90, right = 0, bottom = 270, left = 180), function(to) {
    max(vapply(seq_along(mid), function(i) {
      max(
        bar[[i]] * .arc_cos(lo[[i]] - row, hi[[i]] + row, to),
        end[[i]] * .arc_cos(mid[[i]] - 2 * row, mid[[i]] + 2 * row, to) +
          size / 25.4
      )
    }, numeric(1)))
  }, numeric(1))
  past <- reach - rim
  trim <- ring_in - ifelse(past > 0, past + CLADE_TAIL_GAP_MM * mm, 0)
  trim <- pmin(pmax(trim, 0), ring_in)
  trim[c("top", "bottom")] <- min(trim[c("top", "bottom")])
  if (.has_guides(opts)) {
    # The blank corner of the panel beside the guides grew with the column too.
    trim[["right"]] <- trim[["right"]] +
      ring_in / TREE_RADIAL_FRAC * (1 - COORD_POLAR_FRAC) / 2
  }
  trim
}

# The tips under a node, found by walking the parent links down from it. The
# bar beside a clade spans exactly these rows.
.clade_tip_rows <- function(tree_data, node) {
  front <- node
  seen <- integer(0)
  repeat {
    kids <- tree_data$node[
      tree_data$parent %in% front & tree_data$node != tree_data$parent
    ]
    kids <- setdiff(kids, seen)
    if (!length(kids)) {
      break
    }
    seen <- c(seen, kids)
    front <- kids
  }
  tree_data[tree_data$node %in% c(node, seen) & tree_data$isTip, , drop = FALSE]
}

# The tree data a highlight takes its corners from.
#
# Every tip on an aligned tree is drawn out to the same edge — that is what the
# leader lines do — so a wash that stopped at its own clade's deepest tip ended
# partway along the band it was naming, and the reader had to carry the group
# across the gap the highlight was there to close. Nested clades were worse: two
# highlights over the same rows ended at two different places for no reason a
# reader could see.
#
# Done by handing `geom_hilight()` a copy of the tree data with the tips already
# aligned, rather than by moving the rect afterwards: it computes its own
# corners (`ggtree:::get_clade_position_`), and this frame is the one input it
# takes them from. Only the tips move, so each clade's *left* edge stays on its
# own root branch.
#
# An inward tree draws its tips where they fall — there is no alignment line to
# reach — so it keeps ggtree's own corners.
.aligned_clade_data <- function(opts, tree_data) {
  if (identical(opts$layout, "inward") || !isTRUE(any(tree_data$isTip))) {
    return(tree_data)
  }
  edge <- suppressWarnings(max(tree_data$x[tree_data$isTip], na.rm = TRUE))
  if (!isTRUE(is.finite(edge))) {
    return(tree_data)
  }
  tree_data$x[tree_data$isTip] <- edge
  tree_data
}

# The wash behind each highlighted clade, a clade in front of the one it is
# nested in.
#
# A nested wash is opaque, in the colour the translucent one comes out as over
# the plain background: laid over its parent's it would blend into a colour that
# is on no card of the clade list.
tree_clade_layers <- function(opts, tree_data) {
  # A highlight on a node this tree does not have cannot be drawn, and asking
  # for one is an error rather than an empty layer. It is reachable: a Generate
  # on a smaller isolate selection leaves fewer internal nodes than the
  # highlight was added against.
  rows <- .clade_table(tree_data, .clade_records(opts))
  if (is.null(rows)) {
    return(NULL)
  }
  frame <- .aligned_clade_data(opts, tree_data)
  # Added in reverse, because each `to.bottom` rect goes in under the last.
  lapply(rev(seq_len(nrow(rows))), function(i) {
    above <- seq_len(nrow(rows)) < i
    nested <- any(
      above & rows$lo <= rows$lo[[i]] & rows$hi >= rows$hi[[i]]
    )
    geom_hilight(
      data = frame,
      node = rows$node[[i]],
      fill = if (nested) .clade_tint(rows$color[[i]], opts$bg) else rows$color[[i]],
      alpha = if (nested) 1 else CLADE_ALPHA,
      to.bottom = TRUE
    )
  })
}

# A highlight's colour as its wash shows it over the background.
.clade_tint <- function(color, bg) {
  over <- col2rgb(bg %||% "#ffffff", alpha = TRUE)
  over <- if (over[[4]] == 0) rep(255, 3) else over[1:3]
  mix <- CLADE_ALPHA * col2rgb(color)[, 1] + (1 - CLADE_ALPHA) * over
  rgb(mix[[1]], mix[[2]], mix[[3]], maxColorValue = 255)
}

# The bar and caption beside each highlighted clade.
#
# One layer of each for the whole set rather than one per clade, and the colours
# are passed as a per-row parameter rather than mapped: a mapped colour would
# open a scale and put a guide in the legend box, and the bar already sits next
# to the thing it names.
#
# The bar takes the clade's colour and the caption takes the figure's ink. A
# caption set in its own highlight's colour is the one piece of type here that
# has no room to be fitted — it is as wide as what was typed — so it is the one
# piece that cannot afford to be set in a colour chosen for a wash.
#
# Nested bars stand in columns of their own and the captions past all of them.
# There, and wherever a caption had to move off its neighbour, a connector in
# the clade's colour ties it to its bar.
#
# `at` is the column's place on the axis (`.tiplab_xlim()`), `panel_in` the
# panel's side and `open_angle` the wedge, which only a radial tree reads.
tree_cladelab_layers <- function(
  opts,
  tree_data,
  at,
  panel_in = NULL,
  open_angle = 0
) {
  rows <- .clade_table(tree_data, .clade_captions(opts))
  if (is.null(rows) || is.null(at)) {
    return(NULL)
  }
  size <- .clade_label_size(opts)
  n_tip <- sum(tree_data$isTip)
  rows$label <- vapply(
    rows$label,
    function(x) .clade_caption_text(opts, x),
    "",
    USE.NAMES = FALSE
  )
  rows$x <- at$x + (rows$col - 1) * at$step
  rows$mid <- (rows$lo + rows$hi) / 2
  rows$angle <- 0
  rows$hjust <- 0
  rows$vjust <- 0.5
  if (.is_circular(opts)) {
    rows$text_y <- .clade_ring_rows(opts, rows, n_tip, open_angle, panel_in)
    # A radial tree's y is an angle, so the caption is set along the tip it
    # sits beside; on the left half of the disc that reading is upside down,
    # and the fix is the one ggtree uses for its own tip labels — turn the
    # text through 180 and anchor it at the other end, so it still grows
    # outward from the rim.
    ang <- vapply(
      rows$node,
      function(n) mean(range(.clade_tip_rows(tree_data, n)$angle)),
      numeric(1)
    ) +
      (rows$text_y - rows$mid) * 360 / .radial_y_limit(n_tip, open_angle)
    flip <- ang > 90 & ang < 270
    rows$angle <- ang - 180 * flip
    rows$hjust <- as.numeric(flip)
  } else {
    row_mm <- max(opts$row_mm %||% 0, 1e-6)
    sep <- CLADE_LINE_EM * size / row_mm
    # On a turned tree a caption is set upright under its bar where the bar is
    # long enough to keep it off its neighbours, unless one nested in it is set
    # in the same place.
    wide <- nchar(rows$label) * TIP_CHAR_EM * size / row_mm
    upright <- tree_turned(opts) & wide <= rows$hi - rows$lo
    o <- order(rows$mid)
    half <- ifelse(upright, wide, sep)[o] / 2
    if (any(diff(rows$mid[o]) < head(half, -1L) + half[-1L])) {
      upright[] <- FALSE
    }
    rows$text_y <- if (any(upright)) {
      rows$mid
    } else {
      .clade_caption_rows(rows$mid, sep, 1, n_tip)
    }
    rows$angle[upright] <- 90
    rows$hjust[upright] <- 0.5
    rows$vjust[upright] <- 1
  }

  leaders <- NULL
  if (max(rows$col) > 1L || any(rows$text_y != rows$mid)) {
    last <- max(rows$x)
    # Level with its caption where the bar reaches that far.
    from <- pmin(pmax(rows$text_y, rows$lo), rows$hi)
    ends <- data.frame(
      x = c(rows$x, rep(last, nrow(rows))),
      xend = rep(c(last, last + 0.8 * (at$text_x - last)), each = nrow(rows)),
      y = c(from, from),
      yend = c(from, rows$text_y)
    )
    leaders <- geom_segment(
      data = ends,
      mapping = aes(x = x, xend = xend, y = y, yend = yend),
      colour = rep(rows$color, 2L),
      linewidth = .stroke(opts, CLADE_LEADER_WIDTH),
      inherit.aes = FALSE,
      show.legend = FALSE
    )
  }
  Filter(Negate(is.null), list(
    # Under the bars, so a connector passes behind the ones it crosses.
    leaders,
    geom_segment(
      data = rows,
      mapping = aes(
        x = x,
        xend = x,
        y = lo - CLADE_BAR_EXTEND,
        yend = hi + CLADE_BAR_EXTEND
      ),
      colour = rows$color,
      linewidth = CLADE_BAR_MM * .scale_of(opts) / LINEWIDTH_MM,
      lineend = "round",
      inherit.aes = FALSE,
      show.legend = FALSE
    ),
    geom_text(
      data = rows,
      mapping = aes(
        x = at$text_x,
        y = text_y,
        label = label,
        angle = angle,
        hjust = hjust,
        vjust = vjust
      ),
      colour = opts$line_color,
      size = size,
      inherit.aes = FALSE,
      show.legend = FALSE
    )
  ))
}

# --- Node view ----------------------------------------------------------------

#' Isolates below each internal node, by the number node view prints for it.
#'
#' @param tree phylo Object, as passed to the builder.
#' @param metadata Data frame. As passed to the builder.
#' @param opts List. Tree options; only `root` is read.
#' @return Integer vector named by node number.
#' @export
tree_node_sizes <- function(tree, metadata, opts) {
  tree <- .rooted_tree(tree, metadata, opts)
  nodes <- length(tree$tip.label) + seq_len(tree$Nnode)
  setNames(as.integer(node.depth(tree)[nodes]), nodes)
}

# Where each number goes: the centre of its box beside its node, NA for a number
# with no room. Takes the first corner of the node that is free, in the order
# given, so what comes first in `x`, `y` is placed first.
#
# The node a number belongs to has to be the one nearest to it. That also keeps
# the box off every other node.
.place_beside <- function(x, y, w, h, gap, panel) {
  at <- cbind(x = rep(NA_real_, length(x)), y = NA_real_)
  for (i in seq_along(x)) {
    off <- c(w[[i]] / 2 + gap, h[[i]] / 2 + gap)
    for (corner in list(c(-1, 1), c(-1, -1), c(1, 1), c(1, -1))) {
      to <- c(x[[i]], y[[i]]) + corner * off
      if (
        all(to >= c(w[[i]], h[[i]]) / 2, to <= panel - c(w[[i]], h[[i]]) / 2) &&
          !any((x[-i] - to[[1]])^2 + (y[-i] - to[[2]])^2 <= sum(off^2)) &&
          !any(
            abs(at[, 1] - to[[1]]) < (w + w[[i]]) / 2 &
              abs(at[, 2] - to[[2]]) < (h + h[[i]]) / 2,
            na.rm = TRUE
          )
      ) {
        at[i, ] <- to
        break
      }
    }
  }
  at
}

# The node numbers as they are drawn, in the viewport they are drawn in: only
# there is the distance between two nodes known, whatever the layout.
#
# Every node has a point and its number stands beside it, with nothing behind
# it, so the branching stays in view. `nodes` comes largest clade first, so
# those are the last to lose their number.
.node_label_grob <- function(nodes, size, min_size, ink, turned) {
  x <- convertX(unit(nodes$x, "npc"), "mm", valueOnly = TRUE)
  y <- convertY(unit(nodes$y, "npc"), "mm", valueOnly = TRUE)
  panel <- c(
    convertX(unit(1, "npc"), "mm", valueOnly = TRUE),
    convertY(unit(1, "npc"), "mm", valueOnly = TRUE)
  )
  ems <- viz_fit$string_em(nodes$label)
  for (s in seq(size, min(size, min_size), length.out = 8L)) {
    w <- (ems + 0.1) * s
    h <- rep(0.8 * s, length(w))
    # A turned panel lies on its side, so its text is set the other way.
    at <- if (turned) {
      .place_beside(x, y, h, w, 0.25 * s, panel)
    } else {
      .place_beside(x, y, w, h, 0.25 * s, panel)
    }
    shown <- !is.na(at[, 1])
    if (all(shown)) {
      break
    }
  }
  mm <- function(v) unit(v, "mm")
  grobTree(
    pointsGrob(
      mm(x),
      mm(y),
      pch = 16,
      size = mm(0.45 * s),
      gp = gpar(col = ink)
    ),
    textGrob(
      nodes$label[shown],
      mm(at[shown, 1]),
      mm(at[shown, 2]),
      rot = if (turned) 90 else 0,
      gp = gpar(col = ink, fontsize = s * viz_fit$PT_PER_MM)
    )
  )
}

geom_node_number <- ggproto(
  "GeomNodeNumber",
  Geom,
  required_aes = c("x", "y", "label"),
  draw_key = draw_key_blank,
  draw_panel = function(data, panel_params, coord, style) {
    args <- c(list(nodes = coord$transform(data, panel_params)), style)
    delayGrob(do.call(draw, args), list(draw = .node_label_grob, args = args))
  }
)

# The number of every internal node there is room for.
tree_node_layer <- function(opts, tree, tree_data) {
  nodes <- as.data.frame(tree_data)[!tree_data$isTip, c("x", "y", "node")]
  nodes$label <- as.character(nodes$node)
  nodes <- nodes[order(-node.depth(tree)[nodes$node], nodes$node), ]
  layer(
    geom = geom_node_number,
    stat = "identity",
    position = "identity",
    data = nodes,
    mapping = aes(x = x, y = y, label = label),
    inherit.aes = FALSE,
    show.legend = FALSE,
    params = list(style = list(
      size = .furniture_size(opts, NODE_LABEL_SIZE),
      min_size = .furniture_size(opts, NODE_LABEL_MIN),
      ink = opts$line_color,
      turned = tree_turned(opts)
    ))
  )
}

TILE_GAP <- 0.012

# Where an annotation header sits, in tip rows.
#
# Measured from the *edge* of the column, not from the last tip: a tile is a
# row tall and centred on its tip, so the strip reaches half a row past the
# last one. Anchoring at the tip put every header inside its own top tile.
TILE_TOP_ROWS <- 0.5
TILE_HEADER_GAP <- 0.35
TILE_HEADER_OFFSET <- TILE_TOP_ROWS + TILE_HEADER_GAP

# gheatmap anchors its column names at `max(y) + 1` and nudges from there,
# while a tile strip's header is placed at an absolute y — so the two agree
# only if the nudge cancels that row out. Left uncancelled, the gene names sat
# a full tip row above the strip headers beside them.
GHEATMAP_NAME_BASE <- 1

#' Where each tile strip's centre sits, in x-axis data units.
#'
#' The same arithmetic geom_fruit is given below, run again so the headers can
#' be placed over the strips they name. geom_fruit computes its own positions
#' internally and reports none of them, so a header has no other way to find its
#' strip.
#'
#' @param opts List. Resolved tree options.
#' @param n Integer. Number of strips.
#' @param label_frac Numeric. Tip-label reserve, as a fraction of the tree span.
#' @param max_x Numeric. Deepest tip position.
#' @param tree_span Numeric. Width of the tree in x-axis units.
#' @return Numeric vector of centres, one per strip.
#' @export
tile_centres <- function(opts, n, label_frac, max_x, tree_span) {
  if (!n) {
    return(numeric(0))
  }
  squeeze <- .annotation_squeeze(opts)
  frac <- .tile_span(opts) * squeeze
  gap <- TILE_GAP * squeeze
  first <- label_frac + ANNOTATION_LEAD + gap + frac / 2
  max_x + (first + (seq_len(n) - 1L) * (frac + gap)) * tree_span
}

# Absolute y an annotation header is drawn at: past the far edge of the column
# run on a linear tree, and past the near edge on a radial one, where the
# strips end against the leading edge of the wedge.
.header_y <- function(opts, n_tip) {
  if (.is_circular(opts)) {
    1 - TILE_HEADER_OFFSET
  } else {
    n_tip + TILE_HEADER_OFFSET
  }
}

# The same y, as the nudge gheatmap needs to reach it from `max(y) + 1`.
.heatmap_name_offset <- function(opts, n_tip) {
  .header_y(opts, n_tip) - (n_tip + GHEATMAP_NAME_BASE)
}

tree_tile_layers <- function(
  opts,
  md,
  tiles = NULL,
  label_frac = 0,
  tree_span = 1,
  max_x = NULL,
  n_tip = NULL,
  axis_units = NULL,
  panel_in = NULL,
  legend_max_rows = LEGEND_MAX_ROWS,
  legend_plan = NULL
) {
  axis_in <- tree_axis_in(opts, panel_in %||% opts$width_in %||% 5.5)
  if (is.null(tiles)) {
    tiles <- Filter(
      function(l) identical(l$aesthetic, "tile"),
      opts$layers %||% list()
    )
  }
  if (!length(tiles)) {
    return(NULL)
  }
  # Each strip gets the same width whatever the count — they do not compete for
  # a budget, the canvas grows for them instead (see annotation_total). Squeezed
  # only once the whole annotation run would dwarf the tree.
  #
  # geom_fruit measures `offset` from the previous annotation, so only the first
  # strip has to clear the tip labels — `label_frac` is that reserve as a
  # fraction of the tree's span. Without it the first strip starts at the tree's
  # own edge, directly over the labels.
  squeeze <- .annotation_squeeze(opts)
  frac <- .tile_span(opts) * squeeze
  gap <- TILE_GAP * squeeze

  # `pwidth` is documented as a fraction of the tree width, but a single-column
  # tile strip is drawn at it in *data units*. It is passed as `width` too:
  # without one geom_fruit falls back to `pwidth` and warns on every strip. On a cgMLST
  # tree whose span runs into the hundreds, a pwidth of 0.45 is a hairline,
  # which is exactly how the strip came out. Scaling by the span is what makes
  # the requested fraction the fraction actually drawn.
  pwidth <- frac * tree_span

  # `offset` *is* fractional, and measures to the strip's centre rather than its
  # near edge — hence the half-width in the first strip's clearance.
  layers <- list()
  for (i in seq_along(tiles)) {
    tile <- tiles[[i]]
    layers <- c(
      layers,
      list(
        new_scale_fill(),
        geom_fruit(
          geom = geom_tile,
          mapping = aes(fill = .data[[tile$field]]),
          alpha = 1,
          pwidth = pwidth,
          width = pwidth,
          offset = if (i == 1L) {
            label_frac + ANNOTATION_LEAD + gap + frac / 2
          } else {
            gap + frac
          }
        ),
        .layer_scale(tile, md, "fill", opts, legend_plan, legend_max_rows)
      )
    )
  }

  # A header over each strip. Without one, several strips side by side are a
  # block of colour with nothing saying which variable is which — the legends
  # name the values, not the columns. Drawn the same way the heatmap's column
  # names are: vertical, above the last tip, in the space the header reserve
  # keeps clear.
  if (!is.null(max_x) && !is.null(n_tip) && n_tip > 0) {
    # A linear tree has one edge to hang these off: past where the strips end.
    # A radial one has two, because the gap is a wedge — and the strips end
    # against its *leading* edge, the straight radial cut a header can be
    # aligned to. Set against the other edge they floated in the middle of the
    # opening with nothing to line up with, which is how they read.
    header_y <- .header_y(opts, n_tip)
    centres <- tile_centres(opts, length(tiles), label_frac, max_x, tree_span)
    header_size <- if (is.null(axis_units)) {
      HEADER_SIZE_MAX * .header_type_of(opts)
    } else {
      tree_header_size(
        pwidth,
        axis_units,
        axis_in,
        .scale_of(opts),
        .header_text_of(opts),
        .header_floor(opts)
      )
    }
    # A strip too narrow to carry its variable's name legibly carries none: the
    # colours still mean what the guide says they mean, and a smear of type
    # above them says nothing at all.
    if (!tree_header_drawn(header_size, .scale_of(opts), .header_floor(opts))) {
      return(layers)
    }
    layers <- c(
      layers,
      list(
        geom_text(
          data = data.frame(
            .x = centres,
            .y = header_y,
            .label = vapply(
              tiles,
              function(t) t$title %||% t$field,
              character(1)
            ),
            stringsAsFactors = FALSE
          ),
          mapping = aes(
            x = .data[[".x"]],
            y = .data[[".y"]],
            label = .data[[".label"]]
          ),
          inherit.aes = FALSE,
          angle = 90,
          hjust = if (.is_circular(opts)) 1 else 0,
          vjust = 0.5,
          size = header_size,
          colour = opts$line_color %||% "#000000"
        )
      )
    )
  }
  layers
}

# Warnings the plot emits about itself that say nothing about the plot.
#
# The "Removed N rows" one is the subtle member: `gheatmap()` builds the plot
# it is given in order to find its extent, and a second panel does that while
# the first panel's tiles are momentarily outside a not-yet-widened x scale.
# The finished plot keeps every row — asserted by the two-panel test in
# test-tree_plot.R, which checks the built layer data rather than trusting
# this — so the warning describes an intermediate that is never drawn.
# Messages gheatmap emits about an intermediate it builds and discards.
#
# It re-derives a tree from the plot's own data to place its columns, and that
# frame is not a valid `phylo` — it carries the plot's columns rather than an
# edge matrix — so tidytree says so, twice per panel, in three different ways.
# The finished matrix is correct (the column tests in test-tree_plot.R assert
# every cell of it), so this is the library talking to itself.
#
# ggtree replaces its own y scale while assembling a circular/fan base, and the
# annotation and heatmap reserves replace it again (the `scale_y_continuous()`
# calls below), on purpose and sometimes twice. ggplot2 announces each
# replacement — as a message in some versions and a warning in others — so the
# pattern sits in both muffler lists rather than trusting the inline
# `suppressMessages()`, which never saw ggtree's own and misses the warning form.
.scale_present_chatter <- "Scale for .* is already present"

.muffled_tree_messages <- paste(
  "Invaild edge matrix",
  "invalid tbl_tree object",
  .scale_present_chatter,
  sep = "|"
)

.muffled_tree_warnings <- paste(
  "size.*aesthetic for lines",
  "linewidth",
  "label\\.size",
  "Removed \\d+ rows containing missing values",
  .scale_present_chatter,
  sep = "|"
)

# A condition's message on one line: cli wraps its messages to the console's
# width, and a pattern must not miss one for where the line happened to break.
.one_line <- function(cond) gsub("\\s+", " ", conditionMessage(cond))

#' Build Tree Graphic (Warning Muffled Wrapper)
#'
#' @param tree phylo Object.
#' @param metadata data.frame Metadata table.
#' @param opts List of rendering control parameters.
#' @return Rendered ggplot/ggdraw plot object.
#' @export
build_tree_ggtree <- function(tree, metadata, opts) {
  withCallingHandlers(
    .build_tree_ggtree(tree, metadata, opts),
    warning = function(w) {
      if (grepl(.muffled_tree_warnings, .one_line(w))) {
        invokeRestart("muffleWarning")
      }
    },
    message = function(m) {
      if (grepl(.muffled_tree_messages, .one_line(m))) {
        invokeRestart("muffleMessage")
      }
    }
  )
}

# The tree rooted on the outgroup the reader chose, if any.
.rooted_tree <- function(tree, metadata, opts) {
  if (!is.null(opts$root) && !identical(opts$root, "Automatic")) {
    og <- which(metadata$isolate == opts$root)
    if (length(og)) {
      tree <- root(tree, outgroup = og, resolve.root = TRUE)
    }
  }
  tree
}

.build_tree_ggtree <- function(tree, metadata, opts) {
  # Attach ggplot2 namespace if unattached (required for ggtreeExtra::geom_fruit)
  if (!"package:ggplot2" %in% search()) {
    base::attachNamespace("ggplot2")
  }

  # Solved from exactly what the view sized the canvas from, before anything
  # below reshapes the options or the metadata.
  if (is.null(opts$clade_rows)) {
    opts$clade_rows <- tree_clade_rows(opts, tree, metadata)
  }
  opts <- resolve_text_geometry(opts, metadata)

  # Neighbour-joining estimates branch lengths independently of the topology it
  # builds, so some come out negative — six in a few hundred is ordinary. They
  # are an artefact of the estimator rather than a distance anyone measured,
  # and drawn literally they run *backwards* along their own radius: the
  # crossing, doubled-back segments that make a radial NJ tree look broken.
  # Treating them as zero is what ape's own documentation and ggtree's
  # `ignore.negative.edge` both do.
  if (!is.null(tree$edge.length)) {
    tree$edge.length[tree$edge.length < 0] <- 0
  }

  tree <- .rooted_tree(tree, metadata, opts)

  # Branch lengths as drawn (see that section). The read-outs each mode carries
  # are settled before anything below reads them, and the true distance of every
  # branch is kept by the node it leads to, for the labels.
  branch_mode <- .branch_mode(opts)
  opts <- tree_distance_marks(opts)
  distance <- if (!is.null(tree$edge.length)) {
    setNames(tree$edge.length, tree$edge[, 2])
  }
  branch_length <- if (identical(branch_mode, "cladogram")) {
    "none"
  } else {
    "branch.length"
  }

  md <- tree_tip_metadata(tree, metadata)

  # Validate selections against current metadata columns
  cols <- names(md)
  valid <- function(field) !is.null(field) && field %in% cols
  if (!valid(opts$tiplab)) {
    opts$tiplab <- "isolate"
  }
  # A saved Analysis can outlive the column it mapped, so a layer naming a
  # column this database no longer has is dropped rather than allowed to reach
  # aes() and error.
  opts$layers <- Filter(function(l) valid(l$field), opts$layers %||% list())
  # Gene-level panels draw from the call matrix, not from the metadata table, so
  # only the drug-class ones are validated against its columns.
  opts$heatmaps <- Filter(
    function(h) length(h$cols) > 0L,
    lapply(opts$heatmaps %||% list(), function(h) {
      if (!identical(h$level, "gene")) {
        h$cols <- intersect(h$cols, cols)
      }
      h
    })
  )

  # Mapped columns are normalised in place, so every scale is built from the
  # same levels the geoms will actually draw.
  md <- .normalize_mapped_columns(opts, md)

  # Isolate labels the rows cannot carry legibly are switched off here, before
  # anything is measured against them — the label reserve, the annotation
  # offsets, the aesthetics a mapping may still be drawn on and the guide it
  # would contribute all read `opts$tiplab_show`, and they have to read the
  # same answer. A tree at three hundred tips and half an inch of pitch is the
  # ordinary way to get here; so is winding the text-size control up on one at
  # eighty.
  if (!tree_tiplab_drawn(opts, md)) {
    opts$tiplab_show <- FALSE
  }

  # What one annotation column is worth in tree spans, solved once against this
  # plot's own label reserve. Every width below reads the answer off `opts`.
  opts <- resolve_annotation_widths(opts, md)

  # Truncation is settled on the rooted tree, since depth depends on the root,
  # and only now: how short a cut branch may be drawn depends on the room its
  # mark and value take against the tree's own share of the width, and that
  # share is known once the isolate labels and annotations have been decided.
  broken_nodes <- integer(0)
  if (identical(branch_mode, "shortened") && !is.null(distance)) {
    found <- tree_shorten_branches(tree)
    if (any(found$broken)) {
      chars <- max(nchar(tree_branch_format(
        tree$edge.length[found$broken],
        tree_branch_digits(tree$edge.length)
      )))
      tree_in <- tree_budget_in(opts) * (1 - .tiplab_budget_frac(opts, md))
      need <- c(.break_need_in(opts, chars), .break_need_in(opts, 0)) / tree_in
      found <- tree_shorten_branches(tree, need)
      # A radial tree may then open its centre, which takes that much radius from
      # the tree; one more pass charges the marks for it.
      if (identical(opts$layout, "circular")) {
        tips <- node.depth.edgelength(found$tree)[seq_along(tree$tip.label)]
        centre <- tree_open_centre(tips)
        if (centre > 0) {
          found <- tree_shorten_branches(tree, need * (1 + centre / max(tips)))
        }
      }
      tree <- found$tree
      broken_nodes <- tree$edge[found$broken, 2]
    }
  }
  # Inches the whole panel spans. `opts$width_in` is only the tree-and-labels
  # budget — the canvas grows past it for the annotations — so it is the wrong
  # width to fit a header to. Fitting to it is what drew a thirty-column matrix
  # with headers at the minimum size on a panel nearly twice as wide.
  panel_in <- tree_panel_width_in(opts, md, opts$width_in %||% 5.5)
  # What that panel is worth along the x axis: its width for a linear tree, its
  # radius for a circular one.
  axis_in <- tree_axis_in(opts, panel_in)
  # Every physical length this build draws is multiplied by it (see .scale_of).
  scale <- .scale_of(opts)
  # ...and every header-band label by this as well (see .header_text_of).
  text <- .header_text_of(opts)
  # How tall this plot is drawn. It decides two things nothing else can: how
  # many rows a header of a given height occupies, and whether the guides fit
  # in one column. A circular panel is square and grows with its rings, so its
  # height is the *panel* — not the tree-and-labels budget times an aspect
  # ratio that layout does not use.
  plot_height_in <- if (opts$layout %in% .circular_layouts) {
    panel_in
  } else {
    tree_canvas_height_in(opts, md)
  }
  # The height of the *image*, which is the panel's on a linear tree and the
  # disc's on a radial one (see `tree_image_height_in`). Everything measured
  # against the rows — the tip pitch, the header and class bands — belongs to
  # the panel and keeps `plot_height_in`; the guide box stands in the image and
  # is fitted to this, which is also what the view reserves the canvas from.
  #
  # Provisional on a radial tree, because the disc it is measured from is not
  # yet known: how far the ceiling squeezes the panel depends on how wide the
  # guide box is, and how wide the guide box is depends on how tall it may run.
  # One pass settles it — the height only decides how many columns the keys
  # wrap into, and a column either fits or it does not.
  image_height_in <- if (tree_turned(opts)) {
    tree_turned_height_in(opts, md, panel_in)
  } else {
    .radial_page_in(opts, md, tree_image_height_in(opts, plot_height_in))
  }
  # How tall any one guide may run before its keys wrap into another column.
  #
  # `tree_guide_inputs()` rather than `opts` throughout, so the box is budgeted
  # for the guides this layout will really draw: an inward tree's tile strips
  # and heatmap panels are not drawn at all, and a column reserved for their
  # keys is a column of blank paper.
  guides <- tree_guide_inputs(opts)
  legend_size <- tree_legend_size(opts, image_height_in, md)
  # Width the guides may fold into before they trim (rule L1), the same number
  # the view reserves the canvas from.
  fold_in <- tree_legend_fold_in(opts, md)
  legend_max_rows <- tree_legend_max_rows(
    guides$layers,
    guides$heatmaps,
    legend_size,
    image_height_in,
    scale
  )
  # How much of the panel the annotations asked for the image can actually hold
  # (`tree_panel_squeeze`). Carried on `opts` because every physical reserve is
  # solved against it in `.tiplab_xlim()`, which is called from more than one
  # place and has no way of measuring the guide box for itself.
  opts$panel_squeeze <- tree_panel_squeeze(
    opts,
    panel_in,
    tree_legend_width_in(
      guides$layers,
      md,
      legend_size,
      .legend_base_in(opts),
      guides$heatmaps,
      image_height_in,
      scale,
      fold_in
    )
  )
  # The disc as it will really be drawn, now that the squeeze is known.
  circular <- .is_circular(opts)
  # A page taller than it, for the keys, is blank above and below the disc.
  margins_in <- tree_plot_margin_in(opts, panel_in)
  if (circular) {
    disc_in <- tree_image_height_in(opts, plot_height_in)
    image_height_in <- .radial_page_in(opts, md, disc_in)
    margins_in <- margins_in + c(1, 0, 1, 0) * (image_height_in - disc_in) / 2
  }
  # One solve for the whole guide box: what each guide may list, and where it
  # stacks. Read back by id as each scale is built, so a guide's key budget and
  # its place in the box are decided together rather than each scale guessing.
  legend_plan <- tree_legend_plan(
    guides$layers,
    guides$heatmaps,
    legend_size,
    image_height_in,
    scale,
    md,
    fold_in
  )

  label_reserve <- 0
  # ggtree's own name for the inward-facing radial layout is "inward_circular".
  # This used to translate it to plain "circular", which silently drew the
  # ordinary outward tree instead — picking Inward changed nothing at all.
  # Degrees of circle left open between the last tip and the first. Solved from
  # what the headers need unless the user has set it — the control is theirs,
  # the default is not a guess.
  open_angle <- if (circular) {
    a <- suppressWarnings(as.numeric(opts$open_angle))
    if (length(a) == 1L && !is.na(a) && a >= 0) {
      .clamp(a, 0, OPEN_ANGLE_MAX)
    } else {
      tree_open_angle(opts, md, panel_in)
    }
  } else {
    0
  }

  # ggtree opens the circle only in its "fan" layout — "circular" is the same
  # thing with the wedge closed, so a wedge means asking for the fan.
  layout <- if (identical(opts$layout, "inward")) {
    "inward_circular"
  } else if (circular && open_angle > 0) {
    "fan"
  } else {
    opts$layout
  }

  # An inward tree's radius is a *build* argument, not a scale limit: ggtree
  # maps its axis outward-in and the range it is given becomes the radius. So
  # the axis has to be solved before the plot exists — and solving it needs the
  # tree's depth, which only a built plot reports. One throwaway pass in the
  # default layout answers that; it draws nothing.
  #
  # Setting it twice is what broke the layout outright: the `xlim()` added
  # below fought the range ggtree had already been given, and the tree came out
  # as a blot at the centre with its annotations outside the root.
  inward <- identical(opts$layout, "inward")
  inward_xlim <- if (inward) {
    probe <- suppressWarnings(ggtree(tree, branch.length = branch_length)$data)
    probe_x <- suppressWarnings(max(probe$x, na.rm = TRUE))
    c(
      .tiplab_xlim(opts, md, probe, probe_x, annotation_total(opts))$limit,
      0
    )
  }

  build_base <- function(alpha = NULL) {
    args <- list(
      tree,
      branch.length = branch_length,
      color = opts$line_color,
      # Thinned with the tip count (`tree_branch_width`) so a few hundred
      # branches stay separate lines rather than filling in. Solved here, not
      # read off `opts`: there is no sidebar control for branch width, so
      # nothing in the view carries the fitted value onto it.
      linewidth = .branch_stroke(opts, nrow(md)),
      layout = layout,
      ladderize = TRUE,
      xlim = inward_xlim
    )
    if (identical(layout, "fan")) {
      args$open.angle <- open_angle
    }
    if (!is.null(alpha)) {
      args$alpha <- alpha
    }
    do.call(ggtree, args)
  }

  # Node view dims the tree so the internal node numbers read over it.
  base <- build_base(if (isTRUE(opts$nodelabel_show)) NODE_VIEW_ALPHA)

  tree_data <- base$data
  tree_data$distance <- if (is.null(distance)) {
    NA_real_
  } else {
    unname(distance[as.character(tree_data$node)])
  }
  tree_data$broken <- tree_data$node %in% broken_nodes
  max_x <- max(tree_data$x, na.rm = TRUE)

  # A radial phylogram whose tips crowd its root is drawn around an open centre
  # (`tree_open_centre()`); every radial solve below measures from that circle.
  tree_min_x <- suppressWarnings(min(tree_data$x, na.rm = TRUE))
  open_centre <- if (
    identical(opts$layout, "circular") && !identical(branch_mode, "cladogram")
  ) {
    tree_open_centre(tree_data$x[tree_data$isTip] - tree_min_x)
  } else {
    0
  }
  opts$open_centre <- open_centre

  p <- base %<+% md

  # A mapping whose aesthetic is not drawn contributes neither geom nor scale.
  # Resolving it to NULL here is what keeps the two in step: the scale blocks
  # below are all guarded on these being non-NULL.
  drawn <- function(aes) {
    l <- layer_for(opts, aes)
    if (tree_aesthetic_drawn(opts, aes)) l else NULL
  }
  lab_l <- drawn("tiplab_color")
  pt_l <- drawn("tippoint_color")
  shp_l <- drawn("tippoint_shape")
  tile_ls <- if (tree_annotations_drawn(opts)) {
    Filter(function(l) identical(l$aesthetic, "tile"), opts$layers %||% list())
  } else {
    list()
  }

  # Solve the axis before anything is drawn on it. The tip labels, the tile
  # strips and the heatmap panels all occupy the space to the right of the
  # tree, and each needs to know where the one before it ended: a strip placed
  # without knowing the label reserve lands on top of the labels, which is what
  # clipped the first characters off every isolate name.
  tree_span <- max_x - suppressWarnings(min(tree_data$x, na.rm = TRUE))
  if (!is.finite(tree_span) || tree_span <= 0) {
    tree_span <- max_x
  }
  annot_total <- annotation_total(opts)
  # `opts$width_in` is the tree-and-labels budget, not the whole canvas: the
  # caller grows the canvas for the legend and the annotations rather than
  # taking their room out of the tree (see TREE_PANEL_IN in
  # visualization_tree.R). So the reserve is solved against it unmodified —
  # subtracting the legend here too would charge the tree for it twice, which
  # is what turned a few hundred isolates into a hairline.
  #
  # Solved for a circular tree on the same terms. Its x axis is a radius rather
  # than a width, which `tree_budget_in()` accounts for — and that is the whole
  # difference. Skipping the solve is what let a radial tree draw its labels
  # off every edge of the canvas and its rings straight over them.
  fit <- .tiplab_xlim(opts, md, tree_data, max_x, annot_total)

  # The pitch the tip rows are *really* drawn at.
  #
  # A y-scale expansion does not grow the plot, it compresses what is already
  # in it: the band the column headers need above the last tip and the class
  # names below the first are taken out of the height the rows had, and over a
  # wide heatmap the two together can leave the tips little more than a third
  # of it. Fitting an isolate label to `height_in / n_tip` therefore sizes it
  # for rows the plot does not have, and thirty names sized that way print as
  # one black bar — which is what they did.
  #
  # Two passes, and only two. The reserve above depends on the header sizes,
  # which depend on how much x axis is left once the labels have taken their
  # share, which is what the first `.tiplab_xlim()` above answers; the labels
  # are then fitted to the pitch that comes out of it and the axis re-solved so
  # the reserve beside them matches the size finally drawn. The second round
  # can only shrink the labels, so there is nothing for a third to settle.
  #
  # Linear only. A radial tree's rows are arcs of its own disc and no y
  # expansion touches them.
  if (!circular) {
    n_tip <- sum(tree_data$isTip)
    band_runs <- .class_band_runs(opts)
    band_type <- tree_header_size(
      .heat_span(opts) * .annotation_squeeze(opts) * tree_span,
      fit$limit - suppressWarnings(min(tree_data$x, na.rm = TRUE)),
      axis_in,
      scale,
      text,
      .header_floor(opts)
    )
    opts$header_frac <- heatmap_header_frac(
      opts,
      n_tip,
      tree_span,
      fit$limit - suppressWarnings(min(tree_data$x, na.rm = TRUE)),
      panel_in,
      plot_height_in
    )
    # A page's rows were settled with its width (`tree_print_opts()`).
    if (is.null(opts$print) || is.null(opts$row_mm)) {
      opts$row_mm <- .drawn_tip_pitch(
        opts,
        n_tip,
        plot_height_in,
        opts$header_frac,
        heatmap_class_frac(opts, n_tip, band_runs, band_type, plot_height_in),
        band_runs,
        band_type,
        .header_stack_mm(opts, band_type)
      )
    }
    if (!tree_tiplab_drawn(opts, md)) {
      opts$tiplab_show <- FALSE
    }
    fit <- .tiplab_xlim(opts, md, tree_data, max_x, annot_total)
  } else {
    # A disc has a pitch too, and the leader lines are decided from it
    # (`.leaders_drawn()`). Nothing else on a radial tree reads it — the label
    # room there is solved along the ring instead (`.tiplab_room()`).
    x_min <- tree_min_x - open_centre
    span <- fit$limit - x_min
    opts$row_mm <- .radial_tip_pitch_mm(
      opts,
      panel_in,
      if (isTRUE(span > 0)) (max_x - x_min) / span else NA_real_,
      sum(tree_data$isTip)
    )
  }
  label_reserve <- fit$reserve

  # How much x axis the panel spans, which is what turns a column's width in
  # data units into its width on the page — and so into a type size that fits
  # it.
  axis_units <- fit$limit - (tree_min_x - open_centre)

  # The size a header is set at over a column `cell` units wide.
  header_size_at <- function(cell) {
    tree_header_size(cell, axis_units, axis_in, scale, text, .header_floor(opts))
  }

  # Now the axis is solved, how much of a column's name fits on it is knowable.
  opts$heatmaps <- .resolve_header_visibility(
    opts,
    axis_units,
    axis_in,
    tree_span
  )

  # Inches the tree's *own* span is drawn across — what is left of the
  # tree-and-labels budget once the labels have taken their fraction. This is
  # the only thing that says whether a given branch is physically wide enough
  # to print a number on (tree_branch_keep); the annotations are paid for by a
  # wider canvas, so they do not come out of it.
  span_in <- tree_budget_in(opts) * (1 - .tiplab_budget_frac(opts, md)) *
    tree_span / (tree_span + open_centre)
  # One drawn geometry for the truncation marks and every branch label.
  branch_geom <- tree_branch_geometry(
    tree_data,
    opts,
    tree_span,
    span_in,
    x_limit = inward_xlim[1],
    y_limit = if (circular) {
      .radial_y_limit(sum(tree_data$isTip), open_angle)
    }
  )

  # The tip-label nudge, in x-axis units: a physical gap (mm) becomes data
  # units through how many inches the tree's own span is drawn across. The
  # label reserve already carries the same gap as slack (see X_EXPANSION), so
  # the strip past the labels clears it without a separate booking.
  tiplab_offset <- if (isTRUE(is.finite(span_in) && span_in > 0)) {
    .tiplab_point_gap_mm(opts) / 25.4 * tree_span / span_in
  } else {
    0
  }

  # Assemble plot layers (order maintains visual hierarchy).
  #
  # The new_scale_color() invariant, stated so it survives future edits: emit
  # it *after* the scale it closes and *before* the next geom that maps colour.
  # Each colour-carrying layer contributes exactly one scale + new_scale_color()
  # pair; the shape layer contributes neither, because nothing else in the plot
  # maps shape.
  layers <- c(
    tree_clade_layers(opts, tree_data),
    list(tree_tiplab_layer(opts, md, lab_l, tiplab_offset)),
    if (!is.null(lab_l)) {
      list(
        .layer_scale(lab_l, md, "color", opts, legend_plan, legend_max_rows),
        new_scale_color()
      )
    },
    tree_branch_break_layers(opts, tree_data, tree_span, span_in, branch_geom),
    list(tree_branch_layer(opts, tree_data, tree_span, span_in, branch_geom)),
    list(tree_tippoint_layer(opts, pt_l, shp_l)),
    if (!is.null(pt_l)) {
      list(
        .layer_scale(pt_l, md, "color", opts, legend_plan, legend_max_rows),
        new_scale_color()
      )
    },
    if (!is.null(shp_l)) {
      # Levels come off the normalised column, not the layer's recorded count:
      # "not recorded" is a level the reader needs a mark for, and it is not
      # part of the count the mapping engine capped at six.
      shp_levels <- levels(md[[shp_l$field]])
      shp_real <- setdiff(shp_levels, MISSING_LABEL)
      shp_values <- setNames(
        TREE_SHAPES[seq_along(shp_real)],
        shp_real
      )
      if (MISSING_LABEL %in% shp_levels) {
        shp_values[[MISSING_LABEL]] <- TREE_MISSING_SHAPE
      }
      shp_id <- legend_guide_id("layer", shp_l)
      shp_keys <- tree_legend_breaks(
        names(shp_values),
        md[[shp_l$field]],
        .plan_keys(legend_plan, shp_id)
      )
      # `NA` rather than a colour for the gap key here: a shape scale's values
      # are glyph codes, and NA is the one that draws nothing — the same empty
      # key the colour scales get from a transparent swatch.
      list(scale_shape_manual(
        values = .legend_values(shp_values, shp_keys$breaks, blank = NA),
        limits = .legend_limits(names(shp_values), shp_keys$breaks),
        breaks = shp_keys$breaks,
        name = tree_legend_title(
          shp_l$title,
          shp_keys$hidden,
          shp_keys$total
        ),
        labels = .wrap_legend_labels,
        guide = guide_legend(
          ncol = .plan_ncol(legend_plan, shp_id),
          order = .plan_order(legend_plan, shp_id)
        )
      ))
    },
    if (isTRUE(opts$nodelabel_show)) {
      list(tree_node_layer(opts, tree, tree_data))
    },
    tree_tile_layers(
      opts,
      md,
      tile_ls,
      label_reserve / tree_span,
      tree_span,
      max_x,
      sum(tree_data$isTip),
      axis_units,
      panel_in,
      legend_max_rows,
      legend_plan
    )
  )
  layers <- Filter(Negate(is.null), layers)
  for (layer in layers) {
    p <- p + layer
  }

  # A root edge is a stub drawn *before* the root, at negative x. The inward
  # layout's scale is reversed and bounded at 0, so that stub falls outside it
  # and ggplot drops it with a "removed 1 row" warning — it was never drawn
  # there, so this only stops it being asked for.
  if (isTRUE(opts$rootedge_show) && !identical(opts$layout, "inward")) {
    p <- p + geom_rootedge(
      rootedge = max_x * 0.05,
      linewidth = viz_fit$stroke(AXIS_LINE_WIDTH, opts$print)
    )
  }
  if (isTRUE(opts$treescale_show) && !circular) {
    p <- p +
      geom_treescale(
        x = max_x * 0.5,
        y = -1,
        width = tree_nice_width(max_x * 0.1),
        color = opts$line_color,
        linesize = viz_fit$stroke(AXIS_LINE_WIDTH, opts$print),
        fontsize = .furniture_size(opts, AXIS_LABEL_SIZE)
      )
  }
  if (!circular) {
    # Stacked below the scale bar rather than sharing its row, so switching
    # both on at once still leaves each legible instead of drawing one over
    # the other.
    axis_y <- if (isTRUE(opts$treescale_show)) -2 else -1
    for (layer in tree_axis_layer(opts, max_x, axis_y) %||% list()) {
      p <- p + layer
    }
  }

  # Past every annotation, at the x `fit` reserved for them.
  clade_layers <- tree_cladelab_layers(
    opts,
    tree_data,
    fit$clade,
    panel_in,
    open_angle
  )
  for (layer in clade_layers) {
    p <- p + layer
  }

  # `fit` was solved before the layers were assembled, because the tile strips
  # needed the label reserve to place themselves. An inward tree already
  # carries it as its build range (see `inward_xlim`), and adding it again as a
  # scale limit clips the reversed axis instead of extending it.
  #
  # `expand` is pinned to zero on the right: every annotation past the tips is
  # placed in x-axis units measured against `fit$limit`, so ggplot2's default
  # 5% expansion there would stretch the axis under them and shrink the gap
  # each was given — a tip label that cleared the strip in the solve ended up
  # under it on the page. The right margin the annotations need is
  # ANNOTATION_SLACK, already inside `fit$limit`.
  #
  # On the left a linear tree keeps the default, so the root and the leftmost
  # branch do not sit on the panel edge. A radial tree takes zero there too,
  # and for the opposite reason: its x axis is a *radius*, its left edge is the
  # centre of the disc, and expansion there is not a margin — it is a hole
  # punched through the middle that pushes every ring outward and costs the
  # drawing the outermost twentieth of its radius. The disc has margin enough:
  # CoordPolar draws it across four fifths of a square panel however tightly
  # the axis is fitted (`COORD_POLAR_FRAC`).
  #
  # An open centre is the one deliberate hole (`tree_open_centre()`), set as the
  # lower limit rather than as expansion so it is exactly the radius the solves
  # above were charged for.
  if (!inward) {
    left_expand <- if (circular) 0 else 0.05
    p <- p +
      scale_x_continuous(
        limits = c(
          if (open_centre > 0) {
            tree_min_x -
              max(open_centre, if (isTRUE(opts$rootedge_show)) max_x * 0.05 else 0)
          } else {
            NA
          },
          fit$limit
        ),
        expand = expansion(mult = c(left_expand, 0))
      )
  }
  # Room above the last tip for the annotation headers, which are set
  # vertically and would otherwise be clipped by the panel, and room under the
  # first for the axis numbers' own depth. Set unconditionally rather than only
  # where there are annotations: a bare tree still carries an axis, and
  # ggtree's default 5% was never enough to hold a line of type — which is how
  # the numbers came out sliced along their middle. Replacing ggtree's y scale
  # is the point, so its announcement is not news — it is muffled by
  # `build_tree_ggtree()` (`.muffled_tree_warnings`).
  if (!circular) {
    p <- suppressMessages(
      p +
        scale_y_continuous(
          expand = expansion(
            mult = c(
              max(
                0.02,
                .axis_frac(
                  opts,
                  sum(tree_data$isTip),
                  height_in = plot_height_in
                )
              ),
              max(
                if (annotation_total(opts) > 0) {
                  heatmap_header_frac(
                    opts,
                    sum(tree_data$isTip),
                    tree_span,
                    axis_units,
                    panel_in,
                    plot_height_in
                  )
                } else {
                  0.02
                },
                .branch_break_top_frac(
                  opts,
                  tree_data,
                  sum(tree_data$isTip),
                  plot_height_in
                )
              )
            )
          )
        )
    )
  }

  # A *numeric* legend.position floats the guide box inside the panel, over the
  # tips, with nothing stopping it running off the canvas — which is what put
  # the legend on top of the tree and clipped it at the edge. A string position
  # makes ggplot2's gtable allocate a real guide-box column outside the panel,
  # sized to the widest key label. That is the reserved area, computed by the
  # layout engine rather than guessed at with two sliders.
  p <- p +
    theme_tree(bgcolor = opts$bg) +
    theme(
      plot.margin = do.call(
        margin,
        c(as.list(margins_in), list(unit = "in"))
      ),
      # One rule for both layouts. A circular tree used to put its guides
      # underneath, which took the room out of a panel that has to stay square
      # — so the disc shrank as guides were added, and with nothing reserving
      # room for the labels they were drawn over the keys anyway. Beside the
      # tree the guide box is a column the canvas grows for, exactly as it is
      # for a linear one.
      legend.position = "right",
      legend.direction = opts$legend_orientation,
      # Always stacked. Guides that will not fit wrap their own keys into more
      # columns (see tree_legend_max_rows) rather than the box being thrown
      # sideways, which spent the whole width on a single row of them.
      legend.box = "vertical",
      # Align the guide box to the plot rather than to the panel, so it does
      # not drift as the panel's own width changes with the label reserve.
      legend.location = "plot",
      # Top-aligned beside a linear tree, which is read from the top down.
      # Centred beside a disc, which has no top — and, more to the point, a
      # radial figure's plot margin is pulled inside the image
      # (`tree_plot_margin_in`), so a box justified to the top of the *plot*
      # starts above the top of the paper.
      legend.justification = if (circular) "centre" else "top",
      # Below zero beside a disc whose caption column is blank on this side:
      # the guide box then stands over that blank ring.
      legend.box.spacing = unit(4, "pt") -
        unit(.clade_trim_in(opts, panel_in)[["right"]], "in"),
      # A shade over the keys rather than ggplot2's 1.2: the title is the
      # longest string in the box and the box is a column of the figure, so
      # every point of it is width taken from the tree.
      legend.title = element_text(
        color = opts$line_color,
        size = legend_size * LEGEND_TITLE_RATIO
      ),
      legend.text = element_text(
        color = opts$line_color,
        size = legend_size
      ),
      legend.key.size = unit(0.05 * legend_size, "cm"),
      # The guide box keeps ggplot2's own theme colours unless it is told
      # otherwise — a white backdrop and grey key squares — so every legend on
      # a dark background arrived as a pale block with paler tiles behind the
      # keys. The background colour is one colour for the whole plot; the guides
      # sit on it like everything else.
      legend.background = element_rect(fill = opts$bg, color = NA),
      legend.box.background = element_rect(fill = opts$bg, color = NA),
      legend.key = element_rect(fill = opts$bg, color = NA),
      plot.background = element_rect(fill = opts$bg, color = opts$bg)
    )

  # Each panel gets its own fill scale (new_scale_fill closes the previous
  # one), so AMR's fixed two-colour key and a custom panel's categorical one
  # coexist as separate legends rather than collapsing into one that explains
  # neither.
  # The class runs each panel draws, collected as the panels are drawn so the
  # band below them can be sized from the longest name before it is placed.
  class_runs <- list()
  class_layers <- list()
  # The element-type labels, split by which end they were sent to, and the
  # tallest stack of column headers any panel drew — the top labels clear that.
  element_specs <- list(top = list(), bottom = list())
  # Held in millimetres, not rows: a stack of rotated names is a fixed physical
  # height, and the rows under it move with the reserves (see `.drawn_row_mm()`).
  header_mm_max <- 0
  panels <- if (tree_annotations_drawn(opts)) {
    heatmap_panels(opts, tree_span, label_reserve)$panels
  } else {
    list()
  }
  for (pan_i in seq_along(panels)) {
    pan <- panels[[pan_i]]
    frame <- .heatmap_frame(pan, md, opts$amr_matrix)
    if (is.null(frame)) {
      next
    }
    # gheatmap centres its first column one whole cell past `offset`, so the
    # matrix it draws runs from offset + cell/2 out to offset + (ncol + 0.5) *
    # cell — half a column past the room heatmap_panels reserved for it, which
    # is the half `xlim()` censored the outermost column out of. Backing the
    # offset off by half a cell puts the drawn matrix where the solve says it
    # is.
    cell <- pan$width * tree_span / max(ncol(frame), 1L)
    p <- gheatmap(
      p + new_scale_fill(),
      data = frame,
      # The same solve in both layouts: gheatmap's offset is x-axis units, and
      # for a circular tree those units are radius. Pinning it to 0 there drew
      # the matrix from the tips outward over the labels.
      offset = pan$offset - cell / 2,
      width = pan$width,
      legend_title = pan$title,
      # A panel of a hundred genes is a texture rather than a list, and the
      # names over it are a smear; switched off, the matrix keeps its meaning
      # through the guide and the class strip.
      colnames = !isFALSE(pan$show_gene_names),
      # Headers above the matrix, reading upward. Below it they ran into the
      # tree scale bar and off the bottom of the panel, because a drug class
      # name set vertically is taller than the row of space under the last tip.
      # Above, the space the deleted title block used to hold is free.
      colnames_position = "top",
      colnames_angle = 90,
      hjust = if (circular) 1 else 0,
      # Level with the tile strips' own headers (tree_tile_layers draws those
      # at n_tip + TILE_HEADER_OFFSET), so a row of annotations reads as one
      # row rather than as two at different heights.
      # The same place the tile strips' headers go (see tree_tile_layers),
      # expressed as the nudge that gets there from gheatmap's own baseline.
      colnames_offset_y = .heatmap_name_offset(opts, sum(tree_data$isTip)),
      # Fitted to the column, not fixed: thirty gene names at a fixed size
      # overprint each other into a smear.
      font.size = header_size_at(cell)
    )

    if (!is.null(opts$print)) {
      # The white gaps between the cells are lines too; gheatmap() has no
      # argument for their width.
      tiles <- which(vapply(
        p$layers,
        function(l) inherits(l$geom, "GeomTile"),
        logical(1)
      ))
      p$layers[[max(tiles)]]$aes_params$linewidth <- viz_fit$stroke(
        CELL_BORDER_WIDTH,
        opts$print
      )
    }

    # gheatmap installs a default fill scale of its own, so replacing it is the
    # intended move — but ggplot2 announces every replacement, and this one is
    # not news. Deliberate, so silenced here rather than logged on every draw.
    # Gene panels colour by AMRFinderPlus's method tiers on this panel's own
    # `amr_confidence_palette`; the dormant presence/absence branch keeps its
    # two-colour fill. Either way the guide is one confidence scale.
    fill <- .heatmap_fill(pan)
    lvls <- levels(frame[[1]])
    # The tiers this panel's guide lists. Fixed, not taken from the matrix:
    # gheatmap gathers the frame into a long column whose values ggplot2 then
    # trains the scale on, so a panel that happens to hold no partial call had
    # no key for one either — two panels side by side listing two tiers and
    # four, as though they had been scored differently.
    keys <- .tier_guide_levels(
      pan,
      unlist(lapply(frame, function(v) as.character(unique(v))))
    )
    # `limits` puts the missing tiers back in the guide, but ggplot2 draws a
    # key's swatch only where some layer's *data* holds that value — so they
    # arrived as labels beside an empty square. One zero-area rectangle per
    # tier, at a coordinate this panel already occupies, is the data the guide
    # needs and nothing at all on the figure.
    #
    # A rectangle rather than a tile so that "the layers that draw this matrix"
    # stays exactly the tile layers, here and in the tests that count them.
    p <- p +
      geom_rect(
        data = data.frame(
          .x = max_x + pan$offset,
          .y = 1,
          .tier = factor(keys, levels = lvls)
        ),
        mapping = aes(
          xmin = .data[[".x"]],
          xmax = .data[[".x"]],
          ymin = .data[[".y"]],
          ymax = .data[[".y"]],
          fill = .data[[".tier"]]
        ),
        inherit.aes = FALSE
      )
    p <- suppressMessages(
      p +
        scale_fill_manual(
          values = fill[lvls],
          limits = keys,
          # Without explicit breaks the legend sorts its keys alphabetically —
          # "Absent, Partial, Perfect, Putative, Strong" — which reads as five
          # unrelated categories. These are a confidence scale, so the guide
          # lists them as one, strongest tier first.
          breaks = if (identical(pan$level, "gene")) rev(keys) else keys,
          name = pan$title,
          na.value = fill[[AMR_ABSENT]],
          guide = guide_legend(
            ncol = .plan_ncol(legend_plan, legend_guide_id("heat", pan, pan_i)),
            order = .plan_order(
              legend_plan,
              legend_guide_id("heat", pan, pan_i)
            )
          ),
          drop = FALSE
        )
    )

    # Which classes this panel's columns fall into, and where they sit. A
    # circular panel has no room under it — "below the matrix" is the centre of
    # the disc — so the band is a linear-layout annotation only.
    #
    # Column k is centred one cell past the offset gheatmap was given, which is
    # `pan$offset - cell / 2` — so the first column lands on pan$offset +
    # cell / 2, the middle of the space reserved for it.
    centres <- max_x + pan$offset - cell / 2 + seq_len(ncol(frame)) * cell

    # How tall this panel's own headers stand *in millimetres*, so the element
    # labels above them can clear the tallest set on the figure once the drawn
    # row pitch is known. Zero when the names are off — the element label then
    # takes the row they would have had.
    if (!isFALSE(pan$show_gene_names)) {
      header_mm_max <- max(
        header_mm_max,
        if (is.null(opts$print)) {
          HEADER_ROW_PACK *
            suppressWarnings(max(nchar(names(frame)), 1L)) *
            TIP_CHAR_EM *
            header_size_at(cell)
        } else {
          0
        }
      )
    }

    # This panel's element-type label, filed under the end it was sent to. The
    # x is the middle of its own run of columns, so the label reads as naming
    # that matrix and no other.
    if (!circular && .element_label_drawn(pan)) {
      pos <- .element_pos(pan)
      element_specs[[pos]] <- c(
        element_specs[[pos]],
        list(list(
          label = .element_label_text(pan),
          x = (centres[[1L]] + centres[[length(centres)]]) / 2,
          size = .element_label_size(
            .element_label_text(pan),
            pan$width * tree_span,
            axis_units,
            axis_in,
            scale,
            # Never smaller than this panel's own gene names.
            floor_size = header_size_at(cell),
            text = text,
            floor = if (is.null(opts$print)) 0 else .header_floor(opts)
          )
        ))
      )
    }

    runs <- heatmap_class_runs(pan, names(frame))
    if (!circular && nrow(runs)) {
      class_runs <- c(class_runs, list(runs))
      class_layers <- c(
        class_layers,
        list(list(
          runs = runs,
          centres = centres,
          cell = cell,
          # Set vertically, so what has to fit across is the type height against
          # one column — the same constraint the column names answer to above.
          size = header_size_at(cell)
        ))
      )
    }

    # A clustered panel gets the strip and the dendrogram in place of those
    # brackets (heatmap_class_runs returns none for it). Added inside the loop
    # so the strip's own fill scale is closed by the next panel's
    # `new_scale_fill()`, which is what keeps two panels' guides apart.
    if (!circular && isTRUE(pan$cluster)) {
      for (layer in .heatmap_cluster_layers(
        pan,
        (pan$classes %||% character(0))[
          match(names(frame), pan$labels %||% pan$cols)
        ],
        centres,
        cell,
        attr(frame, "hclust"),
        sum(tree_data$isTip),
        opts$line_color %||% "#000000",
        .class_guide_levels(pan),
        .plan_keys(legend_plan, legend_guide_id("class", pan, pan_i)),
        .plan_order(legend_plan, legend_guide_id("class", pan, pan_i)),
        .plan_ncol(legend_plan, legend_guide_id("class", pan, pan_i)),
        # The tree's own stroke, so the two dendrograms on the figure are one
        # drawing — thinner only where this panel's columns are packed tighter
        # than the tips are.
        .stroke(
          opts,
          min(
            opts$branch_width %||% tree_branch_width(sum(tree_data$isTip)),
            tree_branch_width(ncol(frame))
          )
        )
      )) {
        p <- suppressMessages(p + layer)
      }
    }
  }

  # Placed after the loop so every panel's band is set at one size — two panels
  # whose classes were named at different sizes would read as two kinds of
  # thing rather than one row of annotation. Shrunk from the header size when a
  # long class name would otherwise want a band deeper than the reserve can
  # hold, so the names are never clipped at their far end.
  band_size <- if (length(class_layers)) {
    .class_name_size(
      min(vapply(class_layers, function(l) l$size, numeric(1))),
      sum(tree_data$isTip),
      class_runs,
      .scale_of(opts),
      opts$print
    )
  } else {
    NULL
  }
  for (l in class_layers) {
    for (layer in .heatmap_class_layers(
      l$runs,
      l$centres,
      l$cell,
      band_size,
      opts$line_color %||% "#000000",
      viz_fit$stroke(CLASS_BRACKET_WIDTH, opts$print)
    )) {
      p <- p + layer
    }
  }

  # The element-type labels, placed once the two things they have to clear are
  # known: above, the tallest stack of column headers; below, the deepest band —
  # the same `.bottom_band_rows()` the reserve under them was measured from.
  #
  # The headers' height is physical, so it is converted at the pitch the plot is
  # really drawn at rather than the nominal one. The reserves it needs for that
  # are the very ones set on the scale below, asked for here first.
  if (length(element_specs$top) || length(element_specs$bottom)) {
    n_tip_drawn <- sum(tree_data$isTip)
    if (!is.null(opts$print)) {
      # Every name the labels have to clear, whichever column it stands over.
      cells <- c(
        if (length(opts$heatmaps)) .heat_span(opts),
        if (.n_tiles(opts) > 0) .tile_span(opts)
      )
      header_mm_max <- .header_stack_mm(
        opts,
        header_size_at(max(cells) * .annotation_squeeze(opts) * tree_span)
      )
      # A label wider than the last panel would run off the page beside it.
      element_specs$top <- lapply(element_specs$top, function(s) {
        half_in <- 72 * viz_fit$text_width_in(s$label, s$size) / 25.4 / 2 * 1.1
        s$x <- min(s$x, fit$limit - half_in * axis_units / axis_in)
        s
      })
    }
    band_rows <- .bottom_band_rows(opts, n_tip_drawn, class_runs, band_size)
    # The pitch the tip labels were fitted to, so the label clears the stack it
    # is meant to clear. Taken at the nominal pitch it landed *inside* the gene
    # names: the row it was placed on was a row the plot does not have.
    row_mm <- .drawn_tip_pitch(
      opts,
      n_tip_drawn,
      plot_height_in,
      heatmap_header_frac(
        opts,
        n_tip_drawn,
        tree_span,
        axis_units,
        panel_in,
        plot_height_in
      ),
      heatmap_class_frac(
        opts,
        n_tip_drawn,
        class_runs,
        band_size,
        plot_height_in
      ),
      class_runs,
      band_size,
      header_mm_max
    )
    nudge <- 25.4 * TIP_ROW_IN / row_mm

    if (length(element_specs$top)) {
      for (layer in .element_label_layers(
        element_specs$top,
        .header_y(opts, n_tip_drawn) +
          header_mm_max / row_mm +
          if (is.null(opts$print)) {
            ELEMENT_LABEL_GAP_ROWS * nudge
          } else {
            .element_label_lift_mm(opts) / row_mm
          },
        opts$line_color %||% "#000000"
      )) {
        p <- p + layer
      }
    }
    if (length(element_specs$bottom)) {
      for (layer in .element_label_layers(
        element_specs$bottom,
        0.5 - band_rows - ELEMENT_LABEL_GAP_ROWS * nudge,
        opts$line_color %||% "#000000",
        cap = band_size
      )) {
        p <- p + layer
      }
    }
  }
  # Room under the last tip for whatever hangs there — the class names, or a
  # clustered panel's strip and dendrogram, which were drawn in the loop but
  # need the same reserve. Measured the same way the header reserve above is.
  # Replacing the y scale a second time is deliberate, and its announcement is
  # not news — muffled by `build_tree_ggtree()` (`.muffled_tree_warnings`).
  #
  # Linear only, like the header reserve above and for a sharper reason. On a
  # radial tree y *is* the angle, and the room before the first tip and after
  # the last one is one thing: the wedge. ggtree cuts that wedge by setting the
  # y scale's limits (`ggtree:::open_tree`), so a scale added here replaces it
  # and the reader's Circle opening silently stops meaning anything — 0° and
  # 90° drew the identical picture, the only visible difference being the
  # rotation of a clade caption, which ggtree derives separately. What the band
  # needs is charged to the wedge instead (`tree_open_angle()`).
  # A radial tree's wedge, put back. `gheatmap()` sets a y scale of its own
  # whenever it is drawing a matrix without column names (`expand = c(0, 0)`),
  # which replaces the one ggtree cut the wedge with — so the reader's Circle
  # opening stopped meaning anything the moment a panel had too many genes to
  # name, which is every panel that needs a wedge in the first place. The only
  # visible difference between 0° and 90° was the rotation of a clade caption,
  # which ggtree derives from a separate column.
  if (circular) {
    p <- suppressMessages(
      p +
        scale_y_continuous(
          limits = c(0, .radial_y_limit(sum(tree_data$isTip), open_angle)),
          expand = expansion(mult = c(0, 0))
        )
    )
  }
  if (length(panels) && !circular) {
    p <- suppressMessages(
      p +
        scale_y_continuous(
          expand = expansion(
            mult = c(
              heatmap_class_frac(
                opts,
                sum(tree_data$isTip),
                class_runs,
                band_size,
                plot_height_in
              ) +
                .axis_frac(
                  opts,
                  sum(tree_data$isTip),
                  class_runs,
                  band_size,
                  plot_height_in
                ),
              max(
                heatmap_header_frac(
                  opts,
                  sum(tree_data$isTip),
                  tree_span,
                  axis_units,
                  panel_in,
                  plot_height_in
                ),
                .branch_break_top_frac(
                  opts,
                  tree_data,
                  sum(tree_data$isTip),
                  plot_height_in
                )
              )
            )
          )
        )
    )
  }

  out <- if (tree_turned(opts)) {
    ggdraw() +
      draw_grob(.turn_tree(p, panel_in * opts$panel_squeeze, plot_height_in))
  } else {
    ggdraw(as.ggplot(p, scale = opts$zoom, hjust = opts$h, vjust = opts$v))
  }
  out +
    theme(plot.background = element_rect(fill = opts$bg, color = opts$bg))
}

MAX_PLOT_PX <- 10000

#' Export Tree Visualization to File
#'
#' Saves the plot to disk while safeguarding against excessively high-resolution rasters.
#'
#' @param plot ggplot/ggdraw Object.
#' @param file Character. Destination file path.
#' @param filetype Character. Output format/device ("png", "pdf", "svg", etc.).
#' @param aspect_ratio Numeric. Height-to-width ratio.
#' @param width Numeric. Output width in inches. Default 10.
#' @param dpi Numeric. Desired resolution DPI.
#' @export
save_tree_plot <- function(
  plot,
  file,
  filetype,
  aspect_ratio,
  width = 10,
  dpi = 300
) {
  height <- width * aspect_ratio
  if (!identical(filetype, "svg")) {
    dpi <- max(48, min(dpi, floor(MAX_PLOT_PX / max(width, height))))
  }
  ggsave(
    filename = file,
    plot = plot,
    device = filetype,
    width = width,
    height = height,
    dpi = dpi,
    limitsize = FALSE
  )
}
