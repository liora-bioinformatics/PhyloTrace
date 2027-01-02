# app/logic/mst_plot.R
#
# How an MST is *drawn*. app/logic/phylo.R computes the tree (compute_mst); this
# module turns that igraph into a visNetwork and owns every decision about
# geometry, colour, clustering and legend. The split mirrors phylo.R /
# tree_plot.R: compute once on Generate, draw many times as controls change.
#
# Pure: no shiny, no database.
#
# Four decisions here are load-bearing. Each replaces a vis.js default that
# produced a *wrong* picture rather than merely a plain one, so each is written
# down with the failure it exists to prevent.
#
# 1. Node coordinates are computed here, not by the client's physics engine.
#    A barnes-hut simulation over a few hundred nodes is both the slowest thing
#    in the render — it re-stabilises from scratch on every control change,
#    which is the reload lag — and the least faithful: springs treat the allelic
#    distance as a preference that repulsion then overrules, so the drawn
#    distance between two isolates is not the distance between them. Worse, the
#    old skeleton mode switched *edge* physics off (visEdges(physics = FALSE))
#    while leaving node repulsion on: a graph with no attractive force at all,
#    which is why "Skeleton" drew a hairball with edges shooting across it.
#    Fixed coordinates with physics off is simultaneously the performance fix,
#    the fidelity fix and the skeleton fix.
#
# 2. Edge length is an explicit, named transform of allelic distance. The old
#    `log(weight) * multiplier` sent every single-allele difference to length
#    *zero* (log(1) = 0) — 60 of the 185 edges in the reference database — which
#    is what piled unrelated isolates into one blob. See mst_edge_lengths().
#
# 3. Clusters are drawn as a shaded region behind the graph, never as node fill.
#    Node fill belongs to the mapped variable, and when both wanted it the pie
#    renderer silently won: switching clusters on with a mapping active changed
#    nothing at all on the canvas.
#
# 4. The layout is crossing-free by construction, at every size (see mst_layout),
#    because a crossing in a tree is a false relationship: two lineages appear
#    to touch where no edge exists. The same goes for a node lying on a branch
#    that is not its own, which is avoided wherever the branch lengths leave
#    room. An earlier version turned branches afterwards until no two nodes
#    overlapped, and paid for it with both: on a 263-node collection 4 pairs of
#    branches crossed and 110 times a node sat on a foreign branch.

box::use(
  grDevices[colorRamp, rgb],
  htmltools[htmlEscape],
  htmlwidgets[JS, sizingPolicy],
  stats[median, quantile, setNames],
  utils[head],
  visNetwork,
  rlang[`%||%`, hash],
)

box::use(
  app / logic / date_bins[bin_date_values],
  app / logic / mapping_engine[styled_colors],
  app /
    logic /
    tree_plot[
      MISSING_COLOR,
      MISSING_LABEL,
      mapped_values,
      tree_level_colors,
    ],
  app / logic / viz_export[save_widget_html],
  app / logic / viz_fit[MIN_PRINT_PT, text_floor, text_width_in],
  app / logic / viz_legend[LEGEND_FULL_MAX, legend_fit, legend_key_budget],
)

# --- Geometry constants ------------------------------------------------------

# Pixels the *median* edge is drawn at, at spread 15 (the control's unity
# point). Everything else in the picture is expressed against this, so the
# spread control scales the whole drawing coherently instead of moving nodes and
# edges against each other. The absolute value barely matters — vis.js fits the
# finished drawing to the panel — but the ratios do.
MST_BASE_EDGE_PX <- 90

# Shortest edge any transform may produce, as a share of MST_BASE_EDGE_PX. Two
# isolates one allele apart must still be two visibly separate dots: this is the
# floor the old log() transform lacked.
MST_MIN_EDGE_FRAC <- 0.6

#' Longest edge, as a multiple of the median, before it is drawn at the cap and
#' marked (dashed, with the exact distance in its label and tooltip) rather
#' than to scale — the GrapeTree convention for "for branches longer than X:
#' shorten". Without a cap the single 3145-allele branch in the reference
#' database stretched the drawing to ~100,000 px and squashed everything
#' epidemiologically interesting into one pixel.
#'
#' The default the "Cap at" control is declared with, and the value every
#' caller falls back to when the control has not been reached yet.
#' @export
MST_MAX_EDGE_MULT <- 7

# A node's radius may not exceed this share of the shortest edge, or adjacent
# nodes overlap into the single blob they are supposed to be distinguished from.
MST_NODE_EDGE_FRAC <- 0.42

# Rings a limb's outline is taken in (.limb_outlines()). More rings pack tighter
# and cost time in proportion.
MST_PACK_RINGS <- 96L
# Room kept between two branches for the whole-number positions vis-network
# rounds a node to, in graph units.
MST_LINE_SLACK <- 0.75
# Widest angle a limb may reach to either side of the branch it hangs from, as
# seen from the node above. Below a quarter turn, so a limb always stays in
# front of that node and its outline is a plain interval of angles.
MST_LIMB_SIDE <- 88 * pi / 180
# Widest fan of any node but the root, which has the full circle.
MST_MAX_FAN <- 1.5 * pi
# How narrow a fan may be closed to spare the nodes around it. Which one packs a
# dense tree better depends on the tree, so both are tried.
MST_MIN_FAN <- c(0.7, 0.3) * pi
# Passes over the tree: those spent on improving a drawing, and the most it may
# take to reach a first one.
MST_PACK_TRIES <- 14L
MST_PACK_PASSES <- 60L
# Gaps between nodes to try, widest first, as multiples of the largest radius.
# Fewer on a large collection, where a wide gap never fits and each try costs a
# tenth of a second.
MST_NODE_GAPS <- c(3, 2, 1.2, 0.8, 0.4)
MST_NODE_GAPS_LARGE <- c(1.2, 0.4)
MST_PACK_LARGE <- 500L
# What a wider gap is worth against a smaller drawing: at 0.2, doubling the gap
# makes up for a drawing 15% larger.
MST_GAP_WORTH <- 0.2
# Share of nodes that may lack clear space before the fit draws nodes smaller,
# by how much each time (the second where a tenth of the nodes lack it), and the
# radius on screen it stops at, in pixels.
MST_CROWDING_MAX <- 0.01
MST_CROWDING_SHRINK <- 0.7
MST_CROWDING_SHRINK_FAST <- 0.5
MST_NODE_MIN_PX <- 1.2

# How far a level branch's end is lifted (.unlevel_branches()): one graph unit,
# the smallest step vis-network keeps of a node position.
MST_LEVEL_NUDGE <- 1

# Node counts past which labels stop helping. A merged node in the reference
# database carries up to 15 isolate names; 186 nodes' worth of them is the grey
# smear the old defaults drew.
MST_LABEL_MAX_NODES <- 60L
MST_EDGE_LABEL_MAX <- 60L

# Mean character advance as a share of the font size — the same estimate the
# tree's tip-label reserve is built on (tree_plot$TIP_CHAR_EM).
TEXT_EM <- 0.55

# How much wider than the typical gap between two nodes a label may be before it
# is certainly overlapping its neighbour. Above 1, because labels do not all sit
# at the closest spacing and a little overlap at the edges of a drawing is worth
# having the names.
LABEL_ROOM <- 1.6

.clamp <- function(x, lo, hi) min(max(x, lo), hi)

# "1 isolate" / "249 nodes". Every count this module writes into a legend or a
# caption is read as prose, and "1 nodes" in a figure caption reads as a bug in
# the figure.
.count_label <- function(n, singular, plural = paste0(singular, "s")) {
  sprintf("%d %s", as.integer(n), if (as.integer(n) == 1L) singular else plural)
}

# A distance for prose: whole numbers stay whole, everything else keeps one
# decimal. A median of 4 written "4.0" claims a precision alleles do not have.
.stat_label <- function(x) {
  if (!length(x) || !is.finite(x)) {
    return("NA")
  }
  if (abs(x - round(x)) < 1e-9) {
    format(round(x), trim = TRUE)
  } else {
    formatC(x, format = "f", digits = 1)
  }
}

# --- 1. Edge length model ----------------------------------------------------

#' Edge length transforms, as offered in the control panel.
#'
#' The three that are defensible, and no others:
#'
#' * `log` — log1p of the distance. What GrapeTree offers for exactly this case
#'   ("useful for trees with a wide variety of branch lengths"), and the default
#'   here whenever the spread warrants it. Order is preserved; ratios are not.
#' * `real` — length proportional to allelic distance. The only one that can be
#'   read quantitatively off the page, and unusable on most cgMLST data:
#'   distances inside an outbreak are 0-20 while distances between lineages run
#'   to thousands, so a linear scale draws the epidemiology at sub-pixel size.
#' * `uniform` — every edge the same length, distances read from the labels
#'   only. This is what goeBURST/PHYLOViZ-style drawings do, and it is the
#'   honest choice when the topology rather than the depth is the message.
#' @export
MST_LENGTH_MODES <- c(
  Logarithmic = "log",
  Proportional = "real",
  `Equal length` = "uniform"
)

#' Length transform suited to one weight distribution.
#'
#' Proportional lengths survive only while the longest edge is within
#' `MST_MAX_EDGE_MULT` of the median — which is exactly the range in which the
#' long-branch cap would not have to fire. Past it, log.
#'
#' @param weights Numeric vector of edge weights (allelic distances).
#' @return One of `MST_LENGTH_MODES`.
#' @export
mst_length_mode <- function(weights) {
  w <- weights[is.finite(weights)]
  if (!length(w)) {
    return("uniform")
  }
  med <- max(median(w), 1)
  if (max(w) / med <= MST_MAX_EDGE_MULT) "real" else "log"
}

#' Pixel length of every edge, and which of them are not to scale.
#'
#' The median edge is always `MST_BASE_EDGE_PX` long (times the spread factor)
#' whatever the transform, so switching transform re-proportions the drawing
#' without resizing it. Two guards then apply, and both matter:
#'
#' * a floor, so a one-allele difference is a visible gap rather than the
#'   zero-length edge `log(1)` used to produce;
#' * a cap, past which the edge is drawn at the cap and reported as shortened.
#'   The caller draws those dashed, which is how a reader knows not to measure
#'   them.
#'
#' @param weights Numeric vector of edge weights.
#' @param mode One of `MST_LENGTH_MODES`.
#' @param spread Numeric. The control's value; 15 is unity.
#' @param shorten Logical. Apply the long-branch cap.
#' @param cap_mult Numeric. Longest edge, as a multiple of the median, before it
#'   is capped and marked shortened. Defaults to `MST_MAX_EDGE_MULT`, the value
#'   the control panel itself is calibrated to.
#' @return List with `length` (numeric px) and `shortened` (logical).
#' @export
mst_edge_lengths <- function(
  weights,
  mode = "log",
  spread = 15,
  shorten = TRUE,
  cap_mult = MST_MAX_EDGE_MULT
) {
  n <- length(weights)
  if (!n) {
    return(list(length = numeric(0), shortened = logical(0)))
  }
  w <- as.numeric(weights)
  w[!is.finite(w) | w < 0] <- 0
  factor <- .clamp(as.numeric(spread %||% 15) / 15, 0.2, 4)
  base <- MST_BASE_EDGE_PX * factor

  raw <- switch(
    mode %||% "log",
    uniform = rep(1, n),
    real = w,
    log = log1p(w),
    log1p(w)
  )
  positive <- raw[raw > 0]
  med <- if (length(positive)) median(positive) else 1
  if (!is.finite(med) || med <= 0) {
    med <- 1
  }
  len <- base * raw / med

  floor_px <- base * MST_MIN_EDGE_FRAC
  cap_px <- base * max(as.numeric(cap_mult %||% MST_MAX_EDGE_MULT), 1)
  # Reported before the floor is applied, because a floored edge is still drawn
  # in proportion to its neighbours at the short end; it is only the long end
  # that stops being readable as a distance at all.
  shortened <- if (isTRUE(shorten)) len > cap_px else rep(FALSE, n)
  len <- pmax(len, floor_px)
  if (isTRUE(shorten)) {
    len <- pmin(len, cap_px)
  }
  list(length = len, shortened = shortened)
}

# --- 2. Layout ---------------------------------------------------------------

# Adjacency lists for an undirected tree, in vertex-index space. Built by one
# sort rather than by appending per edge: the latter is quadratic in the degree,
# and a hub node in a cgMLST MST can carry forty edges.
.adjacency <- function(f, t, len, n) {
  nb <- vector("list", n)
  wt <- vector("list", n)
  ends <- c(f, t)
  others <- c(t, f)
  lens <- c(len, len)
  runs <- split(seq_along(ends), ends)
  for (key in names(runs)) {
    i <- as.integer(key)
    nb[[i]] <- others[runs[[key]]]
    wt[[i]] <- lens[runs[[key]]]
  }
  list(nb = nb, wt = wt)
}

# Hop distances from one vertex.
.bfs <- function(nb, n, s) {
  d <- rep(NA_integer_, n)
  d[s] <- 0L
  queue <- integer(n)
  queue[[1]] <- s
  tail <- 1L
  head_i <- 1L
  while (head_i <= tail) {
    v <- queue[[head_i]]
    head_i <- head_i + 1L
    for (u in nb[[v]]) {
      if (is.na(d[u])) {
        d[u] <- d[v] + 1L
        tail <- tail + 1L
        queue[[tail]] <- u
      }
    }
  }
  d
}

# Where the middle of the picture goes.
#
# The graph centre (minimum eccentricity), so the drawing radiates outward and
# the deepest branch is as short as the topology allows. Among equally central
# vertices the one carrying the most isolates wins, then the first by index —
# the layout has to be reproducible, because a saved analysis has to reopen as
# the same picture.
.center_node <- function(nb, n, weight = NULL) {
  if (n <= 2L) {
    return(1L)
  }
  ecc <- if (n <= 800L) {
    vapply(
      seq_len(n),
      function(s) max(.bfs(nb, n, s), na.rm = TRUE),
      integer(1)
    )
  } else {
    # Double sweep: the midpoint of a longest path approximates the centre in
    # O(n) rather than O(n^2). A 2000-node MST is not worth four million BFS
    # steps in R for an exactness nobody can see.
    d1 <- .bfs(nb, n, 1L)
    a <- which.max(d1)
    da <- .bfs(nb, n, a)
    b <- which.max(da)
    db <- .bfs(nb, n, b)
    pmax(da, db)
  }
  best <- which(ecc == min(ecc))
  if (length(best) > 1L && !is.null(weight)) {
    best <- best[weight[best] == max(weight[best])]
  }
  best[[1]]
}

# The node the drawing is fanned out from: the busiest one.
#
# The root is the only node whose children share a full circle (MST_MAX_FAN). A
# cgMLST MST is star-shaped — the 991-isolate reference collection has one node
# with a hundred branches — and that hub needs all of it.
# Ties go to the more central node, then to the one holding more isolates; a
# tree with no node of degree three (a path) keeps the plain centre.
.root_node <- function(nb, n, weight = NULL) {
  deg <- lengths(nb)
  if (n <= 2L || max(deg) < 3L) {
    return(.center_node(nb, n, weight))
  }
  hubs <- which(deg == max(deg))
  if (length(hubs) > 1L) {
    # Double-sweep eccentricity, as in .center_node(): exact enough to break a
    # tie and linear rather than one search per hub.
    da <- .bfs(nb, n, which.max(.bfs(nb, n, 1L)))
    db <- .bfs(nb, n, which.max(da))
    ecc <- pmax(da, db)[hubs]
    central <- !is.na(ecc) & ecc == suppressWarnings(min(ecc, na.rm = TRUE))
    if (any(central)) {
      hubs <- hubs[central]
    }
  }
  if (length(hubs) > 1L && !is.null(weight)) {
    hubs <- hubs[weight[hubs] == max(weight[hubs])]
  }
  hubs[[1]]
}

# The node whose largest limb is smallest: the middle of the tree by node count.
# Rooted here a collection with several big hubs shares the full circle between
# them, where rooting at the busiest hub hands the others half of it.
.balance_node <- function(tree) {
  n <- length(tree$parent)
  largest <- rep(0L, n)
  for (v in tree$order[-1]) {
    p <- tree$parent[[v]]
    largest[[p]] <- max(largest[[p]], tree$size[[v]])
  }
  worst <- pmax(largest, length(tree$order) - tree$size)
  tree$order[[which.min(worst[tree$order])]]
}

# The tree hung from `root`: parent, incoming branch length, depth, children,
# nodes per limb, and the order that visits every parent before its children.
# compute_mst() cannot produce a disconnected graph, but a hand-built one in a
# test could, and laying out the reachable part beats dropping vertices.
.hang_tree <- function(adj, n, root) {
  parent <- rep(NA_integer_, n)
  plen <- numeric(n)
  depth <- integer(n)
  children <- vector("list", n)
  order <- integer(n)
  order[[1]] <- root
  tail <- 1L
  head_i <- 1L
  while (head_i <= tail) {
    v <- order[[head_i]]
    head_i <- head_i + 1L
    down <- !adj$nb[[v]] %in% parent[[v]]
    kids <- adj$nb[[v]][down]
    if (length(kids)) {
      children[[v]] <- kids
      parent[kids] <- v
      plen[kids] <- adj$wt[[v]][down]
      depth[kids] <- depth[[v]] + 1L
      order[tail + seq_along(kids)] <- kids
      tail <- tail + length(kids)
    }
  }
  order <- order[seq_len(tail)]
  size <- rep(1L, n)
  for (v in rev(order)) {
    size[[v]] <- 1L + sum(size[children[[v]]])
  }
  list(
    parent = parent,
    plen = plen,
    depth = depth,
    children = children,
    order = order,
    size = size,
    root = root
  )
}

# Lowest and highest angle per ring and limb, from spans given one by one.
.ring_extent <- function(key, lo, hi, limbs) {
  low <- matrix(Inf, MST_PACK_RINGS, limbs)
  high <- matrix(-Inf, MST_PACK_RINGS, limbs)
  # The last write to a cell wins, so the extreme is written last.
  o <- order(lo, decreasing = TRUE)
  low[key[o]] <- lo[o]
  o <- order(hi)
  high[key[o]] <- hi[o]
  list(lo = low, hi = high)
}

# The outline of every limb hanging from a node, as seen from that node: which
# angles it covers in each of MST_PACK_RINGS rings around it. The node is the
# origin and every limb points along angle 0.
#
# Two outlines come back. `lines_*` is the branches alone, which must not
# overlap or two of them would cross. `full_*` adds the nodes at their drawn
# size plus half the gap, which is what keeps a node off another node and off a
# branch that is not its own.
#
# `x`, `y` are the nodes, `ux`, `uy` the upper end of the branch reaching each,
# `reach` the node's radius plus half the gap, `limb` the limb it belongs to.
.limb_outlines <- function(ux, uy, x, y, reach, limb, limbs, rings) {
  dx <- x - ux
  dy <- y - uy
  len2 <- pmax(dx^2 + dy^2, 1e-12)
  # Along a straight line the angle only ever turns one way, and the distance
  # falls to the closest point and rises after it. Cut there, each half meets a
  # ring boundary once, so its ends inside a ring bound its angles exactly.
  near <- -(ux * dx + uy * dy) / len2
  cut <- pmin(1, pmax(0, near))
  off2 <- (ux + near * dx)^2 + (uy + near * dy)^2
  i <- rep(seq_along(x), 2L)
  side <- rep(c(-1, 1), each = length(x))
  from <- c(rep(0, length(x)), cut)
  to <- c(cut, rep(1, length(x)))
  used <- to - from > 1e-9
  i <- i[used]
  side <- side[used]
  from <- from[used]
  to <- to[used]
  dist_at <- function(s) sqrt((ux[i] + s * dx[i])^2 + (uy[i] + s * dy[i])^2)
  d_from <- dist_at(from)
  d_to <- dist_at(to)
  inner <- pmin(d_from, d_to)
  outer <- pmax(d_from, d_to)

  first <- findInterval(inner, rings, all.inside = TRUE)
  last <- findInterval(outer, rings, all.inside = TRUE)
  piece <- rep(seq_along(i), last - first + 1L)
  ring <- sequence(last - first + 1L, from = first)
  e <- i[piece]
  angle_at <- function(r) {
    s <- near[e] + side[piece] * sqrt(pmax(r^2 - off2[e], 0) / len2[e])
    s <- pmin(to[piece], pmax(from[piece], s))
    px <- ux[e] + s * dx[e]
    py <- uy[e] + s * dy[e]
    a <- atan2(py, px)
    # The hanging node itself has no direction.
    a[px^2 + py^2 < 1e-12] <- NA
    a
  }
  a <- angle_at(pmax(rings[ring], inner[piece]))
  b <- angle_at(pmin(rings[ring + 1L], outer[piece]))
  a[is.na(a)] <- b[is.na(a)]
  b[is.na(b)] <- a[is.na(b)]
  ok <- !is.na(a)
  lines <- .ring_extent(
    ((limb[e] - 1L) * MST_PACK_RINGS + ring)[ok],
    pmin(a, b)[ok],
    pmax(a, b)[ok],
    limbs
  )

  d <- sqrt(x^2 + y^2)
  a <- atan2(y, x)
  half <- asin(pmin(1, reach / pmax(d, 1e-9)))
  first <- findInterval(pmax(d - reach, 0), rings, all.inside = TRUE)
  last <- findInterval(d + reach, rings, all.inside = TRUE)
  j <- rep(seq_along(d), last - first + 1L)
  ring <- sequence(last - first + 1L, from = first)
  dots <- .ring_extent(
    (limb[j] - 1L) * MST_PACK_RINGS + ring,
    a[j] - half[j],
    a[j] + half[j],
    limbs
  )
  list(
    lines_lo = lines$lo,
    lines_hi = lines$hi,
    full_lo = pmin(lines$lo, dots$lo),
    full_hi = pmax(lines$hi, dots$hi)
  )
}

# Seat limbs side by side in the order given, each turned just far enough to
# clear everything already seated in every ring. Returns the turn of each and
# the angle the whole fan takes up, counted ring by ring, so a closed circle is
# judged by where its last limb really meets its first.
.seat_limbs <- function(lo, hi, order, min_turn) {
  front <- rep(-Inf, MST_PACK_RINGS)
  back <- rep(Inf, MST_PACK_RINGS)
  turn <- numeric(length(order))
  last <- -Inf
  for (q in seq_along(order)) {
    i <- order[[q]]
    at <- if (q == 1L) 0 else max(front - lo[, i], last + min_turn)
    turn[[q]] <- at
    last <- at
    front <- pmax(front, hi[, i] + at)
    back <- pmin(back, lo[, i] + at)
  }
  list(turn = turn, span = max(front - back, 0))
}

# Three ways to order the limbs of a fan, by `size`.
#
# Largest in the middle and smaller ones to either side: the limb that carries
# on runs straight ahead, which is what gives a drawing its spokes.
.order_petal <- function(size) {
  o <- order(-size)
  even <- seq_along(o) %% 2L == 0L
  c(rev(o[even]), o[!even])
}
# Each next largest in the widest space left between the larger ones, so that
# the heavy limbs of the root end up all around the circle.
.order_around <- function(size) {
  n <- length(size)
  slot <- vapply(
    seq_len(n) - 1L,
    function(i) {
      at <- 0
      step <- 0.5
      while (i > 0L) {
        at <- at + step * (i %% 2L)
        i <- i %/% 2L
        step <- step / 2
      }
      at
    },
    numeric(1)
  )
  order(-size)[order(slot)]
}
# Large and small in turn, which packs tightest: a short branch fits in the
# space between two long ones.
.order_weave <- function(size) {
  o <- order(-size)
  half <- ceiling(length(o) / 2)
  out <- integer(length(o))
  out[seq(1L, length(o), by = 2L)] <- o[seq_len(half)]
  if (length(o) > 1L) {
    out[seq(2L, length(o), by = 2L)] <- o[-seq_len(half)]
  }
  out
}

# Pack a hung tree so that no two branches cross, at exact branch lengths.
#
# From the tips in: each node's limbs are already drawn, so their real outlines
# are known, and they are seated side by side around it (.seat_limbs()). Every
# limb then has angles of its own in every ring, which is why nothing in one
# can touch anything in another. What GrapeTree's layout does with a sector per
# limb, this does with the limb's outline, which wastes far less of the circle.
#
# A fan that needs more angle than it has gives up the space around its nodes
# first (`squeeze`, 1 = all of it kept), and never the space that keeps its
# branches apart. If even that does not fit, or a limb reaches back past the
# node it hangs from, the widest fans further out are closed and the limbs
# affected are drawn again, in passes over the tree. The least squeezed pass is
# the answer.
#
# `strict` gives up (NULL) unless the first pass needed no squeezing at all.
.pack_tree <- function(tree, radius, gap, cl, min_fan, strict = FALSE) {
  n <- length(tree$parent)
  size <- tree$size
  root <- tree$root
  room <- rep(MST_MAX_FAN, n)
  # What drawing a fan leaves behind for the ones above it and the next pass.
  state <- new.env(parent = emptyenv())
  state$limbs <- vector("list", n)
  state$span <- numeric(n)
  state$squeeze <- rep(1, n)
  state$close_by <- rep(1, n)
  state$invalid <- rep(FALSE, n)
  dirty <- rep(TRUE, n)

  # Ask the widest fans of a limb to close by a factor in the next pass.
  close_limb <- function(b, by) {
    at <- state$limbs[[b]]$id
    at <- at[state$span[at] >= 0.6 * max(state$span[at])]
    state$close_by[at] <- pmin(state$close_by[at], by)
  }

  draw_fan <- function(v) {
    state$invalid[[v]] <- FALSE
    kids <- tree$children[[v]]
    m <- length(kids)
    if (!m) {
      state$limbs[[v]] <- list(id = v, x = 0, y = 0)
      return(invisible(NULL))
    }
    is_root <- v == root
    have <- if (is_root) 2 * pi else room[[v]]
    count <- size[kids]
    limb <- rep(seq_len(m), count)
    id <- unlist(lapply(state$limbs[kids], `[[`, "id"))
    x <- unlist(lapply(state$limbs[kids], `[[`, "x")) + tree$plen[kids][limb]
    y <- unlist(lapply(state$limbs[kids], `[[`, "y"))
    angle <- atan2(y, x)
    if (any(abs(angle) > MST_LIMB_SIDE)) {
      widest <- vapply(split(abs(angle), limb), max, numeric(1))
      for (i in which(widest > MST_LIMB_SIDE & count > 1L)) {
        close_limb(kids[[i]], .clamp(MST_LIMB_SIDE / widest[[i]], 0.6, 0.92))
        state$invalid[[v]] <- TRUE
      }
    }

    # One limb has nothing to be kept apart from.
    if (m == 1L) {
      state$squeeze[[v]] <- 1
      at <- -mean(range(angle))
      state$limbs[[v]] <- list(
        id = c(v, id),
        x = c(0, x * cos(at) - y * sin(at)),
        y = c(0, x * sin(at) + y * cos(at))
      )
      return(invisible(NULL))
    }

    up <- match(tree$parent[id], id)
    ux <- ifelse(is.na(up), 0, x[up])
    uy <- ifelse(is.na(up), 0, y[up])
    reach <- radius[id] + gap / 2
    # Finer rings close in, where a pixel is a wider angle.
    rings <- seq(0, 1, length.out = MST_PACK_RINGS + 1L)^1.5 *
      max(sqrt(x^2 + y^2) + reach) * 1.0001
    out <- .limb_outlines(ux, uy, x, y, reach, limb, m, rings)
    slack <- pmin(MST_LINE_SLACK / rings[-1], 0.02, 0.1 * have / m)
    out$full_lo <- pmin(out$full_lo, out$lines_lo - slack)
    out$full_hi <- pmax(out$full_hi, out$lines_hi + slack)

    heft <- count + tree$plen[kids] / max(tree$plen[kids])
    orders <- list(
      if (is_root) .order_around(heft) else .order_petal(heft),
      .order_weave(heft)
    )
    if (!is.na(cl[[v]])) {
      # A cluster's own branches stay together, the ones leaving it to the
      # sides, so that its region is one shape with nothing foreign inside.
      orders <- lapply(orders, function(o) {
        own <- cl[kids[o]] %in% cl[[v]]
        leaving <- o[!own]
        left <- seq_along(leaving) <= length(leaving) / 2
        c(leaving[left], o[own], leaving[!left])
      })
    }
    seat <- .seat_limbs(out$full_lo, out$full_hi, orders[[1]], 1e-3)
    order <- orders[[1]]
    if (seat$span > have) {
      woven <- .seat_limbs(out$full_lo, out$full_hi, orders[[2]], 1e-3)
      if (woven$span < 0.97 * seat$span) {
        seat <- woven
        order <- orders[[2]]
      }
    }

    turn <- seat$turn
    state$squeeze[[v]] <- 1
    if (seat$span > have) {
      wide <- kids[count > 1L]
      bare <- .seat_limbs(out$lines_lo, out$lines_hi, order, 1e-4)
      if (bare$span >= 0.999 * have) {
        state$invalid[[v]] <- TRUE
        for (b in wide) {
          close_limb(b, .clamp(0.95 * have / bare$span, 0.5, 0.92))
        }
      } else {
        for (b in wide[state$span[wide] > min_fan]) {
          by <- max(min_fan / state$span[[b]], .clamp(have / seat$span, 0.7, 0.95))
          state$close_by[[b]] <- min(state$close_by[[b]], by)
        }
      }
      # Every seating keeps the branches apart, so any mix of two does. The
      # space around the nodes goes first, the slack for rounding after it.
      least <- .seat_limbs(
        out$lines_lo - slack,
        out$lines_hi + slack,
        order,
        1e-4
      )
      if (least$span >= have) {
        state$squeeze[[v]] <- 0
        seat <- least
        least <- bare
      }
      keep <- .clamp(
        (have - least$span) / max(seat$span - least$span, 1e-9),
        0,
        1
      )
      if (state$squeeze[[v]] > 0) {
        state$squeeze[[v]] <- keep
      }
      turn <- least$turn + keep * (seat$turn - least$turn)
    } else if (is_root) {
      turn <- turn + (seq_len(m) - 1) * (have - seat$span) / m
    }

    at <- numeric(m)
    at[order] <- turn
    if (!is_root) {
      at <- at - mean(range(at[limb] + angle))
    }
    cs <- cos(at)[limb]
    sn <- sin(at)[limb]
    state$limbs[[v]] <- list(
      id = c(v, id),
      x = c(0, x * cs - y * sn),
      y = c(0, x * sn + y * cs)
    )
    state$span[[v]] <- diff(range(at))
    invisible(NULL)
  }

  best <- NULL
  stale <- 0L
  fans <- lengths(tree$children)
  for (pass in seq_len(MST_PACK_PASSES)) {
    state$close_by[] <- 1
    for (v in rev(tree$order)) {
      if (dirty[[v]]) {
        draw_fan(v)
        if (v != root) {
          dirty[[tree$parent[[v]]]] <- TRUE
        }
      }
    }
    dirty[] <- FALSE
    if (!any(state$invalid)) {
      lost <- sum((1 - state$squeeze) * fans)
      if (is.null(best) || lost < best$lost - 1e-6) {
        best <- c(state$limbs[[root]], lost = lost)
        stale <- 0L
      } else {
        stale <- stale + 1L
      }
      if (lost == 0 || stale >= 4L) {
        break
      }
    }
    if (strict) {
      return(NULL)
    }
    # Once there is an answer, a few passes may still improve on it.
    if (!is.null(best) && pass >= MST_PACK_TRIES) {
      break
    }
    shut <- which(state$close_by < 1 & state$span > 1e-6)
    if (!length(shut)) {
      break
    }
    room[shut] <- pmin(room[shut], state$span[shut]) * state$close_by[shut]
    dirty[shut] <- TRUE
  }
  # Nothing settled: the last state, ranked behind any drawing that did.
  best %||% c(state$limbs[[root]], lost = n)
}

# How large a drawing is: the height of the smallest 3:2 frame it fits in at any
# rotation, which is what decides how far the view has to zoom out.
.drawing_size <- function(x, y) {
  min(vapply(
    seq(0, 165, by = 15) * pi / 180,
    function(a) {
      max(
        diff(range(x * cos(a) - y * sin(a))) / 1.5,
        diff(range(x * sin(a) + y * cos(a)))
      )
    },
    numeric(1)
  ))
}

#' Crossing-free radial coordinates for an MST, at exact branch lengths.
#'
#' Every limb is packed by its real outline and given angles of its own around
#' the node it hangs from (`.pack_tree()`), so no two branches can cross. A
#' crossing in a tree is a false relationship: two lineages appear to touch
#' where there is no edge. A node drawn on top of a branch that is not its own
#' is the same false statement, so the nodes keep a gap to every other node and
#' branch as well, wherever the branch lengths leave the room.
#'
#' The gap is as wide as the tree allows. It is tried from the widest down, both
#' from the busiest node (`.root_node()`) and from the middle of the tree
#' (`.balance_node()`), and of the first drawings in which everything is clear
#' the one that is both open and compact is taken. A collection too dense for
#' that at any gap gives up space around its
#' nodes, evenly within a fan, but never the crossings: at a given length only
#' so many nodes of a given size fit around a hub. `mst_fit_drawing()` reads
#' what was given up from the `crowding` attribute and draws smaller nodes.
#'
#' @param from,to Character vectors of edge endpoints (node ids).
#' @param edge_len Numeric vector of edge lengths in pixels.
#' @param ids Character vector of every node id, in output order.
#' @param weight Optional numeric per node (isolate counts), for the root choice.
#' @param cluster Optional cluster name per node in `ids` order, NA for none.
#'   A cluster's branches are kept next to each other.
#' @param radius Optional drawn node radii, in the same units as `edge_len`.
#' @return Data frame of `id`, `x`, `y`, `depth` (hops from the root) and
#'   `root` (logical). Its `crowding` attribute is the share of nodes that had
#'   to give up the space around them, 0 when nothing did.
#' @export
mst_layout <- function(
  from,
  to,
  edge_len,
  ids,
  weight = NULL,
  cluster = NULL,
  radius = NULL
) {
  n <- length(ids)
  idx <- setNames(seq_len(n), ids)
  f <- unname(idx[as.character(from)])
  t <- unname(idx[as.character(to)])
  keep <- !is.na(f) & !is.na(t)
  f <- f[keep]
  t <- t[keep]
  len <- as.numeric(edge_len)[keep]
  if (!length(f)) {
    return(data.frame(
      id = as.character(ids),
      x = rep(0, n),
      y = rep(0, n),
      depth = rep(0L, n),
      root = seq_len(n) == 1L,
      stringsAsFactors = FALSE
    ))
  }

  adj <- .adjacency(f, t, len, n)
  hub <- .hang_tree(adj, n, .root_node(adj$nb, n, weight))
  trees <- list(hub)
  middle <- .balance_node(hub)
  if (middle != hub$root) {
    trees <- c(trees, list(.hang_tree(adj, n, middle)))
  }
  cl <- if (is.null(cluster)) rep(NA_character_, n) else as.character(cluster)
  rad <- rep_len(as.numeric(radius %||% 0), n)
  # Without node sizes there is still a drawing to space out.
  unit <- max(rad, 0.02 * median(len))
  gaps <- unit * if (n > MST_PACK_LARGE) MST_NODE_GAPS_LARGE else MST_NODE_GAPS

  # The first gap everything is clear at, from either root, and the one after it:
  # a tighter drawing is worth having when it can be shown that much larger.
  packed <- NULL
  most <- 0
  left <- 2L
  for (gap in gaps) {
    for (candidate in trees) {
      tried <- .pack_tree(candidate, rad, gap, cl, MST_MIN_FAN[[1]], strict = TRUE)
      if (is.null(tried)) {
        next
      }
      worth <- (gap / unit)^MST_GAP_WORTH / .drawing_size(tried$x, tried$y)
      if (worth > most) {
        most <- worth
        packed <- tried
        tree <- candidate
      }
    }
    if (!is.null(packed)) {
      left <- left - 1L
    }
    if (left == 0L) {
      break
    }
  }
  if (is.null(packed)) {
    for (candidate in trees) {
      for (min_fan in MST_MIN_FAN) {
        tried <- .pack_tree(candidate, rad, min(gaps), cl, min_fan)
        if (is.null(packed) || tried$lost < packed$lost) {
          packed <- tried
          tree <- candidate
        }
      }
    }
  }
  x <- numeric(n)
  y <- numeric(n)
  x[packed$id] <- packed$x
  y[packed$id] <- packed$y
  out <- data.frame(
    id = ids,
    x = x - mean(range(x)),
    y = y - mean(range(y)),
    depth = tree$depth,
    root = seq_len(n) == tree$root,
    stringsAsFactors = FALSE
  )
  attr(out, "crowding") <- packed$lost / n
  out
}

# Orientation of the triangle a-b-c, with a tolerance scaled to the
# coordinates. Without the tolerance three nodes that are collinear to within
# floating-point noise — a path, which this layout draws as a straight ray on
# purpose — report as a crossing.
.orient <- function(ax, ay, bx, by, cx, cy, eps) {
  v <- (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
  if (abs(v) <= eps) 0 else sign(v)
}

#' Count edge pairs that cross, for a laid-out MST.
#'
#' Exists to be asserted on rather than displayed: `mst_layout()` claims to
#' produce no crossings, and such a claim is worth exactly as much as the test
#' that checks it. O(edges^2), so a test helper and a diagnostic, not part of a
#' render.
#'
#' @param coords Data frame from `mst_layout()`.
#' @param from,to Edge endpoints.
#' @return Integer count of crossing pairs.
#' @export
mst_count_crossings <- function(coords, from, to) {
  ix <- setNames(seq_len(nrow(coords)), coords$id)
  f <- unname(ix[as.character(from)])
  t <- unname(ix[as.character(to)])
  m <- length(f)
  if (m < 2L) {
    return(0L)
  }
  eps <- 1e-9 * max(abs(c(coords$x, coords$y, 1)))^2
  x <- coords$x
  y <- coords$y
  count <- 0L
  for (i in seq_len(m - 1L)) {
    for (j in seq.int(i + 1L, m)) {
      if (f[[i]] %in% c(f[[j]], t[[j]]) || t[[i]] %in% c(f[[j]], t[[j]])) {
        next
      }
      d1 <- .orient(x[f[j]], y[f[j]], x[t[j]], y[t[j]], x[f[i]], y[f[i]], eps)
      d2 <- .orient(x[f[j]], y[f[j]], x[t[j]], y[t[j]], x[t[i]], y[t[i]], eps)
      d3 <- .orient(x[f[i]], y[f[i]], x[t[i]], y[t[i]], x[f[j]], y[f[j]], eps)
      d4 <- .orient(x[f[i]], y[f[i]], x[t[i]], y[t[i]], x[t[j]], y[t[j]], eps)
      if (d1 * d2 < 0 && d3 * d4 < 0) {
        count <- count + 1L
      }
    }
  }
  count
}

#' Rotate a laid-out MST about its own centre.
#'
#' A rigid rotation of `mst_layout()`'s coordinates. It changes nothing about
#' the tree — no length, no angle between siblings, no crossing, since a
#' rotation is an isometry — only which compass direction the root faces on the
#' canvas. That is worth controlling: the equal-angle layout's starting
#' direction falls out of vertex index order, not out of anything about the
#' data, and the default orientation routinely puts the branch a reader cares
#' about under the legend or off at an awkward diagonal.
#'
#' @param coords Data frame from `mst_layout()`.
#' @param degrees Numeric rotation, clockwise on screen, in degrees.
#' @return `coords` with `x`/`y` rotated.
#' @export
mst_rotate <- function(coords, degrees = 0) {
  theta <- ((as.numeric(degrees %||% 0) %% 360) * pi) / 180
  if (!nrow(coords) || theta == 0) {
    return(coords)
  }
  # Screen y grows downward, so the standard counter-clockwise rotation matrix
  # reads as clockwise once it is drawn — which is the direction the slider is
  # labelled for.
  cs <- cos(theta)
  sn <- sin(theta)
  x <- coords$x
  y <- coords$y
  coords$x <- x * cs - y * sn
  coords$y <- x * sn + y * cs
  coords
}

# Lifts nodes so that no branch is drawn exactly level. vis-network moves a
# rotated edge label onto its branch only when the label's angle is non-zero;
# a branch running exactly level from right to left has angle 0, so its
# distance was written at the canvas origin instead — an orphaned number in
# empty space. vis-network also keeps only the integer part of a position, so
# any two ends sharing a whole-number height are level, which in a crowded
# drawing is common. Expects whole-number heights. Repeated because lifting a
# node can level the next branch along a level chain; bounded by the branch
# count.
.unlevel_branches <- function(y, from, to) {
  for (i in seq_along(from)) {
    level <- which(y[from] == y[to])
    if (!length(level)) {
      break
    }
    y[to[level]] <- y[to[level]] + MST_LEVEL_NUDGE
  }
  y
}

# --- 3. Controls fitted to the data ------------------------------------------

#' Control values the fit returns for a small MST — and so the values the
#' sliders are declared with.
#'
#' Kept in one place for the same reason `TREE_FIT_DEFAULTS` is: these are the
#' fit's calibration anchor (`mst_auto_layout()` returns exactly these at the
#' default spread), and a slider declared with anything else would quietly move
#' the anchor.
#' @export
MST_FIT_DEFAULTS <- list(
  node_size = 23,
  node_size_min = 10,
  node_size_max = 23,
  node_font_size = 13,
  edge_font_size = 20,
  spread = 15,
  length_mode = "log",
  show_label = TRUE,
  show_edge_label = TRUE,
  label_lines = 3L
)

#' Fit the size controls to the graph that was just computed.
#'
#' The MST's own numbers decide these, not the panel: a node radius is legible
#' only relative to the shortest edge beside it (`MST_NODE_EDGE_FRAC`), and the
#' shortest edge follows from the weight distribution and the spread. So the
#' sizes are a *ratio* fit, and what the isolate count changes is not the sizes
#' but whether labels can be drawn at all — a 186-node MST fitted to the panel
#' shows 186 labels at two millimetres, which is the smear in the old default.
#'
#' @param n_nodes Integer. Nodes in the MST (merged groups, not isolates).
#' @param weights Numeric edge weights.
#' @param mode Length transform, or NULL to fit one with `mst_length_mode()`.
#' @param spread Numeric spread control value.
#' @param label_chars Numeric. Characters the longest node label runs to.
#' @return List of fitted control values, plus `labels_legible`.
#' @export
mst_auto_layout <- function(
  n_nodes,
  weights = numeric(0),
  mode = NULL,
  spread = MST_FIT_DEFAULTS$spread,
  label_chars = 12
) {
  n <- max(as.integer(n_nodes %||% 1L), 1L)
  mode <- mode %||% mst_length_mode(weights)
  lens <- mst_edge_lengths(weights, mode, spread)$length
  shortest <- if (length(lens)) min(lens) else MST_BASE_EDGE_PX
  typical <- if (length(lens)) median(lens) else MST_BASE_EDGE_PX

  r_max <- .clamp(round(shortest * MST_NODE_EDGE_FRAC), 6, 40)
  r_min <- .clamp(round(r_max * 0.42), 4, r_max)
  font <- .clamp(round(r_max * 0.55), 8, 20)

  # A label is written *under* its node and centred on it, so what it collides
  # with is the label of the next node along — and how much room that leaves is
  # the distance between them. Which means the label *source* decides this as
  # much as the node count does: 37 nodes labelled with their host species fit
  # comfortably, and the same 37 labelled with 35-character assembly accessions
  # are a solid block of text. Both of the things the user can do about it —
  # pick a shorter source, or raise the spread — feed back through this, so the
  # labels come back on by themselves once there is room.
  label_px <- max(as.numeric(label_chars %||% 12), 1) * font * TEXT_EM
  labels_legible <- n <= MST_LABEL_MAX_NODES &&
    label_px <= typical * LABEL_ROOM
  list(
    node_size = r_max,
    node_size_min = r_min,
    node_size_max = r_max,
    node_font_size = font,
    edge_font_size = .clamp(round(font * 1.5), 8, 22),
    spread = spread,
    length_mode = mode,
    show_label = labels_legible,
    show_edge_label = length(lens) <= MST_EDGE_LABEL_MAX,
    # Isolate names per merged node before the label says "+ n more". One
    # merged node in the reference database holds fifteen accessions, and a
    # fifteen-line label is a column of text through the middle of the drawing.
    label_lines = if (n <= 25L) 3L else 1L,
    labels_legible = labels_legible
  )
}

# --- 3b. The fit against the drawing ------------------------------------------
#
# mst_auto_layout() fits sizes to the edge lengths alone. What decides whether a
# drawing is legible is the drawing: how many nodes share its area, how far the
# view has to zoom out to show all of it, and where the cluster names land. So
# the full fit lays the tree out and measures it, the way the Tree engine fits
# to its canvas. All sizes on the canvas are in graph units, which vis.js scales
# by the zoom; type is judged by what that zoom makes of it on paper.

#' Width, in inches, the MST is assumed to be printed at: a two-column journal
#' figure, as the Epi canvas is. The export draws exactly what is on screen, so
#' a label is legible when it would reach `MIN_PRINT_PT` at this width.
#' @export
MST_PRINT_IN <- 7

#' Height over width of the page a print target opens on, and the range offered.
#' @export
MST_PAGE_ASPECT <- 0.6

#' @export
MST_PAGE_ASPECT_RANGE <- c(0.3, 2.5)

# Room, in canvas pixels, kept between the drawing and the canvas edge, and the
# band the two-line caption takes at the foot (two 16px lines, 4px padding top
# and bottom, 6px off the edge — see .caption_js).
MST_FIT_MARGIN_PX <- 12
MST_CAPTION_PX <- 46
MST_CAPTION_FONT_PX <- 12

# The furthest the view zooms in to fill the canvas. vis.js's own fit stops at
# 1, which left a small tree floating in the middle of an empty panel.
MST_MAX_ZOOM <- 10

# And the furthest out, where the legend leaves the drawing no room at all.
MST_MIN_ZOOM <- 1e-4

# Zoom the fit aims for on a small tree, by lengthening every branch (the
# spread). Above 1 the canvas magnifies graph units, and the smallest font and
# node the sliders allow turn into large type on screen.
MST_ZOOM_TARGET <- 1

# Largest node radius as a share of the radius of the disc each node would get
# if the drawing's area were shared out evenly. At 0.19 the 972-node reference
# collection was first drawn with no overlapping pair.
MST_NODE_DENSITY_FRAC <- 0.19

# Largest node radius on screen, as a share of the canvas width.
MST_NODE_MAX_FRAC <- 0.016

# Cluster region width as a share of the largest node radius, so a busier
# drawing, which fits smaller nodes, draws narrower regions with them.
MST_CLUSTER_PAD_FRAC <- 0.8

# Type sizes the fit aims for on paper at MST_PRINT_IN, in points.
MST_LABEL_PT <- 7
MST_EDGE_LABEL_PT <- 6.5
MST_CLUSTER_LABEL_PT <- 8

# Range the node- and edge-label font search tries, in graph units — the same
# span the two sliders cover. A search that could only ever land on 30 (the
# old single-formula ceiling) is why a large collection's labels always drew
# at the slider maximum instead of whatever size the drawing had room for.
MST_FONT_MIN <- 6L
MST_FONT_MAX <- 30L

# Share of its own branch an allelic-distance label may take up. It is drawn
# sitting on the line, so unlike a node label — which sits in open space below
# the node — it can run onto the nodes at either end of its own branch; kept
# under 1 for a margin at both ends.
MST_EDGE_LABEL_ROOM <- 0.85

# Mean advance of the bold sans-serif the cluster names are set in, in ems.
MST_CLUSTER_LABEL_EM <- 0.62

# More cluster names than this are a second legend written over the drawing.
MST_CLUSTER_LABEL_MAX <- 30L

# Nodes a cluster name may cover on average before the drawing is too busy to
# write names over.
MST_CLUSTER_LABEL_BUSY <- 2

# The canvas as width and height, from whatever the browser reported. 16:9 is
# only the fallback's shape; the canvas itself fills its panel.
.canvas_size <- function(canvas_px) {
  px <- suppressWarnings(as.numeric(unlist(canvas_px)))
  px <- px[is.finite(px)]
  w <- if (length(px) >= 1L && px[[1]] >= 200) px[[1]] else 1200
  h <- if (length(px) >= 2L && px[[2]] >= 200) px[[2]] else w * 9 / 16
  c(w, h)
}

# The printed page in canvas pixels: how many a point of it takes, and what the
# three things painted in pixels rather than graph units - the legend's type, the
# caption's and the legend's strokes - have to measure to hold a print target
# (rule P1). Without one the page is MST_PRINT_IN wide and holds nothing but the
# sizes the engine has on screen. With one those do not apply: 16px is 8 pt on a
# wide canvas and 12 pt on a narrow one, and the figure is read on paper.
.page_px <- function(opts) {
  print <- opts$print
  per_pt <- .canvas_size(opts$canvas_px)[[1]] / ((print$width_in %||% MST_PRINT_IN) * 72)
  text <- ceiling((print$text_pt %||% 0) * per_pt)
  # The size text is set at on paper where there is room, as cluster names are.
  want <- max(ceiling(MST_CLUSTER_LABEL_PT * per_pt), text)
  list(
    per_pt = per_pt,
    # Smallest and preferred. A pixel over, which notes are set under the keys.
    legend = if (is.null(print)) {
      c(MST_LEGEND_FONT_MIN_PX, MST_LEGEND_FONT_PX)
    } else {
      c(text, want) + 1
    },
    caption = if (is.null(print)) MST_CAPTION_FONT_PX else want,
    line = (print$line_pt %||% 0) * per_pt
  )
}

# The height a caption of `n` lines takes at the foot of the canvas
# (.caption_js); two lines at the usual size are MST_CAPTION_PX.
.caption_px <- function(n, font) if (n > 0L) n * (font + 4) + 14 else 0

# The caption's lines. Squeezed into the canvas by the browser where they are too
# long, which on a print target would be type narrower than the size it is set
# at, so there they are wrapped - beside the legend where that reaches down far
# enough to push the caption aside.
.caption_lines <- function(opts, mode, counts, weights, box = NULL) {
  lines <- c(
    mst_scale_caption(mode, opts$shorten_long, opts$cap_mult %||% MST_MAX_EDGE_MULT),
    mst_stats_caption(counts, weights)
  )
  if (is.null(opts$print)) {
    return(lines)
  }
  canvas <- .canvas_size(opts$canvas_px)
  beside <- if (!is.null(box) && box[[2]] > canvas[[2]] / 2) box[[1]] else 0
  chars <- (canvas[[1]] - beside - 36) / (.page_px(opts)$caption * TEXT_EM)
  strwrap(lines, max(floor(chars), 12))
}

# The zoom at which a `w` x `h` drawing fills the canvas, with the legend box
# (`legend`, width and height in pixels) beside it or above it — whichever
# leaves the larger drawing — and the caption band below (`caption`, its height in
# pixels, or whether there is the usual one). The browser runs the same
# arithmetic when it frames the drawing (.fit_view_js).
.fit_scale <- function(w, h, canvas, legend = NULL, caption = TRUE) {
  m <- MST_FIT_MARGIN_PX
  if (is.logical(caption)) {
    caption <- if (isTRUE(caption)) MST_CAPTION_PX else 0
  }
  bottom <- canvas[[2]] - m - caption
  right <- canvas[[1]] - m
  fill <- function(left, top) {
    min((right - left) / max(w, 1), (bottom - top) / max(h, 1))
  }
  if (is.null(legend)) {
    return(fill(m, m))
  }
  max(fill(m + legend[[1]], m), fill(m, m + legend[[2]]))
}

# The legend panel's size in pixels, estimated the way the browser lays it out
# (.drawn_js): the widest label, the solved columns and rows, and the gap left
# to the drawing.
.legend_box_px <- function(
  items,
  canvas,
  type_px = c(MST_LEGEND_FONT_MIN_PX, MST_LEGEND_FONT_PX)
) {
  if (!length(items)) {
    return(NULL)
  }
  geom <- mst_legend_layout(items, canvas, type_px)
  # Only a key's label stands behind a symbol; a header or a note starts at the
  # column's edge.
  needs <- vapply(
    geom$items,
    function(i) {
      nchar(i$label %||% "") * geom$font_size * TEXT_EM +
        if (identical(i$kind, "key")) geom$symbol_size * 2.2 else 0
    },
    numeric(1)
  )
  col <- min(max(needs) + 8, canvas[[1]] * geom$width / geom$ncol)
  c(col * geom$ncol + 18, geom$rows * geom$step_y + 24)
}

# The rotation that lets the drawing fill the canvas the most, in 5-degree
# steps. A bounding box repeats every half turn, so only half of one is tried,
# and among near-equal answers the one closest to the drawing as laid out wins.
.best_rotation <- function(x, y, radius, canvas, legend = NULL, caption = TRUE) {
  angles <- seq(0, 175, by = 5)
  scores <- vapply(
    angles,
    function(a) {
      t <- a * pi / 180
      rx <- x * cos(t) - y * sin(t)
      ry <- x * sin(t) + y * cos(t)
      .fit_scale(
        diff(range(rx)) + 2 * radius,
        diff(range(ry)) + 2 * radius,
        canvas,
        legend,
        caption
      )
    },
    numeric(1)
  )
  near <- angles[scores >= max(scores) * (1 - 1e-3)]
  signed <- ifelse(near > 90, near - 180, near)
  pick <- which.min(abs(signed))
  list(
    degrees = signed[[pick]],
    scale = scores[match(near[[pick]], angles)]
  )
}

# The largest cluster-name size, in graph units, at which every name is legible
# on paper, no two names overlap and the names do not sit on top of too many
# nodes — or 0, for a drawing with too many clusters or too busy to name them.
.cluster_label_fit <- function(blobs, x, y, radius, zoom, px_per_pt, floor = MIN_PRINT_PT) {
  hi <- min(round(max(MST_CLUSTER_LABEL_PT, floor) * px_per_pt / zoom), 48)
  lo <- max(ceiling(floor * px_per_pt / zoom), 1)
  if (!length(blobs)) {
    return(.clamp(hi, 0, 48))
  }
  if (length(blobs) > MST_CLUSTER_LABEL_MAX || lo > hi) {
    return(0)
  }
  for (s in seq(hi, lo, by = -1)) {
    # The same placement the frames will make at this size.
    spots <- .place_cluster_labels(blobs, x, y, radius, s)
    if (!any(spots$clash) && mean(spots$cover) <= MST_CLUSTER_LABEL_BUSY) {
      return(s)
    }
  }
  0
}

# Share of node labels allowed to overlap another before the labels are left
# off: a few collisions at the edge of a fan are worth having the names.
MST_LABEL_CLASH_SHARE <- 0.1

# Do the node labels, as `fr` draws them at `font`, overlap one another beyond
# MST_LABEL_CLASH_SHARE? A count-and-length rule cannot see a hub: twelve short
# names fanned around one node collide however few nodes there are overall.
.node_labels_clash <- function(fr, font) {
  text <- as.character(fr$nodes$label)
  if (length(text) < 2L) {
    return(FALSE)
  }
  lines <- strsplit(text, "\n", fixed = TRUE)
  half <- vapply(
    lines,
    function(l) if (length(l)) max(nchar(l)) else 0L,
    integer(1)
  ) *
    font *
    TEXT_EM /
    2
  x0 <- fr$coords$x - half
  x1 <- fr$coords$x + half
  y0 <- fr$coords$y + fr$nodes$size
  y1 <- y0 + (lengths(lines) + 0.5) * font
  over <- outer(x0, x1, "<") &
    t(outer(x0, x1, "<")) &
    outer(y0, y1, "<") &
    t(outer(y0, y1, "<"))
  diag(over) <- FALSE
  mean(rowSums(over) > 0) > MST_LABEL_CLASH_SHARE
}

# Do the allelic distances, written at the middle of each branch at `font`,
# overlap one another beyond MST_LABEL_CLASH_SHARE? The twenty leaves of one hub
# put twenty numbers within a few pixels of each other.
.edge_labels_clash <- function(fr, font) {
  e <- fr$edges
  if (nrow(e) < 2L) {
    return(FALSE)
  }
  ix <- setNames(seq_len(nrow(fr$coords)), fr$coords$id)
  f <- ix[e$from]
  t <- ix[e$to]
  mx <- (fr$coords$x[f] + fr$coords$x[t]) / 2
  my <- (fr$coords$y[f] + fr$coords$y[t]) / 2
  half <- (nchar(as.character(e$weight)) * font * TEXT_EM + font * 0.4) / 2
  x0 <- mx - half
  x1 <- mx + half
  y0 <- my - font / 2
  y1 <- my + font / 2
  over <- outer(x0, x1, "<") &
    t(outer(x0, x1, "<")) &
    outer(y0, y1, "<") &
    t(outer(y0, y1, "<"))
  diag(over) <- FALSE
  mean(rowSums(over) > 0) > MST_LABEL_CLASH_SHARE
}

# Does any allelic-distance label, set at `font`, run longer than
# MST_EDGE_LABEL_ROOM of its own branch? `.edge_labels_clash` only catches a
# label colliding with a *neighbour* — a single long number stranded on a
# short branch near a hub has nothing beside it to collide with, and still
# needs catching, because it runs onto the nodes at either end of its own
# line rather than onto another label.
.edge_labels_overflow <- function(fr, font) {
  e <- fr$edges
  if (!nrow(e)) {
    return(FALSE)
  }
  ix <- setNames(seq_len(nrow(fr$coords)), fr$coords$id)
  f <- ix[e$from]
  t <- ix[e$to]
  len <- sqrt(
    (fr$coords$x[f] - fr$coords$x[t])^2 + (fr$coords$y[f] - fr$coords$y[t])^2
  )
  width <- nchar(as.character(e$weight)) * font * TEXT_EM
  mean(width > len * MST_EDGE_LABEL_ROOM) > MST_LABEL_CLASH_SHARE
}

# The largest node-label size, in graph units, at which the labels are legible
# on paper, fit beside the typical gap between two nodes (LABEL_ROOM) and do
# not overlap one another beyond MST_LABEL_CLASH_SHARE — or the print-anchored
# size with `show = FALSE`, for a drawing too crowded, or too printed-down,
# for any size in range to clear all three. Searches downward the way
# `.cluster_label_fit` does, rather than computing one size and only then
# discovering it does not fit.
.node_label_fit <- function(fr, zoom, px_per_pt, label_chars, typical, floor = MIN_PRINT_PT) {
  hi <- .clamp(
    round(max(MST_LABEL_PT, floor) * px_per_pt / zoom),
    MST_FONT_MIN,
    MST_FONT_MAX
  )
  lo <- max(ceiling(floor * px_per_pt / zoom), MST_FONT_MIN)
  chars <- max(as.numeric(label_chars %||% 12), 1)
  if (nrow(fr$nodes) > MST_LABEL_MAX_NODES || lo > hi) {
    return(list(size = hi, show = FALSE))
  }
  for (s in seq(hi, lo, by = -1)) {
    if (chars * s * TEXT_EM > typical * LABEL_ROOM) {
      next
    }
    if (!.node_labels_clash(fr, s)) {
      return(list(size = s, show = TRUE))
    }
  }
  list(size = hi, show = FALSE)
}

# The largest allelic-distance size at which every branch still has room for
# its own number (`.edge_labels_overflow`) and no two labels overlap
# (`.edge_labels_clash`) — or the print-anchored size with `show = FALSE` when
# nothing in range clears both.
.edge_label_fit <- function(fr, zoom, px_per_pt, floor = MIN_PRINT_PT) {
  hi <- .clamp(
    round(max(MST_EDGE_LABEL_PT, floor) * px_per_pt / zoom),
    MST_FONT_MIN,
    MST_FONT_MAX
  )
  lo <- max(ceiling(floor * px_per_pt / zoom), MST_FONT_MIN)
  if (nrow(fr$edges) > MST_EDGE_LABEL_MAX || lo > hi) {
    return(list(size = hi, show = FALSE))
  }
  for (s in seq(hi, lo, by = -1)) {
    if (.edge_labels_overflow(fr, s) || .edge_labels_clash(fr, s)) {
      next
    }
    return(list(size = s, show = TRUE))
  }
  list(size = hi, show = FALSE)
}

#' Fit every geometry control to the drawing the graph actually makes.
#'
#' Two passes. The first lays the tree out without sizes (cheap) and decides
#' what depends only on its shape: the rotation that fills the canvas best, the
#' spread that keeps a small tree's type within the sliders, and the node size
#' the drawing's density allows. The second draws it at those sizes — the same
#' frames the render then takes from the layout cache — and fits what depends
#' on where things landed: the zoom the legend leaves, the node- and
#' edge-label sizes a downward search finds room for (`.node_label_fit`,
#' `.edge_label_fit`), and whether the cluster names fit at all.
#'
#' @param graph igraph MST from `compute_mst()`.
#' @param metadata Isolate metadata frame.
#' @param opts Resolved control values; `canvas_px` is the on-screen canvas.
#' @param label_chars Numeric. Characters the longest node label runs to.
#' @param mode Character. A length mode the reader has chosen, which is fitted
#'   to; NULL lets the fit choose.
#' @return List of fitted control values: `node_size`, `node_size_min`,
#'   `node_size_max`, `node_font_size`, `edge_font_size`, `spread`,
#'   `length_mode`, `show_label`,
#'   `show_edge_label`, `label_lines`, `labels_legible`, `rotation`,
#'   `cluster_width`, `cluster_label_size`, and the predicted `zoom`.
#' @export
mst_fit_drawing <- function(graph, metadata, opts, label_chars = 12, mode = NULL) {
  canvas <- .canvas_size(opts$canvas_px)
  page <- .page_px(opts)
  px_per_pt <- page$per_pt
  floor_pt <- text_floor(opts$print)
  drawn <- .drawn_graph(graph, opts)
  ids <- drawn$ids
  edges <- drawn$edges
  n <- length(ids)
  counts <- mst_node_sizes(ids)
  anchor <- MST_FIT_DEFAULTS$spread
  shorten <- !isFALSE(opts$shorten_long)
  cap <- opts$cap_mult %||% MST_MAX_EDGE_MULT

  # -- pass 1: the shape
  first <- mst_auto_layout(n, edges$weight, spread = anchor, label_chars = label_chars)
  mode <- mode %||% first$length_mode
  caption <- if (isFALSE(opts$show_caption)) {
    0
  } else if (is.null(opts$print)) {
    MST_CAPTION_PX
  } else {
    .caption_px(length(.caption_lines(opts, mode, counts, edges$weight)), page$caption)
  }
  lens <- mst_edge_lengths(edges$weight, mode, anchor, shorten, cap)$length
  plain <- mst_layout(edges$from, edges$to, lens, ids, counts)
  found <- .found_clusters(ids, edges, counts, metadata, opts)
  legend <- if (!isFALSE(opts$show_legend)) {
    .legend_box_px(
      mst_legend_items(
        clusters = if (
          isTRUE(opts$show_clusters) &&
            !isFALSE(opts$legend_clusters) &&
            nrow(found$table)
        ) {
          found$table
        },
        threshold = opts$cluster_threshold,
        scaled = isTRUE(opts$scale_nodes) && max(counts) > 1L,
        unclustered = sum(counts[is.na(found$node)])
      ),
      canvas,
      page$legend
    )
  }
  turn <- .best_rotation(
    plain$x,
    plain$y,
    first$node_size,
    canvas,
    legend,
    caption
  )

  # A small tree zoomed in past MST_ZOOM_TARGET is drawn with longer branches
  # instead, which is the same picture with type and nodes in slider range.
  spread <- if (turn$scale > MST_ZOOM_TARGET) {
    .clamp(round(anchor * turn$scale / MST_ZOOM_TARGET), anchor, 60)
  } else {
    anchor
  }
  grow <- mst_edge_lengths(1, "uniform", spread)$length /
    mst_edge_lengths(1, "uniform", anchor)$length
  zoom <- turn$scale / grow

  base <- mst_auto_layout(n, edges$weight, mode, spread, label_chars)
  r_max <- base$node_size
  if (n > 1L) {
    area <- (diff(range(plain$x)) * grow + 2 * r_max) *
      (diff(range(plain$y)) * grow + 2 * r_max)
    dense <- MST_NODE_DENSITY_FRAC * sqrt(area / n / pi)
    r_max <- min(r_max, dense, MST_NODE_MAX_FRAC * canvas[[1]] / zoom)
  }
  r_max <- .clamp(round(r_max), 2, 60)

  # Laid out at those sizes, and smaller nodes tried while the layout reports
  # that some of them have no clear space. These are the arguments mst_frames()
  # lays out with, so the drawing below reuses the answer.
  lens <- mst_edge_lengths(
    edges$weight,
    mode,
    spread,
    isTRUE(opts$shorten_long),
    cap
  )$length
  repeat {
    r_min <- .clamp(round(r_max * 0.42), 1, r_max)
    radii <- mst_node_radii(
      counts,
      if (isTRUE(opts$scale_nodes)) c(r_min, r_max) else r_max
    )
    seated <- .cached_layout(
      edges$from,
      edges$to,
      lens,
      ids,
      counts,
      cluster = found$node,
      radius = radii
    )
    crowding <- attr(seated, "crowding") %||% 0
    shrink <- if (crowding > 0.1) MST_CROWDING_SHRINK_FAST else MST_CROWDING_SHRINK
    smaller <- max(round(r_max * shrink), ceiling(MST_NODE_MIN_PX / zoom))
    if (
      crowding <= MST_CROWDING_MAX ||
        smaller >= r_max
    ) {
      break
    }
    r_max <- smaller
  }
  # The rotation is fitted to the drawing itself, not to the first pass.
  turn <- .best_rotation(seated$x, seated$y, r_max, canvas, legend, caption)

  pad <- .clamp(round(MST_CLUSTER_PAD_FRAC * r_max), 1, 60)

  # -- pass 2: the drawing at those sizes
  fitted <- opts
  fitted$length_mode <- mode
  fitted$spread <- spread
  fitted$node_size <- if (isTRUE(opts$scale_nodes)) c(r_min, r_max) else r_max
  fitted$rotation <- turn$degrees
  fitted$cluster_width <- pad
  # Drawn on at build time regardless of what the search below decides to
  # show, so the frames carry real label text and branch weights for the fit
  # checks to measure — a size is fitted to what a label would actually say,
  # not to "".
  fitted$show_label <- TRUE
  fitted$show_edge_label <- TRUE
  # Regions are built whether or not they are shown, so the names are sized for
  # the moment the reader switches them on.
  fitted$show_clusters <- TRUE
  fitted$cluster_label_size <- 0
  fr <- .frames_at(graph, metadata, fitted)
  box <- if (!isFALSE(opts$show_legend)) .legend_box_px(fr$legend, canvas, page$legend)

  # The zoom a label size is judged against. Node labels are the one thing
  # here that feeds back into their own budget: showing them grows the
  # extent, which shrinks the zoom, which shrinks the print-anchored size that
  # was computed from it. So this is measured twice — once bare, to search a
  # node size against, and again with that size's labels actually counted in
  # the extent, to settle the zoom everything after (the edge labels, the
  # cluster names) is measured against. Two rounds is enough: the box a label
  # adds is small next to the whole tree's.
  bare <- .drawn_extent(fr$coords$x, fr$coords$y, fr$nodes$size, fr$blobs)
  zoom_bare <- .fit_scale(
    bare[[3]] - bare[[1]],
    bare[[4]] - bare[[2]],
    canvas,
    box,
    caption
  )
  ix <- setNames(seq_len(nrow(fr$coords)), fr$coords$id)
  edge_len <- sqrt(
    (fr$coords$x[ix[fr$edges$from]] - fr$coords$x[ix[fr$edges$to]])^2 +
      (fr$coords$y[ix[fr$edges$from]] - fr$coords$y[ix[fr$edges$to]])^2
  )
  typical <- if (length(edge_len)) median(edge_len) else MST_BASE_EDGE_PX
  node_fit <- .node_label_fit(fr, zoom_bare, px_per_pt, label_chars, typical, floor_pt)

  ext <- if (node_fit$show) {
    .drawn_extent(
      fr$coords$x,
      fr$coords$y,
      fr$nodes$size,
      fr$blobs,
      labels = fr$nodes$label,
      font = node_fit$size
    )
  } else {
    bare
  }
  zoom <- .fit_scale(ext[[3]] - ext[[1]], ext[[4]] - ext[[2]], canvas, box, caption)
  edge_fit <- .edge_label_fit(fr, zoom, px_per_pt, floor_pt)
  cluster_size <- .cluster_label_fit(
    fr$blobs,
    fr$coords$x,
    fr$coords$y,
    fr$nodes$size,
    zoom,
    px_per_pt,
    floor_pt
  )
  # On a print target a label that was wanted stays wanted where the page has no
  # room for it. mst_frames() leaves it off and says so, rather than the fit
  # switching it off without a word. Not one the drawing has too many of for it
  # to be worth having on any page.
  wanted <- function(shown, count, most) {
    !is.null(opts$print) && isTRUE(shown) && count <= most
  }
  if (wanted(cluster_size == 0, length(fr$blobs), MST_CLUSTER_LABEL_MAX)) {
    cluster_size <- .clamp(ceiling(floor_pt * px_per_pt / zoom), 1, 48)
  }

  list(
    node_size = r_max,
    node_size_min = r_min,
    node_size_max = r_max,
    node_font_size = node_fit$size,
    edge_font_size = edge_fit$size,
    spread = spread,
    length_mode = mode,
    show_label = node_fit$show || wanted(opts$show_label, n, MST_LABEL_MAX_NODES),
    show_edge_label = edge_fit$show ||
      wanted(opts$show_edge_label, nrow(edges), MST_EDGE_LABEL_MAX),
    label_lines = base$label_lines,
    labels_legible = node_fit$show,
    rotation = turn$degrees,
    cluster_width = pad,
    cluster_label_size = cluster_size,
    zoom = zoom
  )
}

# --- 4. Clustering -----------------------------------------------------------

# `scheme_cluster_distance()` (once `mst_threshold_default()`) used to live
# here. It reads a database's scheme, not a drawing, so it sits next to
# `load_db_scheme_overview()` in app/logic/database_functions.R, where the
# stored-cluster panel can reach it without importing the plotting module.

#' The cluster assignment offered as a variable to map, rather than only as a
#' shaded region.
#'
#' Not a metadata column — it is computed from the drawing, at whatever
#' threshold the control currently holds — but it reaches the renderer as one,
#' because "colour the nodes by this" is the same question whether the answer
#' comes from the database or from the tree. Two things it does that the region
#' cannot: it survives an unclustered node sitting close to a cluster (the
#' colour is on the node, not around it), and it answers "which node is in no
#' cluster?" by pointing at it rather than by leaving a gap in a shape.
#' @export
MST_CLUSTER_FIELD <- "__cluster__"

#' The level a node in no cluster takes under `MST_CLUSTER_FIELD`.
#'
#' Distinct from `MISSING_LABEL`: nothing is missing about it. The threshold
#' looked at this isolate and put it in no cluster, which is an answer.
#' @export
MST_UNCLUSTERED <- "Unclustered"

# The cluster assignment as one value per *isolate*, which is the shape the
# mapping path reads (it looks each node's members up in the metadata frame).
.cluster_column <- function(ids, node_cluster) {
  members <- .members(ids)
  data.frame(
    isolate = unlist(members, use.names = FALSE),
    cluster = rep(
      ifelse(is.na(node_cluster), MST_UNCLUSTERED, node_cluster),
      lengths(members)
    ),
    stringsAsFactors = FALSE
  )
}

# Which of the two clusterings this drawing is of, in one place: the fit pass
# and the draw pass must never disagree about it, because the layout is built
# from one and the regions and the legend from the other.
#
# `opts$cluster_column` names a metadata column holding a saved definition's
# assignment. Set, the plot shows that definition; unset, it shows single
# linkage at the threshold on the slider. The column's two non-label values
# are dropped here rather than in `mst_stored_clusters()`, which has no
# business knowing what this application calls an isolate it did not cluster.
.found_clusters <- function(ids, edges, counts, metadata, opts) {
  col <- opts$cluster_column
  if (
    is.null(col) ||
      !nzchar(col) ||
      !is.data.frame(metadata) ||
      is.null(metadata[[col]]) ||
      is.null(metadata$isolate)
  ) {
    return(mst_clusters(
      ids,
      edges$from,
      edges$to,
      edges$weight,
      opts$cluster_threshold,
      counts
    ))
  }
  values <- as.character(metadata[[col]])
  keep <- !is.na(values) & !values %in% (opts$cluster_not_in %||% character(0))
  mst_stored_clusters(
    ids,
    edges$from,
    edges$to,
    values[keep],
    as.character(metadata$isolate)[keep],
    counts
  )
}

#' The clusters of a saved definition, read rather than recomputed.
#'
#' Returns what `mst_clusters()` returns, so everything downstream - the
#' layout, the shaded regions, the legend, the mappable column - is indifferent
#' to which of the two produced it.
#'
#' Read, because recomputing it here could not reproduce it. A saved definition
#' clusters only the isolates at or above its completeness gate, over the
#' distance matrix of *those* isolates; this tree spans every isolate on the
#' plot. Dropping the gated-out nodes from the tree afterwards is not the same
#' partition: two eligible isolates within the threshold of each other can be
#' joined in the tree only through a node the gate removed, and would come
#' apart here while the definition holds them together. The stored assignment
#' is the definition's own answer, and the only way the plot and the database
#' variable can be guaranteed to agree.
#'
#' @param ids Character vector of node ids (isolates joined by newlines).
#' @param from,to Edges of the MST, as node ids.
#' @param values Character vector of stored labels, one per isolate.
#' @param isolates Character vector naming `values`.
#' @param sizes Optional isolate counts per node, for ordering clusters.
#' @return The shape `mst_clusters()` returns.
#' @export
mst_stored_clusters <- function(ids, from, to, values, isolates, sizes = NULL) {
  n <- length(ids)
  sizes <- if (is.null(sizes)) rep(1L, n) else as.integer(sizes)
  empty <- list(
    node = rep(NA_character_, n),
    edge = rep(NA_character_, length(from)),
    table = data.frame(
      cluster = character(0),
      nodes = integer(0),
      isolates = integer(0),
      stringsAsFactors = FALSE
    )
  )
  if (!n || !length(values)) {
    return(empty)
  }
  lookup <- setNames(as.character(values), as.character(isolates))
  # A node is a set of isolates the tree draws as one. It carries a label only
  # when every isolate in it carries that same label: a node its members
  # disagree about is in no one cluster, and colouring it for the majority
  # would put a label on isolates the definition did not give it to. The
  # caller passes labels only - the stored "Unclustered" and "Not clustered
  # (incomplete)" never reach here - so an isolate with no label reads as NA
  # and its node is left grey, like any node the plot's own clustering omits.
  node <- vapply(
    .members(ids),
    function(m) {
      got <- unique(lookup[m])
      got <- got[!is.na(got)]
      if (length(got) == 1L) got else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  keep <- which(!is.na(node))
  if (!length(keep)) {
    return(empty)
  }

  counts <- vapply(split(sizes[keep], node[keep]), sum, integer(1))
  nodes_in <- lengths(split(keep, node[keep]))
  # Largest first, as `mst_clusters()` orders its own, so the legend reads the
  # same way whichever produced it. Ties by name, which is stable and, for the
  # PT- labels a definition issues, is also oldest first.
  ord <- order(-counts, -nodes_in, names(counts))
  at <- setNames(seq_len(n), ids)
  a <- node[at[as.character(from)]]
  b <- node[at[as.character(to)]]
  # An edge belongs to a cluster only while both its ends do; one leaving the
  # cluster is drawn plain, which is what `mst_clusters()` gives too.
  edge <- ifelse(!is.na(a) & !is.na(b) & a == b, a, NA_character_)
  list(
    node = node,
    edge = unname(edge),
    table = data.frame(
      cluster = names(counts)[ord],
      nodes = as.integer(nodes_in[ord]),
      isolates = as.integer(counts[ord]),
      stringsAsFactors = FALSE
    )
  )
}

#' Single-linkage clusters at an allelic-distance threshold.
#'
#' Connected components of the MST's own edges at or below the threshold. That
#' is not an approximation of single-linkage clustering on the full distance
#' matrix — it is exactly it, because a minimum spanning tree contains, for
#' every threshold, a spanning forest of the graph of all pairs within that
#' threshold. Single linkage at a fixed allelic distance is also the definition
#' the public cgMLST clustering schemes use (cgMLST.org complex types,
#' EnteroBase HierCC), which is what makes the number in this control comparable
#' to a published one.
#'
#' @param ids Character vector of node ids.
#' @param from,to,weight Edges of the MST.
#' @param threshold Numeric allelic distance.
#' @param sizes Optional isolate counts per node, for ordering clusters.
#' @return List: `node` (cluster name per node, NA for singletons), `edge`
#'   (cluster name per edge, NA when the edge leaves its cluster) and `table`
#'   (one row per cluster: `cluster`, `nodes`, `isolates`).
#' @export
mst_clusters <- function(ids, from, to, weight, threshold, sizes = NULL) {
  n <- length(ids)
  sizes <- if (is.null(sizes)) rep(1L, n) else as.integer(sizes)
  empty <- list(
    node = rep(NA_character_, n),
    edge = rep(NA_character_, length(from)),
    table = data.frame(
      cluster = character(0),
      nodes = integer(0),
      isolates = integer(0),
      stringsAsFactors = FALSE
    )
  )
  if (!n || !length(from)) {
    return(empty)
  }
  thr <- suppressWarnings(as.numeric(threshold))
  if (!length(thr) || !is.finite(thr)) {
    return(empty)
  }

  ix <- setNames(seq_len(n), ids)
  f <- unname(ix[as.character(from)])
  t <- unname(ix[as.character(to)])
  qual <- which(!is.na(f) & !is.na(t) & as.numeric(weight) <= thr)

  # Union-find over the qualifying edges. igraph's components() would answer
  # this too, but building a second graph to ask a question the edge list
  # already answers costs more than the dozen lines.
  parent <- seq_len(n)
  find <- function(i) {
    while (parent[[i]] != i) {
      i <- parent[[i]]
    }
    i
  }
  for (e in qual) {
    ra <- find(f[[e]])
    rb <- find(t[[e]])
    if (ra != rb) {
      parent[[ra]] <- rb
    }
  }
  comp <- vapply(seq_len(n), find, integer(1))

  members <- split(seq_len(n), comp)
  multi <- members[lengths(members) > 1L]
  if (!length(multi)) {
    return(empty)
  }
  # Largest first, so "Cluster 1" is the one a reader looks at first. Ties
  # broken by the first member index, so the numbering is reproducible.
  isolates <- vapply(multi, function(m) sum(sizes[m]), integer(1))
  ord <- order(-isolates, -lengths(multi), vapply(multi, min, integer(1)))
  multi <- multi[ord]
  names(multi) <- paste("Cluster", seq_along(multi))

  node <- rep(NA_character_, n)
  for (nm in names(multi)) {
    node[multi[[nm]]] <- nm
  }
  # An edge belongs to a cluster only when it is *inside* one: the edge that
  # links two clusters is above the threshold by definition, and drawing it as
  # part of either would be the halo claiming a relationship the threshold
  # rejects.
  edge <- rep(NA_character_, length(f))
  both <- !is.na(node[f]) & !is.na(node[t]) & node[f] == node[t]
  edge[both] <- node[f][both]

  list(
    node = node,
    edge = edge,
    table = data.frame(
      cluster = names(multi),
      nodes = as.integer(lengths(multi)),
      isolates = as.integer(vapply(
        multi,
        function(m) sum(sizes[m]),
        integer(1)
      )),
      row.names = NULL,
      stringsAsFactors = FALSE
    )
  )
}

# Daylight, in graph units, a region keeps clear of the nearest node that is
# not one of its members. Small, but non-zero: a region that stops exactly at a
# foreign node's edge still reads as touching it.
MST_BLOB_CLEARANCE <- 3

# Background left around a node that is in no cluster at all, where a region
# still covers it.
#
# A backstop now: regions narrow around every node that is not theirs (see
# mst_cluster_blobs), so what is left for the ring is a band that could not get
# narrower than MST_BLOB_MIN_BAND where a branch passes right by such a node.
# The most it is cut; the frames scale it to half the region width, because a
# five-unit ring around a three-unit node is a larger hole than the node.
#
# It has to be an erase and not a disc of background colour, because the canvas
# may be transparent over the panel's own hatched backdrop, and a white disc
# there is a white disc.
MST_NODE_CASING <- 5

# The thinnest a branch's band may be pinched to before it stops joining
# anything. A band has no node to sit behind — that is the member discs' job at
# either end — so unlike a disc it may narrow to a thread, and where a node in
# no cluster passes close by, a thread is the honest width.
MST_BLOB_MIN_BAND <- 1

# How strongly a cluster region is painted. Fixed rather than a control: at
# this share the region reads as a colour behind the nodes without drowning
# the branches and outlines drawn over it.
MST_CLUSTER_OPACITY <- 0.77

# Stroke width, in graph units, of a cluster drawn as an outline only. A little
# heavier than a branch (1.6) so the boundary does not read as one more edge.
MST_CLUSTER_OUTLINE_WIDTH <- 2.5

#' How a cluster region can be drawn: a translucent fill in the cluster's own
#' colour, or only its boundary, stroked in the edge colour.
#' @export
MST_CLUSTER_STYLES <- c(Filled = "fill", Outline = "outline")

# Distance from a point to a line *segment* (not the infinite line): the
# perpendicular where the foot falls inside the segment, the nearer endpoint
# where it does not.
#
# Vectorised over *either* argument — many points against one segment, or one
# point against many. That is why the projection is not written with ifelse():
# ifelse() returns a result the length of its test, so a scalar `len2 > 0` (one
# segment, many points) silently truncated the answer to the first point. A
# zero-length segment divides to a non-finite `t`, which is what the guard
# below is for; both its endpoints are the same, so any `t` gives that point.
.point_seg_dist <- function(px, py, ax, ay, bx, by) {
  dx <- bx - ax
  dy <- by - ay
  t <- ((px - ax) * dx + (py - ay) * dy) / (dx * dx + dy * dy)
  t[!is.finite(t)] <- 0
  t <- pmin(pmax(t, 0), 1)
  sqrt((px - (ax + t * dx))^2 + (py - (ay + t * dy))^2)
}

# How wide the region may be *at each place it is drawn* before it reaches a
# node that is not in the cluster.
#
# Per disc and per capsule, not one number for the whole cluster, and that is
# the difference between the rule working and not. The half-width used to be
# `max member radius + pad` everywhere, so the reference database's largest
# cluster — which holds one 16px merged node among 175 mostly 6px ones — painted
# a 30px halo around every single-isolate node in it as well. Two unclustered
# nodes 14px from their nearest member ended up inside a coloured region,
# reading as members of a cluster the threshold had excluded them from. Capping
# that one shared number instead would be no better: the tightest spot in a
# 175-node cluster would shrink the halo below the big node's own rim, which is
# not a region either. Each place gets the width its own surroundings allow.
#
# `others` is the nodes this region must not reach — every node that is not one
# of its members.
.blob_clearance <- function(x, y, others, coords, radius, seg = NULL) {
  n <- if (is.null(seg)) length(x) else nrow(seg)
  # Nothing to keep clear of.
  if (!length(others) || !length(x)) {
    return(rep(Inf, n))
  }
  ox <- coords$x[others]
  oy <- coords$y[others]
  orim <- radius[others]
  if (is.null(seg)) {
    # Discs: the reach of each member centre.
    vapply(
      seq_len(n),
      function(i) {
        min(sqrt((ox - x[[i]])^2 + (oy - y[[i]])^2) - orim)
      },
      numeric(1)
    ) -
      MST_BLOB_CLEARANCE
  } else {
    # Capsules: the reach of each intra-cluster branch along its whole length.
    vapply(
      seq_len(n),
      function(i) {
        min(
          .point_seg_dist(
            ox,
            oy,
            seg[[i, 1]],
            seg[[i, 2]],
            seg[[i, 3]],
            seg[[i, 4]]
          ) -
            orim
        )
      },
      numeric(1)
    ) -
      MST_BLOB_CLEARANCE
  }
}

#' The shaded region behind each cluster.
#'
#' Follows the cluster's own subtree — a disc at each member node and a capsule
#' along each edge *inside* the cluster — rather than enclosing it in a convex
#' hull. The hull was the first attempt and it fails on the shape real data
#' takes: at the reference scheme's own threshold of 12 alleles, 175 of the 186
#' nodes fall into one complex type, and the convex hull of 175 nodes is most of
#' the canvas — so it swallowed the second cluster whole and no amount of
#' padding separated them. A region that follows the topology cannot do that: it
#' covers only where the cluster actually is.
#'
#' Each disc and each capsule is then narrowed until it no longer reaches a node
#' outside the cluster (see `.blob_clearance()`). Membership is a *claim* —
#' these isolates are within the threshold of each other and that one is not —
#' and a region wide enough to swallow the node next to it makes the drawing say
#' the opposite of what the threshold decided. The padding control therefore
#' sets the width the region would like, not the width it gets.
#'
#' Returned as geometry rather than as a drawn polygon so the arrangement is
#' testable here and the canvas work stays in one small JS function.
#'
#' @param coords Data frame from `mst_layout()`.
#' @param node_cluster Cluster name per node (NA for none).
#' @param edge_cluster Cluster name per edge (NA when the edge leaves it).
#' @param from,to Edge endpoints.
#' @param radius Numeric node radii, recycled.
#' @param pad Numeric padding in pixels around the nodes.
#' @return Named list, one entry per cluster, each with `x`, `y` (member node
#'   centres), `seg` (a four-column matrix of intra-cluster edge endpoints),
#'   `r` (each disc's half-width), `seg_r` (a two-column matrix, each band's
#'   half-width at its two ends) and `radius`, the widest of them — what the
#'   cluster's name is offset by.
#' @export
mst_cluster_blobs <- function(
  coords,
  node_cluster,
  edge_cluster,
  from,
  to,
  radius = 20,
  pad = 10
) {
  keep <- !is.na(node_cluster)
  if (!any(keep)) {
    return(list())
  }
  radius <- rep_len(radius, nrow(coords))
  # Which nodes a region has to narrow itself around: every node that is not
  # one of its own, whether it belongs to another cluster or to none. Leaving
  # the unclustered ones to the ring cut out of the finished region
  # (MST_NODE_CASING) kept the outline smooth while halos were wide, but on the
  # 991-isolate reference collection it left 70 of them sitting inside a
  # region with a white ring round each — where narrowing for them too leaves
  # ten, at any width.
  claimed <- seq_len(nrow(coords))
  ix <- setNames(seq_len(nrow(coords)), coords$id)
  f <- unname(ix[as.character(from)])
  t <- unname(ix[as.character(to)])

  names_by_size <- names(sort(table(node_cluster[keep]), decreasing = TRUE))
  out <- lapply(names_by_size, function(nm) {
    rows <- which(!is.na(node_cluster) & node_cluster == nm)
    e <- which(
      !is.na(edge_cluster) & edge_cluster == nm & !is.na(f) & !is.na(t)
    )
    seg <- cbind(
      coords$x[f[e]],
      coords$y[f[e]],
      coords$x[t[e]],
      coords$y[t[e]]
    )
    x <- coords$x[rows]
    y <- coords$y[rows]
    # A disc's floor is the node's own rim: narrower than the node it is drawn
    # behind is not a region. Two nodes closer together than their own two rims
    # is a layout collision, which no choice of region width can fix.
    own <- radius[rows]
    foreign <- setdiff(claimed, rows)
    disc <- pmax(
      own,
      pmin(own + pad, .blob_clearance(x, y, foreign, coords, radius))
    )

    # A branch's band is drawn as wide as the disc at each of its ends and
    # *tapers* between them, so the region follows the nodes' own sizes instead
    # of running at the widest of them from end to end. That last part is what
    # let a cluster holding one large merged node paint a band that wide along
    # every branch leaving it, straight over an unclustered node sitting beside
    # one — the shape said "member" where the threshold said the opposite.
    at <- setNames(seq_along(rows), rows)
    band <- if (nrow(seg)) {
      room <- pmax(
        MST_BLOB_MIN_BAND,
        .blob_clearance(x, y, foreign, coords, radius, seg = seg)
      )
      cbind(
        pmin(disc[at[as.character(f[e])]], room),
        pmin(disc[at[as.character(t[e])]], room)
      )
    } else {
      matrix(numeric(0), nrow = 0, ncol = 2)
    }
    list(x = x, y = y, seg = seg, r = disc, seg_r = band)
  })
  # The name is offset by the widest part of the region, so it clears the shape
  # whatever the rest of it narrowed to.
  out <- lapply(out, function(b) {
    b$radius <- max(c(b$r, as.vector(b$seg_r)), 0)
    b
  })
  # Largest first, so a small cluster sitting inside a large one's region is
  # painted last and stays visible.
  setNames(out, names_by_size)
}

# --- 5. Node content ---------------------------------------------------------

# The isolates behind one node id. compute_mst() merges zero-distance isolates
# and joins their names with a newline, so the id is also the membership list.
.members <- function(ids) strsplit(as.character(ids), "\n", fixed = TRUE)

#' Merge nodes no further apart than a threshold.
#'
#' The generalisation of what `compute_mst()` already does at distance zero:
#' contract every branch at or below `threshold` and let the nodes it joined
#' become one. This is GrapeTree's "collapse branches" and it is how a cgMLST
#' MST of any size is made readable — published figures collapse at 50, 100 or
#' 150 alleles depending on what the figure is about, and GrapeTree does it
#' unasked past 20,000 nodes.
#'
#' It is a contraction of a tree, so the result is a tree: no branch can end up
#' parallel to another, and no cycle can appear. The merged node's id is its
#' members' names newline-joined, which is exactly the shape a zero-distance
#' merge already produces — so counts, radii, pies, labels and tooltips all read
#' it without knowing collapsing happened.
#'
#' @param ids Character vector of node ids.
#' @param from,to,weight Edges of the MST.
#' @param threshold Numeric allelic distance; below 1 collapses nothing.
#' @return List with `ids`, `edges` (`from`, `to`, `weight`) and `merged`, the
#'   number of branches contracted.
#' @export
mst_collapse <- function(ids, from, to, weight, threshold = 0) {
  ids <- as.character(ids)
  edges <- data.frame(
    from = as.character(from),
    to = as.character(to),
    weight = as.numeric(weight),
    stringsAsFactors = FALSE
  )
  none <- list(ids = ids, edges = edges, merged = 0L)

  thr <- suppressWarnings(as.numeric(threshold %||% 0))
  n <- length(ids)
  if (!n || !nrow(edges) || !length(thr) || !is.finite(thr) || thr < 1) {
    return(none)
  }

  ix <- setNames(seq_len(n), ids)
  f <- unname(ix[edges$from])
  t <- unname(ix[edges$to])
  ok <- !is.na(f) & !is.na(t)
  qual <- which(ok & edges$weight <= thr)
  if (!length(qual)) {
    return(none)
  }

  parent <- seq_len(n)
  find <- function(i) {
    while (parent[[i]] != i) {
      i <- parent[[i]]
    }
    i
  }
  for (e in qual) {
    ra <- find(f[[e]])
    rb <- find(t[[e]])
    if (ra != rb) {
      parent[[ra]] <- rb
    }
  }
  comp <- vapply(seq_len(n), find, integer(1))

  # Members in the original node order, so a saved analysis reopens as the same
  # picture rather than one whose node ids depend on hash iteration.
  merged_id <- vapply(
    split(ids, comp),
    function(m) paste(m, collapse = "\n"),
    character(1)
  )
  new_id <- unname(merged_id[as.character(comp)])

  keep <- ok & comp[f] != comp[t]
  list(
    ids = unique(new_id),
    edges = data.frame(
      from = new_id[f[keep]],
      to = new_id[t[keep]],
      weight = edges$weight[keep],
      stringsAsFactors = FALSE
    ),
    merged = length(qual)
  )
}

#' Isolate counts per node id.
#' @param ids Character vector of node ids.
#' @return Integer vector.
#' @export
mst_node_sizes <- function(ids) {
  vapply(.members(ids), length, integer(1), USE.NAMES = FALSE)
}

#' Node label text.
#'
#' A merged node shows at most `max_lines` of its members and then how many it
#' left out, because the alternative — every accession in a fifteen-isolate
#' node, which is what this used to do — is a column of text down the middle of
#' the drawing.
#'
#' @param ids Node ids.
#' @param metadata Isolate metadata frame.
#' @param field Column to label with; falls back to `isolate`.
#' @param max_lines Integer lines before the label summarises.
#' @return Character vector.
#' @export
mst_node_labels <- function(ids, metadata, field, max_lines = 3L) {
  if (is.null(field) || !isTRUE(field %in% names(metadata))) {
    field <- "isolate"
  }
  max_lines <- max(as.integer(max_lines %||% 3L), 1L)
  vapply(
    .members(ids),
    function(members) {
      vals <- as.character(metadata[match(members, metadata$isolate), field])
      vals[is.na(vals) | !nzchar(vals)] <- MISSING_LABEL
      vals <- unique(vals)
      if (length(vals) <= max_lines) {
        return(paste(vals, collapse = "\n"))
      }
      paste0(
        paste(vals[seq_len(max_lines)], collapse = "\n"),
        sprintf("\n+ %d more", length(vals) - max_lines)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

#' Hover text for a node: how many isolates, which, and their mapped values.
#'
#' The reason a large MST can be drawn with labels off at all. Without it,
#' switching labels off to make 186 nodes legible also made them anonymous.
#'
#' @param ids Node ids.
#' @param metadata Isolate metadata frame.
#' @param fields Character vector of columns to report.
#' @param cluster Optional cluster name per node.
#' @return Character vector of HTML.
#' @export
mst_node_titles <- function(
  ids,
  metadata,
  fields = character(0),
  cluster = NULL
) {
  fields <- intersect(fields, names(metadata))
  members <- .members(ids)
  vapply(
    seq_along(members),
    function(i) {
      m <- members[[i]]
      rows <- match(m, metadata$isolate)
      lead <- if (length(m) == 1L) {
        sprintf("<b>%s</b>", htmlEscape(m))
      } else {
        sprintf(
          "<b>%d isolates</b><br>%s%s",
          length(m),
          paste(htmlEscape(head(m, 8L)), collapse = "<br>"),
          if (length(m) > 8L) sprintf("<br>+ %d more", length(m) - 8L) else ""
        )
      }
      extra <- vapply(
        fields,
        function(f) {
          vals <- unique(as.character(metadata[rows, f]))
          vals <- vals[!is.na(vals) & nzchar(vals)]
          if (!length(vals)) {
            return("")
          }
          htmlEscape(sprintf("%s: %s", f, paste(head(vals, 4L), collapse = ", ")))
        },
        character(1),
        USE.NAMES = FALSE
      )
      paste(
        c(
          lead,
          if (!is.null(cluster) && !is.na(cluster[[i]])) cluster[[i]],
          extra[nzchar(extra)]
        ),
        collapse = "<br>"
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

#' Node radii from isolate counts.
#'
#' Area proportional to the count, i.e. radius to its square root — the
#' convention every published MST figure states ("size of the circles is
#' proportional to the number of isolates"), and the only one that does not
#' overstate a large node by the square of its size.
#'
#' @param counts Integer isolates per node.
#' @param size_range Numeric length-2 min/max radius, or length-1 for fixed.
#' @return Numeric radii.
#' @export
mst_node_radii <- function(counts, size_range) {
  counts <- pmax(as.numeric(counts), 1)
  size_range <- as.numeric(size_range)
  if (length(size_range) < 2L) {
    return(rep(size_range[[1]], length(counts)))
  }
  lo <- min(size_range)
  hi <- max(size_range)
  span <- max(counts) - 1
  if (span <= 0) {
    return(rep(lo, length(counts)))
  }
  lo + (hi - lo) * sqrt((counts - 1) / span)
}

# --- 6. Variable mapping -----------------------------------------------------

#' Per-node value shares for one mapped variable.
#'
#' A node is a *set* of isolates, so a categorical variable over it is a
#' distribution rather than a value — which is why the fill is a pie and not a
#' colour. Continuous variables collapse to their mean, because a pie of
#' numbers means nothing.
#'
#' @param ids Node ids.
#' @param metadata Isolate metadata frame.
#' @param field Column name.
#' @return List with `levels` (NULL when continuous), `shares` (list of named
#'   numeric vectors per node, names being levels), `counts` (isolates per
#'   level across the drawn nodes, NULL when continuous) and `value` (numeric
#'   per node, continuous only).
#' @export
mst_node_values <- function(ids, metadata, field, layer = NULL) {
  # A declared date arrives from SQLite as character, so without this it fell
  # to the discrete branch and drew one pie slice per distinct date string. A
  # granularity turns it into an ordered factor of intervals; without one it
  # parses to Date and drives the gradient.
  vals <- if (identical(layer$transform, "as_date")) {
    bin_date_values(metadata[[field]], layer$granularity)
  } else {
    metadata[[field]]
  }
  is_date <- inherits(vals, "Date")
  continuous <- is.numeric(vals) || is_date
  rows <- lapply(.members(ids), function(m) match(m, metadata$isolate))

  if (continuous) {
    num <- suppressWarnings(as.numeric(vals))
    return(list(
      levels = NULL,
      date = is_date,
      shares = vector("list", length(ids)),
      counts = NULL,
      value = vapply(
        rows,
        function(r) {
          v <- num[r]
          if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
        },
        numeric(1)
      )
    ))
  }

  mapped <- mapped_values(vals)
  lev <- levels(mapped)
  shares <- lapply(rows, function(r) {
    v <- as.character(mapped[r])
    v[is.na(v)] <- MISSING_LABEL
    tab <- table(factor(v, levels = lev))
    tab <- tab[tab > 0]
    setNames(as.numeric(tab) / sum(tab), names(tab))
  })
  # How often each level is met on the drawing, which decides the keys a
  # trimmed legend keeps (mst_legend_layout).
  drawn <- as.character(mapped[unlist(rows)])
  drawn[is.na(drawn)] <- MISSING_LABEL
  list(
    levels = lev,
    date = FALSE,
    shares = shares,
    counts = setNames(as.integer(table(factor(drawn, levels = lev))), lev),
    value = rep(NA_real_, length(ids))
  )
}

#' Colours for a continuous variable's node values.
#' @param values Numeric per node.
#' @param palette Palette name.
#' @param reverse Whether the palette runs backwards.
#' @return Character vector of hex colours, grey where the value is missing.
#' @export
mst_gradient_colors <- function(values, palette, reverse = FALSE) {
  finite <- values[is.finite(values)]
  if (!length(finite)) {
    return(rep(MISSING_COLOR, length(values)))
  }
  stops <- unname(tree_level_colors(as.character(seq_len(64)), palette))
  if (isTRUE(reverse)) {
    stops <- rev(stops)
  }
  rng <- range(finite)
  span <- diff(rng)
  idx <- if (span <= 0) {
    rep(32L, length(values))
  } else {
    pmax(1L, pmin(64L, as.integer(round(1 + 63 * (values - rng[[1]]) / span))))
  }
  out <- stops[idx]
  out[!is.finite(values)] <- MISSING_COLOR
  out
}

# Safe named lookup: a level the caller did not colour must fall back, not
# error, because `x[["absent"]]` on a named vector is a subscript error.
.lookup <- function(map, key, default) {
  if (is.null(map) || !length(map) || !isTRUE(key %in% names(map))) {
    return(default)
  }
  unname(map[[key]])
}

# --- 7. Legend ---------------------------------------------------------------

# The legend's type in CSS px: the size it starts at, and the floor it shrinks
# to before any key is cut. Below 11px a key stops being readable.
MST_LEGEND_FONT_PX <- 16
MST_LEGEND_FONT_MIN_PX <- 11
# Row pitch as a multiple of the type size: the renderer's `stepY`.
MST_LEGEND_ROW_EM <- 1.9
# Most columns the legend wraps into before its type shrinks instead (L1 in
# docs/figure-text-rules.md).
MST_LEGEND_WRAP_MAX <- 3L
# The share of the canvas height the legend may run down, and the shares of its
# width the panel takes at least and at most. Past about a third of the width
# the plot is a legend with a diagram beside it: labels ellipsise instead, and
# the node tooltips carry the untruncated value.
MST_LEGEND_HEIGHT_SHARE <- 0.92
MST_LEGEND_WIDTH_MIN <- 0.12
MST_LEGEND_WIDTH_MAX <- 0.36
# Characters a key is budgeted for when the panel's width is estimated. Not a
# truncation limit — the browser measures the real string and ellipsises what
# does not fit — but set below the longest key it has to hold, the estimate is
# what does the truncating. A cluster key states both its counts
# ("Cluster 1 – 247 isolates in 175 nodes"), which is what 22 was too tight for.
MST_LEGEND_LABEL_CHARS <- 36L

# One legend entry. `kind` is "header", "key" or "note"; headers and notes are
# drawn as text-only nodes, which is how one legend block carries sections.
# `section` ties a header and its keys together for the trim, and `weight` is
# how often a key is met on the drawing; entries without a section are notes
# that are always drawn.
.legend_entry <- function(
  kind,
  label,
  color = NULL,
  shape = "dot",
  section = NULL,
  weight = NULL
) {
  list(
    kind = kind,
    label = label,
    color = color,
    shape = shape,
    section = section,
    weight = weight
  )
}

# The header and every key one mapping layer contributes, as section `section`.
.layer_entries <- function(layer, section) {
  keys <- layer$levels %||% character(0)
  if (!length(keys)) {
    return(list())
  }
  c(
    list(.legend_entry("header", layer$title, section = section)),
    lapply(keys, function(k) {
      .legend_entry(
        "key",
        k,
        color = .lookup(layer$colors, k, MISSING_COLOR),
        shape = .lookup(layer$shapes, k, "dot"),
        section = section,
        weight = .lookup(layer$counts, k, 0)
      )
    })
  )
}

#' The legend's entries, in draw order.
#'
#' Sections in a fixed order — mapped variables, then clusters, then the note
#' about node size — so a reader who has seen one of these figures knows where
#' to look in the next. Every key is listed: how many of them the canvas has
#' room for is `mst_legend_layout()`'s to decide.
#'
#' @param layers List of legend layer records (`title`, `levels`, `colors`,
#'   `shapes`, and `counts`, the isolates per level that rank the keys a
#'   trimmed legend keeps).
#' @param clusters Cluster table from `mst_clusters()`, or NULL.
#' @param cluster_colors Named colours per cluster, as they look on the canvas.
#' @param threshold Cluster threshold, for the section header.
#' @param scaled Logical. Node size encodes the isolate count.
#' @param unclustered Isolates in no cluster, or NULL to leave it unsaid.
#' @param cluster_shape Key shape for a cluster: `"square"` for a filled region,
#'   `"outline"` for one drawn as its boundary only.
#' @return List of entries.
#' @export
mst_legend_items <- function(
  layers = list(),
  clusters = NULL,
  cluster_colors = character(0),
  threshold = NULL,
  scaled = FALSE,
  unclustered = NULL,
  cluster_shape = "square"
) {
  items <- unlist(
    lapply(seq_along(layers), function(i) .layer_entries(layers[[i]], i)),
    recursive = FALSE
  )
  items <- items %||% list()

  if (!is.null(clusters) && nrow(clusters)) {
    section <- length(layers) + 1L
    items <- c(
      items,
      list(.legend_entry(
        "header",
        if (is.null(threshold)) {
          "Clusters"
        } else {
          sprintf("Clusters (≤ %s alleles)", threshold)
        },
        section = section
      )),
      lapply(seq_len(nrow(clusters)), function(i) {
        .legend_entry(
          "key",
          sprintf(
            "%s – %s",
            clusters$cluster[[i]],
            .count_label(clusters$isolates[[i]], "isolate")
          ),
          color = .lookup(cluster_colors, clusters$cluster[[i]], MISSING_COLOR),
          shape = cluster_shape,
          section = section,
          weight = clusters$isolates[[i]]
        )
      })
    )
    # The clusters account for part of the collection and the reader cannot
    # subtract their way to the rest: the cluster keys may be trimmed, and a
    # singleton is in no cluster at all yet is still an isolate in this tree.
    # Naming it keeps the section a complete partition of the isolates.
    #
    # Isolates throughout, as every key here is. How many *nodes* they came out
    # as is a fact about the drawing rather than about the clustering, and the
    # caption already gives it once for the whole tree.
    left <- suppressWarnings(as.integer(unclustered %||% NA_integer_))
    if (length(left) >= 1L && !is.na(left[[1]]) && left[[1]] > 0L) {
      items <- c(
        items,
        list(.legend_entry(
          "note",
          sprintf("Unclustered – %s", .count_label(left[[1]], "isolate"))
        ))
      )
    }
  }

  if (isTRUE(scaled) && length(items)) {
    items <- c(items, list(.legend_entry("note", "Node area ∝ isolates")))
  }
  items
}

# The section each entry belongs to, NA for a note drawn whatever the room.
.entry_sections <- function(items) {
  vapply(
    items,
    function(i) as.integer(i$section %||% NA_integer_),
    integer(1)
  )
}

# Entries one section stands in when it lists `keys` of its `demand`: the
# header, the keys, and the "+ N more" note when it is trimmed. The cost
# viz_legend$legend_key_budget() shares the room out by.
.section_entries <- function(keys, demand) {
  as.integer(keys + 1L + (keys < demand))
}

# A legend column's width in px for labels of `chars` characters at `font`: an
# estimate only, since the renderer measures the text it is about to draw.
# TEXT_EM is the same mean advance the tree's legend reserve is built on.
.legend_col_px <- function(chars, font) {
  chars * font * TEXT_EM + font * 2.6
}

# The entries with each section cut to its key budget: its most frequent keys
# kept in their own order, a missing value's key always among them (its grey
# cannot be guessed from the others), and a "+ N more" note after the last.
.trim_legend <- function(items, keys) {
  sec <- .entry_sections(items)
  kinds <- vapply(items, function(i) i$kind %||% "", character(1))
  keep <- rep(TRUE, length(items))
  more <- integer(length(items))
  for (s in names(keys)) {
    at <- which(sec == as.integer(s) & kinds == "key")
    hidden <- length(at) - keys[[s]]
    if (hidden <= 0L) {
      next
    }
    weight <- vapply(
      items[at],
      function(i) suppressWarnings(as.numeric(i$weight %||% 0)),
      numeric(1)
    )
    weight[is.na(weight)] <- 0
    weight[vapply(items[at], function(i) identical(i$label, MISSING_LABEL), logical(1))] <- Inf
    kept <- head(order(-weight, seq_along(at)), keys[[s]])
    keep[at[-kept]] <- FALSE
    more[[max(which(sec == as.integer(s)))]] <- hidden
  }
  out <- list()
  for (i in seq_along(items)) {
    if (keep[[i]]) {
      out <- c(out, items[i])
    }
    if (more[[i]] > 0L) {
      out <- c(out, list(.legend_entry("note", sprintf("+ %d more", more[[i]]))))
    }
  }
  out
}

#' Geometry for a legend of `items`, given the canvas it has to fit in.
#'
#' Replaces three sliders — orientation, font size, key size — because none of
#' the three had an answer the user could know: the font that suits four keys
#' overflows at forty-six, and the width that fits "Kenya" truncates
#' "Antimicrobial resistance surveillance".
#'
#' Legends wrap, then shrink, then trim (L1 in docs/figure-text-rules.md). The
#' room is the canvas: `MST_LEGEND_HEIGHT_SHARE` of its height, and at most
#' `MST_LEGEND_WIDTH_MAX` of its width for the columns. At each type size the
#' keys first wrap into up to `MST_LEGEND_WRAP_MAX` columns, as many as that
#' width holds; the type shrinks towards the smallest allowed only where no
#' wrap holds every key; and only where the floor does not either are keys cut,
#' least frequent first, each trimmed section ending in "+ N more". The keys are
#' budgeted by the entries the room holds (viz_legend$legend_key_budget), and a
#' section lists at most `LEGEND_FULL_MAX` keys however much room there is (L2).
#'
#' @param items List from `mst_legend_items()`.
#' @param canvas_px Numeric length-2 canvas size in pixels.
#' @param type_px Numeric length-2. Smallest type a key may be set in, and the
#'   size it starts at.
#' @return List with `ncol`, `font_size`, `symbol_size`, `step_y` (row pitch),
#'   `width` (the share of the canvas the panel may take), `rows`, `items` (the
#'   entries to draw, trimmed) and `complete` (FALSE where keys were cut).
#' @export
mst_legend_layout <- function(
  items,
  canvas_px = c(900, 600),
  type_px = c(MST_LEGEND_FONT_MIN_PX, MST_LEGEND_FONT_PX)
) {
  if (!length(items)) {
    return(list(
      ncol = 1L,
      font_size = 14,
      symbol_size = 12,
      step_y = 27,
      width = 0,
      rows = 0L,
      items = list(),
      complete = TRUE
    ))
  }
  # unlist(): the caller reads these off the browser's clientData, which hands
  # them over as a list often enough that coercing here is cheaper than trusting.
  px <- suppressWarnings(as.numeric(unlist(canvas_px)))
  px <- px[is.finite(px)]
  w <- max(if (length(px) >= 1L) px[[1]] else 900, 200)
  h <- max(if (length(px) >= 2L) px[[2]] else 600, 200)

  sec <- .entry_sections(items)
  is_key <- vapply(items, function(i) identical(i$kind, "key"), logical(1))
  ids <- unique(sec[!is.na(sec)])
  demand <- vapply(ids, function(s) sum(is_key & sec %in% s), integer(1))
  cap <- as.integer(pmin(demand, LEGEND_FULL_MAX))
  fixed <- sum(is.na(sec))
  chars <- min(
    max(nchar(vapply(items, function(i) i$label %||% "", character(1))), 1L),
    MST_LEGEND_LABEL_CHARS
  )

  # The plan at one type size: the fewest columns, up to as many as the width
  # holds, that list every section up to its cap; else the widest wrap, with
  # the keys its entries have room for. `rows` and `room` count entries, which
  # is what the renderer's column-major flow fills.
  plan_at <- function(font) {
    step <- round(font * MST_LEGEND_ROW_EM)
    per_col <- max(floor(h * MST_LEGEND_HEIGHT_SHARE / step), 1)
    widest <- .clamp(
      floor(w * MST_LEGEND_WIDTH_MAX / .legend_col_px(chars, font)),
      1L,
      MST_LEGEND_WRAP_MAX
    )
    for (cols in seq_len(widest)) {
      room <- per_col * cols
      keys <- legend_key_budget(
        demand,
        room - fixed,
        full_max = cap,
        guide_rows = .section_entries
      )
      plan <- list(
        keys = keys,
        cap = cap,
        ncol = as.integer(cols),
        room = room,
        rows = fixed + sum(.section_entries(keys, demand))
      )
      if (all(plan$keys >= plan$cap) && plan$rows <= plan$room) {
        return(plan)
      }
    }
    plan
  }
  fit <- legend_fit(type_px[[2]], type_px[[1]], plan_at)
  # Whole pixels: the bisection's size, rounded down, holds whatever it held.
  font <- floor(fit$size)
  plan <- plan_at(font)
  shown <- .trim_legend(items, setNames(plan$keys, ids))
  ncol <- plan$ncol
  list(
    ncol = ncol,
    font_size = font,
    symbol_size = .clamp(round(font * 0.85), 8, max(18, round(type_px[[1]] * 0.85))),
    step_y = round(font * MST_LEGEND_ROW_EM),
    width = .clamp(
      .legend_col_px(chars, font) * ncol / w,
      MST_LEGEND_WIDTH_MIN,
      MST_LEGEND_WIDTH_MAX
    ),
    rows = as.integer(ceiling(length(shown) / ncol)),
    items = shown,
    complete = isTRUE(all(plan$keys >= plan$cap) && plan$rows <= plan$room)
  )
}

# The legend, as a JSON payload for the canvas renderer below.
#
# Not `visLegend()`. That draws the keys as nodes of a *second* vis.js network in
# a strip beside the first, and a network laid out by hand is never framed: with
# 27 keys it showed five of them, at arbitrary zoom, with the labels running off
# both edges — which is the "legend breaks for edge cases" this replaces. There
# is no parameter that fixes it, because the strip has no idea how tall its own
# contents are.
#
# Drawn onto the main canvas instead, in screen space, from an arrangement R
# solved (`mst_legend_layout()`) and text the browser measures. R decides how
# many columns and how large the type, because those follow from the number of
# keys; the browser decides the width, because only it knows how wide a string
# is in the font it is about to use.
.legend_spec <- function(items, geom, position, font_color, panel_color, line = 1) {
  entries <- vapply(
    items,
    function(it) {
      sprintf(
        '{"k":"%s","l":%s,"c":"%s","s":"%s"}',
        it$kind,
        .json_string(it$label %||% ""),
        it$color %||% "rgba(0,0,0,0)",
        it$shape %||% "dot"
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
  sprintf(
    paste0(
      '{"items":[%s],"font":%s,"sym":%s,"stepY":%s,"ncol":%s,',
      '"maxw":%s,"lw":%s,"pos":"%s","fg":"%s","bg":"%s"}'
    ),
    paste(entries, collapse = ","),
    geom$font_size,
    geom$symbol_size,
    geom$step_y,
    geom$ncol,
    round(geom$width, 4),
    round(max(line, 1), 2),
    position,
    font_color,
    panel_color
  )
}

# Minimal JSON string escaping: a category name can carry a quote or a
# backslash, and one of those in a widget's JS is a blank plot with a console
# error nobody sees.
.json_string <- function(x) {
  x <- gsub("\\\\", "\\\\\\\\", as.character(x))
  x <- gsub('"', '\\\\"', x)
  paste0('"', gsub("[\r\n\t]", " ", x), '"')
}

# --- 8. Canvas renderers -----------------------------------------------------

# Pie / shape / border renderer.
#
# One custom renderer rather than three aesthetics fighting over `color`:
# vis.js gives a node one fill, and an MST node is a set of isolates that may
# hold several values of the mapped variable. This draws the shape, clips the
# wedges to it, strokes the border in its own colour and writes the label
# outside — so fill, shape, border colour and label colour become four
# independent channels on one node.
#
# `metadata` is a per-node JSON string (see .node_spec): vis.js hands the
# renderer only the node's own fields, so everything per-node has to travel
# there.
MST_NODE_RENDERER <- JS(
  "({ctx, x, y, state: {selected, hover}, style, font, label, metadata}) => {
  var spec = {};
  try { spec = JSON.parse(metadata || '{}'); } catch (e) { spec = {}; }
  var r = style.size;
  var shape = spec.shape || 'dot';
  var slices = spec.slices || [];
  var path = function() {
    ctx.beginPath();
    if (shape === 'square') {
      ctx.rect(x - r, y - r, 2 * r, 2 * r);
      ctx.closePath();
    } else if (shape === 'diamond' || shape === 'triangle' ||
               shape === 'triangleDown' || shape === 'hexagon') {
      var k = shape === 'diamond' ? 4 : (shape === 'hexagon' ? 6 : 3);
      var off = shape === 'triangleDown' ? Math.PI / 2 : -Math.PI / 2;
      var rr = shape === 'triangle' || shape === 'triangleDown' ? r * 1.25 : r;
      for (var i = 0; i < k; i++) {
        var a = off + i * 2 * Math.PI / k;
        var px = x + rr * Math.cos(a), py = y + rr * Math.sin(a);
        if (i === 0) { ctx.moveTo(px, py); } else { ctx.lineTo(px, py); }
      }
      ctx.closePath();
    } else {
      ctx.arc(x, y, r, 0, 2 * Math.PI);
      ctx.closePath();
    }
  };
  var drawNode = function() {
    if (style.shadow) {
      ctx.save();
      ctx.shadowColor = style.shadowColor;
      ctx.shadowBlur = style.shadowSize;
      ctx.shadowOffsetX = style.shadowX;
      ctx.shadowOffsetY = style.shadowY;
      path();
      ctx.fillStyle = slices.length ? slices[0].c : style.color;
      ctx.fill();
      ctx.restore();
    }
    if (slices.length > 1) {
      ctx.save();
      path();
      ctx.clip();
      var a0 = -Math.PI / 2;
      for (var i = 0; i < slices.length; i++) {
        var a1 = a0 + 2 * Math.PI * slices[i].v;
        ctx.beginPath();
        ctx.moveTo(x, y);
        ctx.arc(x, y, r * 1.6, a0, a1);
        ctx.closePath();
        ctx.fillStyle = slices[i].c;
        ctx.fill();
        ctx.strokeStyle = 'rgba(255,255,255,0.9)';
        ctx.lineWidth = spec.bw || 1;
        ctx.stroke();
        a0 = a1;
      }
      ctx.restore();
    } else {
      path();
      ctx.fillStyle = slices.length ? slices[0].c : style.color;
      ctx.fill();
    }
    path();
    ctx.strokeStyle = spec.border || '#000000';
    ctx.lineWidth = (spec.bw || 1) * (selected || hover ? 2.5 : 1);
    ctx.stroke();
  };
  var drawLabel = function() {
    if (!label) { return; }
    var lines = String(label).split('\\n');
    ctx.font = font.size + 'px ' + font.face;
    ctx.textAlign = 'center';
    ctx.textBaseline = 'middle';
    for (var i = 0; i < lines.length; i++) {
      var ly = y + r + (i + 1) * font.size;
      if (font.strokeWidth > 0) {
        ctx.lineWidth = font.strokeWidth;
        ctx.strokeStyle = font.strokeColor;
        ctx.lineJoin = 'round';
        ctx.strokeText(lines[i], x, ly);
      }
      ctx.fillStyle = spec.lc || font.color;
      ctx.fillText(lines[i], x, ly);
    }
  };
  return {
    drawNode: drawNode,
    drawExternalLabel: drawLabel,
    nodeDimensions: {width: 2 * r, height: 2 * r}
  };
}"
)

# One cluster's geometry as a JSON record, shared by the two hooks that draw it
# — the region underneath the graph and the name on top of it.
.blob_spec <- function(blobs, colors, label_color = NULL) {
  vapply(
    names(blobs),
    function(nm) {
      b <- blobs[[nm]]
      col <- .lookup(colors, nm, MISSING_COLOR)
      # Where the name goes (.place_cluster_labels), or above the topmost
      # member for a region the frames did not place a name for.
      top <- if (length(b$y)) which.min(b$y) else NA_integer_
      spot <- b$label %||%
        list(
          x = if (is.na(top)) 0 else b$x[[top]],
          y = if (is.na(top)) 0 else b$y[[top]] - b$radius,
          align = "center"
        )
      sprintf(
        paste0(
          '{"x":[%s],"y":[%s],"s":[%s],"rp":[%s],"rs":[%s],',
          '"r":%s,"c":"%s","lc":"%s","l":%s,"lx":%s,"ly":%s,"la":"%s"}'
        ),
        paste(round(b$x, 1), collapse = ","),
        paste(round(b$y, 1), collapse = ","),
        paste(round(as.vector(t(b$seg)), 1), collapse = ","),
        paste(round(b$r, 1), collapse = ","),
        paste(round(as.vector(t(b$seg_r)), 1), collapse = ","),
        round(b$radius, 1),
        col,
        label_color %||% col,
        .json_string(nm),
        round(spot$x, 1),
        round(spot$y, 1),
        spot$align
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# The cluster regions, drawn under the graph in graph coordinates so they pan
# and zoom with it. beforeDrawing rather than afterDrawing: a region drawn over
# the nodes reads as a shape in front of them.
#
# One region is one path: every member disc and every intra-cluster capsule is
# added as a subpath and the whole thing filled in a single call. That is what
# lets the colour be drawn at the user's own opacity instead of as an opaque
# tint — a fill per shape composites each overlap again, so a translucent region
# came out as a patchwork of darker patches wherever a disc met a capsule. The
# subpaths are wound in one direction for the same reason: nonzero winding
# subtracts an overlap traversed the other way, which would punch holes in it.
.blob_renderer <- function(
  blobs,
  colors,
  opacity = MST_CLUSTER_OPACITY,
  loose = NULL,
  outline = 0
) {
  # Nodes in no cluster, as a ring erased from the finished regions. Erased
  # rather than painted: the canvas may be transparent over the panel's own
  # backdrop, and there is no colour that is "the background" in that case.
  # Where no region reaches a node, erasing nothing costs nothing, so every
  # unclustered node is emitted and the geometry needs no proximity test.
  cut <- if (is.null(loose) || !length(loose$x)) {
    ""
  } else {
    paste0(
      "var C=[",
      paste(round(loose$x, 1), collapse = ","),
      "],CY=[",
      paste(round(loose$y, 1), collapse = ","),
      "],CR=[",
      paste(round(loose$r + (loose$casing %||% MST_NODE_CASING), 1), collapse = ","),
      "];",
      "ctx.save();ctx.globalCompositeOperation='destination-out';",
      "ctx.beginPath();for(var q=0;q<C.length;q++){",
      "ctx.moveTo(C[q]+CR[q],CY[q]);",
      "ctx.arc(C[q],CY[q],CR[q],0,2*Math.PI);}",
      "ctx.fill();ctx.restore();"
    )
  }
  # Outline mode strokes the region's path twice the wanted width and then
  # erases the path's interior, which leaves only the part of the stroke outside
  # the union of discs and capsules — the boundary, without the seams where the
  # subpaths overlap. That erase must not touch what is already on the canvas
  # (another cluster's outline), so each region is drawn on a scratch canvas
  # cached on the visible one, under the same transform, and copied across.
  JS(paste0(
    "function(ctx){var B=[",
    paste(.blob_spec(blobs, colors), collapse = ","),
    "];var A=",
    round(.clamp(as.numeric(opacity %||% MST_CLUSTER_OPACITY), 0, 1), 3),
    ";var OW=",
    round(max(as.numeric(outline %||% 0), 0), 2),
    ";var O,OC;if(OW>0){",
    "O=ctx.canvas.__mstOutline||(ctx.canvas.__mstOutline=",
    "document.createElement('canvas'));",
    "if(O.width!==ctx.canvas.width)O.width=ctx.canvas.width;",
    "if(O.height!==ctx.canvas.height)O.height=ctx.canvas.height;",
    "OC=O.getContext('2d');}",
    "B.forEach(function(b){if(!b.x.length)return;var c=ctx;",
    "if(OW>0){c=OC;c.setTransform(1,0,0,1,0,0);",
    "c.clearRect(0,0,O.width,O.height);c.setTransform(ctx.getTransform());}",
    "c.save();c.beginPath();",
    # A capsule per intra-cluster edge, as a quad of half-width b.rs[k] about
    # the segment; its round ends are the member discs added straight after.
    # The half-widths are per shape, not per cluster: each one is as wide as its
    # own surroundings allow (see .blob_clearance).
    "for(var i=0,k=0;i+3<b.s.length;i+=4,k+=2){",
    "var ax=b.s[i],ay=b.s[i+1],bx=b.s[i+2],by=b.s[i+3];",
    "var ra=b.rs[k],rb=b.rs[k+1];",
    "var dx=bx-ax,dy=by-ay,L=Math.sqrt(dx*dx+dy*dy);if(!L)continue;",
    "var ux=-dy/L,uy=dx/L;",
    "c.moveTo(ax-ux*ra,ay-uy*ra);c.lineTo(bx-ux*rb,by-uy*rb);",
    "c.lineTo(bx+ux*rb,by+uy*rb);c.lineTo(ax+ux*ra,ay+uy*ra);",
    "c.closePath();}",
    "for(var j=0;j<b.x.length;j++){var pr=b.rp[j];",
    "c.moveTo(b.x[j]+pr,b.y[j]);",
    "c.arc(b.x[j],b.y[j],pr,0,2*Math.PI);}",
    "if(OW>0){c.lineJoin='round';c.lineWidth=2*OW;c.strokeStyle=b.c;",
    "c.stroke();c.globalCompositeOperation='destination-out';c.fill();",
    "c.restore();ctx.save();ctx.setTransform(1,0,0,1,0,0);",
    "ctx.drawImage(O,0,0);ctx.restore();}",
    "else{c.globalAlpha=A;c.fillStyle=b.c;c.fill();c.restore();}});",
    cut,
    "}"
  ))
}

# Where each cluster's name is written, at type size `size` in graph units.
#
# Anchored to the region's own edge node rather than to its mean — a cluster laid
# out along a diagonal has a mean nowhere near its outline, which is how a name
# once floated in open space beside the shape it named. Four places are tried
# per region: above its topmost member, below its bottommost, and beside its
# rightmost and leftmost. Regions are placed largest first (the order
# mst_cluster_blobs() returns them in), each taking the side that overlaps no
# name already placed and covers the fewest nodes. With only "above", names in
# a dense part of a 150-isolate drawing collided at every legible size and the
# fit had to switch all of them off.
#
# Returns one row per region: the anchor (`x`, baseline `y`, `align`), the box
# the text fills (`x0`, `y0`, `x1`, `y1`), whether every side collided
# (`clash`) and how many nodes the box covers (`cover`).
.place_cluster_labels <- function(blobs, x, y, radius, size) {
  gap <- size * 0.35
  placed <- matrix(numeric(0), 0, 4)
  rows <- vector("list", length(blobs))
  for (i in seq_along(blobs)) {
    b <- blobs[[i]]
    w <- nchar(names(blobs)[[i]]) * size * MST_CLUSTER_LABEL_EM
    top <- which.min(b$y)
    bottom <- which.max(b$y)
    left <- which.min(b$x)
    right <- which.max(b$x)
    cand <- data.frame(
      x = c(
        b$x[[top]],
        b$x[[bottom]],
        b$x[[right]] + b$radius + gap,
        b$x[[left]] - b$radius - gap
      ),
      y = c(
        b$y[[top]] - b$radius - gap,
        b$y[[bottom]] + b$radius + gap + size,
        b$y[[right]] + size / 2,
        b$y[[left]] + size / 2
      ),
      align = c("center", "center", "left", "right"),
      stringsAsFactors = FALSE
    )
    cand$x0 <- cand$x - w * c(0.5, 0.5, 0, 1)
    cand$x1 <- cand$x0 + w
    cand$y0 <- cand$y - size
    cand$y1 <- cand$y
    clash <- vapply(
      seq_len(nrow(cand)),
      function(k) {
        nrow(placed) > 0L &&
          any(
            placed[, 1] < cand$x1[[k]] &
              cand$x0[[k]] < placed[, 3] &
              placed[, 2] < cand$y1[[k]] &
              cand$y0[[k]] < placed[, 4]
          )
      },
      logical(1)
    )
    cover <- vapply(
      seq_len(nrow(cand)),
      function(k) {
        sum(
          x + radius > cand$x0[[k]] &
            x - radius < cand$x1[[k]] &
            y + radius > cand$y0[[k]] &
            y - radius < cand$y1[[k]]
        )
      },
      numeric(1)
    )
    free <- which(!clash)
    pick <- if (length(free)) free[[which.min(cover[free])]] else 1L
    rows[[i]] <- cbind(
      cand[pick, ],
      clash = !length(free),
      cover = cover[[pick]]
    )
    placed <- rbind(
      placed,
      c(cand$x0[[pick]], cand$y0[[pick]], cand$x1[[pick]], cand$y1[[pick]])
    )
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# The cluster names, in graph coordinates but drawn *after* the graph.
#
# They used to ride along in the region hook, which is a beforeDrawing handler —
# so every name was painted underneath the nodes and branches and any that
# landed on the tree was simply covered up. Two things fix that: drawing them
# last, and a halo behind the glyphs so they stay legible over whatever they do
# cross.
#
# Where each name goes is decided in R (.place_cluster_labels): beside the
# region, at whichever of its four sides is clear of the names already placed.
.cluster_label_js <- function(
  blobs,
  colors,
  size = 16,
  color = NULL,
  halo = "#ffffff"
) {
  size <- max(round(as.numeric(size %||% 16)), 0)
  if (!length(blobs) || size <= 0) {
    return("")
  }
  paste0(
    "var CL=[",
    paste(.blob_spec(blobs, colors, color), collapse = ","),
    "];var LS=",
    size,
    ";ctx.save();ctx.font='bold '+LS+'px sans-serif';",
    "ctx.textAlign='center';ctx.textBaseline='bottom';",
    "ctx.lineJoin='round';ctx.lineWidth=Math.max(3,LS*0.28);",
    "ctx.strokeStyle='",
    halo,
    "';",
    "CL.forEach(function(b){if(!b.x.length)return;",
    "ctx.textAlign=b.la||'center';",
    "ctx.strokeText(b.l,b.lx,b.ly);",
    "ctx.fillStyle=b.lc;ctx.fillText(b.l,b.lx,b.ly);});",
    "ctx.restore();"
  )
}

#' One-line caption stating how branch length is to be read.
#'
#' A minimum spanning tree has no natural scale bar the way a phylogeny with a
#' substitution rate does — the allelic distance is already printed on every
#' branch — but *which* of `MST_LENGTH_MODES` decided how long to draw one is
#' not otherwise visible anywhere on the canvas, and the three modes draw very
#' different pictures from the same numbers: a reader who assumes proportional
#' length while looking at a log-scaled tree will misjudge how related two
#' clusters are. This is this medium's equivalent of a scale bar, in the spirit
#' of the legend line a BioNumerics-style figure prints for its own convention
#' ("thick/short = 1 locus different").
#'
#' @param mode One of `MST_LENGTH_MODES`.
#' @param shorten Logical. Long branches are capped and dashed.
#' @param cap_mult Numeric. The cap actually in force, as a multiple of the
#'   median — the same value `mst_edge_lengths()` was called with.
#' @return A character string, never empty.
#' @export
mst_scale_caption <- function(
  mode,
  shorten = TRUE,
  cap_mult = MST_MAX_EDGE_MULT
) {
  base <- switch(
    mode %||% "log",
    real = "Branch length is proportional to allelic distance.",
    uniform = "Branch lengths are not to scale.",
    "Branch length is log-scaled."
  )
  if (isTRUE(shorten) && !identical(mode, "uniform")) {
    paste(
      base,
      sprintf(
        "Branches over %sx the median are capped and dashed.",
        cap_mult %||% MST_MAX_EDGE_MULT
      )
    )
  } else {
    base
  }
}

#' One-line summary of what the drawn tree is made of.
#'
#' Two numbers a reader of the figure otherwise has to take on trust. How many
#' nodes the isolates came out as says whether the picture is one dot per
#' isolate or a collapsed one — a 253-isolate collection drawn as 249 nodes is
#' a different claim from 253 — and it is the only place the effect of the
#' collapse threshold is stated. The median and mean allelic distance are the
#' distribution the branches were drawn from: a median far below the mean is
#' the long-tailed case the log scale and the branch cap exist for, so the two
#' numbers together are what makes the sentence beside them checkable.
#'
#' @param counts Isolate counts per node, from `mst_node_sizes()`.
#' @param weights Edge weights (allelic distances) of the drawn tree.
#' @return A character string; empty when there is nothing drawn.
#' @export
mst_stats_caption <- function(counts, weights) {
  counts <- suppressWarnings(as.numeric(counts))
  counts <- counts[is.finite(counts)]
  if (!length(counts)) {
    return("")
  }
  out <- sprintf(
    "%s in %s",
    .count_label(sum(counts), "isolate"),
    .count_label(length(counts), "node")
  )

  w <- suppressWarnings(as.numeric(weights))
  w <- w[is.finite(w)]
  if (length(w)) {
    out <- paste0(
      out,
      sprintf(
        # Branch lengths, named as such: these summarise the tree's edges, which
        # are the shortest links in the data, and read as "allelic distance"
        # they were taken for the mean over all isolate pairs that the sidebar
        # status reports — a much larger number for the same collection.
        "; branch length median %s, mean %s, range %s–%s alleles",
        .stat_label(median(w)),
        .stat_label(mean(w)),
        .stat_label(min(w)),
        .stat_label(max(w))
      )
    )
  }
  paste0(out, ".")
}

# The caption: one or more lines at the foot of the canvas, flush with the
# legend's edge so it reads as the legend's footnote, and sized to its own text
# rather than to a column grid — the legend's per-key layout would ellipsise a
# sentence meant to be read whole. Lines rather than one long
# sentence because the two things it says — the length convention and the
# summary statistics — are read separately, and a caption wider than the canvas
# is squeezed by fillText() into unreadable condensed type.
.caption_js <- function(
  lines,
  font_color,
  panel_color,
  side = "left",
  font = MST_CAPTION_FONT_PX
) {
  lines <- as.character(lines %||% character(0))
  lines <- lines[!is.na(lines) & nzchar(lines)]
  if (!length(lines)) {
    return("")
  }
  paste0(
    "var pr=ctx.canvas.width/ctx.canvas.clientWidth;",
    "ctx.save();ctx.setTransform(pr,0,0,pr,0,0);",
    "var W=ctx.canvas.clientWidth,H=ctx.canvas.clientHeight;",
    "var f=",
    font,
    ";ctx.font=f+'px sans-serif';",
    "var ls=[",
    paste(.json_string(lines), collapse = ","),
    "];",
    "var lh=f+4,tw=0;",
    "ls.forEach(function(s){tw=Math.max(tw,ctx.measureText(s).width);});",
    # 8 and 10: the legend panel's own padding and offset, so the two line up.
    "var pad=4,bh=ls.length*lh+2*pad,y0=H-bh-6;",
    # A legend reaching down to the caption moves it to the legend's other side.
    "var res=this.__ptReserve,off=10+(res&&res.h>y0?res.w:0);",
    "var bw=Math.min(tw+16,W-10-off);",
    # What the framing has to keep clear at the foot (.fit_view_js).
    "this.__ptCaption=bh+6;",
    "var R=",
    if (identical(side, "right")) "true" else "false",
    ",x0=R?W-bw-off:off;",
    "ctx.globalAlpha=0.88;ctx.fillStyle='",
    panel_color,
    "';",
    "ctx.fillRect(x0,y0,bw,bh);",
    # Quieter than the legend above it; the panel's fill keeps it legible.
    "ctx.globalAlpha=0.75;ctx.fillStyle='",
    font_color,
    "';ctx.textAlign=R?'right':'left';",
    "ctx.textBaseline='middle';",
    "ls.forEach(function(s,i){",
    "ctx.fillText(s,R?x0+bw-8:x0+8,y0+pad+lh/2+i*lh,bw-16);});",
    "ctx.restore();"
  )
}

# Draws the cluster names and the legend, frames the drawing in the panel, and
# clears the loading overlay — one function, because vis.js takes one handler
# per event.
#
# Order matters twice over. The cluster names go first, while the context is
# still in *graph* coordinates, so they pan and zoom with the tree they name;
# everything after `.legend_js`/`.caption_js` resets the transform to screen
# space, where a legend and a caption belong.
#
# All of it hangs off a completed draw. The overlay has to, because with physics
# off there is no stabilisation and `stabilizationIterationsDone` never fires.
# The fit has to for a related reason: vis.js frames a network for you only at
# the end of a *simulation*, so a network handed finished coordinates is drawn at
# whatever zoom and offset the canvas happened to start at — which is how a
# correctly laid-out 186-node MST came out half off the panel.
#
# The fit runs once, not on every draw: fit() itself redraws, so a fit per draw
# would loop, and it would overrule the user the moment they scrolled. When a
# legend is drawn the fit also gives up the strip the legend occupies, so the
# two do not sit on top of each other. A resize is the one case where
# re-framing is what the user meant.
.drawn_js <- function(
  legend_spec = NULL,
  caption = NULL,
  caption_fg = "#000000",
  caption_bg = "#ffffff",
  cluster_labels = "",
  extent = NULL,
  caption_side = "left",
  caption_font = MST_CAPTION_FONT_PX
) {
  legend <- if (is.null(legend_spec)) {
    ""
  } else {
    paste0(
      "var L=",
      legend_spec,
      ";",
      "if(L.items.length){",
      "var pr=ctx.canvas.width/ctx.canvas.clientWidth;",
      "ctx.save();ctx.setTransform(pr,0,0,pr,0,0);",
      "var W=ctx.canvas.clientWidth,H=ctx.canvas.clientHeight;",
      "var fit=function(s,avail){",
      "if(ctx.measureText(s).width<=avail)return s;",
      "while(s.length>1&&ctx.measureText(s+'\\u2026').width>avail)",
      "{s=s.slice(0,-1);}return s+'\\u2026';};",
      "var font=function(it){return (it.k==='header'?'bold '+L.font:",
      "it.k==='key'?L.font:L.font-1)+'px sans-serif';};",
      # Each entry measured in its own font, and only a key's label stands
      # behind a symbol: the widest note used to be given that room as well.
      "var wid=0,gut=L.sym*2.2;L.items.forEach(function(it){ctx.font=font(it);",
      "wid=Math.max(wid,ctx.measureText(it.l).width+(it.k==='key'?gut:0));});",
      "var colW=Math.min(wid+8,(W*L.maxw)/L.ncol);",
      "var rows=Math.ceil(L.items.length/L.ncol);",
      "var pw=colW*L.ncol+8,ph=rows*L.stepY+14;",
      "var x0=L.pos==='right'?W-pw-10:10,y0=10;",
      "ctx.globalAlpha=0.88;ctx.fillStyle=L.bg;",
      "ctx.fillRect(x0,y0,pw,ph);ctx.globalAlpha=1;",
      "ctx.lineWidth=L.lw;ctx.textBaseline='middle';",
      "L.items.forEach(function(it,i){",
      "var col=Math.floor(i/rows),row=i%rows;",
      "var cx=x0+8+col*colW,cy=y0+7+row*L.stepY+L.stepY/2;",
      "if(it.k==='key'){var r=L.sym/2;",
      "ctx.beginPath();",
      "if(it.s==='square'||it.s==='outline'){ctx.rect(cx,cy-r,2*r,2*r);}",
      "else if(it.s==='dot'){ctx.arc(cx+r,cy,r,0,2*Math.PI);}",
      "else{var k=it.s==='diamond'?4:(it.s==='hexagon'?6:3);",
      "var off=it.s==='triangleDown'?Math.PI/2:-Math.PI/2;",
      "for(var j=0;j<k;j++){var a=off+j*2*Math.PI/k;",
      "var px=cx+r+r*Math.cos(a),py=cy+r*Math.sin(a);",
      "if(j===0){ctx.moveTo(px,py);}else{ctx.lineTo(px,py);}}",
      "ctx.closePath();}",
      "if(it.s==='outline'){ctx.lineWidth=Math.max(2,L.lw);ctx.strokeStyle=it.c;ctx.stroke();",
      "ctx.lineWidth=L.lw;}else{ctx.fillStyle=it.c;ctx.fill();",
      "ctx.strokeStyle='rgba(0,0,0,0.45)';ctx.stroke();}",
      "ctx.font=font(it);ctx.fillStyle=L.fg;",
      "ctx.textAlign='left';",
      "ctx.fillText(fit(it.l,colW-gut-6),cx+gut,cy);",
      "}else{",
      "ctx.font=font(it);ctx.fillStyle=L.fg;ctx.textAlign='left';",
      "ctx.fillText(fit(it.l,colW-4),cx,cy);}});",
      "ctx.restore();",
      # What the framing has to leave clear, in pixels, so the drawing and its
      # key do not land on each other: the panel and the 10px it stands off.
      "this.__ptReserve={w:pw+10,h:ph+10,side:L.pos};}"
    )
  }
  paste0(
    "function(ctx){",
    cluster_labels,
    legend,
    .caption_js(caption, caption_fg, caption_bg, caption_side, caption_font),
    if (.has_extent(extent)) MST_FIT_JS,
    "if(!this.__ptFitted){this.__ptFitted=true;",
    .fit_view_js(extent),
    "}",
    # Reports the draw to app/js/plot-reveal.js, which ends this stage's
    # loading overlay and UI hold. Absent from a saved HTML file, hence the
    # guard.
    "if(window.__ptPlotDrawn&&this.body)window.__ptPlotDrawn(this.body.container);}"
  )
}

.has_extent <- function(extent) length(extent) == 4L && all(is.finite(extent))

# Frame the view on the drawing's extent, as large as the canvas allows.
#
# Replaces vis.js's fit(), which frames the nodes only — so a cluster name or
# the outer edge of a region was cut off at the canvas edge — never zooms past
# 1, and knows nothing of the legend or the caption painted over the canvas.
# The drawing is fitted into what those leave: the legend is kept clear either
# beside or above the drawing, whichever leaves it larger, and the caption band
# below. Same arithmetic as .fit_scale(), which the fit predicts sizes with.
.fit_view_js <- function(extent) {
  if (!.has_extent(extent)) {
    return("this.fit({animation:false});")
  }
  paste0(
    "var E=[",
    paste(round(extent, 1), collapse = ","),
    "];",
    "var W=ctx.canvas.clientWidth,H=ctx.canvas.clientHeight;",
    "if(W>0&&H>0){",
    "var M=",
    MST_FIT_MARGIN_PX,
    ",bw=Math.max(E[2]-E[0],1),bh=Math.max(E[3]-E[1],1);",
    "var box=function(l,t,r,b){",
    "return{s:Math.min((r-l)/bw,(b-t)/bh),l:l,t:t,r:r,b:b};};",
    "var bot=H-M-(this.__ptCaption||0),res=this.__ptReserve;",
    "var best=box(M,M,W-M,bot);",
    "if(res){var side=res.side==='right'?box(M,M,W-M-res.w,bot)",
    ":box(M+res.w,M,W-M,bot);",
    "var above=box(M,M+res.h,W-M,bot);best=side.s>=above.s?side:above;}",
    "var s=Math.max(Math.min(best.s,",
    MST_MAX_ZOOM,
    "),",
    MST_MIN_ZOOM,
    ");",
    "var cx=(best.l+best.r)/2,cy=(best.t+best.b)/2;",
    "this.moveTo({scale:s,animation:false,position:{",
    "x:(E[0]+E[2])/2-(cx-W/2)/s,y:(E[1]+E[3])/2-(cy-H/2)/s}});}"
  )
}

MST_RESIZE_JS <- "function(){this.__ptFitted=false;}"

# The visNetwork binding answers every container resize (a sidebar collapsing)
# with a bare network.fit(), which lands after the re-framing above and undoes
# it: vis.js's fit() knows nothing of the legend or the caption, so the drawing
# ended up underneath them. On this network fit() therefore means our framing.
MST_FIT_JS <- paste0(
  "if(!this.__ptFit){this.__ptFit=true;",
  "this.fit=function(){this.__ptFitted=false;this.redraw();};}"
)

# Keeps the node/edge tooltip inside the plot (PB-72). The tooltip is not
# vis.js's (the visNetwork binding hides that one) but the binding's own
# `position: fixed` div, put 5px right of the cursor and never pulled back in:
# near the right edge it ran under the controls sidebar, and a long isolate list
# ran off the bottom of the window. The binding fills and places it in its own
# showPopup handler, which runs before this one. Here it is capped at the plot's
# size, allowed to wrap, flipped to the left of the cursor if it would cross the
# right edge, and clamped inside the plot.
MST_POPUP_JS <- paste0(
  "function(){var g=this.body.container,t=null,i,P=5;",
  "for(i=0;i<g.children.length;i++)",
  "if(g.children[i].style.position==='fixed')t=g.children[i];",
  "if(!t)return;var b=g.getBoundingClientRect(),s=t.style;",
  # The binding put the top-left corner at (cursor x + 5, cursor y - 20).
  "var x=parseFloat(s.left)-5,y=parseFloat(s.top)+20;",
  "s.boxSizing='border-box';s.whiteSpace='normal';",
  "s.overflowWrap='anywhere';s.overflow='hidden';",
  "s.maxWidth=Math.max(0,b.width-2*P)+'px';",
  "s.maxHeight=Math.max(0,b.height-2*P)+'px';",
  # Measured at the plot's left edge, so it is not wrapped by the window edge.
  "s.left=b.left+P+'px';var w=t.offsetWidth,h=t.offsetHeight;",
  "var l=x+5;if(l+w>b.right-P)l=x-5-w;",
  "l=Math.max(b.left+P,Math.min(l,b.right-P-w));",
  "var tp=Math.max(b.top+P,Math.min(y-20,b.bottom-P-h));",
  "s.left=l+'px';s.top=tp+'px';}"
)

# --- 9. Frames ---------------------------------------------------------------

# The last few layouts, keyed by every argument they were built from.
#
# `mst_frames()` is rebuilt for any control at all — a colour, a legend switch —
# and the layout inside it is the one costly step: on the 991-isolate reference
# collection trying the gaps and roots takes about a second.
# None of those controls reach the layout's arguments, so the answer is looked
# up rather than solved again. The result is a pure function of the key, so a
# hit is always the layout a fresh solve would have produced.
MST_LAYOUT_CACHE_SIZE <- 4L
.layout_cache <- new.env(parent = emptyenv())

# The nodes and edges that are actually drawn: the graph's own, after the
# collapse threshold has merged the branches at or below it. Shared by the
# frames and the fit, which have to agree on what is being drawn.
.drawn_graph <- function(graph, opts) {
  data <- visNetwork$toVisNetworkData(graph)
  collapsed <- mst_collapse(
    data$nodes$id,
    data$edges$from,
    data$edges$to,
    data$edges$weight,
    opts$collapse_threshold %||% 0
  )
  list(ids = collapsed$ids, edges = collapsed$edges, collapsed = collapsed)
}

# The bounding box, in graph units, of everything drawn: the nodes, the cluster
# regions, the node labels hanging below their nodes and the cluster names above
# their regions. The view is framed on this (.fit_view_js), so nothing drawn is
# cut off at the canvas edge — vis.js frames nodes only, and the regions and
# names are painted by hooks it knows nothing about.
.drawn_extent <- function(
  x,
  y,
  radius,
  blobs = list(),
  labels = NULL,
  font = 0
) {
  if (!length(x)) {
    return(c(-1, -1, 1, 1))
  }
  x0 <- min(x - radius)
  x1 <- max(x + radius)
  y0 <- min(y - radius)
  y1 <- max(y + radius)
  for (b in blobs) {
    if (length(b$x)) {
      x0 <- min(x0, b$x - b$r)
      x1 <- max(x1, b$x + b$r)
      y0 <- min(y0, b$y - b$r)
      y1 <- max(y1, b$y + b$r)
    }
    # The name's box, where the frames placed one.
    if (!is.null(b$label)) {
      x0 <- min(x0, b$label$x0)
      x1 <- max(x1, b$label$x1)
      y0 <- min(y0, b$label$y0)
      y1 <- max(y1, b$label$y1)
    }
  }
  if (!is.null(labels) && font > 0) {
    text <- as.character(labels)
    has <- nzchar(trimws(text))
    if (any(has)) {
      lines <- strsplit(text, "\n", fixed = TRUE)
      half <- vapply(
        lines,
        function(l) if (length(l)) max(nchar(l)) else 0L,
        integer(1)
      ) *
        font *
        TEXT_EM /
        2
      depth <- radius + (lengths(lines) + 0.5) * font
      x0 <- min(x0, (x - half)[has])
      x1 <- max(x1, (x + half)[has])
      y1 <- max(y1, (y + depth)[has])
    }
  }
  c(x0, y0, x1, y1)
}

#' Forget Every Remembered MST Layout
#'
#' The cache outlives Shiny sessions, so app/logic/session_restart.R clears it
#' when the user returns to the start screen: the next database starts from
#' nothing rather than next to the last one's layouts.
#'
#' @return Called for its side effect.
#' @export
clear_layout_cache <- function() {
  rm(list = ls(.layout_cache, all.names = TRUE), envir = .layout_cache)
  invisible(NULL)
}

# Look a layout up by its arguments, solving and remembering it on a miss.
.cached_layout <- function(...) {
  args <- list(...)
  key <- hash(args)
  hit <- .layout_cache[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  out <- do.call(mst_layout, args)
  order <- c(setdiff(.layout_cache$.order %||% character(0), key), key)
  stale <- head(order, max(length(order) - MST_LAYOUT_CACHE_SIZE, 0L))
  if (length(stale)) {
    rm(list = stale, envir = .layout_cache)
  }
  .layout_cache$.order <- setdiff(order, stale)
  assign(key, out, envir = .layout_cache)
  out
}

# The value a node takes for an aesthetic that can hold only one: the level with
# the largest share. A merged node with three countries has to pick, and the pie
# is where the whole distribution stays visible — which is why fill is the
# recommended aesthetic and these are the alternates.
.dominant <- function(shares, lookup, default) {
  vapply(
    shares,
    function(s) {
      if (is.null(s) || !length(s)) {
        return(default)
      }
      .lookup(lookup, names(s)[[which.max(s)]], default)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# The per-node renderer payload, one JSON string per node. `border` and `lc` are
# one colour for the whole drawing — the outline follows the edge colour and the
# caption the text colour — but they still travel per node, because vis.js hands
# a custom renderer only the node's own fields.
.node_spec <- function(slices, shapes, border, label_color, fills, line = 1) {
  vapply(
    seq_along(shapes),
    function(i) {
      sl <- slices[[i]]
      body <- if (is.null(sl) || !length(sl)) {
        sprintf('[{"v":1,"c":"%s"}]', fills[[i]])
      } else {
        paste0(
          "[",
          paste(
            sprintf('{"v":%s,"c":"%s"}', round(unname(sl), 4), names(sl)),
            collapse = ","
          ),
          "]"
        )
      }
      sprintf(
        '{"slices":%s,"shape":"%s","border":"%s","bw":%s,"lc":"%s"}',
        body,
        shapes[[i]],
        border,
        round(line, 2),
        label_color
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# Legend record + the per-node values for one mapping layer. Returns the layer's
# contribution to each channel; the caller decides which channel it lands in.
.layer_channel <- function(layer, ids, metadata, node_color) {
  vals <- mst_node_values(ids, metadata, layer$field, layer)
  continuous <- is.null(vals$levels)

  if (continuous) {
    finite <- vals$value[is.finite(vals$value)]
    breaks <- if (length(finite)) {
      quantile(finite, c(0, 0.5, 1), names = FALSE)
    } else {
      numeric(0)
    }
    # An unbinned date is carried as days since the epoch, which is meaningless
    # in a legend — it has to read back out as a date.
    keys <- if (!length(breaks)) {
      character(0)
    } else if (isTRUE(vals$date)) {
      format(as.Date(round(breaks), origin = "1970-01-01"), "%Y-%m-%d")
    } else {
      format(breaks, digits = 3, trim = TRUE)
    }
    colors <- if (length(breaks)) {
      setNames(mst_gradient_colors(breaks, layer$palette, layer$reverse), keys)
    } else {
      character(0)
    }
    per_node <- mst_gradient_colors(vals$value, layer$palette, layer$reverse)
    return(list(
      keys = keys,
      counts = NULL,
      colors = colors,
      node_color = per_node,
      # A gradient fill is a one-slice pie: the renderer path stays the same
      # whether the variable is continuous or not.
      slices = lapply(per_node, function(c) setNames(1, c))
    ))
  }

  clusters <- identical(layer$field, MST_CLUSTER_FIELD)
  colors <- styled_colors(
    tree_level_colors(vals$levels, layer$palette),
    layer,
    c(MISSING_LABEL, if (clusters) MST_UNCLUSTERED)
  )
  # "Unclustered" is grey for the same reason a missing value is: it is the
  # level a reader scans for, and a palette colour makes it look like one more
  # cluster among the rest. Keyed on the field, not the word, so a real column
  # that happens to hold "Unclustered" keeps its own colour.
  if (clusters && MST_UNCLUSTERED %in% names(colors)) {
    colors[[MST_UNCLUSTERED]] <- MISSING_COLOR
  }
  list(
    keys = vals$levels,
    counts = vals$counts,
    colors = colors,
    node_color = .dominant(vals$shares, colors, MISSING_COLOR),
    # Shares are keyed by level; the renderer needs them keyed by colour.
    slices = lapply(vals$shares, function(s) {
      if (!length(s)) {
        return(setNames(1, node_color))
      }
      setNames(
        unname(s),
        vapply(
          names(s),
          function(k) .lookup(colors, k, MISSING_COLOR),
          character(1),
          USE.NAMES = FALSE
        )
      )
    })
  )
}

#' Everything the drawing needs, derived once from the graph.
#'
#' Split out from `build_mst_visnetwork()` so the full render and the
#' incremental (visNetworkProxy) update path build the *same* nodes and edges
#' from the same code. A proxy update that disagreed with a full render would
#' show one picture until the next Generate and a different one after it.
#'
#' @param graph igraph MST from `compute_mst()`.
#' @param metadata Isolate metadata frame.
#' @param opts Resolved control values.
#' @return List with `nodes`, `edges`, `coords`, `counts`, `clusters`,
#'   `cluster_colors`, `blobs`, `legend`, `custom` and `length_mode`. On a print
#'   target also `page`: the `zoom` the whole drawing is framed at, the `unit`
#'   (graph units a printed point takes there), `left_off`, the labels the page
#'   has no room for, and `settled`, whether the target's floors are all held.
#' @export
mst_frames <- function(graph, metadata, opts) {
  if (is.null(opts$print)) {
    return(.frames_at(graph, metadata, opts))
  }
  # Everything in graph units is scaled by the zoom the view is framed at, and
  # that zoom follows from the drawing's own extent, labels included. So the
  # target's floors are solved here, against the drawing they belong to, rather
  # than in the fit: a slider moved or a plot reopened afterwards holds them just
  # the same. Sizes only ever grow to the floor, and a label that cannot be set
  # there is left off.
  px <- .page_px(opts)
  left_off <- character(0)
  repeat {
    at <- opts
    settled <- FALSE
    for (pass in seq_len(MST_PAGE_PASSES)) {
      fr <- .frames_at(graph, metadata, at)
      zoom <- .page_zoom(fr, at)
      unit <- px$per_pt / zoom
      least <- opts$print$text_pt * unit
      sizes <- c("node_font_size", "edge_font_size", "cluster_label_size")
      # A cluster label size of 0 is the reader switching the names off.
      sizes <- sizes[vapply(sizes, function(f) !isTRUE(at[[f]] == 0), logical(1))]
      at$line_min <- opts$print$line_pt * unit
      short <- sizes[vapply(sizes, function(f) (at[[f]] %||% 0) < least, logical(1))]
      if (!length(short) && isTRUE(fr$line >= at$line_min * (1 - 1e-6))) {
        settled <- TRUE
        break
      }
      # A little over, since bigger type is itself part of the extent.
      at[short] <- ceiling(least * 1.02)
      at$line_min <- at$line_min * 1.02
    }
    over <- .page_label_over(fr, at, settled)
    if (is.null(over)) {
      break
    }
    left_off <- c(left_off, over)
    opts[[over]] <- if (identical(over, "cluster_label_size")) 0 else FALSE
  }
  fr$page <- list(
    zoom = zoom,
    unit = unit,
    left_off = left_off,
    settled = settled && zoom > MST_MIN_ZOOM
  )
  fr
}

# Passes the page solve takes at most; it settles in two or three.
MST_PAGE_PASSES <- 8L

# The zoom the view frames the whole drawing at (.fit_view_js).
.page_zoom <- function(fr, opts) {
  canvas <- .canvas_size(opts$canvas_px)
  px <- .page_px(opts)
  box <- if (!isFALSE(opts$show_legend)) .legend_box_px(fr$legend, canvas, px$legend)
  lines <- if (!isFALSE(opts$show_caption)) {
    .caption_lines(opts, fr$length_mode, fr$counts, fr$edges$weight, box)
  }
  ext <- fr$extent
  # A legend as wide as the page leaves no room at all; the browser then frames
  # at this zoom too.
  .clamp(
    .fit_scale(
      ext[[3]] - ext[[1]],
      ext[[4]] - ext[[2]],
      canvas,
      box,
      .caption_px(length(lines), px$caption)
    ),
    MST_MIN_ZOOM,
    MST_MAX_ZOOM
  )
}

# The first set of labels that runs into itself on the page, as the option that
# switches it off, or NULL. Node labels go first: they are the only ones the
# drawing itself shrinks for.
.page_label_over <- function(fr, opts, settled) {
  spots <- lapply(fr$blobs, function(b) b$label)
  clash <- any(vapply(spots, function(l) isTRUE(l$clash), logical(1)))
  cover <- mean(vapply(spots, function(l) as.numeric(l$cover %||% 0), numeric(1)))
  edges_over <- .edge_labels_overflow(fr, opts$edge_font_size) ||
    .edge_labels_clash(fr, opts$edge_font_size)
  if (isTRUE(opts$show_label) && (!settled || .node_labels_clash(fr, opts$node_font_size))) {
    "show_label"
  } else if (isTRUE(opts$show_edge_label) && edges_over) {
    "show_edge_label"
  } else if (
    !isTRUE(opts$cluster_label_size == 0) &&
      length(spots) > 0L &&
      (clash || cover > MST_CLUSTER_LABEL_BUSY)
  ) {
    "cluster_label_size"
  }
}

#' What an MST could not hold of its print target.
#'
#' @param fr List from `mst_frames()`, drawn on a print target.
#' @param opts The options it was drawn with.
#' @return Character vector for `viz_fit$print_status()`, empty when all fits.
#' @export
mst_print_issues <- function(fr, opts) {
  print <- opts$print
  canvas <- .canvas_size(opts$canvas_px)
  size <- sprintf("at %g pt", print$text_pt)
  names <- c(
    show_label = "node labels",
    show_edge_label = "allelic distances",
    cluster_label_size = "cluster names"
  )
  geom <- if (length(fr$legend) && !isFALSE(opts$show_legend)) {
    mst_legend_layout(fr$legend, canvas, .page_px(opts)$legend)
  }
  # What a key's text has of its column (.drawn_js), against what it needs.
  key_room <- canvas[[1]] * (geom$width %||% 0) / (geom$ncol %||% 1L) -
    (geom$symbol_size %||% 0) * 2.2 - 6
  key_need <- vapply(
    Filter(function(i) identical(i$kind, "key"), geom$items %||% list()),
    function(i) text_width_in(i$label %||% "", geom$font_size) * 72,
    numeric(1)
  )
  c(
    if (length(fr$page$left_off)) {
      paste("there is no room for the", names[fr$page$left_off], size)
    },
    if (!is.null(geom) && !geom$complete) {
      paste("the legend cannot list every key", size)
    },
    if (any(key_need > key_room)) {
      paste("the legend's labels are cut short", size)
    },
    if (!fr$page$settled) {
      paste(if (is.null(geom)) "the tree" else "the tree and its legend", "need a wider page", size)
    },
    # A node needs as much fill between its outlines as they are wide.
    if (2 * min(fr$nodes$size) / fr$page$unit < 2 * print$line_pt) {
      sprintf("the smallest nodes are too small for lines of %g pt", print$line_pt)
    }
  )
}

#' The printed page an MST is drawn on.
#'
#' Changing the shape only re-frames the network, leaving background on the
#' longer side; laying it out again for the new shape is what Auto-fit does.
#'
#' @param print List from `viz_fit$print_target()`, or NULL.
#' @param aspect Numeric. Height over width the reader asked for.
#' @return NULL without a target, else list(width_in, aspect, capped), the
#'   aspect held to the tallest a figure may stand on the page.
#' @export
mst_page <- function(print, aspect) {
  if (is.null(print)) {
    return(NULL)
  }
  tallest <- print$height_in / print$width_in
  list(
    width_in = print$width_in,
    aspect = min(aspect, tallest),
    capped = aspect > tallest
  )
}

# The frames at the sizes `opts` holds, whatever the page they are for.
# `line_min` is the thinnest stroke, in graph units (see mst_frames()).
.frames_at <- function(graph, metadata, opts) {
  line <- opts$line_min %||% 0
  drawn <- .drawn_graph(graph, opts)
  ids <- drawn$ids
  edges <- drawn$edges
  collapsed <- drawn$collapsed

  counts <- mst_node_sizes(ids)
  n <- length(ids)

  # -- cluster assignment
  #
  # Ahead of the layout, not after it: the branches inside a cluster are kept
  # next to each other and the ones leaving it are put to the sides (see
  # mst_layout's `cluster`). The regions themselves are built further down, once
  # there are coordinates to build them from.
  #
  # Computed whatever the controls say, and that is deliberate. It is a function
  # of the threshold, which is an analysis parameter; the two things that read
  # it — the shaded regions and the mappable assignment — are display choices.
  # Deriving it only when one of them is switched on made the *layout* move when
  # a checkbox did: the same database drew a different arrangement with the
  # regions hidden, which is the one thing a toggle must never do. An unusable
  # threshold yields no clusters and the layout falls back to the plain fan.
  mapped_clusters <- any(vapply(
    opts$layers %||% list(),
    function(l) identical(l$field, MST_CLUSTER_FIELD),
    logical(1)
  ))
  found <- .found_clusters(ids, edges, counts, metadata, opts)
  if (mapped_clusters) {
    # As a metadata column, so the mapping path reads it exactly like any other
    # variable — one join, one legend, one set of pie slices.
    col <- .cluster_column(ids, found$node)
    metadata[[MST_CLUSTER_FIELD]] <- col$cluster[match(
      metadata$isolate,
      col$isolate
    )]
  }

  # -- geometry
  mode <- opts$length_mode %||% mst_length_mode(edges$weight)
  lens <- mst_edge_lengths(
    edges$weight,
    mode,
    opts$spread %||% MST_FIT_DEFAULTS$spread,
    isTRUE(opts$shorten_long),
    opts$cap_mult %||% MST_MAX_EDGE_MULT
  )
  # The size control is one slider that grows a second handle when node area
  # encodes the duplicate count, so what arrives here is a vector of one or two.
  # Reading it for what it is, rather than falling back to the fitted defaults,
  # is what makes the slider do anything at all while "Scale by duplicates" is
  # on.
  #
  # Ahead of the layout, which keeps nodes of this size clear of each other.
  sizes <- as.numeric(opts$node_size %||% MST_FIT_DEFAULTS$node_size)
  sizes <- sizes[is.finite(sizes)]
  if (!length(sizes)) {
    sizes <- MST_FIT_DEFAULTS$node_size
  }
  size_range <- if (isTRUE(opts$scale_nodes)) {
    if (length(sizes) >= 2L) {
      range(sizes)
    } else {
      c(MST_FIT_DEFAULTS$node_size_min, sizes[[1]])
    }
  } else {
    sizes[[length(sizes)]]
  }
  radii <- mst_node_radii(counts, size_range)
  pad <- opts$cluster_width %||% round(max(radii) * 0.45)

  coords <- .cached_layout(
    edges$from,
    edges$to,
    lens$length,
    ids,
    counts,
    cluster = found$node,
    radius = radii
  )
  crowding <- attr(coords, "crowding") %||% 0
  coords <- mst_rotate(coords, opts$rotation)
  # Whole numbers, because vis-network truncates a node position to one: made
  # here, the regions, the framing and the nodes all share the same set instead
  # of the nodes sitting up to a unit off the regions painted around them.
  coords$x <- round(coords$x)
  coords$y <- .unlevel_branches(
    round(coords$y),
    match(edges$from, ids),
    match(edges$to, ids)
  )

  # -- cluster regions
  clusters <- NULL
  cluster_colors <- character(0)
  key_colors <- character(0)
  blobs <- list()
  if (isTRUE(opts$show_clusters) && !is.null(found) && nrow(found$table)) {
    clusters <- found
    # An outlined cluster is told apart by its name, not its colour: every
    # boundary is drawn in the edge colour, as part of the graph's linework.
    cluster_colors <- if (identical(opts$cluster_style, "outline")) {
      setNames(
        rep(opts$edge_color %||% "#000000", nrow(clusters$table)),
        clusters$table$cluster
      )
    } else {
      tree_level_colors(
        clusters$table$cluster,
        opts$cluster_col_scale %||% "viridis"
      )
    }
    # A filled region is translucent and its key is not, so the key takes the
    # colour the region comes out as on the canvas. A transparent canvas has no
    # colour of its own and counts as white, as it does for the label halos.
    key_colors <- if (identical(opts$cluster_style, "outline")) {
      cluster_colors
    } else {
      canvas <- if (isTRUE(opts$transparent)) {
        "#ffffff"
      } else {
        opts$background %||% "#ffffff"
      }
      vapply(
        cluster_colors,
        function(col) {
          rgb(colorRamp(c(canvas, col))(MST_CLUSTER_OPACITY), maxColorValue = 255)
        },
        character(1)
      )
    }
    blobs <- mst_cluster_blobs(
      coords,
      clusters$node,
      clusters$edge,
      edges$from,
      edges$to,
      radii,
      # How far the region reaches past the nodes and branches it covers. One
      # slider, because the old Area/Skeleton pair drew the same region and
      # differed only in this.
      pad
    )
    label_size <- as.numeric(opts$cluster_label_size %||% 16)
    if (length(blobs) && label_size > 0) {
      spots <- .place_cluster_labels(
        blobs,
        coords$x,
        coords$y,
        radii,
        label_size
      )
      for (i in seq_along(blobs)) {
        blobs[[i]]$label <- as.list(spots[i, ])
      }
    }
  }

  # -- mapping layers
  layers <- Filter(
    function(l) isTRUE(l$field %in% names(metadata)),
    opts$layers %||% list()
  )
  node_color <- opts$node_color %||% "#B2FACA"
  fills <- rep(node_color, n)
  slices <- rep(list(NULL), n)
  shapes <- rep(opts$shape %||% "dot", n)
  # The outline follows the branch colour and the caption the text colour. Both
  # used to be mappable channels and neither could be read at the size a node is
  # drawn, so they are plain styling now — one colour for the whole drawing.
  border_color <- opts$edge_color %||% "#000000"
  label_color <- opts$node_font_color %||% "#000000"
  legend_layers <- list()

  for (l in layers) {
    ch <- .layer_channel(l, ids, metadata, node_color)
    fills <- ch$node_color
    slices <- ch$slices
    legend_layers <- c(
      legend_layers,
      list(list(
        title = l$title %||% l$field,
        levels = ch$keys,
        counts = ch$counts,
        colors = ch$colors
      ))
    )
  }

  # The custom renderer earns its keep as soon as anything is per-node: a pie.
  # With no mapping the native shapes are cheaper and look the same.
  custom <- length(layers) > 0L

  nodes <- data.frame(
    id = ids,
    label = if (isTRUE(opts$show_label)) {
      mst_node_labels(
        ids,
        metadata,
        opts$field,
        opts$label_lines %||% MST_FIT_DEFAULTS$label_lines
      )
    } else {
      ""
    },
    title = mst_node_titles(
      ids,
      metadata,
      vapply(layers, function(l) l$field, character(1)),
      if (is.null(clusters)) NULL else clusters$node
    ),
    x = coords$x,
    y = coords$y,
    size = radii,
    shape = if (custom) "custom" else shapes,
    color.background = fills,
    color.border = border_color,
    # Canvas pixels: the one stroke vis.js divides by the zoom itself. Everywhere
    # else, the custom renderer's outline included, a width is in graph units.
    borderWidth = max(1, .page_px(opts)$line),
    font.size = opts$node_font_size %||% MST_FIT_DEFAULTS$node_font_size,
    font.color = label_color,
    metadata = .node_spec(slices, shapes, border_color, label_color, fills, max(1, line)),
    stringsAsFactors = FALSE
  )

  # -- edges
  #
  # The branch font travels per edge rather than in visEdges(). Both live in the
  # widget's *options*, which the incremental (visNetworkProxy) path cannot
  # touch — so a font size or colour set there changed nothing until the next
  # full rebuild, and nothing rebuilds for a font. As a column it is data, and
  # data is exactly what the proxy pushes.
  # rep(, ne) rather than a bare scalar for every constant column: a threshold
  # that collapses the whole tree into one node leaves no edges at all, and
  # data.frame() recycles a length-1 column against a length-0 one by refusing
  # to build the frame.
  ne <- nrow(edges)
  edges_out <- data.frame(
    # Every edge needs a stable id, and this is not cosmetic. vis.js's DataSet
    # update() looks each item up by id and *appends* the ones it cannot find —
    # so an id-less edge table pushed through visUpdateEdges() added a second
    # copy of all 185 branches rather than updating them. The visible symptom
    # was allelic distances that could be switched on but never off again: the
    # new, unlabelled edges were drawn straight on top of the labelled ones that
    # were still there. Row position is a sound id here because every input that
    # can change the edge *set* — the graph, the collapse threshold — rebuilds
    # the widget instead of pushing into it (see `shell` in the view module).
    id = if (ne) paste0("e", seq_len(ne)) else character(0),
    from = edges$from,
    to = edges$to,
    weight = edges$weight,
    # A single space, not "": vis.js's Edge.setOptions() only overwrites a
    # label when the incoming value is truthy, so an update pushing label ""
    # is silently ignored and the last real label stays on screen forever —
    # the switch reads as on-only. A lone space is truthy, applies, and draws
    # nothing.
    label = if (isTRUE(opts$show_edge_label)) {
      as.character(edges$weight)
    } else {
      rep(" ", ne)
    },
    title = sprintf("%s allele differences", edges$weight),
    width = rep(max(1.6, line), ne),
    color = rep(opts$edge_color %||% "#000000", ne),
    font.size = rep(
      opts$edge_font_size %||% MST_FIT_DEFAULTS$edge_font_size,
      ne
    ),
    font.color = rep(opts$edge_font_color %||% "#000000", ne),
    # A capped branch is drawn dashed, so its length is visibly not a
    # measurement — the signal GrapeTree gives for a shortened branch.
    dashes = lens$shortened,
    stringsAsFactors = FALSE
  )

  # Where the regions have to be opened up for a node that is in none of them.
  # Empty unless regions are actually drawn — there is nothing to cut out of.
  loose <- if (is.null(clusters)) {
    NULL
  } else {
    out <- which(is.na(clusters$node))
    list(
      x = coords$x[out],
      y = coords$y[out],
      r = radii[out],
      casing = .clamp(0.5 * pad, 1, MST_NODE_CASING)
    )
  }

  extent <- .drawn_extent(
    coords$x,
    coords$y,
    radii,
    blobs,
    labels = if (isTRUE(opts$show_label)) nodes$label,
    font = opts$node_font_size %||% MST_FIT_DEFAULTS$node_font_size
  )

  list(
    nodes = nodes,
    edges = edges_out,
    coords = coords,
    extent = extent,
    counts = counts,
    clusters = clusters,
    # The assignment at the threshold, whether or not the regions are drawn, so
    # the sidebar status can report clusters the canvas is hiding.
    cluster_table = found$table,
    loose = loose,
    cluster_colors = cluster_colors,
    blobs = blobs,
    # As drawn, for the parts the widget paints outside its data.
    cluster_label_size = opts$cluster_label_size,
    line = line,
    # Which sections the legend carries is the reader's choice; the regions and
    # the mapping are drawn either way.
    legend = mst_legend_items(
      if (isFALSE(opts$legend_layers)) list() else legend_layers,
      if (is.null(clusters) || isFALSE(opts$legend_clusters)) {
        NULL
      } else {
        clusters$table
      },
      key_colors,
      opts$cluster_threshold,
      isTRUE(opts$scale_nodes) && max(counts) > 1L,
      # Isolates, not nodes: a node the threshold left out of every cluster may
      # still carry several zero-distance isolates.
      if (is.null(clusters)) NULL else sum(counts[is.na(clusters$node)]),
      cluster_shape = if (identical(opts$cluster_style, "outline")) {
        "outline"
      } else {
        "square"
      }
    ),
    custom = custom,
    length_mode = mode,
    collapsed = collapsed$merged,
    # Share of nodes the layout found no clear space for (see mst_layout()).
    crowding = crowding
  )
}

# --- 10. Widget --------------------------------------------------------------

#' Build the interactive MST widget.
#'
#' @param graph igraph MST from `compute_mst()`.
#' @param metadata Isolate metadata frame.
#' @param opts Resolved control values.
#' @param frames Optional pre-built `mst_frames()` result.
#' @return A `visNetwork` htmlwidget.
#' @export
build_mst_visnetwork <- function(graph, metadata, opts, frames = NULL) {
  fr <- frames %||% mst_frames(graph, metadata, opts)

  background <- if (isTRUE(opts$transparent)) {
    "rgba(0,0,0,0)"
  } else {
    opts$background %||% "#ffffff"
  }
  # The halo a label needs to stay readable over an edge. On a transparent
  # canvas there is no background colour to borrow, so white it is.
  halo <- if (isTRUE(opts$transparent)) "#ffffff" else background

  vis <- visNetwork$visNetwork(fr$nodes, fr$edges, background = background) |>
    visNetwork$visNodes(
      shadow = isTRUE(opts$shadow),
      ctxRenderer = if (fr$custom) MST_NODE_RENDERER else NULL,
      font = list(
        color = opts$node_font_color %||% "#000000",
        size = opts$node_font_size %||% MST_FIT_DEFAULTS$node_font_size,
        strokeWidth = 3,
        strokeColor = halo
      )
    ) |>
    visNetwork$visEdges(
      # Straight, not curved. A curve claims a path the data does not, and
      # vis.js's default "dynamic" smoothing adds a hidden support node per edge
      # — 185 invisible bodies for this database's MST, all simulated on every
      # frame.
      smooth = FALSE,
      # Size and colour are per edge (see mst_frames), so only the parts that
      # cannot be: the halo, which follows the canvas background, and the
      # placement.
      font = list(strokeWidth = 4, strokeColor = halo, align = "middle")
    ) |>
    # Coordinates come from mst_layout(); there is nothing left to simulate.
    visNetwork$visPhysics(enabled = FALSE, stabilization = FALSE) |>
    visNetwork$visOptions(collapse = FALSE) |>
    visNetwork$visInteraction(
      hover = TRUE,
      tooltipDelay = 200,
      zoomView = TRUE,
      # Dragging a node is the one interaction that can make this plot lie. The
      # coordinates *are* the data — every branch is drawn at the length its
      # allelic distance earned — so moving one silently breaks that, and the
      # cluster regions cannot follow it in any case: they are painted from the
      # coordinates R computed, baked into a canvas hook at build time. Panning
      # and zooming stay; only moving a node is refused.
      dragNodes = FALSE
    )

  px <- .page_px(opts)
  legend <- if (length(fr$legend) && !isFALSE(opts$show_legend)) {
    geom <- mst_legend_layout(
      fr$legend,
      opts$canvas_px %||% c(900, 600),
      px$legend
    )
    .legend_spec(
      geom$items,
      geom,
      opts$legend_ori %||% "left",
      opts$node_font_color %||% "#000000",
      halo,
      px$line
    )
  }
  # Its own switch, independent of the legend's: a mapping and a cluster
  # threshold are the reader's own choices, but which length transform drew the
  # branches is not, and a caption with no way to hide it would be exactly the
  # kind of control nobody asked for either way.
  caption <- if (!isFALSE(opts$show_caption)) {
    .caption_lines(
      opts,
      fr$length_mode,
      fr$counts,
      fr$edges$weight,
      if (!is.null(legend)) {
        .legend_box_px(fr$legend, .canvas_size(opts$canvas_px), px$legend)
      }
    )
  }

  # The region goes under the graph and its name goes over it, so the two are
  # separate hooks over the same geometry.
  cluster_labels <- if (length(fr$blobs)) {
    # Set in the figure's ink over a halo of its background, like every other
    # piece of type on the canvas.
    .cluster_label_js(
      fr$blobs,
      fr$cluster_colors,
      fr$cluster_label_size %||% 16,
      opts$node_font_color %||% "#000000",
      halo
    )
  } else {
    ""
  }

  events <- list(
    afterDrawing = JS(.drawn_js(
      legend,
      caption,
      opts$node_font_color %||% "#000000",
      halo,
      cluster_labels,
      fr$extent,
      opts$legend_ori %||% "left",
      px$caption
    )),
    resize = JS(MST_RESIZE_JS),
    showPopup = JS(MST_POPUP_JS)
  )
  if (length(fr$blobs)) {
    events$beforeDrawing <- .blob_renderer(
      fr$blobs,
      fr$cluster_colors,
      MST_CLUSTER_OPACITY,
      fr$loose,
      outline = if (identical(opts$cluster_style, "outline")) {
        max(MST_CLUSTER_OUTLINE_WIDTH, fr$line)
      } else {
        0
      }
    )
  }
  do.call(visNetwork$visEvents, c(list(graph = vis), events))
}

#' Save an MST widget as a standalone HTML file.
#'
#' The widget is re-sized to fill the browser viewport before it is written.
#' visNetwork ships `browser.fill = FALSE` and no default dimensions, so a saved
#' widget is a fixed 960x500 box inside a padded page: it wastes most of a large
#' screen, and once the network needs more room than that it overflows the box
#' and the page scrolls. Filling the viewport with zero padding is what makes the
#' exported file usable as the thing it is meant for — a whole screen showing one
#' network.
#'
#' @param widget visNetwork widget.
#' @param file Output path.
#' @param background Canvas background colour.
#' @export
save_mst_html <- function(widget, file, background) {
  widget$sizingPolicy <- sizingPolicy(
    browser.fill = TRUE,
    browser.padding = 0,
    viewer.fill = TRUE,
    viewer.padding = 0
  )
  # Explicit dimensions would win over the fill policy.
  widget$width <- NULL
  widget$height <- NULL
  # Not visNetwork::visSave(): that needs pandoc (see save_widget_html()).
  save_widget_html(widget, file, background = background)
}
