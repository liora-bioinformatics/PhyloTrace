# The print target, engine by engine: what the reader sets in the sidebar is
# what comes out on paper (rule P1, docs/figure-text-rules.md). The sidebar side
# of it is tested with each engine's view.

box::use(
  ape[rtree],
  igraph[graph_from_data_frame],
  rlang[`%||%`],
  stats[setNames],
  utils[modifyList],
)
box::use(
  app / logic / amr_plot,
  app / logic / epi_plot,
  app / logic / mst_plot,
  app / logic / tree_plot,
  app / logic / viz_fit,
  app / logic / viz_helpers,
  app / logic / viz_legend,
)

page <- viz_fit$print_target(TRUE, 170)
column <- viz_fit$print_target(TRUE, 85)

# A PDF rounds its coordinates to a hundredth.
expect_on_page <- function(draw, width_in, height_in, print) {
  expect_equal(width_in, print$width_in)
  expect_lte(height_in, print$height_in + 1e-6)
  marks <- page_marks(draw, width_in, height_in)
  expect_gte(min(marks$text_pt), print$text_pt - 0.02)
  expect_gte(min(marks$line_pt), print$line_pt - 0.006)
  expect_identical(marks$off, character(0))
}

# A key as long as real metadata gets, and as many as it gets.
long_key <- "United Kingdom of Great Britain and Northern Ireland"

test_that("a print target is off unless asked for, and cleans its fields", {
  expect_null(viz_fit$print_target(FALSE, 170, 0.5, 7))
  expect_null(viz_fit$print_target(NULL))
  target <- viz_fit$print_target(TRUE)
  expect_equal(target$width_in * 25.4, 170)
  expect_equal(target$height_in * 25.4, 225)
  expect_equal(c(target$line_pt, target$text_pt), c(0.5, 7))
  # A field being cleared is its default, and one out of range its limit.
  odd <- viz_fit$print_target(TRUE, NA, 99, "")
  expect_equal(odd$width_in * 25.4, 170)
  expect_equal(odd$line_pt, viz_fit$PRINT_RANGE$line_pt[[2]])
  expect_equal(odd$text_pt, 7)
})

test_that("the floors are the screen's own without a target", {
  expect_equal(viz_fit$text_floor(NULL), viz_fit$MIN_PRINT_PT)
  expect_equal(viz_fit$stroke(0.01, NULL), 0.01)
  expect_null(viz_fit$print_status(NULL))
  expect_equal(viz_fit$text_floor(page), 7)
  expect_equal(viz_fit$stroke(0.01, page) * viz_fit$PT_PER_LINEWIDTH, 0.5)
  expect_equal(viz_fit$stroke(3, page), 3)
})

test_that("a label too wide for its room is cut and marked", {
  expect_equal(viz_fit$shorten(long_key, 7), long_key)
  cut <- viz_fit$shorten(c(long_key, "Austria", NA), 7, 1)
  expect_match(cut[[1]], "^United Kingdom.*\u2026$")
  expect_lte(viz_fit$text_width_in(cut[[1]], 7), 1)
  expect_equal(cut[2:3], c("Austria", NA))
})

test_that("the status says plainly when the figure does not fit", {
  # A figure that fits needs no line in the sidebar.
  ok <- viz_fit$print_status(page)
  expect_true(ok$ok)
  expect_null(viz_helpers$print_status_line(ok))
  bad <- viz_fit$print_status(page, "there are too many bars")
  expect_false(bad$ok)
  expect_match(bad$text, "cannot be drawn within these limits at 170 mm")
  expect_match(bad$text, "too many bars")
})

test_that("a page grows to the shortest height that holds its legend", {
  expect_equal(viz_legend$legend_page_height(3, 9, function(h) TRUE), 3)
  expect_equal(
    viz_legend$legend_page_height(3, 9, function(h) h >= 5),
    5,
    tolerance = 0.01
  )
  # Whole at no height, the page is as tall as it may be and keys are trimmed.
  expect_equal(viz_legend$legend_page_height(3, 9, function(h) FALSE), 9)
})

# --- Tree --------------------------------------------------------------------

tree_case <- function(
  n,
  print,
  layout = "rectangular",
  hosts = c("Human", "Cattle", "Food"),
  turned = FALSE,
  genes = NULL,
  labels = NA,
  layers = NULL,
  caption = NULL
) {
  set.seed(3)
  tree <- rtree(n)
  tree$tip.label <- sprintf("GCF_%06d.1", seq_len(n))
  md <- data.frame(
    isolate = tree$tip.label,
    host = rep(hosts, length.out = n),
    # Three drugs of one scale, each holding some of its levels.
    imipenem = rep(c("Resistant", "Susceptible", NA), length.out = n),
    cefepime = rep(c("Resistant", "Intermediate", "Susceptible", NA), length.out = n),
    piperacillin = rep(c("Resistant", "Susceptible"), length.out = n)
  )
  amr <- NULL
  if (!is.null(genes)) {
    amr <- data.frame(isolate = tree$tip.label)
    amr[genes$gene] <- "Strong"
  }
  opts <- tree_plot$tree_distance_marks(list(
    root = "Automatic", layout = layout, branch_mode = "scaled",
    line_color = "#000000", bg = "#ffffff", tiplab_show = TRUE,
    tiplab = "isolate", tiplab_size = 4, tiplab_color = "#000000",
    branch_show = FALSE, branch_size = 4, branch_color = "#000000",
    tippoint_show = FALSE, tippoint_alpha = 0.7, tippoint_size = 4,
    tippoint_color = "#3A4657", tippoint_shape = 16, nodelabel_show = FALSE,
    clades = if (!is.null(caption)) {
      list(list(node = n + 2L, color = "#4E79A7", label = caption))
    } else {
      list()
    },
    rootedge_show = TRUE, turned = turned, amr_matrix = amr,
    heatmaps = if (!is.null(genes)) {
      list(list(
        kind = "amr", level = "gene", section = "amr", cols = genes$gene,
        labels = genes$gene, classes = genes$class, palette = "Reds",
        title = "Resistance genes", element = "AMR", show_element_type = TRUE
      ))
    },
    layers = layers %||% list(list(
      id = "L1", field = "host", aesthetic = "tile", palette = "Set2",
      title = "Host", n_levels = length(hosts)
    )),
    width_in = 5.5, zoom = 1, h = 0, v = 0, legend_orientation = "vertical",
    legend_size = tree_plot$LEGEND_SIZE_PT, text_scale = 1, aspect = 0.6,
    aspect_fitted = TRUE, open_angle = 0, print = print
  ))
  fit <- tree_plot$tree_fit(n, opts, md, 12, labels)
  opts$aspect <- fit$aspect
  opts$tiplab_size <- fit$tiplab_size
  opts$tiplab_show <- if (is.na(labels)) fit$labels_legible else labels
  opts <- tree_plot$tree_print_opts(opts, md)
  size <- tree_plot$tree_canvas_in(tree_plot$resolve_text_geometry(opts, md), md)
  list(tree = tree, md = md, opts = opts, size = size)
}

test_that("a tree holds its print target on paper", {
  # Branches fitted to 253 tips are drawn at a quarter of a point on screen.
  for (case in list(
    tree_case(253, page),
    tree_case(40, column),
    tree_case(40, page, "circular")
  )) {
    expect_on_page(
      function() base::print(tree_plot$build_tree_ggtree(case$tree, case$md, case$opts)),
      case$size$canvas_in,
      case$size$height_in,
      case$opts$print
    )
    expect_length(tree_plot$tree_print_issues(case$opts, case$md), 0L)
  }
})

test_that("a tree too large for the page says its branches merge", {
  case <- tree_case(900, page)
  expect_match(
    tree_plot$tree_print_issues(case$opts, case$md),
    "run into each other",
    all = FALSE
  )
})

test_that("a tree's legend and class names fit pages of every shape", {
  many <- c(long_key, sprintf("Country %02d", 1:29))
  genes <- data.frame(
    gene = c("blaTEM-1", "tet(A)", "aac(6')-Ib", "sul1"),
    class = c("Beta-lactam", "Tetracycline", "Aminoglycoside", "Sulfonamide")
  )
  for (case in list(
    # The page is taller than the disc, for the keys around it.
    tree_case(60, page, "circular", many),
    tree_case(60, page, hosts = many, turned = TRUE),
    # Eight isolates leave four drug classes a line of type each.
    tree_case(8, column, genes = genes)
  )) {
    expect_on_page(
      function() base::print(tree_plot$build_tree_ggtree(case$tree, case$md, case$opts)),
      case$size$canvas_in,
      case$size$height_in,
      case$opts$print
    )
  }
})

test_that("a page cuts no key, caption or name it has room for", {
  drug <- function(field, title, n_levels) {
    list(
      id = field, field = field, aesthetic = "tile", palette = "Set2",
      title = title, n_levels = n_levels, legend_key = "G1"
    )
  }
  shared <- list(
    drug("imipenem", "Ast Imipenem", 2L),
    drug("cefepime", "Ast Cefepime", 3L),
    drug("piperacillin", "Ast Piperacillin Tazobactam", 2L)
  )
  titles <- vapply(shared, function(l) l$title, character(1))
  genes <- data.frame(
    gene = c("blaKPC-2", "blaNDM-1", "blaOXA-48", "blaCMY-2", "tet(A)"),
    class = c(rep("Beta-lactam", 4), "Tetracycline")
  )
  drawn <- function(case) {
    marks <- page_marks(
      function() base::print(tree_plot$build_tree_ggtree(case$tree, case$md, case$opts)),
      case$size$canvas_in,
      case$size$height_in
    )
    expect_identical(marks$off, character(0))
    marks$shown
  }
  issues <- function(case) tree_plot$tree_print_issues(case$opts, case$md)

  # The first drug holds three of the four levels its guide lists.
  case <- tree_case(150, page, genes = genes, layers = shared, caption = "AmpC")
  seen <- drawn(case)
  expect_true(all(c("Intermediate", "AmpC", titles, genes$gene) %in% seen))
  expect_false(any(grepl(" shown$|^\\.\\.\\.$", seen)))
  expect_length(issues(case), 0L)

  # A caption the page cannot hold is cut before a variable loses its name.
  long <- "Carbapenemase producers of the hospital outbreak in 2019"
  case <- tree_case(150, page, genes = genes, layers = shared, caption = long)
  seen <- drawn(case)
  expect_true(all(c("Intermediate", titles, genes$gene) %in% seen))
  expect_false(long %in% seen)
  expect_match(issues(case), "caption is too long")

  # Long names over strips alone, and columns no wider than large type needs.
  case <- tree_case(60, viz_fit$print_target(TRUE, 120), layers = shared)
  expect_true(all(titles %in% drawn(case)))
  case <- tree_case(
    150, viz_fit$print_target(TRUE, 170, 0.5, 9),
    genes = genes, layers = shared[2:3]
  )
  expect_true(all(genes$gene %in% drawn(case)))
  expect_length(issues(case), 0L)

  # Round a disc the names hang from its middle, and the page is made tall enough.
  case <- tree_case(60, viz_fit$print_target(TRUE, 120), "circular", layers = shared)
  expect_true(all(titles %in% drawn(case)))
})

test_that("isolate names give way to mapped variables, and come off without a word", {
  # Few isolates: the page grows until their names fit.
  few <- tree_case(25, page)
  expect_true(few$opts$tiplab_show)
  expect_true(tree_plot$tree_tiplab_drawn(few$opts, few$md))
  # Turned on a column there is no room for them, and nobody asked for them.
  turned <- tree_case(25, column, turned = TRUE)
  expect_false(turned$opts$tiplab_show)
  expect_false(any(grepl("isolate labels", tree_plot$tree_print_issues(turned$opts, turned$md))))
  # Asked for by hand, the page says why they are missing.
  asked <- tree_case(25, column, turned = TRUE, labels = TRUE)
  expect_match(
    tree_plot$tree_print_issues(asked$opts, asked$md),
    "no room for the isolate labels",
    all = FALSE
  )
})

# --- Epi curve ---------------------------------------------------------------

test_that("an epi curve holds its print target on paper", {
  set.seed(1)
  counts <- function(n_cat, days) {
    d <- data.frame(
      date_bin = as.Date("2022-01-03") + 7 * sample(days %/% 7, 300, TRUE),
      stratum = sample(sprintf("Ward %02d", seq_len(n_cat)), 300, TRUE)
    )
    d <- stats::aggregate(list(count = rep(1L, 300)), d, sum)
    d$stratum <- factor(d$stratum, sort(unique(d$stratum)))
    d
  }
  for (case in list(
    list(data = counts(6, 400), print = page),
    # Ten years of weeks on one column: bars thinner than the white gap between
    # them would be, which then goes.
    list(data = counts(6, 3650), print = column),
    list(data = counts(40, 400), print = column)
  )) {
    opts <- list(interval = "week", col_scale = "Set2", print = case$print)
    lay <- epi_plot$epi_layout(case$data, opts)
    expect_on_page(
      function() {
        base::print(epi_plot$build_epi_ggplot(case$data, c(opts, list(layout = lay))))
      },
      lay$width_in,
      lay$height_in,
      case$print
    )
  }
})

test_that("an epi curve's dates and keys stay on a narrow page", {
  # A week's outbreak, one busy decade and countries with long names.
  cases <- list(
    list(start = "2016-03-08", by = "day", n = 25, each = 1, square = FALSE),
    list(start = "2016-01-01", by = "year", n = 9, each = 30, square = TRUE),
    list(start = "2016-01-04", by = "week", n = 90, each = 9, square = FALSE)
  )
  for (case in cases) {
    for (print in list(column, page, viz_fit$print_target(TRUE, 50))) {
      bins <- seq(as.Date(case$start), by = case$by, length.out = case$n)
      data <- data.frame(
        date_bin = bins,
        stratum = factor(rep_len(c(long_key, "Austria"), case$n)),
        count = rep_len(c(case$each, 1L), case$n)
      )
      opts <- list(
        interval = case$by, col_scale = "Set2", square = case$square, print = print
      )
      lay <- epi_plot$epi_layout(data, opts)
      # No two dates run into each other, or read the same.
      label_in <- viz_fit$text_width_in(
        format(lay$x_breaks, if (case$by == "year") "%Y" else "%d %b %Y"),
        lay$axis_pt
      )
      expect_gt(min(diff(as.numeric(lay$x_breaks))) * lay$day_in, label_in)
      expect_on_page(
        function() base::print(epi_plot$build_epi_ggplot(data, c(opts, list(layout = lay)))),
        lay$width_in,
        lay$height_in,
        print
      )
    }
  }
  expect_match(lay$issues, "labels are cut short at 7 pt", all = FALSE)
})

# --- AMR ---------------------------------------------------------------------

presence <- function(n_iso, n_gene) {
  set.seed(1)
  genes <- sprintf("gene%02d", seq_len(n_gene))
  mat <- matrix(
    stats::rbinom(n_iso * n_gene, 1, 0.4),
    n_iso,
    dimnames = list(sprintf("ISO-%03d", seq_len(n_iso)), genes)
  )
  mat[1, ] <- 1L
  attr(mat, "genes") <- data.frame(
    gene = genes,
    element_type = "AMR",
    group = rep_len(c("Beta-lactam", "Macrolide", "Tetracycline"), n_gene)
  )
  mat
}

amr_case <- function(mat, print, show_row_names = NA) {
  opts <- list(column_grouping = "cluster", grid_color = "#FFFFFF")
  blocks <- amr_plot$amr_column_blocks(mat, "cluster")
  elements <- amr_plot$amr_element_blocks(mat, "cluster")
  width <- amr_plot$amr_canvas_width_in(ncol(mat), print = print)
  dend <- amr_plot$amr_dend_cm(100, width)
  fit <- amr_plot$amr_auto_layout(
    nrow(mat), ncol(mat), width,
    show_row_names = show_row_names,
    row_label_chars = 7, row_label_text = rownames(mat), col_label_chars = 6,
    block_titles = blocks$titles, block_cols = blocks$cols,
    element_titles = elements$titles, element_cols = elements$cols,
    dend_cm = dend,
    legend_guides = amr_plot$amr_legend_guides(mat, opts),
    print = print
  )
  list(fit = fit, width = width, opts = c(opts, list(dend_size = dend), fit))
}

test_that("an AMR heatmap holds its print target on paper", {
  mat <- presence(40, 25)
  case <- amr_case(mat, page)
  height <- case$width * case$fit$aspect
  expect_length(case$fit$issues, 0L)
  expect_true(case$fit$legible && case$fit$cols_legible)
  expect_on_page(
    function() {
      base::print(amr_plot$amr_as_ggplot(
        amr_plot$build_amr_heatmap(mat, case$opts),
        width_in = case$width,
        height_in = height
      ))
    },
    case$width,
    height,
    page
  )
})

test_that("an AMR heatmap says which names a page has no room for", {
  # The screen widens the canvas for ninety gene names; a page cannot.
  crowded <- amr_case(presence(300, 90), page, show_row_names = TRUE)$fit
  expect_lte(crowded$aspect * page$width_in, page$height_in + 1e-6)
  expect_match(crowded$issues, "gene columns are too narrow", all = FALSE)
  expect_match(crowded$issues, "no room for the isolate names", all = FALSE)
  expect_null(amr_case(presence(300, 90), NULL)$fit$issues)
})

test_that("long isolate names make way for the matrix, and are kept when asked for", {
  mat <- presence(40, 25)
  rownames(mat) <- sprintf("Klebsiella_pneumoniae_ST258_isolate_%03d", 1:40)
  fit <- amr_case(mat, column)$fit
  expect_false(fit$show_row_names)
  expect_false(fit$starved)
  expect_true(amr_case(mat, column, show_row_names = TRUE)$fit$show_row_names)
})

test_that("a prevalence chart's counts and keys stay on a narrow page", {
  df <- data.frame(
    item = c("aac(6')-III", "blaPEN-I", "dpsA"),
    n = c(12L, 12L, 11L),
    group = c("Phenicol/Oxazolidinone/Quinolone", "Resistance", "Stress")
  )
  for (print in list(viz_fit$print_target(TRUE, 50), viz_fit$print_target(TRUE, 120))) {
    for (scale in c(1, 2)) {
      fit <- amr_plot$amr_prevalence_layout(
        df$item,
        df$group,
        text_scale = scale,
        print = print
      )
      expect_on_page(
        function() base::print(amr_plot$build_amr_prevalence(df, fit)),
        fit$width_in,
        fit$width_in * fit$aspect,
        print
      )
    }
  }
})

test_that("a prevalence chart holds its print target on paper", {
  bars <- function(n) {
    data.frame(
      item = sprintf("gene%03d", seq_len(n)),
      n = rev(seq_len(n)),
      group = rep_len(c("Beta-lactam", "Aminoglycoside", "Tetracycline"), n)
    )
  }
  df <- bars(30)
  fit <- amr_plot$amr_prevalence_layout(df$item, df$group, print = column)
  expect_length(fit$issues, 0L)
  # The keys start at the panel, beside the names, and no longer fit one row.
  expect_gt(fit$legend_nrow, 1L)
  expect_on_page(
    function() base::print(amr_plot$build_amr_prevalence(df, fit)),
    fit$width_in,
    fit$width_in * fit$aspect,
    column
  )
  many <- bars(200)
  fit <- amr_plot$amr_prevalence_layout(many$item, many$group, print = page)
  expect_match(fit$issues, "too many bars", all = FALSE)
})

# --- MST ---------------------------------------------------------------------

mst_case <- function(n, print, ...) {
  set.seed(5)
  ids <- sprintf("I%03d", seq_len(n))
  graph <- graph_from_data_frame(
    data.frame(
      from = ids[vapply(seq_len(n - 1L), function(i) sample.int(i, 1L), 1L)],
      to = ids[-1],
      weight = sample(c(2, 5, 30, 60), n - 1L, TRUE)
    ),
    directed = FALSE,
    vertices = data.frame(name = ids)
  )
  meta <- data.frame(isolate = ids)
  opts <- modifyList(
    list(
      show_label = TRUE, field = "isolate", label_lines = 1L,
      show_edge_label = TRUE, node_font_size = 6, edge_font_size = 6,
      node_color = "#B2FACA", edge_color = "#000000", scale_nodes = TRUE,
      node_size = c(8, 20), length_mode = "log", spread = 15,
      shorten_long = TRUE, cap_mult = 7, rotation = 0, collapse_threshold = 0,
      layers = list(), show_clusters = TRUE, cluster_threshold = 5,
      cluster_width = 15, cluster_label_size = 6, canvas_px = c(1200, 675),
      print = print
    ),
    list(...)
  )
  list(
    graph = graph, meta = meta, opts = opts,
    frames = mst_plot$mst_frames(graph, meta, opts)
  )
}

test_that("an MST is drawn at its print target's floors whatever the sliders say", {
  case <- mst_case(8, page)
  fr <- case$frames
  # Points on paper of a size in graph units.
  pt <- function(units) units / fr$page$unit
  expect_gte(pt(fr$edges$width[[1]]), 0.5)
  expect_gte(pt(fr$nodes$font.size[[1]]), 7)
  expect_gte(pt(fr$edges$font.size[[1]]), 7)
  expect_gte(pt(fr$cluster_label_size), 7)
  # The node border is the one stroke vis.js draws in canvas pixels.
  expect_gte(fr$nodes$borderWidth[[1]] / (1200 / (page$width_in * 72)), 0.5)
  expect_length(fr$page$left_off, 0L)
  expect_length(mst_plot$mst_print_issues(fr, case$opts), 0L)
  # The unit is the one the whole drawing is really framed at.
  impl <- attr(mst_plot, "namespace")
  expect_equal(
    fr$page$unit,
    impl$.page_px(case$opts)$per_pt / impl$.page_zoom(fr, case$opts),
    tolerance = 0.02
  )
})

test_that("an MST leaves off the labels a page has no room for, and says so", {
  case <- mst_case(60, column)
  expect_false(any(nzchar(case$frames$nodes$label)))
  expect_match(
    mst_plot$mst_print_issues(case$frames, case$opts),
    "no room for the node labels at 7 pt",
    all = FALSE
  )
})

test_that("an MST's page takes the shape asked for, up to the page's own height", {
  expect_null(mst_plot$mst_page(NULL, 0.6))
  asked <- mst_plot$mst_page(page, 0.6)
  expect_equal(asked$aspect, 0.6)
  expect_false(asked$capped)
  tall <- mst_plot$mst_page(page, 2.5)
  expect_equal(tall$width_in * tall$aspect, page$height_in)
  expect_true(tall$capped)
})

test_that("an MST says when its legend leaves the tree no room", {
  narrow <- mst_case(60, viz_fit$print_target(TRUE, 50))
  expect_gt(narrow$frames$page$zoom, 0)
  expect_match(
    mst_plot$mst_print_issues(narrow$frames, narrow$opts),
    "need a wider page",
    all = FALSE
  )
})

test_that("an MST without a target is drawn as it always was", {
  fr <- mst_case(8, NULL)$frames
  expect_null(fr$page)
  expect_equal(fr$edges$width[[1]], 1.6)
  expect_equal(fr$nodes$borderWidth[[1]], 1)
  expect_equal(fr$nodes$font.size[[1]], 6)
})

test_that("an MST's legend and caption are set in points, whatever the canvas measures", {
  impl <- attr(mst_plot, "namespace")
  items <- list(
    impl$.legend_entry("header", "Clusters"),
    impl$.legend_entry("key", "Cluster 1 \u2013 247 isolates")
  )
  target <- function(pt) viz_fit$print_target(TRUE, 170, 0.5, pt)
  for (w in c(500, 680, 1000, 1480)) {
    for (pt in c(5, 8, 10)) {
      px <- impl$.page_px(list(canvas_px = c(w, w * 0.6), print = target(pt)))
      font <- mst_plot$mst_legend_layout(items, c(w, w * 0.6), px$legend)$font_size
      # Whole pixels, and one over for the notes under the keys.
      over <- 2 / px$per_pt
      expect_gte(font / px$per_pt, max(pt, 8))
      expect_lte(font / px$per_pt, max(pt, 8) + over)
      expect_gte(px$caption / px$per_pt, max(pt, 8))
      expect_lte(px$caption / px$per_pt, max(pt, 8) + over)
    }
  }
})
