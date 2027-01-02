box::use(
  shiny[NS, isolate, observe, reactive, reactiveVal, testServer],
  testthat[
    expect_equal,
    expect_false,
    expect_gt,
    expect_gte,
    expect_identical,
    expect_match,
    expect_setequal,
    expect_true,
    test_that
  ],
  withr[local_tempdir],
)
box::use(
  app / logic / clusters[append_cluster, save_clusters],
  app / logic / mst_plot,
  app / logic / mst_plot[mst_node_sizes],
  app / logic / tree_plot[MISSING_COLOR],
  app / logic / viz_helpers[PLOT_SETTLE_MS, control_ids],
  app / view / visualization_mst,
)

impl <- attr(visualization_mst, "namespace")

# The drawing is built once its inputs stop moving (plot_inputs), so a mock
# session has to be walked past that timer before a change reaches the frames.
settle <- function(session) {
  session$flushReact()
  session$elapse(PLOT_SETTLE_MS + 50)
  session$flushReact()
}

# Five isolates, two of them with identical profiles — so the MST has a merged
# node, which is the case every per-node decision in this engine turns on.
alleles <- function() {
  list(
    ref = ref_alleles(),
    A = c(g1 = seqv("A1"), g2 = seqv("A2"), g3 = seqv("A3")),
    B = c(g1 = seqv("B1"), g2 = seqv("A2"), g3 = seqv("A3")),
    C = c(g1 = seqv("C1"), g2 = seqv("C2"), g3 = seqv("A3")),
    D = c(g1 = seqv("D1"), g2 = seqv("C2"), g3 = seqv("D3")),
    E = c(g1 = seqv("D1"), g2 = seqv("C2"), g3 = seqv("D3"))
  )
}

isolates <- c("A", "B", "C", "D", "E")

meta <- function() {
  meta_df(
    isolates,
    extra = list(
      host = c("Human", "Human", "Bovine", "Bovine", "Ovine"),
      purpose = c("Outbreak", "Outbreak", "Routine", "Routine", "Routine"),
      # Unique per isolate, so it cannot group them — the profile says so and
      # the mapping engine refuses it.
      ward = c("A", "B", "C", "D", "E")
    )
  )
}

# `complex_type` NULL leaves the scheme silent about its cluster distance, which
# is the other branch of the threshold default.
fixture_db <- function(dir, complex_type = 7L) {
  db <- file.path(dir, "local.db")
  build_db(db, alleles(), metadata = meta())
  if (!is.null(complex_type)) {
    con <- DBI::dbConnect(RSQLite::SQLite(), db)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(
      con,
      "INSERT INTO scheme_overview (key, value) VALUES ('Complex Type Distance', ?)",
      params = list(as.character(complex_type))
    )
  }
  db
}

# testServer starts every input NULL, and mst_frames() dereferences most of
# them, so stand the whole control panel up at its coded defaults.
set_mst_inputs <- function(session, ...) {
  defaults <- list(
    mst_show_label = TRUE,
    mst_show_edge_label = TRUE,
    mst_node_label_fontsize = 13,
    mst_edge_font_size = 20,
    mst_text_color = "#000000",
    mst_color_node = "#B2FACA",
    mst_color_edge = "#000000",
    mst_edge_font_color = "#000000",
    mst_background_color = "#ffffff",
    mst_background_transparent = TRUE,
    mst_scale_nodes = TRUE,
    mst_shadow = FALSE,
    mst_length_mode = "log",
    mst_edge_length_scale = 15,
    mst_shorten_long = TRUE,
    mst_cap_mult = 7,
    mst_rotation = 0,
    mst_collapse_threshold = 0,
    mst_show_clusters = TRUE,
    mst_cluster_col_scale = "viridis",
    mst_cluster_width = 15,
    mst_cluster_label_size = 20,
    mst_show_legend = TRUE,
    mst_legend_ori = "left",
    mst_show_scale_caption = TRUE
  )
  do.call(session$setInputs, utils::modifyList(defaults, list(...)))
}

args_for <- function(db, generate) {
  list(
    db_path = reactive(db),
    viz_metadata = reactive(meta()),
    selected_isolates = reactive(isolates),
    generate = generate,
    plot_type = reactive("MST")
  )
}

# --- The cluster threshold ----------------------------------------------------

test_that("the threshold defaults to the scheme's complex-type distance", {
  dir <- local_tempdir()
  db <- fixture_db(dir, complex_type = 7L)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    # The value and who chose it: the tooltip names the provider only for a
    # figure the provider published.
    expect_identical(scheme_threshold(), list(value = 7L, source = "published"))
    # The mirror is what the render reads, so that is where the default has to
    # land — not only in the visible control.
    expect_identical(fitted$mst_cluster_threshold, 7L)
  })
})

test_that("a scheme with no complex-type distance keeps the placeholder", {
  dir <- local_tempdir()
  db <- fixture_db(dir, complex_type = NULL)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    expect_identical(scheme_threshold(), NULL)
    expect_identical(
      fitted$mst_cluster_threshold,
      impl$THRESHOLD_PLACEHOLDER
    )
  })
})

test_that("a threshold the user set is never overwritten by the scheme's", {
  dir <- local_tempdir()
  db <- fixture_db(dir, complex_type = 7L)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session, mst_cluster_threshold = 3)
    apply_scheme_threshold()
    expect_equal(fitted$mst_cluster_threshold, 3)
    # Reset is the one route that is allowed to take it back.
    apply_scheme_threshold(force_default = TRUE)
    expect_identical(fitted$mst_cluster_threshold, 7L)
  })
})

# --- Generate and the fit -----------------------------------------------------

test_that("Generate computes the MST and fits the controls to it", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)

    expect_true(generated())
    # D and E share a profile, so five isolates make four nodes.
    expect_equal(igraph::vcount(mst_obj()), 4)
    expect_true(fitted$mst_show_label)
    # Two handles, because the size means smallest and largest.
    expect_identical(length(fitted$mst_node_size), 2L)

    fr <- frames()
    expect_identical(nrow(fr$nodes), 4L)
    expect_identical(nrow(fr$edges), 3L)
    # One of those four stands for two isolates.
    expect_identical(max(mst_node_sizes(fr$nodes$id)), 2L)
  })
})

test_that("a Generate for the other engine leaves this one's graph alone", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  plot_type <- reactiveVal("MST")
  args <- args_for(db, generate)
  args$plot_type <- plot_type
  testServer(visualization_mst$server, args = args, {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    before <- mst_obj()

    plot_type("Tree")
    generate(2L)
    settle(session)
    expect_identical(mst_obj(), before)
  })
})

# --- Variable mapping ---------------------------------------------------------

test_that("a mapped variable takes the fill; a second replaces it", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)

    session$setInputs(mst_layer_add = "host")
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$aesthetic, "node_fill")
    settle(session)
    # The fill is what shows a merged node's whole distribution.
    expect_true(frames()$custom)

    # Node fill is the MST's only channel, so a second variable replaces the
    # first rather than stacking onto it.
    session$setInputs(mst_layer_add = "purpose")
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$field, "purpose")

    # Adding the same variable twice is a no-op rather than a duplicate layer.
    session$setInputs(mst_layer_add = "purpose")
    expect_identical(length(mst_layers()), 1L)

    # A column that names every isolate uniquely cannot group them, so it is
    # refused, and the current mapping stays.
    session$setInputs(mst_layer_add = "ward")
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$field, "purpose")
  })
})

test_that("the cluster assignment is offered as a variable and colours the nodes", {
  # Why it exists: the legend counts *isolates*, the canvas shows *nodes*, and
  # the shaded region says which nodes are in a cluster only by where it stops.
  # Colouring the nodes says it on the nodes themselves, so "four unclustered"
  # can be checked by looking rather than by subtracting.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(
      session,
      mst_cluster_threshold = 1,
      mst_show_clusters = FALSE
    )
    generate(1L)
    settle(session)

    # Offered by the picker, ahead of the database's own columns.
    prof <- profiles()
    expect_identical(prof$field[[1]], mst_plot$MST_CLUSTER_FIELD)
    expect_identical(prof$group[[1]], "Clustering")
    # ... but not as a node *label*: it exists only while the frames are built.
    expect_false(mst_plot$MST_CLUSTER_FIELD %in% label_profile()$field)

    session$setInputs(mst_layer_add = mst_plot$MST_CLUSTER_FIELD)
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$field, mst_plot$MST_CLUSTER_FIELD)
    settle(session)

    # Mapped even with the regions switched off — the two are separate choices.
    fills <- frames()$nodes$color.background
    expect_true(MISSING_COLOR %in% fills)
    keys <- Filter(function(i) identical(i$kind, "key"), frames()$legend)
    labels <- vapply(keys, function(i) i$label, character(1))
    expect_true(mst_plot$MST_UNCLUSTERED %in% labels)
    expect_true(any(grepl("^Cluster ", labels)))

    # Grey, not a palette colour: it is the level a reader is scanning for.
    grey <- which(fills == MISSING_COLOR)
    expect_true(length(grey) > 0L)
  })
})

test_that("deleting the mapped layer leaves none", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    session$setInputs(mst_layer_add = "host")
    id <- mst_layers()[[1]]$id
    session$setInputs(mst_layer_delete = id)
    expect_identical(mst_layers(), list())
  })
})

test_that("the mapping list is emptied by a reset", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    session$setInputs(mst_layer_add = "host")
    expect_identical(length(mst_layers()), 1L)

    # The button only opens the confirmation dialog.
    session$setInputs(reset_settings = 1)
    expect_identical(length(mst_layers()), 1L)

    session$setInputs(reset_settings_confirm = 1)
    expect_identical(mst_layers(), list())
  })
})

# --- The node size slider -----------------------------------------------------

test_that("the size slider has two handles only while nodes are scaled", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session, mst_scale_nodes = TRUE)
    expect_true(grepl('data-type="double"', output$mst_node_size_ui$html))
    session$setInputs(mst_scale_nodes = FALSE)
    expect_false(grepl('data-type="double"', output$mst_node_size_ui$html))
  })
})

# --- What forces a rebuild ----------------------------------------------------

test_that("a colour change is a data push, not a rebuilt network", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    before <- shell()

    session$setInputs(mst_color_edge = "#FF0000")
    settle(session)
    # Same shell: the widget is left standing and the new edge table is pushed
    # into it.
    expect_identical(shell(), before)
    expect_identical(unique(drawn()$edges$color), "#FF0000")
  })
})

test_that("allelic distances can be switched back off once shown", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session, mst_show_edge_label = TRUE)
    generate(1L)
    settle(session)
    expect_false(identical(unique(drawn()$edges$label), ""))
    labelled <- drawn()$edges$id

    session$setInputs(mst_show_edge_label = FALSE)
    settle(session)
    # A single space, not "" — vis.js only overwrites a label on a truthy
    # incoming value (see mst_frames()'s comment), so "" would be silently
    # ignored and the last real label would stay on screen forever.
    expect_identical(unique(drawn()$edges$label), " ")
    # Same ids, so the push updates the branches already on the canvas. Without
    # them vis.js appended a second, unlabelled copy of every branch on top of
    # the labelled ones — which stayed, and stayed readable.
    expect_identical(drawn()$edges$id, labelled)
  })
})

test_that("the widget is rebuilt on a changed value, not a changed input", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    built <- shell_built()
    expect_false(is.null(built))

    # Re-reporting a value it already holds — which is what every echo of an
    # update*Input() message is — must not republish and so must not rebuild.
    session$setInputs(mst_shadow = FALSE, mst_legend_ori = "left")
    settle(session)
    expect_identical(shell_built(), built)

    session$setInputs(mst_legend_ori = "right")
    settle(session)
    expect_false(identical(shell_built(), built))
  })
})

test_that("a saved definition's labels reach the drawn network", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  save_clusters(db, 7L)
  table <- reactiveVal(append_cluster(meta(), db))
  generate <- reactiveVal(0L)
  args <- args_for(db, generate)
  args$viz_metadata <- reactive(table())
  testServer(visualization_mst$server, args = args, {
    drawn_names <- function() {
      widget <- paste(as.character(output$mst_plot), collapse = "")
      unique(unlist(regmatches(
        widget,
        gregexpr("PT-[0-9]{4}|Cluster [0-9]+", widget)
      )))
    }
    set_mst_inputs(session)
    settle(session)
    # Reported once by the control before it is filled, then picked.
    session$setInputs(mst_definition = impl$CUSTOM_DEFINITION)
    session$setInputs(mst_definition = "7")
    session$setInputs(mst_definition = impl$CUSTOM_DEFINITION)
    generate(1L)
    settle(session)
    expect_identical(drawn_names(), "Cluster 1")

    # At the distance already on screen, so nothing but the choice changes.
    expect_equal(fitted$mst_cluster_threshold, 7)
    session$setInputs(mst_definition = "7")
    settle(session)
    expect_identical(drawn_names(), "PT-0001")

    # The definition is run again and issues another label.
    now <- table()
    now$cluster_t7 <- sub("PT-0001", "PT-0002", now$cluster_t7)
    table(now)
    settle(session)
    expect_identical(drawn_names(), "PT-0002")
  })
})

test_that("a plot opens on the definition saved at the default distance", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  save_clusters(db, 7L)
  generate <- reactiveVal(0L)
  policy <- reactiveVal("ignore_na")
  args <- args_for(db, generate)
  args$na_handling <- reactive(policy())
  testServer(visualization_mst$server, args = args, {
    set_mst_inputs(session)
    settle(session)
    expect_identical(chosen(), "7")

    # The control's first report is what it was built with, not a pick.
    session$setInputs(mst_definition = impl$CUSTOM_DEFINITION)
    settle(session)
    expect_identical(chosen(), "7")

    # "This plot" is a choice, and a reset is what takes it back.
    session$setInputs(mst_definition = "7")
    session$setInputs(mst_definition = impl$CUSTOM_DEFINITION)
    apply_scheme_threshold()
    expect_identical(chosen(), NULL)
    apply_scheme_threshold(force_default = TRUE)
    expect_identical(chosen(), "7")

    # A plot saved on its own clustering reopens on it.
    restore(list(
      mst_definition = impl$CUSTOM_DEFINITION,
      mst_cluster_threshold = 7
    ))
    expect_identical(chosen(), NULL)
    restore(list(mst_definition = "7", mst_cluster_threshold = 7))
    expect_identical(chosen(), "7")

    # Another policy leaves the definition, and a reset asks for its own back.
    policy("omit")
    settle(session)
    expect_identical(chosen(), NULL)
    apply_scheme_threshold(force_default = TRUE)
    settle(session)
    expect_identical(chosen(), "7")
    expect_identical(request_na_handling(), "ignore_na")
  })
})

test_that("a definition brings the missing-value policy it was saved with", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  save_clusters(db, 7L, na_policy = "omit")
  policy <- reactiveVal("ignore_na")
  args <- args_for(db, reactiveVal(0L))
  args$na_handling <- reactive(policy())
  testServer(visualization_mst$server, args = args, {
    set_mst_inputs(session)
    settle(session)
    # Opens on it, and asks for the policy only once the control is there.
    expect_identical(chosen(), "7")
    expect_identical(request_na_handling(), NULL)
    session$setInputs(mst_definition = impl$CUSTOM_DEFINITION)
    expect_identical(request_na_handling(), "omit")
    policy("omit")
    settle(session)
    expect_identical(chosen(), "7")
    expect_identical(request_na_handling(), NULL)

    # The user's own policy leaves it, for good.
    policy("category")
    settle(session)
    expect_identical(chosen(), NULL)
    apply_scheme_threshold()
    expect_identical(chosen(), NULL)

    # Picking it again asks again, and survives the wait.
    session$setInputs(mst_definition = "7")
    settle(session)
    expect_identical(chosen(), "7")
    expect_identical(request_na_handling(), "omit")
    policy("omit")
    settle(session)
    expect_identical(chosen(), "7")

    # A saved plot carries its policy ahead of the control's report.
    policy("ignore_na")
    settle(session)
    saved <- list(mst_definition = "7", mst_cluster_threshold = 7)
    restore(c(saved, .na_handling = "omit"))
    settle(session)
    expect_identical(chosen(), "7")
    restore(c(saved, .na_handling = "category"))
    expect_identical(chosen(), NULL)
  })
})

test_that("two definition updates in transit at once settle", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  save_clusters(db, 7L)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    settle(session)
    session$setInputs(mst_definition = impl$CUSTOM_DEFINITION)
    session$setInputs(mst_definition = "7")
    settle(session)

    # The browser reports every update it is sent, one round trip late.
    pushed <- new.env()
    pushed$echoes <- character()
    root <- session$rootScope()
    unlockBinding("sendInputMessage", root)
    root$sendInputMessage <- function(inputId, message) {
      if (grepl("mst_definition$", inputId)) {
        pushed$echoes <- c(pushed$echoes, unlist(message$value))
      }
    }
    settle(session)
    pushed$echoes <- character()

    chosen(NULL)
    session$flushReact()
    chosen("7")
    session$flushReact()
    expect_identical(pushed$echoes, c(impl$CUSTOM_DEFINITION, "7"))

    reported <- 0L
    while (length(pushed$echoes) > reported && reported < 20L) {
      reported <- reported + 1L
      session$setInputs(mst_definition = pushed$echoes[[reported]])
    }
    expect_identical(reported, 2L)
    expect_identical(chosen(), "7")
  })
})

test_that("a plot opens on its own clustering without such a definition", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  save_clusters(db, 3L)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    settle(session)
    expect_identical(chosen(), NULL)
  })
})

test_that("a burst of control changes is drawn once, and a round trip not at all", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    runs <- new.env()
    runs$n <- 0L
    observe({
      frames()
      runs$n <- runs$n + 1L
    })
    settle(session)
    runs$n <- 0L
    before <- drawn()

    # A colour dragged through three values reaches the frames once, on the
    # last, and only once it has settled.
    session$setInputs(mst_color_edge = "#FF0000")
    session$setInputs(mst_color_edge = "#00FF00")
    session$setInputs(mst_color_edge = "#0000FF")
    expect_identical(drawn(), before)
    expect_identical(runs$n, 0L)
    settle(session)
    expect_identical(runs$n, 1L)
    expect_identical(unique(drawn()$edges$color), "#0000FF")

    # A value that goes and comes back before it settles is no change at all.
    session$setInputs(mst_color_edge = "#FF0000")
    session$setInputs(mst_color_edge = "#0000FF")
    settle(session)
    expect_identical(runs$n, 1L)
  })
})

test_that("collapsing folds the tree and says how far", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    nodes <- nrow(frames()$nodes)
    before <- shell()

    session$setInputs(mst_collapse_threshold = 1)
    settle(session)
    expect_lt(nrow(frames()$nodes), nodes)
    # A node the threshold folded away has to actually leave the canvas, and the
    # incremental path only ever updates or adds by id — it never removes one.
    expect_false(identical(shell(), before))
  })
})

test_that("rotation turns the drawing and rebuilds it", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    before <- frames()$coords$x

    session$setInputs(mst_rotation = 90)
    settle(session)
    expect_false(isTRUE(all.equal(frames()$coords$x, before)))
  })
})

test_that("the branch font is a data push too", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    before <- shell()

    session$setInputs(mst_edge_font_size = 26, mst_edge_font_color = "#FF0000")
    settle(session)
    # It used to reach neither path: not the shell, which does not depend on it,
    # and not the data, which did not carry it — so the control did nothing.
    expect_identical(shell(), before)
    expect_identical(unique(drawn()$edges$font.size), 26)
    expect_identical(unique(drawn()$edges$font.color), "#FF0000")
  })
})

test_that("the size slider reaches the radii while duplicates scale them", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session, mst_scale_nodes = TRUE)
    generate(1L)
    settle(session)

    session$setInputs(mst_node_size = c(8, 44))
    settle(session)
    expect_equal(range(frames()$nodes$size), c(8, 44))
  })
})

test_that("the label switch survives everything but a fresh Generate", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)

    session$setInputs(mst_show_label = FALSE)
    settle(session)
    expect_false(fitted$mst_show_label)

    # A refit used to ride along with the label source and take this with it.
    session$setInputs(mst_node_label = "isolate")
    settle(session)
    expect_false(fitted$mst_show_label)
  })
})

test_that("the label source is a full metadata picker, defaulting to Isolate", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    settle(session)
    expect_identical(fitted$mst_node_label, "isolate")
    # Every metadata column is offered, Isolate included — the same set
    # mst_layer_add draws from, plus Isolate itself.
    expect_true(all(c("isolate", "host", "purpose") %in% profiles()$field))

    session$setInputs(mst_node_label = "host")
    settle(session)
    expect_identical(fitted$mst_node_label, "host")
  })
})

test_that("Isolate is a selectable label source, not disabled for being unique", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    settle(session)
    # field_profiles() marks isolate non-groupable (it is unique per row),
    # which is correct for the *mapping* picker but would grey Isolate out of
    # the label picker too if the same profile reached it unmodified.
    prof <- profiles()
    expect_false(prof$groupable[prof$field == "isolate"])
    expect_true(label_profile()$groupable[prof$field == "isolate"])
  })
})

test_that("a cluster region's look rebuilds the network", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session, mst_show_clusters = TRUE)
    generate(1L)
    settle(session)
    before <- shell()

    # The region is painted by a beforeDrawing hook, which is baked into the
    # widget — the proxy cannot reach it, so every one of these has to rebuild.
    for (change in list(
      list(mst_cluster_width = 40),
      list(mst_cluster_label_size = 0)
    )) {
      previous <- shell()
      do.call(session$setInputs, change)
      settle(session)
      expect_false(identical(shell(), previous))
    }
    expect_false(identical(shell(), before))
  })
})

test_that("a legacy layer on a channel that is gone lands back on the fill", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    restore(list(
      .layers = list(list(
        id = "L1",
        field = "host",
        title = "Host",
        aesthetic = "node_border",
        palette = "viridis",
        n_levels = 2L,
        continuous = FALSE,
        auto = FALSE
      ))
    ))
    settle(session)
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$aesthetic, "node_fill")
  })
})

test_that("a change to the geometry rebuilds the network", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    # Generate fits the spread to the drawing, so start from a known one.
    session$setInputs(mst_edge_length_scale = 15)
    settle(session)
    before <- shell()
    extent <- diff(range(frames()$coords$x))

    session$setInputs(mst_edge_length_scale = 30)
    settle(session)
    expect_false(identical(shell(), before))
    expect_equal(diff(range(frames()$coords$x)), extent * 2)
  })
})

# --- Saved analyses -----------------------------------------------------------

test_that("a snapshot carries the mapping layers as well as the controls", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    session$setInputs(mst_layer_add = "host")
    snap <- snapshot()
    expect_true("mst_show_label" %in% names(snap))
    expect_identical(length(snap$.layers), 1L)
    expect_identical(snap$.layers[[1]]$field, "host")
  })
})

test_that("a saved analysis restores its layers, mirrors included", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    session$setInputs(mst_layer_add = "host")
    snap <- snapshot()
    session$setInputs(reset_settings_confirm = 1)
    expect_identical(mst_layers(), list())

    restore(snap)
    settle(session)
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$field, "host")
    # The mirror, not just the control: a restored value the browser does not
    # echo back would otherwise never reach the render.
    expect_identical(fitted$mst_node_label, "isolate")
    expect_equal(fitted$mst_edge_length_scale, snap[["mst_edge_length_scale"]])
  })
})

test_that("a saved analysis restores a non-default label source", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    session$setInputs(mst_node_label = "host")
    settle(session)
    snap <- snapshot()
    expect_identical(snap$mst_node_label, "host")

    # reset_settings' own revert to Isolate happens behind shinyjs::delay(),
    # which needs a browser to fire and so never runs inside testServer — mimic
    # it directly instead, the way the module's own delayed callback would.
    populate_metadata_selects(force_default = TRUE)
    expect_identical(fitted$mst_node_label, "isolate")

    restore(snap)
    settle(session)
    expect_identical(fitted$mst_node_label, "host")
  })
})

test_that("a pre-rewrite snapshot's pie mapping becomes a fill layer", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    restore(list(
      mst_color_var = TRUE,
      mst_col_var = "host",
      mst_col_scale = "Viridis",
      # And "Scale allelic distance" off, which is now a named transform.
      mst_scale_edges = FALSE
    ))
    settle(session)
    expect_identical(length(mst_layers()), 1L)
    expect_identical(mst_layers()[[1]]$field, "host")
    expect_identical(mst_layers()[[1]]$aesthetic, "node_fill")
    expect_identical(fitted$mst_length_mode, "uniform")
  })
})

test_that("a snapshot with no mapping at all restores no layers", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    restore(list(mst_color_var = FALSE, mst_show_label = FALSE))
    expect_identical(mst_layers(), list())
  })
})

# --- Reset settings and Auto-fit ----------------------------------------------

test_that("every control the sidebar renders is in the reset catalogue", {
  # Checked against the panel rather than against itself: the catalogue exists
  # because shinyjs::reset() silently skipped whole widget families, and only
  # the rendered markup says which families the panel actually holds.
  ids <- rendered_control_ids(
    impl$mst_controls(NS("x"), options_ui = ""),
    drop = c(
      "auto_fit",
      "reset_settings",
      # Clears itself the moment it is picked from.
      "mst_layer_add",
      # Derived, not set: the picker follows the distance and the missing-value
      # policy, so a reset of those two re-selects it on the next flush. In the
      # catalogue it would be a setting that resetting could put out of step
      # with the clustering it names.
      "mst_definition",
      # Restored by populate_metadata_selects(), which has to set its choices
      # from the loaded database as well as its value.
      "mst_node_label"
    )
  )
  expect_catalogued(ids, impl$MST_CONTROL_DEFAULTS)
})

test_that("every catalogued control is filed under exactly one family", {
  families <- control_ids(impl$MST_CONTROLS)
  expect_identical(anyDuplicated(families), 0L)
  # mst_node_size is catalogued but rendered server-side, so it is the one id
  # the panel walk above cannot see.
  expect_setequal(families, names(impl$MST_CONTROL_DEFAULTS))
})

test_that("a reset returns the pickers shinyjs::reset() used to skip", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    sent <- record_input_messages(session)

    session$setInputs(reset_settings_confirm = 1)
    settle(session)

    for (id in c(
      "mst_length_mode",
      "mst_legend_ori",
      "mst_cluster_col_scale"
    )) {
      expect_true(any(endsWith(names(sent()), id)))
    }
  })
})

test_that("Auto-fit re-solves the geometry and leaves the rest alone", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    fit <- isolate(fitted$mst_edge_length_scale)

    session$setInputs(
      mst_edge_length_scale = 50,
      mst_node_label_fontsize = 30,
      mst_color_node = "#FF0000"
    )
    settle(session)
    expect_equal(isolate(fitted$mst_edge_length_scale), 50)

    session$setInputs(auto_fit = 1)
    settle(session)
    # Nothing about the tree or the canvas changed, so the geometry re-solves
    # to exactly what it was the first time.
    expect_equal(isolate(fitted$mst_edge_length_scale), fit)
    # What the reader asked the drawing to be is fitted to, not overruled.
    expect_equal(isolate(fitted$mst_node_label_fontsize), 30)
    session$setInputs(mst_length_mode = "uniform")
    session$setInputs(auto_fit = 2)
    settle(session)
    expect_identical(isolate(fitted$mst_length_mode), "uniform")
    # A colour is a deliberate choice, left alone.
    expect_equal(isolate(input$mst_color_node), "#FF0000")
  })
})

test_that("Auto-fit leaves a mapping alone, even as the legend it adds moves the fit", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    fit_before <- isolate(fitted$mst_node_label_fontsize)

    session$setInputs(mst_layer_add = "host")
    settle(session)
    expect_identical(length(mst_layers()), 1L)

    session$setInputs(auto_fit = 1)
    settle(session)
    # The mapping itself is a deliberate choice, left alone by Auto-fit...
    expect_identical(length(mst_layers()), 1L)
    # ...even though the legend it now draws leaves less room for the tree on
    # a small canvas: the view has to zoom out further to fit beside it, and a
    # label anchored to a fixed size on the printed page has to grow in graph
    # units to still land there.
    expect_gt(isolate(fitted$mst_node_label_fontsize), fit_before)
  })
})

test_that("Auto-fit before a network exists changes nothing", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session, mst_node_label_fontsize = 30)
    settle(session)
    session$setInputs(auto_fit = 1)
    settle(session)
    expect_equal(isolate(fitted$mst_node_label_fontsize), 30)
  })
})

test_that("the status reports isolates, clusters and the matrix's problems", {
  fr <- list(counts = c(1L, 2L, 1L, 1L, 1L), cluster_table = data.frame(cluster = "Cluster 1"))
  dist <- list(n = 6L, missing = "ghost", mean = 7.25, all_identical = FALSE)

  html <- as.character(impl$mst_status(fr, dist, 10, "ignore_na"))

  expect_match(html, "1 isolate left out", fixed = TRUE)
  expect_match(html, "6 isolates in 5 nodes", fixed = TRUE)
  expect_match(html, "Mean pairwise distance 7.2 alleles", fixed = TRUE)
  expect_match(html, "1 cluster at \u2264 10 alleles", fixed = TRUE)
})

test_that("the status says so when the threshold finds no cluster", {
  fr <- list(counts = c(1L, 1L), cluster_table = data.frame(cluster = character(0)))

  html <- as.character(impl$mst_status(fr, NULL, 3, "ignore_na"))

  expect_match(html, "No clusters at \u2264 3 alleles", fixed = TRUE)
  expect_false(grepl("Mean pairwise", html))
})

test_that("the rendered status reads off the drawn network and the matrix", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  args <- args_for(db, generate)
  # A selected isolate the database holds no profile for.
  args$selected_isolates <- reactive(c(isolates, "ghost"))
  testServer(visualization_mst$server, args = args, {
    set_mst_inputs(session)
    generate(1L)
    settle(session)

    html <- output$mst_status_ui$html
    expect_match(html, "1 isolate left out", fixed = TRUE)
    expect_match(html, "ghost", fixed = TRUE)
    expect_match(html, "5 isolates in 4 nodes", fixed = TRUE)
    expect_match(html, "Mean pairwise distance", fixed = TRUE)
    expect_match(html, "alleles", fixed = TRUE)
  })
})

test_that("a reopened network keeps its saved geometry on its redraw", {
  # The Generate that redraws a reopened plot must not refit the geometry the
  # plot was saved with (PHYL-136); the next one does.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  saved <- list(
    mst_show_label = FALSE,
    mst_show_edge_label = FALSE,
    mst_length_mode = "uniform",
    mst_node_label_fontsize = 31,
    mst_edge_font_size = 33,
    mst_edge_length_scale = 41,
    mst_rotation = 90,
    mst_cluster_width = 29,
    mst_cluster_label_size = 37
  )
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    session$flushReact()

    restore(saved)
    generate(1L)
    settle(session)
    for (id in names(saved)) {
      expect_equal(fitted[[id]], saved[[id]], label = id)
    }

    generate(2L)
    settle(session)
    expect_true(fitted$mst_show_label)
  })
})

test_that("the print target draws the MST for the page, and gives the screen back", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    screen <- frames()

    session$setInputs(mst_print = TRUE, mst_print_width = 85, mst_print_line = 1)
    settle(session)
    expect_gte(frames()$edges$width[[1]] / frames()$page$unit, 1)
    expect_false(is.null(print_state()))
    # Every size follows from the framing, which only a rebuild can change.
    expect_identical(shell_built()$page$print, print_mirror$target())
    saved <- snapshot()

    session$setInputs(mst_print = FALSE)
    settle(session)
    expect_equal(frames(), screen)
    expect_true(is.null(print_state()))

    # A reopened plot is on its page ahead of the browser's echo.
    restore(saved)
    settle(session)
    expect_equal(mst_opts()$print$width_in * 25.4, 85)
  })
})

test_that("a colour picked for one value is kept on the mapping", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  testServer(visualization_mst$server, args = args_for(db, reactiveVal(0L)), {
    set_mst_inputs(session)
    first <- sort(unique(viz_metadata()$host))[[1]]
    session$setInputs(mst_layer_add = "host")
    session$setInputs(mst_layer_edit = mst_layers()[[1]]$id)
    session$setInputs(
      mst_layer_palette = "Set1",
      mst_layer_color_mode = "each",
      mst_layer_color_1 = "#D7191C"
    )
    session$setInputs(mst_layer_apply = 1)
    expect_identical(mst_layers()[[1]]$colors, stats::setNames(list("#D7191C"), first))
  })
})

test_that("moving the nodes redraws the network without pushing into the old one", {
  # The cluster regions are baked into the widget, so nodes pushed into it
  # before the rebuild stood off their regions until the new one was drawn.
  pushes <- 0L
  imports <- parent.env(impl)
  real <- imports$visUpdateNodes
  unlockBinding("visUpdateNodes", imports)
  withr::defer({
    imports$visUpdateNodes <- real
    lockBinding("visUpdateNodes", imports)
  })
  imports$visUpdateNodes <- function(...) pushes <<- pushes + 1L
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    pushes <<- 0L

    for (change in list(list(mst_rotation = 45), list(mst_edge_length_scale = 30))) {
      before <- drawn()
      do.call(session$setInputs, change)
      settle(session)
      expect_false(identical(drawn()$coords, before$coords))
      expect_identical(pushes, 0L)
    }

    # What the widget can take in place still is.
    session$setInputs(mst_color_edge = "#FF0000")
    settle(session)
    expect_identical(pushes, 1L)
  })
})

test_that("a print target gives the canvas the page's shape, kept by a restore", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  testServer(visualization_mst$server, args = args_for(db, generate), {
    set_mst_inputs(session)
    generate(1L)
    settle(session)
    expect_identical(page(), NULL)
    expect_identical(capture_height(4000), NULL)

    session$setInputs(mst_print = TRUE, mst_aspect_ratio = 0.5)
    settle(session)
    expect_equal(mst_opts()$canvas_px[[2]] / mst_opts()$canvas_px[[1]], 0.5)
    expect_equal(capture_height(4000), 2000)

    session$returned$restore(list(mst_print = TRUE, mst_aspect_ratio = 0.8))
    expect_equal(page()$aspect, 0.8)
  })
})

test_that("the element the canvas size is read from has a box to report", {
  html <- as.character(visualization_mst$ui("mst"))
  tag <- regmatches(html, regexpr('<div[^>]*id="mst-plot_area"[^>]*>', html))
  expect_match(tag, "shiny-report-size")
  expect_match(tag, "display: flex")
})
