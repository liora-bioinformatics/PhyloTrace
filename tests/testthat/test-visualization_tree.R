box::use(
  shiny[isolate, NS, observe, reactive, reactiveVal, testServer],
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_length,
    expect_lt,
    expect_match,
    expect_setequal,
    expect_true,
    test_that
  ],
  stats[setNames],
  withr[local_tempdir],
)
box::use(
  app / logic / amr_plot,
  app / logic / field_profile[field_profiles],
  app / logic / tree_plot,
  app / logic / viz_export,
  app / logic / viz_fit,
  app / logic / viz_helpers[control_ids, PLOT_SETTLE_MS],
  app / view / visualization_tree,
)

impl <- attr(visualization_tree, "namespace")

# The plot barrier settles the controls before it rebuilds anything, so that a
# slider drag is one redraw rather than one per reported value. A mock session
# has to be walked past that timer or the tree is never built.
settle <- function(session) {
  session$flushReact()
  session$elapse(PLOT_SETTLE_MS + 50)
  session$flushReact()
}

# Four isolates is the smallest tree the distance matrix will build (>= 3).
alleles <- function() {
  list(
    ref = ref_alleles(),
    A = c(g1 = seqv("A1"), g2 = seqv("A2"), g3 = seqv("A3")),
    B = c(g1 = seqv("B1"), g2 = seqv("A2"), g3 = seqv("A3")),
    C = c(g1 = seqv("C1"), g2 = seqv("C2"), g3 = seqv("A3")),
    D = c(g1 = seqv("D1"), g2 = seqv("C2"), g3 = seqv("D3"))
  )
}

fixture_db <- function(dir) {
  db <- file.path(dir, "local.db")
  build_db(db, alleles(), metadata = meta_df(c("A", "B", "C", "D")))
  db
}

# testServer starts every input NULL, and the ggtree build dereferences most of
# them (a NULL size reaches unit() and errors), so stand the whole control
# panel up at its coded defaults.
set_tree_inputs <- function(session) {
  session$setInputs(
    nj_root_isolate = "Automatic",
    nj_layout = "rectangular",
    nj_color = "#000000",
    nj_bg = "#ffffff",
    nj_tiplab_show = TRUE,
    nj_tiplab = "isolate",
    nj_tiplab_size = 4,
    nj_tiplab_color = "#000000",
    nj_mapping_show = FALSE,
    nj_show_branch_label = FALSE,
    nj_branch_size = 4,
    nj_branch_color = "#000000",
    nj_tippoint_size = 4,
    nj_tippoint_color = "#3A4657",
    nj_tipcolor_mapping_show = FALSE,
    nj_tipshape_mapping_show = FALSE,
    nj_nodelabel_show = FALSE,
    nj_heatmap_show = FALSE,
    nj_rootedge_show = FALSE,
    nj_turned = FALSE,
    nj_aspect_ratio = 0.6
  )
}

# --- The fitted-control mirrors ----------------------------------------------

test_that("a fitted value reaches the plot without waiting for the input", {
  testServer(
    visualization_tree$server,
    args = list(plot_type = reactiveVal("Tree")),
    {
      set_tree_inputs(session)
      session$flushReact()

      # What the fit does at Generate. The input still holds 4 — in the browser
      # the new value has only just been sent.
      set_fitted("nj_tiplab_size", 2.3)
      session$flushReact()

      expect_equal(tree_opts()$tiplab_size, 2.3)
      expect_equal(isolate(input$nj_tiplab_size), 4)
    }
  )
})

test_that("the browser echoing a fitted value back does not redraw", {
  testServer(
    visualization_tree$server,
    args = list(plot_type = reactiveVal("Tree")),
    {
      set_tree_inputs(session)
      session$flushReact()

      draws <- 0L
      observe({
        tree_opts()
        draws <<- draws + 1L
      })
      session$flushReact()
      expect_identical(draws, 1L)

      # The fit: one redraw, with the right values.
      set_fitted("nj_tiplab_size", 2.3)
      session$flushReact()
      expect_identical(draws, 2L)

      # The echo of the updateSliderInput that went with it. This is the second
      # and third render a Generate used to log.
      session$setInputs(nj_tiplab_size = 2.3)
      session$flushReact()
      expect_identical(draws, 2L)

      # A user drag is a real change and must still redraw.
      session$setInputs(nj_tiplab_size = 7)
      session$flushReact()
      expect_identical(draws, 3L)
      expect_equal(tree_opts()$tiplab_size, 7)
    }
  )
})

test_that("adding a mapping layer redraws once, and only when it changes", {
  # The old per-aesthetic pickers were rewritten on every Generate whether or
  # not their switch was on, and each rewrite echoed back from the browser a
  # flush later — a second draw for a mapping the plot was not drawing. Layers
  # are written only by a user action, so there is no server-sent value left to
  # echo; this test pins that property to the new shape.
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    ward = sprintf("W-%02d", 1:8),
    purpose = rep(c("outbreak", "surveillance"), 4),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()

      draws <- 0L
      observe({
        tree_opts()
        draws <<- draws + 1L
      })
      session$flushReact()
      draws <- 0L

      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      expect_identical(draws, 1L)
      expect_identical(length(tree_opts()$layers), 1L)
      expect_equal(tree_opts()$layers[[1]]$field, "purpose")

      # Confirming the same set again is a no-op, and so not a second draw.
      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      expect_identical(draws, 1L)

      # A column with a different value per isolate groups nothing, so it has
      # no aesthetic to take and adds no layer — and still must not redraw.
      session$setInputs(nj_layer_add_confirm = c("purpose", "ward"))
      session$flushReact()
      expect_identical(draws, 1L)
      expect_identical(length(tree_opts()$layers), 1L)

      # Unticking everything and confirming removes the mapping.
      session$setInputs(nj_layer_add_confirm = list())
      session$flushReact()
      expect_identical(draws, 2L)
      expect_identical(length(tree_opts()$layers), 0L)
    }
  )
})

test_that("a mapping layer can be removed again", {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    purpose = rep(c("outbreak", "surveillance"), 4),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()

      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      id <- tree_opts()$layers[[1]]$id

      session$setInputs(nj_layer_delete = id)
      session$flushReact()
      expect_identical(length(tree_opts()$layers), 0L)
    }
  )
})

test_that("Generate resolving a select costs no extra draw", {
  # The reported case, as the console reported it: one Generate logged
  # "tree rebuild: tiplab" and "tree rebuild: tiles" *after* it had already
  # drawn. Both came from updates the server sends to the browser, which reach
  # input$ only on the echo — a flush after the tree was drawn from the stale
  # value. Resolving them into the mirrors instead puts them in the same draw
  # as the tree they belong to.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      # The label source still on the placeholder the UI ships with, which is
      # not a column of this database — what Generate has to resolve.
      session$setInputs(nj_tiplab = "Species")
      session$flushReact()

      draws <- 0L
      observe({
        tree_plot_built()
        draws <<- draws + 1L
      })
      session$flushReact()
      draws <- 0L

      generate(1L)
      settle(session)

      expect_identical(draws, 1L)
      expect_equal(tree_opts()$tiplab, "isolate")
      # Nothing is mapped, so there is nothing for the mappings to contribute.
      expect_identical(length(tree_opts()$layers), 0L)
    }
  )
})

test_that("a second Generate on the same isolates still draws", {
  # The barrier republishes only on a real difference, which is the point of it
  # — but re-confirming the same isolate set re-arms Generate without changing
  # anything it computes: the same tree from the same metadata. Nothing was
  # republished, no plot was drawn, and the loading overlay (which comes down
  # on the plot's own value event) spun on over a picture that was already
  # correct until its 45-second client-side timeout. Pressing Generate is an
  # explicit request for the plot, so it draws one.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      draws <- 0L
      observe({
        tree_plot_built()
        draws <<- draws + 1L
      })
      session$flushReact()
      draws <- 0L

      generate(1L)
      settle(session)
      expect_identical(draws, 1L)

      # Identical selection, identical options: the tree computed is the very
      # same object.
      generate(2L)
      settle(session)
      expect_identical(draws, 2L)
    }
  )
})

test_that("a mapping re-fits the layout, like a heatmap does", {
  # A mapped strip carries a header, and a header is a band taken out of the
  # height the rows had (tree_band_in) — exactly what a heatmap's column names
  # do. The mappings were left out of the re-fit back when a strip was thought
  # to be paid for by a wider canvas alone, so the aspect stayed at the answer
  # for a tree with nothing beside it until the next Generate or Auto-fit.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(
    isolate = c("A", "B", "C", "D"),
    purpose = c("outbreak", "surveillance", "outbreak", "surveillance"),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)

      sent <- record_input_messages(session)
      session$setInputs(nj_layer_add_confirm = "purpose")
      settle(session)

      # The fit sends its answer unconditionally, so the message is the proof
      # that it ran at all — whatever this particular mapping resolves to.
      expect_length(grep("nj_aspect_ratio$", names(sent()), value = TRUE), 1L)
    }
  )
})

test_that("the canvas changes with the picture, not before it", {
  # renderPlot takes its width and height from plot_canvas(). Read live, those
  # moved a whole debounce ahead of the image: removing a heatmap resized the
  # box while the plot drawn for the old one was still on screen, so the
  # branches stretched across the gap it left for a fraction of a second.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)
      before <- plot_canvas()$height_in

      session$setInputs(nj_aspect_ratio = 3)
      session$flushReact()
      expect_identical(plot_canvas()$height_in, before)

      settle(session)
      expect_gt(plot_canvas()$height_in, before)
    }
  )
})

test_that("the canvas knows whether the aspect is still the fit's", {
  # Only a fitted aspect lets the annotation columns widen the page for the
  # text size (G1); a ratio the reader set holds (G4). A saved Analysis carries
  # which it was, so it reopens at the same width.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)
      expect_true(tree_opts()$aspect_fitted)
      # The browser echoing the fitted value back is not a hand-set ratio.
      session$setInputs(nj_aspect_ratio = isolate(fitted$nj_aspect_ratio))
      session$flushReact()
      expect_true(tree_opts()$aspect_fitted)
      saved <- snapshot()
      expect_equal(saved$.fit_aspect, isolate(fitted$nj_aspect_ratio))

      session$setInputs(nj_aspect_ratio = 3)
      session$flushReact()
      expect_false(tree_opts()$aspect_fitted)

      restore(saved)
      session$flushReact()
      expect_true(tree_opts()$aspect_fitted)
    }
  )
})

test_that("Generate names the isolates when the rows can hold a name", {
  # The fit decides the labels in both directions wherever it is armed at all.
  # Only ever switching them *off* left a tree fitted for labels with none on
  # it — the aspect had bought the rows and nothing was set in them until
  # Auto-fit was pressed, which is what made Auto-fit look like it had turned
  # something on by itself.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$setInputs(nj_tiplab_show = FALSE)
      session$flushReact()
      expect_false(isolate(fitted$nj_tiplab_show))

      generate(1L)
      settle(session)
      # Four tips have room for their names, so the fit draws them.
      expect_true(isolate(fitted$nj_tiplab_show))
    }
  )
})

test_that("the label source carries the database's own fields before Generate", {
  # The reported bug: every variable picker listed the placeholder names
  # viz_helpers declares them with — "Isolation Date", "Host", "Country" — which
  # are columns of no real database, and only a Generate replaced them.
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    organism = rep("P. aeruginosa", 8),
    purpose = rep(c("outbreak", "surveillance"), 4),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()

      # No generate() at all.
      expect_equal(isolate(fitted$nj_tiplab), "isolate")
    }
  )
})

test_that("a mapping is offered every column, and picks the aesthetic itself", {
  # The behaviour the rewrite is for: the shape picker used to *hide* any
  # column with more than six levels, so a user looking for `country` found
  # nothing and no reason why. Now every column is profiled and offered, and
  # the engine — not the user — decides what a column can drive.
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:40),
    organism = rep("P. aeruginosa", 40),
    purpose = rep(c("outbreak", "surveillance", "screening", "referral"), 10),
    country = sprintf("C%02d", seq_len(40) %% 20),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()

      # Four levels fits the six-shape ceiling, so it takes the scarce
      # aesthetic and leaves the colours free.
      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      expect_equal(tree_opts()$layers[[1]]$aesthetic, "tippoint_shape")

      # Twenty levels cannot be shapes and would be noise as text colour, so it
      # goes to a strip with a generated palette — no ColorBrewer overflow.
      session$setInputs(nj_layer_add_confirm = c("purpose", "country"))
      session$flushReact()
      expect_equal(tree_opts()$layers[[2]]$aesthetic, "tile")
      expect_equal(tree_opts()$layers[[2]]$palette, "viridis")

      # The points are the mapping's: they are drawn because something is
      # mapped onto them, and for no other reason.
      expect_true(tree_opts()$tippoint_show)

      # And they go with it. Leaving them behind put dots on the tree that
      # nothing was mapped to.
      session$setInputs(nj_layer_delete = "L1")
      session$flushReact()
      expect_length(tree_opts()$layers, 1L)
      expect_false(tree_opts()$tippoint_show)
    }
  )
})

test_that("the tip points have no controls of their own", {
  # A tip point is drawn because a variable is mapped onto it, so the mark is
  # the mapping's: its colour or its shape carries the value and its size is
  # fitted to the row pitch. The three controls that used to sit in Elements
  # were three ways to contradict a mapping the reader had just made — hiding
  # the marks a legend was drawn for, overriding the shape scale, fading them
  # out — so the panel is gone and the plot's own values are fixed.
  ids <- rendered_control_ids(impl$tree_controls(NS("x")), drop = character(0))
  expect_false(any(
    c(
      "nj_tippoint_show",
      "nj_tippoint_shape",
      "nj_tippoint_alpha",
      "nj_tippoint_size"
    ) %in%
      ids
  ))
  # The fit still solves a point size; it simply has nowhere to be typed in.
  expect_true("nj_tippoint_size" %in% names(impl$FITTED_DEFAULTS))

  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:12),
    purpose = rep(c("outbreak", "surveillance", "screening"), 4),
    stringsAsFactors = FALSE
  )
  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      expect_false(tree_opts()$tippoint_show)

      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      expect_equal(tree_opts()$layers[[1]]$aesthetic, "tippoint_shape")
      expect_true(tree_opts()$tippoint_show)
      # Fixed, and the same whatever the mapping is.
      expect_identical(tree_opts()$tippoint_shape, impl$TIPPOINT_SHAPE)
      expect_identical(tree_opts()$tippoint_alpha, impl$TIPPOINT_ALPHA)

      session$setInputs(nj_layer_delete = "L1")
      session$flushReact()
      expect_length(tree_opts()$layers, 0L)
      expect_false(tree_opts()$tippoint_show)
    }
  )
})

test_that("the tree's own width is fixed, not taken from the browser", {
  # renderPlot re-executes whenever the output's pixel size changes, so a canvas
  # sized from session$clientData redraws the tree — a second of work for a few
  # hundred tips — on every width the browser reports, which is what drew one
  # Generate three times. The width the plot, the label reserve and the export
  # all work from is a constant instead. (A resize cannot be simulated here:
  # testServer's session refuses writes to clientData.)
  testServer(
    visualization_tree$server,
    args = list(plot_type = reactiveVal("Tree")),
    {
      set_tree_inputs(session)
      session$flushReact()
      expect_equal(plot_width_in(), impl$TREE_PANEL_IN)
      expect_equal(tree_opts()$width_in, impl$TREE_PANEL_IN)
    }
  )
})

test_that("the branch mode alone decides the distance read-outs", {
  expect_true(
    impl$TREE_CONTROL_DEFAULTS$nj_branch_lengths %in% tree_plot$BRANCH_MODES
  )
  # No switch for either scale: a wrong one cannot be picked.
  ids <- rendered_control_ids(impl$tree_controls(NS("x")))
  expect_false(any(c("nj_axis_show", "nj_treescale_show") %in% ids))

  testServer(
    visualization_tree$server,
    args = list(plot_type = reactiveVal("Tree")),
    {
      set_tree_inputs(session)
      session$setInputs(nj_branch_lengths = "scaled")
      session$flushReact()
      expect_true(tree_opts()$axis_show)
      expect_false(tree_opts()$treescale_show)

      session$setInputs(nj_branch_lengths = "shortened")
      session$flushReact()
      expect_false(tree_opts()$axis_show)
      expect_true(tree_opts()$treescale_show)

      # A cladogram writes its distances on the branches whatever the switch.
      session$setInputs(
        nj_branch_lengths = "cladogram",
        nj_show_branch_label = FALSE
      )
      session$flushReact()
      expect_false(tree_opts()$axis_show)
      expect_false(tree_opts()$treescale_show)
      expect_true(tree_opts()$branch_show)
    }
  )
})

test_that("the truncated mode is only offered a tree with something to cut", {
  # A synonym for "to scale" is not a choice, and a reader who picks it to see
  # what it does would get nothing for the click.
  expect_identical(
    impl$branch_length_choices(FALSE),
    tree_plot$BRANCH_MODES[tree_plot$BRANCH_MODES != "shortened"]
  )
  expect_identical(impl$branch_length_choices(TRUE), tree_plot$BRANCH_MODES)

  # The fixture's four isolates are far too few edges for a quartile to mean
  # anything (tree_plot's BRANCH_BREAK_MIN_EDGES), so Generate never has a
  # truncated mode to offer — and the picker's own choices, not only the
  # chosen value, have to say so.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      sent <- record_input_messages(session)
      generate(1L)
      settle(session)

      msg <- sent()[[grep("^nj_branch_lengths$", names(sent()), value = TRUE)]]
      expect_false(grepl("shortened", msg$options))
      expect_false(identical(isolate(fitted$nj_branch_lengths), "shortened"))
    }
  )
})

test_that("the canvas grows for what is drawn beside the tree", {
  # The reported failure: an annotation or a legend was paid for out of the
  # tree's own width, so switching a heatmap on turned the tree into a hairline.
  # The tree's budget is fixed; the canvas is what moves.
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    purpose = rep(c("outbreak", "surveillance"), 4),
    amr_gly = rep(c("aac", ""), 4),
    stringsAsFactors = FALSE
  )
  attr(meta, "amr_cols") <- "amr_gly"

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta, amr_cols = "amr_gly")),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()
      bare <- plot_canvas()
      expect_equal(bare$canvas_in, impl$TREE_PANEL_IN)

      # A mapping adds a legend, and a tile strip beside the tips.
      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      mapped <- plot_canvas()
      expect_gt(mapped$canvas_in, bare$canvas_in)
      # The tree itself keeps its width, and the height keeps its row pitch.
      expect_equal(tree_opts()$width_in, impl$TREE_PANEL_IN)
      expect_equal(mapped$height_in, bare$height_in)
    }
  )
})

test_that("a radial canvas is the disc, not the square it is drawn in", {
  # The reported fault. A circular figure was sized to the square panel
  # CoordPolar draws the disc across four fifths of, so a tenth of its height
  # was blank ring above the drawing and another tenth below — whitespace the
  # reader crops off by hand after exporting.
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$setInputs(nj_layout = "circular")
      session$flushReact()
      round <- plot_canvas()

      # The panel is the tree's whole budget; the image is the disc inside it.
      expect_lt(round$height_in, impl$TREE_PANEL_IN)
      expect_gt(round$height_in, impl$TREE_PANEL_IN * 0.75)
      # With nothing beside it a disc is square on the page.
      expect_equal(round$canvas_in, round$height_in)
    }
  )
})

test_that("the canvas cannot grow without limit", {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    v = rep(c("an extremely long category label", "another very long one"), 4),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$setInputs(nj_layer_add_confirm = "v")
      session$flushReact()
      expect_lte(
        plot_canvas()$canvas_in,
        impl$TREE_PANEL_IN * viz_fit$CANVAS_MAX_FACTOR
      )
    }
  )
})

test_that("Generate draws the tree exactly once, already fitted", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  selected <- reactiveVal(c("A", "B", "C", "D"))
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = selected,
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()

      # The actual ggtree build — what the "Rendering … tree_plot" lines count.
      draws <- 0L
      observe({
        tree_plot_built()
        draws <<- draws + 1L
      })
      session$flushReact()
      # Nothing before Generate. The left sidebar is a form the user submits, so
      # a freshly opened tab shows its "press Generate" prompt rather than a tree
      # nobody asked for — and does not spend a second computing one.
      expect_identical(draws, 0L)
      expect_false(generated())

      # Generate over an isolate set: a tree and a fit, so exactly one draw, with
      # the fitted values already in it. This is where three used to be logged,
      # one per control echoing back.
      selected(c("A", "B", "C"))
      generate(1L)
      settle(session)

      expect_identical(draws, 1L)
      expect_true(generated())
      expect_identical(length(tree_obj()$tip.label), 3L)

      # Three tips on the fixed canvas: a squat plot with large labels.
      opts <- tree_opts()
      expect_equal(opts$tiplab_size, isolate(fitted$nj_tiplab_size))
      expect_true(opts$tiplab_size > 4)
      expect_equal(isolate(fitted$nj_aspect_ratio), 0.5)

      # And every echo the browser will now send back changes nothing.
      session$setInputs(
        nj_tiplab_size = isolate(fitted$nj_tiplab_size),
        nj_aspect_ratio = isolate(fitted$nj_aspect_ratio),
        nj_tippoint_size = isolate(fitted$nj_tippoint_size),
        nj_branch_size = isolate(fitted$nj_branch_size)
      )
      session$flushReact()
      expect_identical(draws, 1L)
    }
  )
})

# --- The AMR heatmap controls ------------------------------------------------

# Two resistance genes (one under each of two drug classes) and one virulence
# gene, across 8 isolates. gene_catalog()/amr_matrix() read amr_results (and
# amr_summary for the rollup class) straight off the database now, so the
# heatmap tests need a real one rather than metadata attributes.
amr_fixture_db <- function(dir) {
  path <- file.path(dir, "amr.db")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(
    con,
    "CREATE TABLE amr_results (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       isolate TEXT, gene_symbol TEXT, element_type TEXT, element_subtype TEXT,
       class TEXT, subclass TEXT, method TEXT, pct_identity REAL,
       pct_coverage REAL, called_at TEXT)"
  )
  DBI::dbExecute(
    con,
    "CREATE TABLE amr_summary (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       isolate TEXT, section TEXT, drug_class TEXT, genes TEXT, called_at TEXT)"
  )

  # `class` and `drug_class` deliberately disagree, the way the real tables do:
  # AMRFinderPlus writes a broad heading in caps, abritamr re-files the same hit
  # under a finer curated one. The vocabulary switch is the difference between
  # them, so a fixture where they matched could not tell them apart.
  isolates <- sprintf("ISO-%02d", 1:8)
  genes <- list(
    list(
      gene = "blaOXA-2",
      element = "AMR",
      class = "BETA-LACTAM",
      drug_class = "Carbapenemase",
      section = "matches",
      isolates = isolates[c(TRUE, FALSE)]
    ),
    list(
      gene = "aac(6')-Ib3",
      element = "AMR",
      class = "AMINOGLYCOSIDE",
      drug_class = "Aminoglycoside (AAC)",
      section = "matches",
      isolates = isolates[1:4]
    ),
    list(
      gene = "exoU",
      element = "VIRULENCE",
      class = "VIRULENCE",
      drug_class = "Secretion system",
      section = "virulence",
      isolates = isolates[c(TRUE, FALSE)]
    )
  )
  for (g in genes) {
    for (iso in g$isolates) {
      DBI::dbExecute(
        con,
        "INSERT INTO amr_results
           (isolate, gene_symbol, element_type, class, method, called_at)
         VALUES (?, ?, ?, ?, ?, ?)",
        list(iso, g$gene, g$element, g$class, "EXACTX", "2026-01-01")
      )
      DBI::dbExecute(
        con,
        "INSERT INTO amr_summary (isolate, section, drug_class, genes, called_at)
         VALUES (?, ?, ?, ?, ?)",
        list(iso, g$section, g$drug_class, g$gene, "2026-01-01")
      )
    }
  }
  path
}

# What one heatmap card's own gene picker reports. Its input id is per panel,
# so the name has to be built rather than written.
set_genes <- function(session, id, genes) {
  do.call(
    session$setInputs,
    setNames(list(genes), paste0("nj_heatmap_cols_", id))
  )
  session$flushReact()
}

amr_args <- function(db) {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    purpose = rep(c("outbreak", "surveillance"), 4),
    stringsAsFactors = FALSE
  )
  list(
    db_path = reactive(db),
    viz_metadata = reactive(meta),
    field_profiles = reactive(field_profiles(meta)),
    plot_type = reactiveVal("Tree")
  )
}

test_that("adding a heatmap draws every gene of its element type", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$flushReact()
    expect_identical(length(tree_opts()$heatmaps), 0L)

    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()

    hs <- tree_opts()$heatmaps
    expect_identical(length(hs), 1L)
    expect_identical(hs[[1]]$level, "gene")
    expect_identical(hs[[1]]$element, "AMR")
    # Default settings mean every gene of the element type — and only that
    # type: the virulence gene belongs to a panel of its own.
    expect_setequal(hs[[1]]$cols, c("blaOXA-2", "aac(6')-Ib3"))
  })
})

test_that("the virulence element draws its own genes and nothing else", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "VIRULENCE")
    session$flushReact()

    hs <- tree_opts()$heatmaps
    expect_identical(length(hs), 1L)
    expect_identical(hs[[1]]$element, "VIRULENCE")
    expect_identical(hs[[1]]$cols, "exoU")
    expect_identical(hs[[1]]$title, "Virulence genes")
  })
})

test_that("choosing genes narrows a heatmap, and costs exactly one redraw", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    id <- tree_opts()$heatmaps[[1]]$id

    draws <- 0L
    observe({
      tree_opts()
      draws <<- draws + 1L
    })
    session$flushReact()
    draws <- 0L

    # The picker lives in the card, so what the browser reports first is the
    # selection the card was drawn from — not a change, and not a redraw.
    set_genes(session, id, c("blaOXA-2", "aac(6')-Ib3"))
    expect_identical(draws, 0L)

    set_genes(session, id, "blaOXA-2")
    expect_identical(draws, 1L)
    hs <- tree_opts()$heatmaps
    expect_identical(hs[[1]]$cols, "blaOXA-2")
    expect_identical(hs[[1]]$labels, "blaOXA-2")
  })
})

test_that("a heatmap starts on the AMR plot's own colours and unclustered", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()

    h <- tree_opts()$heatmaps[[1]]
    expect_false(isTRUE(h$cluster))
    expect_identical(h$cluster_distance, amr_plot$AMR_CLUSTER_DISTANCE_DEFAULT)
    expect_identical(h$cluster_method, amr_plot$AMR_CLUSTER_METHOD_DEFAULT)
    expect_identical(
      c(h$color_absent, h$color_partial, h$color_strong, h$color_present),
      unname(tree_plot$AMR_CONFIDENCE_COLORS)
    )
  })
})

test_that("the colour modal sets one panel's colours, not its genes", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    id <- tree_opts()$heatmaps[[1]]$id
    before <- tree_opts()$heatmaps[[1]]$cols

    session$setInputs(nj_heatmap_colors = id)
    session$setInputs(
      nj_heatmap_present = "#112233",
      nj_heatmap_strong = "#445566",
      nj_heatmap_partial = "#778899",
      nj_heatmap_absent = "#AABBCC"
    )
    session$setInputs(nj_heatmap_apply = 1)
    session$flushReact()

    h <- tree_opts()$heatmaps[[1]]
    expect_identical(h$color_present, "#112233")
    expect_identical(h$color_absent, "#AABBCC")
    # The modal declares no gene picker, so applying it leaves the panel's
    # columns exactly where the gene picker left them.
    expect_identical(h$cols, before)
  })
})

test_that("colour is per panel where clustering and labels are shared", {
  # The split the sidebar makes: two panels, one recoloured, and only that one
  # changes \u2014 while a shared switch moves both.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    session$setInputs(nj_heatmap_add = "VIRULENCE")
    session$flushReact()
    hs <- tree_opts()$heatmaps
    skip_if_not(length(hs) == 2L, "fixture has only one element type")

    session$setInputs(nj_heatmap_colors = hs[[1]]$id)
    session$setInputs(nj_heatmap_present = "#112233")
    session$setInputs(nj_heatmap_apply = 1)
    session$flushReact()

    after <- tree_opts()$heatmaps
    expect_identical(after[[1]]$color_present, "#112233")
    expect_false(identical(after[[2]]$color_present, "#112233"))

    # And a shared control reaches both.
    session$setInputs(nj_heatmap_cluster = TRUE)
    session$flushReact()
    expect_true(all(vapply(
      tree_opts()$heatmaps,
      function(h) isTRUE(h$cluster),
      logical(1)
    )))
  })
})

test_that("the shared switches ride into every panel", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()

    # Sidebar inputs now, so there is no modal to open and no Apply to press:
    # setting one applies it to the block.
    session$setInputs(
      nj_heatmap_cluster = TRUE,
      nj_heatmap_dend = 15,
      nj_heatmap_gene_names = FALSE,
      nj_heatmap_class_names = FALSE,
      nj_heatmap_strip = FALSE
    )
    session$flushReact()

    h <- tree_opts()$heatmaps[[1]]
    expect_identical(h$dend_depth, 15)
    expect_false(h$show_gene_names)
    expect_false(h$show_class_names)
    expect_false(h$show_class_strip)
  })
})

test_that("a panel added later adopts the shared settings already set", {
  # The reason the shared observer reads the panel list as well as the inputs:
  # a matrix must join the block arranged like the ones beside it, not on the
  # defaults it was born with.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_cluster = TRUE, nj_heatmap_gene_names = FALSE)
    session$flushReact()
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()

    h <- tree_opts()$heatmaps[[1]]
    expect_true(h$cluster)
    expect_false(h$show_gene_names)
  })
})

test_that("the element-type label is off by default and switchable to either end", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    expect_false(isTRUE(tree_opts()$heatmaps[[1]]$show_element_type))

    session$setInputs(nj_heatmap_element = TRUE)
    session$flushReact()
    expect_true(tree_opts()$heatmaps[[1]]$show_element_type)
    expect_identical(
      tree_opts()$heatmaps[[1]]$element_pos,
      tree_plot$ELEMENT_POS_DEFAULT
    )

    session$setInputs(nj_heatmap_element_pos = "bottom")
    session$flushReact()
    expect_identical(tree_opts()$heatmaps[[1]]$element_pos, "bottom")
  })
})

test_that("the strip's colour scale is the reader's to pick", {
  # A new panel starts on the shared default so a class matches the AMR tab;
  # the colour modal's scale picker rides into that one panel.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    id <- tree_opts()$heatmaps[[1]]$id
    expect_identical(
      tree_opts()$heatmaps[[1]]$strip_scale,
      tree_plot$CLASS_STRIP_SCALE
    )

    session$setInputs(nj_heatmap_colors = id)
    session$setInputs(nj_heatmap_strip_scale = "Dark2")
    session$setInputs(nj_heatmap_apply = 1)
    session$flushReact()

    expect_identical(tree_opts()$heatmaps[[1]]$strip_scale, "Dark2")
  })
})

test_that("the colour mode picks which of the two colour controls is live", {
  # Both sets of values survive the switch \u2014 the modal keeps whichever half
  # was hidden, so flipping back does not lose the swatches.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    id <- tree_opts()$heatmaps[[1]]$id
    # The ramp leads, because the tiers are ordered and only a ramp says so.
    expect_identical(tree_opts()$heatmaps[[1]]$color_mode, "scale")

    session$setInputs(nj_heatmap_colors = id)
    session$setInputs(
      nj_heatmap_present = "#112233",
      nj_heatmap_color_mode = "scale",
      nj_heatmap_heat_scale = "Oranges"
    )
    session$setInputs(nj_heatmap_apply = 1)
    session$flushReact()

    h <- tree_opts()$heatmaps[[1]]
    expect_identical(h$color_mode, "scale")
    expect_identical(h$heat_scale, "Oranges")
    # The swatch the reader set before switching away is still on the record.
    expect_identical(h$color_present, "#112233")
  })
})

test_that("each panel added gets a ramp of its own", {
  # Two matrices side by side are read as one picture, so the second panel has
  # to be told apart from the first by hue and not only by position.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    session$setInputs(nj_heatmap_add = "VIRULENCE")
    session$flushReact()

    scales <- vapply(
      tree_opts()$heatmaps,
      function(h) h$heat_scale,
      character(1)
    )
    expect_identical(scales, c("Purples", "Oranges"))
  })
})

test_that("switching classification re-files the genes it keeps", {
  # The two vocabularies are two readings of the same hits, so changing one
  # rewrites the panel's classes (and its column order, which is class order)
  # without touching which genes it draws.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    before <- tree_opts()$heatmaps[[1]]
    expect_identical(before$vocabulary, amr_plot$AMR_CLASS_VOCABULARY_DEFAULT)

    session$setInputs(nj_heatmap_vocabulary = "rollup")
    session$flushReact()

    after <- tree_opts()$heatmaps[[1]]
    expect_identical(after$vocabulary, "rollup")
    expect_setequal(after$cols, before$cols)
    # Same genes, re-filed: AMRFinderPlus files blaOXA-2 under the broad
    # beta-lactam heading, where abritamr calls it a carbapenemase.
    expect_identical(
      before$classes[match("blaOXA-2", before$cols)],
      "Beta-lactam"
    )
    expect_identical(
      after$classes[match("blaOXA-2", after$cols)],
      "Carbapenemase"
    )
  })
})

test_that("clearing the gene picker keeps every gene", {
  # The picker's placeholder says an empty selection means "all genes", not an
  # empty matrix — same contract the old always-visible picker made.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    id <- tree_opts()$heatmaps[[1]]$id

    set_genes(session, id, "blaOXA-2")
    expect_identical(tree_opts()$heatmaps[[1]]$cols, "blaOXA-2")

    set_genes(session, id, character(0))
    expect_setequal(
      tree_opts()$heatmaps[[1]]$cols,
      c("blaOXA-2", "aac(6')-Ib3")
    )
  })
})

test_that("each heatmap card's gene picker moves only its own panel", {
  # One observer per card, and each closes over its own panel id — a loop
  # variable shared between them would have made every pick land on the last
  # card drawn.
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    session$setInputs(nj_heatmap_add = "VIRULENCE")
    session$flushReact()
    ids <- vapply(tree_opts()$heatmaps, function(h) h$id, character(1))

    set_genes(session, ids[[1]], "blaOXA-2")
    hs <- tree_opts()$heatmaps
    expect_identical(hs[[1]]$cols, "blaOXA-2")
    expect_identical(hs[[2]]$cols, "exoU")
  })
})

test_that("heatmap panels draw in the order they were added", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "VIRULENCE")
    session$flushReact()
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()

    hs <- tree_opts()$heatmaps
    expect_identical(length(hs), 2L)
    # Add order, not a fixed element order — the same rule mapping layers draw
    # by.
    expect_identical(
      vapply(hs, function(h) h$element, character(1)),
      c("VIRULENCE", "AMR")
    )
  })
})

test_that("removing a heatmap drops its panel", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_heatmap_add = "AMR")
    session$flushReact()
    id <- tree_opts()$heatmaps[[1]]$id
    expect_identical(length(tree_opts()$heatmaps), 1L)

    session$setInputs(nj_heatmap_delete = id)
    session$flushReact()
    expect_identical(length(tree_opts()$heatmaps), 0L)
  })
})

test_that("a database with no AMR results offers no heatmap", {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:8),
    purpose = rep(c("outbreak", "surveillance"), 4),
    stringsAsFactors = FALSE
  )
  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      # A stale or forced value still cannot add a panel with nothing behind it.
      session$setInputs(nj_heatmap_add = "AMR")
      session$flushReact()
      expect_identical(length(tree_opts()$heatmaps), 0L)
    }
  )
})

# --- Reset settings and Auto-fit ---------------------------------------------

test_that("every control the sidebar renders is in the reset catalogue", {
  # The bug this pins: "Reset settings" was shinyjs::reset() plus a short
  # hand-written patch list, so a control whose widget family that helper
  # cannot reach — and there are four of them — was simply never returned. The
  # catalogue has to be checked against the panel rather than against itself,
  # which is why this reads the ids out of the rendered UI.
  ids <- rendered_control_ids(
    impl$tree_controls(NS("x")),
    drop = c(
      "auto_fit",
      "reset_settings",
      # renderUI mount points that do not end in _ui.
      "nj_heatmap_none",
      "nj_heatmap_shared",
      # Both adders are rebuilt from the list they add to (the mapping picker
      # re-ticked from it) — so there is no value for a catalogue to restore.
      "nj_layer_add",
      "nj_heatmap_add",
      "nj_parentnode",
      # Restored by populate_metadata_selects(), which has to set their choices
      # from the loaded database as well as their value.
      impl$MIRRORED_SELECTS
    )
  )
  expect_catalogued(ids, impl$TREE_CONTROL_DEFAULTS)
})

test_that("the isolate labels have no size control of their own", {
  # One "Text size" moves every piece of type on the figure, and the label
  # itself is fitted to the row it has to sit in. A second control for this one
  # string could only ask for a size the row cannot hold - which the engine
  # refuses anyway (tree_plot's tree_tiplab_drawn).
  ids <- rendered_control_ids(impl$tree_controls(NS("x")), drop = character(0))
  expect_false("nj_tiplab_size" %in% ids)
  expect_true("nj_text_size" %in% ids)
  # The fit still solves a label size; it simply has nowhere to be typed in.
  expect_true("nj_tiplab_size" %in% names(impl$FITTED_DEFAULTS))
})

test_that("every catalogued control is filed under exactly one family", {
  families <- control_ids(impl$TREE_CONTROLS)
  # A control filed twice would be sent two update messages of different kinds,
  # one of which its binding ignores — which is the failure mode the families
  # exist to prevent.
  expect_identical(anyDuplicated(families), 0L)
  expect_setequal(families, names(impl$TREE_CONTROL_DEFAULTS))
})

test_that("Reset settings discards nothing until it is confirmed", {
  dir <- local_tempdir()
  db <- amr_fixture_db(dir)
  testServer(visualization_tree$server, args = amr_args(db), {
    set_tree_inputs(session)
    session$setInputs(nj_layer_add_confirm = "purpose", nj_heatmap_add = "AMR")
    session$flushReact()
    expect_length(nj_layers(), 1L)
    expect_length(nj_heatmaps(), 1L)

    # The button only opens the dialog.
    session$setInputs(reset_settings = 1L)
    session$flushReact()
    expect_length(nj_layers(), 1L)
    expect_length(nj_heatmaps(), 1L)

    session$setInputs(reset_settings_confirm = 1L)
    session$flushReact()
    expect_length(nj_layers(), 0L)
    expect_length(nj_heatmaps(), 0L)
  })
})

test_that("a reset returns the fitted controls to the fit, not to the code", {
  # The five fitted sliders are declared with the values they hold before any
  # data is loaded, so restoring *those* would hand back a plot no setting in
  # the panel had produced — a four-tip tree at the aspect ratio meant for
  # fifteen.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)
      fit <- isolate(fitted$nj_aspect_ratio)
      expect_false(isTRUE(all.equal(fit, impl$FITTED_DEFAULTS$nj_aspect_ratio)))

      session$setInputs(nj_aspect_ratio = 8)
      session$flushReact()
      expect_equal(isolate(fitted$nj_aspect_ratio), 8)

      session$setInputs(reset_settings_confirm = 1L)
      session$flushReact()
      expect_equal(isolate(fitted$nj_aspect_ratio), fit)
    }
  )
})

test_that("Auto-fit re-solves the geometry and leaves the rest alone", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(
    isolate = c("A", "B", "C", "D"),
    purpose = c("outbreak", "surveillance", "outbreak", "surveillance"),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      session$setInputs(nj_layer_add_confirm = "purpose")
      session$flushReact()
      fit <- isolate(fitted$nj_aspect_ratio)

      # The reported shape of the problem: a hand-set aspect ratio spreads the
      # rows without growing the type, and nothing tells the reader how to get
      # back.
      session$setInputs(
        nj_aspect_ratio = 8,
        nj_tiplab_size = 0.6,
        nj_tiplab_color = "#FF0000"
      )
      session$flushReact()

      session$setInputs(auto_fit = 1L)
      session$flushReact()

      expect_equal(isolate(fitted$nj_aspect_ratio), fit)
      expect_true(isolate(fitted$nj_tiplab_size) > 0.6)
      # Only the geometry: a colour and a mapping are deliberate choices and
      # are not the fit's to overrule.
      expect_equal(tree_opts()$tiplab_color, "#FF0000")
      expect_length(nj_layers(), 1L)
    }
  )
})

test_that("Auto-fit before a tree exists changes nothing", {
  testServer(
    visualization_tree$server,
    args = list(plot_type = reactiveVal("Tree")),
    {
      set_tree_inputs(session)
      session$setInputs(nj_aspect_ratio = 8)
      session$flushReact()

      session$setInputs(auto_fit = 1L)
      session$flushReact()
      expect_equal(isolate(fitted$nj_aspect_ratio), 8)
    }
  )
})

test_that("a reset's coded default cannot land on top of the re-fit", {
  # The fitted sliders are sent twice in a reset's single flush: once with the
  # coded default, then again with the value the fit solved. The browser keeps
  # the last message per input, so the fit has to be that message — a guard
  # that skipped the second send (because the *stale* input already held the
  # fitted value) let the default's echo win, and a tree fitted to aspect 1
  # came back at 0.6.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)
      fit <- isolate(fitted$nj_aspect_ratio)

      sent <- record_input_messages(session)

      session$setInputs(reset_settings_confirm = 1L)
      session$flushReact()
      key <- grep("nj_aspect_ratio$", names(sent()), value = TRUE)
      expect_length(key, 1L)
      # updateSliderInput formats its value on the way out.
      expect_equal(as.numeric(sent()[[key]]$value), fit)
    }
  )
})

test_that("Auto-fit keeps the text size and layout the reader chose", {
  # They are what the figure is fitted *to*. The aspect is the fit's answer, and
  # is solved again.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      session$setInputs(nj_text_size = 160)
      session$flushReact()
      expect_equal(tree_opts()$text_scale, 1.6)

      session$setInputs(nj_layout = "circular", nj_aspect_ratio = 2.5)
      session$flushReact()
      session$setInputs(auto_fit = 1L)
      session$flushReact()
      expect_equal(tree_opts()$text_scale, 1.6)
      expect_identical(isolate(fitted$nj_layout), "circular")
      expect_lt(isolate(fitted$nj_aspect_ratio), 2.5)

      # A new Generate is a new plot, and starts over.
      generate(2L)
      session$flushReact()
      expect_length(pinned(), 0L)
    }
  )
})

test_that("the print target re-fits the tree to the page, and gives the screen back", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  args <- list(
    db_path = reactive(db),
    viz_metadata = reactive(data.frame(isolate = c("A", "B", "C", "D"))),
    selected_isolates = reactiveVal(c("A", "B", "C", "D")),
    generate = generate,
    plot_type = reactiveVal("Tree")
  )
  saved <- NULL
  testServer(visualization_tree$server, args = args, {
    set_tree_inputs(session)
    generate(1L)
    settle(session)
    screen <- plot_canvas()
    expect_true(is.null(print_state()))

    session$setInputs(nj_print = TRUE, nj_print_width = 85)
    settle(session)
    expect_equal(plot_canvas()$canvas_in * 25.4, 85)
    expect_false(is.null(print_state()))
    session$setInputs(auto_fit = 1L)
    settle(session)
    expect_equal(plot_canvas()$canvas_in * 25.4, 85)
    saved <<- snapshot()

    session$setInputs(nj_print = FALSE)
    settle(session)
    expect_equal(plot_canvas(), screen)
  })
  # A reopened plot is the page it was saved as, on its first draw.
  testServer(visualization_tree$server, args = args, {
    set_tree_inputs(session)
    restore(saved)
    generate(2L)
    settle(session)
    expect_equal(plot_canvas()$canvas_in * 25.4, 85)
  })
})

test_that("the text scale reaches the plot as a multiplier, not a percentage", {
  testServer(
    visualization_tree$server,
    args = list(plot_type = reactiveVal("Tree")),
    {
      set_tree_inputs(session)
      session$setInputs(nj_text_size = 75)
      session$flushReact()
      expect_equal(tree_opts()$text_scale, 0.75)
    }
  )
})

test_that("the aspect fit grows for a heatmap's header band", {
  # A heatmap's column names stand in a band taken *out of* the plot's height,
  # so a figure with one has to be taller or its rows are squeezed to nothing.
  # Adding a panel re-fits for exactly that reason; a mapping does not, because
  # the canvas grows sideways for it instead.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)
      bare <- isolate(fitted$nj_aspect_ratio)

      # The shared switches ride into every panel, so the names have to be on
      # in the sidebar for the panel to carry them.
      session$setInputs(
        nj_heatmap_gene_names = TRUE,
        nj_heatmap_class_names = TRUE,
        nj_heatmap_element = TRUE
      )
      nj_heatmaps(list(list(
        id = "H1",
        kind = "amr",
        level = "gene",
        title = "Resistance genes",
        cols = paste0("g", 1:12),
        labels = rep("aac(6')-Ie/aph(2'')-Ia", 12),
        classes = rep("Beta-lactam", 12),
        show_gene_names = TRUE,
        show_class_names = TRUE,
        show_element_type = TRUE,
        element_pos = "top",
        cluster = FALSE,
        dend_depth = 0
      )))
      session$flushReact()

      o <- isolate(tree_opts())
      expect_true(isolate(fitted$nj_aspect_ratio) > bare)
    }
  )
})

test_that("the export is the figure on screen, at the size it is on screen", {
  # No figure-size control any more: the canvas is already a physical size and
  # every type size on it was fitted to that canvas, so a second width would
  # mean either rebuilding the design (a different figure) or stretching this
  # one. `width_cm` is what tells the export panel to stop asking.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)

      expect_true(is.function(export$width_cm))
      expect_equal(
        export$width_cm(),
        plot_canvas()$canvas_in * viz_export$CM_PER_IN
      )

      file <- file.path(dir, "tree.png")
      export$save(file, "png", list(dpi = 96))
      expect_true(file.exists(file))
      # The pixel dimensions are the canvas at the requested resolution, and
      # nothing else — the export decides how finely, never how big.
      header <- readBin(file, "raw", 33)
      width <- sum(as.integer(header[17:20]) * 256^(3:0))
      expect_lt(abs(width - round(plot_canvas()$canvas_in * 96)), 2)
    }
  )
})

# --- Clade highlights ---------------------------------------------------------

# The sidebar's clade picker offers internal nodes, which for a
# Neighbour-Joining tree of n tips are n+1 .. 2n-2 — so the four-isolate
# fixture offers "5" and "6".
.clade_args <- function(dir, isolates = c("A", "B", "C", "D")) {
  db <- fixture_db(dir)
  list(
    db_path = reactive(db),
    viz_metadata = reactiveVal(
      data.frame(isolate = isolates, stringsAsFactors = FALSE)
    ),
    selected_isolates = reactiveVal(isolates),
    generate = reactiveVal(0L),
    plot_type = reactiveVal("Tree")
  )
}

test_that("picking a node adds a highlight and clears the picker", {
  # The picker is an adder, like Mapping's and Heatmap's: it holds no value
  # between picks, so the same node can be re-picked after a delete and a
  # stale selection cannot re-fire on a later flush.
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      sent <- record_input_messages(session)

      session$setInputs(nj_parentnode = "5")
      session$flushReact()

      clades <- nj_clades()
      expect_length(clades, 1L)
      expect_identical(clades[[1]]$node, "5")
      expect_identical(clades[[1]]$label, "")
      expect_identical(clades[[1]]$color, tree_plot$CLADE_PALETTE[[1]])
      expect_true(any(grepl("nj_parentnode$", names(sent()))))
    }
  )
})

test_that("a second highlight opens in a different colour", {
  # Telling two washes apart is the whole reason a reader adds the second one,
  # so the colour is chosen rather than asked for.
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()

      session$setInputs(nj_parentnode = "5")
      session$flushReact()
      session$setInputs(nj_parentnode = "6")
      session$flushReact()

      colors <- vapply(nj_clades(), function(cl) cl$color, character(1))
      expect_length(unique(colors), 2L)
      expect_true(all(colors %in% tree_plot$CLADE_PALETTE))
    }
  )
})

test_that("the same node cannot be highlighted twice", {
  # Two washes on one clade draw one over an identical one and leave two cards
  # claiming it.
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()

      session$setInputs(nj_parentnode = "5")
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$flushReact()

      expect_length(nj_clades(), 1L)
    }
  )
})

test_that("the picker stops offering a node that is already highlighted", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      sent <- record_input_messages(session)

      session$setInputs(nj_parentnode = "5")
      session$flushReact()

      last <- tail(grep("nj_parentnode$", names(sent()), value = TRUE), 1L)
      expect_false("5" %in% sent()[[last]]$choices)
    }
  )
})

test_that("editing a highlight sets its caption and its colour", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$flushReact()

      id <- nj_clades()[[1]]$id
      session$setInputs(
        nj_clade_edit = id,
        nj_clade_label = "  Outbreak A  ",
        nj_clade_color = "#123456"
      )
      session$setInputs(nj_clade_apply = 1L)
      session$flushReact()

      cl <- nj_clades()[[1]]
      expect_identical(cl$label, "Outbreak A")
      expect_identical(cl$color, "#123456")
    }
  )
})

test_that("removing a highlight removes only that one", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$flushReact()
      session$setInputs(nj_parentnode = "6")
      session$flushReact()

      session$setInputs(nj_clade_delete = nj_clades()[[1]]$id)
      session$flushReact()

      expect_length(nj_clades(), 1L)
      expect_identical(nj_clades()[[1]]$node, "6")
    }
  )
})

test_that("the highlights reach the plot as records", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$flushReact()

      clades <- tree_opts()$clades
      expect_length(clades, 1L)
      expect_identical(clades[[1]]$node, "5")
    }
  )
})

test_that("a captioned tree tells the plot where its clades are", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$flushReact()
      nj_clades(lapply(nj_clades(), function(cl) {
        cl$label <- "Outbreak"
        cl
      }))
      tree_obj(ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);"))
      session$flushReact()
      expect_equal(tree_opts()$clade_rows$n_tip, 4)

      set_fitted("nj_layout", "circular")
      session$flushReact()
      expect_equal(tree_opts()$clade_rows$n_tip, 4)
      expect_identical(tree_opts()$clade_rows$rows$label, "Outbreak")
    }
  )
})

test_that("a highlight's card says how many isolates its node holds", {
  card <- function(label, sizes) {
    clade <- list(id = "C1", node = "6", label = label, color = "#FF8888")
    as.character(impl$.clade_layer_cards(identity, list(clade), sizes))
  }
  for (label in c("", "AmpC")) {
    expect_match(card(label, c(`6` = 2L)), "Node 6 (2 isolates)", fixed = TRUE)
    # No tree yet, or a node it does not have.
    expect_match(card(label, NULL), "Node 6<", fixed = TRUE)
    expect_match(card(label, c(`5` = 4L)), "Node 6<", fixed = TRUE)
  }
})

test_that("the node picker says how many isolates a node holds", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      # No tree yet: the numbers alone.
      expect_null(node_sizes())
      expect_identical(clade_node_ids(viz_metadata()), c("5", "6"))

      sent <- record_input_messages(session)
      tree_obj(ape::read.tree(text = "((A:1,B:1):1,C:1,D:1);"))
      session$flushReact()
      expect_identical(node_sizes(), c(`5` = 4L, `6` = 2L))
      picker <- sent()[grep("nj_parentnode$", names(sent()))]
      expect_match(
        paste(unlist(picker), collapse = " "),
        "Node 6 (2 isolates)",
        fixed = TRUE
      )

      # Another selection than the tree's: back to plain numbers.
      viz_metadata(data.frame(isolate = c("A", "B", "C")))
      session$flushReact()
      expect_null(node_sizes())
    }
  )
})

test_that("a highlight is dropped when its node leaves the tree", {
  # A Generate on a smaller selection leaves fewer internal nodes than the
  # highlight was added against, and geom_hilight errors on one the tree does
  # not have rather than drawing nothing.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  meta <- reactiveVal(data.frame(
    isolate = c("A", "B", "C", "D"),
    stringsAsFactors = FALSE
  ))

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = meta,
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "6")
      session$flushReact()
      expect_length(nj_clades(), 1L)

      # Three isolates leave one internal node, numbered 4.
      meta(data.frame(isolate = c("A", "B", "C"), stringsAsFactors = FALSE))
      session$flushReact()

      expect_length(nj_clades(), 0L)
    }
  )
})

test_that("a highlight re-fits the layout, like a heatmap does", {
  # A captioned highlight widens the canvas for its caption column, and the
  # aspect the fit solves is an aspect of that canvas.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)

      sent <- record_input_messages(session)
      session$setInputs(nj_parentnode = "5")
      settle(session)

      expect_length(grep("nj_aspect_ratio$", names(sent()), value = TRUE), 1L)
    }
  )
})

test_that("Reset settings drops the clade highlights", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$flushReact()
      expect_length(nj_clades(), 1L)

      reset_tree_settings()
      session$flushReact()

      expect_length(nj_clades(), 0L)
    }
  )
})

test_that("a saved Analysis restores its highlights, however it stored them", {
  testServer(
    visualization_tree$server,
    args = .clade_args(local_tempdir()),
    {
      set_tree_inputs(session)
      session$flushReact()
      session$setInputs(nj_parentnode = "5")
      session$setInputs(nj_parentnode = "6")
      session$flushReact()

      saved <- isolate(snapshot())
      reset_tree_settings()
      session$flushReact()

      restore(saved)
      session$flushReact()
      expect_setequal(
        vapply(nj_clades(), function(cl) cl$node, character(1)),
        c("5", "6")
      )

      # And the shape a tree saved before highlights carried anything of their
      # own was stored in: a node list and one shared swatch.
      reset_tree_settings()
      session$flushReact()
      restore(list(nj_parentnode = c("5", "6"), nj_clade_scale = "#D0F221"))
      session$flushReact()

      expect_length(nj_clades(), 2L)
      expect_true(all(
        vapply(nj_clades(), function(cl) cl$color, "") == "#D0F221"
      ))
    }
  )
})

test_that("the status names the tips and algorithm, and warns on a flat matrix", {
  dist <- list(n = 4L, missing = character(0), mean = 0, all_identical = TRUE)

  html <- as.character(impl$tree_status(4L, dist, "UPGMA", "omit"))

  expect_match(html, "4 tips, UPGMA", fixed = TRUE)
  expect_match(html, "All pairwise distances are 0", fixed = TRUE)
  expect_match(html, "Mean pairwise distance 0 alleles", fixed = TRUE)
})

test_that("the rendered status names the tips and the isolate left out", {
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D", "ghost")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      generate(1L)
      settle(session)

      html <- output$tree_status_ui$html
      expect_match(html, "1 isolate left out", fixed = TRUE)
      expect_match(html, "4 tips, Neighbour-Joining", fixed = TRUE)
      expect_match(html, "Mean pairwise distance", fixed = TRUE)
    }
  )
})

# --- Reopening a saved tree -------------------------------------------------

test_that("a reopened tree keeps its saved layout on its redraw", {
  # Generate chooses the layout from the tree's shape and fits the sliders to
  # it; the Generate that redraws a reopened plot must not, or a tree saved
  # circular comes back rectangular (PHYL-136). The next Generate fits again.
  dir <- local_tempdir()
  db <- fixture_db(dir)
  generate <- reactiveVal(0L)
  meta <- data.frame(isolate = c("A", "B", "C", "D"), stringsAsFactors = FALSE)
  saved <- list(
    nj_layout = "circular",
    nj_branch_lengths = "cladogram",
    nj_aspect_ratio = 1.7,
    nj_tiplab_size = 9.5,
    nj_branch_size = 2.5,
    nj_tippoint_size = 7.5,
    nj_open_angle = 40,
    nj_tiplab_show = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      db_path = reactive(db),
      viz_metadata = reactive(meta),
      selected_isolates = reactiveVal(c("A", "B", "C", "D")),
      generate = generate,
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$flushReact()

      restore(saved)
      generate(1L)
      settle(session)
      for (id in names(saved)) {
        expect_equal(isolate(fitted[[id]]), saved[[id]], label = id)
      }

      generate(2L)
      settle(session)
      expect_false(isTRUE(all.equal(isolate(fitted$nj_tiplab_size), 9.5)))
    }
  )
})

test_that("the edit dialog shares a palette, leaves the group and rejoins it", {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:80),
    drug_a = rep(c("R", "S"), 40),
    drug_b = rep(c("S", "S", "R", "R"), 20),
    stringsAsFactors = FALSE
  )

  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      pal <- function() vapply(nj_layers(), function(l) l$palette, "")
      edit <- function(...) {
        # The button sends an event every time; a mock input only on a change.
        session$setInputs(nj_layer_edit = NULL)
        session$setInputs(nj_layer_edit = nj_layers()[[2]]$id)
        session$setInputs(nj_layer_aesthetic = nj_layers()[[2]]$aesthetic, ...)
        session$setInputs(nj_layer_apply = stats::runif(1))
        session$flushReact()
      }
      set_tree_inputs(session)
      session$setInputs(nj_layer_add_confirm = c("drug_a", "drug_b"))
      session$flushReact()
      expect_length(unique(pal()), 1L)

      # Dragged into a new order: same layers, same colours.
      was <- nj_layers()
      session$setInputs(nj_layer_order = list(was[[2]]$id, was[[1]]$id))
      session$flushReact()
      expect_identical(nj_layers(), rev(was))
      session$setInputs(nj_layer_order = list(was[[1]]$id, was[[2]]$id))
      session$flushReact()

      edit(nj_layer_palette = "Accent", nj_layer_share = TRUE)
      expect_identical(unname(pal()), c("Accent", "Accent"))

      edit(nj_layer_palette = "Accent", nj_layer_share = FALSE)
      expect_identical(pal()[[1]], "Accent")
      expect_false(pal()[[2]] == "Accent")
      own <- pal()[[2]]

      edit(nj_layer_palette = own, nj_layer_share = TRUE)
      expect_identical(unname(pal()), c("Accent", "Accent"))
      keys <- vapply(tree_opts()$layers, function(l) l$legend_key, "")
      expect_length(unique(keys), 1L)
    }
  )
})

test_that("turning the tree swaps the page's sides, and only for a linear one", {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:80),
    drug = rep(c("R", "S"), 40),
    stringsAsFactors = FALSE
  )
  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$setInputs(nj_layout = "rectangular", nj_aspect_ratio = 3)
      session$flushReact()
      flat <- plot_canvas()
      session$setInputs(nj_turned = TRUE)
      session$flushReact()
      turned <- plot_canvas()
      expect_true(tree_opts()$turned)
      expect_equal(turned$canvas_in, flat$height_in)
      expect_equal(turned$height_in, flat$canvas_in)
      expect_true(snapshot()$nj_turned)

      session$setInputs(nj_layout = "circular")
      session$flushReact()
      disc <- plot_canvas()
      session$setInputs(nj_turned = FALSE)
      session$flushReact()
      expect_equal(plot_canvas(), disc)
    }
  )
})

test_that("colours picked in the edit dialog reach the tree and a saved plot", {
  meta <- data.frame(
    isolate = sprintf("ISO-%02d", 1:80),
    drug_a = rep(c("R", "S", "I", ""), 20),
    drug_b = rep(c("S", "I", "R", "R"), 20),
    stringsAsFactors = FALSE
  )
  testServer(
    visualization_tree$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profiles(meta)),
      plot_type = reactiveVal("Tree")
    ),
    {
      set_tree_inputs(session)
      session$setInputs(nj_layer_add_confirm = c("drug_a", "drug_b"))
      session$flushReact()
      l <- nj_layers()[[1]]
      session$setInputs(
        nj_layer_edit = l$id,
        nj_layer_aesthetic = l$aesthetic,
        nj_layer_palette = l$palette,
        nj_layer_share = TRUE,
        nj_layer_color_mode = "each",
        nj_layer_color_1 = "#FDAE61",
        nj_layer_color_2 = "#D7191C",
        nj_layer_color_3 = "#2C7BB6"
      )
      session$setInputs(nj_layer_apply = 1)
      session$flushReact()
      want <- list(I = "#FDAE61", R = "#D7191C", S = "#2C7BB6")
      expect_identical(nj_layers()[[1]]$colors, want)
      expect_identical(nj_layers()[[2]]$colors, want)
      keys <- vapply(tree_opts()$layers, function(x) x$legend_key, "")
      expect_length(unique(keys), 1L)

      saved <- jsonlite::parse_json(
        jsonlite::toJSON(
          session$getReturned()$snapshot(),
          auto_unbox = TRUE, null = "null", na = "null"
        ),
        simplifyVector = TRUE
      )
      nj_layers(list())
      session$getReturned()$restore(saved)
      session$flushReact()
      expect_identical(nj_layers()[[2]]$colors, want)
    }
  )
})
