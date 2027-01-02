box::use(
  shiny[NS, reactive, reactiveVal, testServer],
  testthat[
    expect_equal,
    expect_false,
    expect_gt,
    expect_identical,
    expect_length,
    expect_s3_class,
    expect_setequal,
    expect_true,
    test_that
  ],
)
box::use(
  app / logic / epi_plot,
  app / logic / field_profile,
  app / logic / viz_helpers[PLOT_SETTLE_MS, control_ids],
  app / view / visualization_epi,
)

impl <- attr(visualization_epi, "namespace")

# The curve is drawn once its inputs stop moving (see plot_inputs), so a mock
# session has to be walked past that timer before a change reaches the plot.
settle <- function(session) {
  session$flushReact()
  session$elapse(PLOT_SETTLE_MS + 50)
  session$flushReact()
}

meta_fixture <- function() {
  data.frame(
    isolate = paste0("ISO-", 1:6),
    sample_collection_date = c(
      "2026-01-14",
      "2026-01-18",
      "2026-02-03",
      "junk",
      NA,
      "2026-02-04"
    ),
    organism = c(
      "E. coli",
      "E. coli",
      "S. enterica",
      "E. coli",
      "E. coli",
      "S. enterica"
    ),
    geo_loc_name_country = c(
      "Germany",
      "France",
      "Germany",
      "Germany",
      "France",
      "France"
    ),
    stringsAsFactors = FALSE
  )
}

# The controls the curve reads. Mirrors what the UI declares, so a test starts
# from the same place a freshly loaded sidebar does.
set_default_inputs <- function(session) {
  session$setInputs(
    epi_interval = "week",
    epi_plot_mode = "stacked"
  )
}

# Map a variable onto the bar fill, the way picking one in the Mapping tab
# does. The palette and any date grouping are the engine's own choices from
# here, exactly as they are for a real pick.
map_variable <- function(session, field) {
  session$setInputs(epi_layer_add = field)
}

test_that("Generate bins the metadata only while Epi is the active engine", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)

      # Two ISO weeks carry the four isolates with a readable date.
      expect_true(generated())
      expect_identical(nrow(epi_data()), 2L)
    }
  )
})

test_that("a sibling engine's Generate leaves the Epi curve untouched", {
  # The Generate button is shared by every engine, so the guard in the observer
  # is the only thing stopping an MST Generate from clearing this one.
  generate <- reactiveVal(0L)
  plot_type <- reactiveVal("Epi")

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = plot_type
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      before <- epi_data()

      plot_type("MST")
      generate(2L)
      settle(session)

      expect_true(generated())
      expect_identical(epi_data(), before)
    }
  )
})

test_that("the interval re-bins the curve without another Generate", {
  # The interval used to be read only at Generate while the axis tick format
  # was live, so changing it moved the labels but not the bars — which read as
  # a broken control. Binning is cheap, so it tracks the picker directly.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      weekly <- nrow(epi_data())

      session$setInputs(epi_interval = "day")
      daily <- nrow(epi_data())

      # Four datable isolates fall in two ISO weeks but four separate days.
      expect_identical(weekly, 2L)
      expect_identical(daily, 4L)
    }
  )
})

test_that("a mapping re-splits the curve without another Generate", {
  # The bar fill is the medium's only channel and it does not stack, so one
  # variable at a time. build_epi_data still accepts a vector for a composite
  # category — see epi_plot's own tests for that coverage — but the curve no
  # longer offers a way to ask for one.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      expect_identical(unique(epi_data()$stratum), epi_plot$EPI_ALL_LABEL)

      map_variable(session, "organism")
      expect_identical(sort(unique(epi_data()$stratum)), c("E. coli", "S. enterica"))

      # A second variable replaces the first rather than being composited:
      # one channel.
      map_variable(session, "geo_loc_name_country")
      expect_identical(length(epi_layers()), 1L)
      expect_identical(epi_layers()[[1]]$field, "geo_loc_name_country")
      expect_identical(sort(unique(epi_data()$stratum)), c("France", "Germany"))

      # Removing the mapping puts the single series back.
      session$setInputs(epi_layer_delete = epi_layers()[[1]]$id)
      expect_identical(unique(epi_data()$stratum), epi_plot$EPI_ALL_LABEL)
    }
  )
})

test_that("a mapped variable lands on the bar fill with a palette of its own", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      map_variable(session, "organism")

      l <- epi_layers()[[1]]
      expect_identical(l$field, "organism")
      expect_identical(l$aesthetic, "bar_fill")
      expect_identical(l$n_levels, 2L)
      # The engine picks the palette off the variable's own profile; a curve
      # with no mapping falls back to the module's default.
      expect_true(nzchar(l$palette %||% ""))
    }
  )
})

test_that("the interval default is fitted to the dataset's span", {
  # A fixed default can't serve both a short outbreak and a decade of
  # surveillance. The fixture spans three weeks, so days read fine.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      settle(session)

      expect_identical(fitted_interval(), "day")
    }
  )
})

test_that("a decade of data fits the interval up to months", {
  meta <- meta_fixture()
  meta$sample_collection_date <- format(
    seq(as.Date("2015-01-01"), as.Date("2024-12-31"), length.out = 6)
  )

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      settle(session)

      # Days would need 3653 bars across the span; months fit the budget.
      expect_identical(fitted_interval(), "month")
    }
  )
})

test_that("a database with no readable dates produces no curve", {
  generate <- reactiveVal(0L)
  meta <- meta_fixture()
  meta$sample_collection_date <- NA_character_

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)

      expect_false(generated())
    }
  )
})

test_that("annotations are added, rejected without a label, and deleted", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(
        epi_anno_type = "milestone",
        epi_anno_start = as.Date("2026-01-20"),
        epi_anno_label = "Intervention"
      )
      session$setInputs(epi_add_anno = 1)
      expect_identical(nrow(annotations()), 1L)

      # A blank label is refused rather than adding an unlabelled marker.
      session$setInputs(epi_anno_label = "")
      session$setInputs(epi_add_anno = 2)
      expect_identical(nrow(annotations()), 1L)

      # Deletes arrive through one delegated input carrying the row's id (see
      # the single observeEvent(input$anno_delete)), not a per-row observer.
      session$setInputs(anno_delete = annotations()$id[1])
      expect_identical(nrow(annotations()), 0L)
    }
  )
})

test_that("a period annotation ending before it starts is refused", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(
        epi_anno_type = "period",
        epi_anno_start = as.Date("2026-03-01"),
        epi_anno_end = as.Date("2026-02-01"),
        epi_anno_label = "Backwards"
      )
      session$setInputs(epi_add_anno = 1)

      expect_identical(nrow(annotations()), 0L)
    }
  )
})

test_that("an exactly duplicated period is refused, an overlapping one is not", {
  # Two periods over the same span can't be told apart however they're drawn,
  # so the duplicate is refused. Merely overlapping spans are fine — the layout
  # gives each its own lane.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(
        epi_anno_type = "period",
        epi_anno_start = as.Date("2026-01-01"),
        epi_anno_end = as.Date("2026-03-01"),
        epi_anno_label = "First"
      )
      session$setInputs(epi_add_anno = 1)
      expect_identical(nrow(annotations()), 1L)

      # Same span, different label → still indistinguishable on the plot.
      session$setInputs(epi_anno_label = "Same span")
      session$setInputs(epi_add_anno = 2)
      expect_identical(nrow(annotations()), 1L)

      # Overlapping but not identical → allowed.
      session$setInputs(
        epi_anno_end = as.Date("2026-04-01"),
        epi_anno_label = "Overlapping"
      )
      session$setInputs(epi_add_anno = 3)
      expect_identical(nrow(annotations()), 2L)
    }
  )
})

test_that("Reset settings clears the annotation list", {
  # The annotations reactiveVal is not an input, so shinyjs::reset() cannot see
  # it — without the explicit clear in reset_epi_settings() the milestones would
  # survive a reset.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(
        epi_anno_type = "milestone",
        epi_anno_start = as.Date("2026-01-20"),
        epi_anno_label = "Intervention"
      )
      session$setInputs(epi_add_anno = 1)
      expect_identical(nrow(annotations()), 1L)

      session$setInputs(reset_settings_confirm = 1)
      expect_identical(nrow(annotations()), 0L)
    }
  )
})

test_that("Reset settings clears the mapping", {
  # The layer list is reactiveVal state, not an input, so shinyjs::reset()
  # cannot reach it — the reset has to clear it itself.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      map_variable(session, "organism")
      expect_identical(length(epi_layers()), 1L)

      session$setInputs(reset_settings_confirm = 1)

      expect_identical(length(epi_layers()), 0L)
    }
  )
})

test_that("the mapping picker offers the metadata fields but not the plotted date", {
  # The choices are this database's own columns, unknown until the metadata
  # exists, so they are pushed at the picker rather than declared with it.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      settle(session)

      expect_identical(
        sort(mappable_fields()),
        c("geo_loc_name_country", "organism")
      )
      # Splitting the curve by its own x axis draws one series per bar, and an
      # isolate id names every isolate uniquely.
      expect_false("sample_collection_date" %in% mappable_fields())
      expect_false("isolate" %in% mappable_fields())
    }
  )
})

test_that("the plot carries no background grid", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      grid <- ggplot2::ggplot_build(epi_ggplot())$plot$theme$panel.grid

      expect_s3_class(grid, "element_blank")
    }
  )
})

test_that("the plot builds from the generated data in every style", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(epi_stratify = "organism")
      generate(1L)
      settle(session)

      # "square" is a PLOT_MODES choice, not a separate switch — see mode_for()
      # /square_for(). It must fold back to the stacked curve with square cells
      # rather than reach build_epi_ggplot as a third, unknown mode.
      for (mode in c("stacked", "square", "cumulative")) {
        session$setInputs(epi_plot_mode = mode)
        settle(session)
        expect_s3_class(epi_ggplot(), "ggplot")
      }
    }
  )
})

test_that("the 'square' mode choice folds to the stacked curve with squares on", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)

      session$setInputs(epi_plot_mode = "square")
      expect_identical(mode_for(), "stacked")
      expect_true(square_for())

      session$setInputs(epi_plot_mode = "stacked")
      expect_identical(mode_for(), "stacked")
      expect_false(square_for())

      session$setInputs(epi_plot_mode = "cumulative")
      expect_identical(mode_for(), "cumulative")
      expect_false(square_for())
    }
  )
})

test_that("an echo that changes nothing the curve is built from does not redraw it", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      drawn <- plot_inputs()
      expect_false(is.null(drawn))

      # What a Generate sets off: the server-rendered date axis, interval and
      # date range mounting with the values the curve already used, and the
      # aspect slider reporting the fit it was just set to.
      bins <- epi_bins()
      session$setInputs(
        epi_date_field = date_field(),
        epi_interval = current_interval(),
        epi_daterange = slider_bounds(1L, length(bins)),
        epi_aspect_ratio = aspect_mirror()
      )
      settle(session)
      expect_identical(plot_inputs(), drawn)

      # Another Generate over the same data still draws, so its overlay comes
      # down, and draws the same curve.
      generate(2L)
      settle(session)
      expect_false(identical(plot_inputs(), drawn))
      expect_identical(plot_inputs()$data, drawn$data)

      # A real change draws.
      before <- plot_inputs()
      session$setInputs(epi_background_color = "#123456")
      settle(session)
      expect_false(identical(plot_inputs(), before))
    }
  )
})

# Collects the playback commands the module sends its browser-side player.
capture_anim <- function(session) {
  sent <- new.env()
  sent$msgs <- list()
  root <- .subset2(session, "parent")
  root$sendCustomMessage <- function(type, message) {
    if (identical(type, "pt-epi-anim")) {
      sent$msgs[[length(sent$msgs) + 1L]] <- message
    }
  }
  sent
}

# The commands sent so far, in order.
anim_cmds <- function(sent) vapply(sent$msgs, `[[`, "", "cmd")

test_that("Play prepares one wipe run and leaves the drawn curve alone", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      sent <- capture_anim(session)
      set_default_inputs(session)
      session$setInputs(epi_interval = "day")
      generate(1L)
      settle(session)
      drawn <- plot_inputs()
      bins <- epi_bins()

      session$setInputs(epi_play = 1)
      expect_true(anim_playing())
      # The browser plays the run; the curve on screen is not redrawn.
      expect_identical(plot_inputs(), drawn)
      expect_identical(win_end_idx(), 0L)
      expect_identical(anim_cmds(sent), c("prepare", "play"))
      play <- sent$msgs[[2]]
      expect_identical(play$kind, "wipe")
      expect_length(play$urls, 2L)
      # A stop at every bin start and at the last bin's end, left to right
      # across the image.
      edges <- unclass(play$edges)
      expect_length(edges, length(bins) + 1L)
      expect_true(all(diff(edges) > 0))
      expect_true(edges[1] > 0 && edges[length(edges)] < 1)
    }
  )
})

test_that("cumulative lines wipe too, their end labels handed to the browser", {
  # The labels follow the newest bin, so the images leave them out and the
  # browser glides them along with the line ends.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      sent <- capture_anim(session)
      set_default_inputs(session)
      session$setInputs(epi_interval = "day", epi_plot_mode = "cumulative", epi_label_ends = TRUE)
      generate(1L)
      settle(session)

      session$setInputs(epi_play = 1)
      play <- sent$msgs[[length(sent$msgs)]]
      expect_identical(play$kind, "wipe")
      expect_length(play$labels$y, length(epi_bins()))
      expect_true(play$labels$size_px > 0)
    }
  )
})

test_that("a paused run hands the bin it stopped at back as the window", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      sent <- capture_anim(session)
      set_default_inputs(session)
      session$setInputs(epi_interval = "day")
      generate(1L)
      settle(session)

      session$setInputs(epi_play = 1)
      session$setInputs(epi_play = 2)
      expect_false(anim_playing())
      expect_identical(anim_cmds(sent)[3], "pause")

      # A report about an older run changes nothing.
      session$setInputs(anim_event = list(run = 0L, type = "stopped", bins = 2L))
      expect_identical(win_end_idx(), 0L)

      session$setInputs(anim_event = list(run = 1L, type = "stopped", bins = 2L))
      expect_identical(win_start_idx(), 1L)
      expect_identical(win_end_idx(), 2L)
      release <- sent$msgs[[length(sent$msgs)]]
      expect_identical(release$cmd, "release")
      # The browser keeps its frame up until the curve has re-rendered to it.
      expect_true(release$wait)
      settle(session)
      expect_identical(plot_inputs()$opts$reveal_to, epi_bins()[2])
    }
  )
})

test_that("a run played to the end leaves the window as it was", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      sent <- capture_anim(session)
      set_default_inputs(session)
      session$setInputs(epi_interval = "day")
      generate(1L)
      settle(session)
      n <- length(epi_bins())

      session$setInputs(epi_play = 1)
      session$setInputs(anim_event = list(run = 1L, type = "done", bins = n))
      expect_false(anim_playing())
      expect_identical(win_end_idx(), 0L)
      expect_false(sent$msgs[[length(sent$msgs)]]$wait)
    }
  )
})

test_that("a zoomed date axis plays every bin as its own frame", {
  # The axis moves with the window, so there is no one layout to wipe across.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      sent <- capture_anim(session)
      set_default_inputs(session)
      session$setInputs(epi_interval = "day", epi_zoom_axis = TRUE)
      generate(1L)
      settle(session)

      session$setInputs(epi_play = 1)
      play <- sent$msgs[[length(sent$msgs)]]
      expect_identical(play$cmd, "play")
      expect_identical(play$kind, "frames")
      expect_length(play$urls, length(epi_bins()))
    }
  )
})

test_that("changing the curve mid-run drops the run", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      sent <- capture_anim(session)
      set_default_inputs(session)
      generate(1L)
      settle(session)

      session$setInputs(epi_play = 1)
      session$setInputs(epi_background_color = "#123456")
      settle(session)
      expect_false(anim_playing())
      expect_identical(anim_cmds(sent)[length(sent$msgs)], "abort")
    }
  )
})

test_that("the export is the canvas the curve is drawn on", {
  # One drawing: the exported file is the preview at the size it is on
  # screen, Square blocks mode's true squares included.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)

      lay <- epi_layout()
      expect_equal(lay$width_in, epi_plot$EPI_CANVAS_IN)
      expect_equal(export$width_cm(), lay$width_in * 2.54)
      expect_equal(export$aspect(), lay$height_in / lay$width_in)
      # Generate fitted the aspect.
      expect_equal(aspect_mirror(), lay$fitted_aspect)

      # A reader's ratio is drawn as set, and stops the fit overriding it.
      session$setInputs(epi_aspect_ratio = 0.9)
      settle(session)
      expect_false(aspect_follows_fit())
      expect_equal(epi_layout()$plot_height_in, 0.9 * lay$width_in)

      session$setInputs(epi_plot_mode = "square")
      settle(session)
      square <- epi_layout()
      expect_true(square$square)
      expect_equal(export$aspect(), square$height_in / square$width_in)
    }
  )
})

test_that("Auto-fit keeps the text size and returns the aspect to the fit", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)

      session$setInputs(epi_text_size = 160, epi_aspect_ratio = 2)
      settle(session)
      expect_equal(epi_layout()$text_scale, 1.6)
      expect_equal(epi_layout()$aspect, 2)

      session$setInputs(auto_fit = 1L)
      settle(session)
      expect_equal(epi_layout()$text_scale, 1.6)
      expect_true(aspect_follows_fit())
      expect_equal(aspect_mirror(), epi_layout()$fitted_aspect)
    }
  )
})

test_that("the print target lays the curve out on the page, and gives the screen back", {
  generate <- reactiveVal(0L)
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      screen <- epi_layout()[c("width_in", "height_in")]

      session$setInputs(epi_print = TRUE, epi_print_width = 85)
      settle(session)
      expect_equal(epi_layout()$width_in * 25.4, 85)
      expect_true(print_state()$ok)
      session$setInputs(auto_fit = 1L)
      settle(session)
      expect_equal(epi_layout()$width_in * 25.4, 85)
      saved <- snapshot()

      session$setInputs(epi_print = FALSE)
      settle(session)
      expect_equal(epi_layout()[c("width_in", "height_in")], screen)

      # A reopened plot is laid out on the page it was saved for at once, ahead
      # of the browser reporting the restored switch.
      restore(saved)
      settle(session)
      expect_equal(epi_layout()$width_in * 25.4, 85)
    }
  )
})

test_that("show_cumulative_for is guarded off once Cumulative is picked", {
  # The switch itself is hidden by a conditionalPanel once Cumulative is
  # picked, but its last value survives underneath — guard it server-side too
  # rather than trust the client to have cleared it.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      expect_false(show_cumulative_for())

      session$setInputs(epi_show_cumulative = TRUE)
      expect_true(show_cumulative_for())

      session$setInputs(epi_plot_mode = "square")
      expect_true(show_cumulative_for())

      session$setInputs(epi_plot_mode = "cumulative")
      expect_false(show_cumulative_for())
    }
  )
})

test_that("the cumulative overlay switch reaches the plot only outside Cumulative", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      map_variable(session, "organism")
      session$setInputs(epi_show_cumulative = TRUE)
      generate(1L)
      settle(session)

      n_steps <- function() {
        sum(vapply(epi_ggplot()$layers, function(l) inherits(l$geom, "GeomStep"), logical(1)))
      }

      # Stacked: the overlay's halo pass plus its visible line (see the comment
      # in build_epi_ggplot on why the line needs the halo to stay legible over
      # the bars). Two strata means a legend is shown, but its invisible seed
      # layer draws as GeomCol in stacked mode, so it adds nothing here.
      expect_identical(n_steps(), 2L)

      # Cumulative's own curve is already a step line, so the overlay is
      # guarded off rather than doubled up on top of it — if it leaked through,
      # this would be 4 (curve + seed + the overlay's own halo + line) instead
      # of 2. The legend seed layer draws as GeomStep here (matching the curve
      # style) rather than GeomCol, so it still counts for one.
      session$setInputs(epi_plot_mode = "cumulative")
      settle(session)
      expect_identical(n_steps(), 2L)
    }
  )
})

test_that("the zoom-axis switch is off by default and narrows the axis when on", {
  # Off (the declared default) must mean fixed_axis = TRUE reaches the plot —
  # build_epi_ggplot treats a missing fixed_axis as fixed too, but the view
  # should not rely on that: it always sends an explicit value.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      session$setInputs(epi_step_end_prev = 1)
      settle(session)
      x_range <- function() {
        ggplot2::ggplot_build(epi_ggplot())$layout$panel_params[[1]]$x.range
      }

      fixed <- diff(x_range())
      session$setInputs(epi_zoom_axis = TRUE)
      settle(session)
      zoomed <- diff(x_range())

      expect_true(zoomed < fixed)
    }
  )
})

test_that("a fresh curve starts with the window untouched", {
  # 0 means "not overridden" for both handles: track the natural start/end of
  # whatever epi_bins() currently is, rather than a Date captured up front.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)

      expect_identical(win_start_idx(), 0L)
      expect_identical(win_end_idx(), 0L)
      bins <- epi_bins()
      expect_identical(win_start_date(), bins[1])
      expect_identical(win_end_date(), bins[length(bins)])
    }
  )
})

test_that("the step buttons move one interval and clamp against each other", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)

      # Two bins in the fixture. Stepping the end back lands on the first.
      session$setInputs(epi_step_end_prev = 1)
      expect_identical(win_end_idx(), 1L)
      # Clamped: the end can't pass below the start.
      session$setInputs(epi_step_end_prev = 2)
      expect_identical(win_end_idx(), 1L)

      session$setInputs(epi_step_end_next = 1)
      expect_identical(win_end_idx(), 2L)

      # The start clamps symmetrically against the end.
      session$setInputs(epi_step_start_next = 1)
      expect_identical(win_start_idx(), 2L)
      session$setInputs(epi_step_start_next = 2)
      expect_identical(win_start_idx(), 2L)

      session$setInputs(epi_step_start_prev = 1)
      expect_identical(win_start_idx(), 1L)
    }
  )
})

test_that("the window reveals only the bins inside it", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      bars <- function() nrow(ggplot2::ggplot_build(epi_ggplot())$data[[1]])

      expect_identical(bars(), 2L)
      session$setInputs(epi_step_end_prev = 1)
      settle(session)
      expect_identical(bars(), 1L)
    }
  )
})

test_that("dragging the range slider sets the window, snapped to the bin it lands in", {
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      bins <- epi_bins()

      session$setInputs(epi_daterange = c(bins[1], bins[1]))
      expect_identical(win_start_date(), bins[1])
      expect_identical(win_end_date(), bins[1])

      # The right handle rests on its bin's LAST day, not the bin's name.
      # Nearest-bin-start snapping rounded that into the following bin; the
      # bin a handle lands *inside* is the one it means.
      session$setInputs(
        epi_daterange = c(bins[1], epi_plot$bin_end_date(bins[1], "week"))
      )
      expect_identical(win_end_date(), bins[1])
    }
  )
})

test_that("the range slider is labelled in collected dates, not bin names", {
  # A bin is named by its first day, so the last bin's name trails the last
  # collection date — the slider read "up to 2020-12-01" for a database
  # collected through 2020-12-12. The handles carry the span the bins cover,
  # clipped to what was actually collected.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      bins <- epi_bins()

      # Full span: the first and last dates in the metadata, not 2026-01-12
      # (the opening bin's name) through 2026-02-02 (the closing bin's).
      expect_identical(
        slider_bounds(1L, length(bins)),
        as.Date(c("2026-01-14", "2026-02-04"))
      )
      # A window closing on an interior bin runs to that bin's own last day.
      expect_identical(
        slider_bounds(1L, 1L),
        as.Date(c("2026-01-14", "2026-01-18"))
      )
      # The window itself still travels as bin starts — that is what the plot
      # compares its date_bin column against.
      expect_identical(win_start_date(), bins[1])
      expect_identical(win_end_date(), bins[length(bins)])
    }
  )
})

test_that("a re-bin resets the window and stops any playback", {
  # New bins mean the old window points at nothing meaningful.
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      session$setInputs(epi_step_end_prev = 1)
      expect_identical(win_end_idx(), 1L)

      session$setInputs(epi_interval = "day")
      settle(session)

      expect_identical(win_start_idx(), 0L)
      expect_identical(win_end_idx(), 0L)
      expect_false(anim_playing())
    }
  )
})

test_that("Reset settings rebuilds the interval and date-range controls", {
  # Both are rendered by renderUI (bucket 5 in the viz_helpers.R checklist):
  # shinyjs::reset() has no page-load value for either, so the reset has to
  # force a rebuild instead of trying to restore one.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      before <- interval_rebuild()

      session$setInputs(reset_settings_confirm = 1)

      expect_gt(interval_rebuild(), before)
    }
  )
})

test_that("plot_area renders the stage with the shared overlay classes", {
  # The stage is built server-side by renderUI, not in ui(): the plot output,
  # the prompt/loading overlays and the hidden download target all mount here.
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      html <- as.character(output$plot_area$html)

      # Ids carry the module's namespace, whatever testServer mocks it as.
      expect_true(grepl(session$ns("epi_plot"), html, fixed = TRUE))
      expect_true(grepl(session$ns("plot_stage"), html, fixed = TRUE))
      # Keeps .viz-plot-stage so the shared .viz-plot-prompt overlay and the
      # `.is-loading > .viz-loading` toggle still reach it, and adds
      # .epi-stage to undo that class's flex centering.
      expect_true(grepl("viz-plot-stage epi-stage", html, fixed = TRUE))
      expect_true(grepl("viz-loading", html, fixed = TRUE))
      # What app/js/plot-reveal.js waits on before ending the loading overlay
      # and the UI hold: this output's image, decoded.
      expect_true(grepl(
        sprintf('data-pt-output="%s"', session$ns("epi_plot")),
        html,
        fixed = TRUE
      ))
      expect_true(grepl('data-pt-reveal="image"', html, fixed = TRUE))
    }
  )
})

test_that("ui() mounts the controls under the id", {
  html <- as.character(visualization_epi$ui("epi"))

  # The blanket shinyjs::reset() target.
  expect_true(grepl("epi-controls_wrap", html, fixed = TRUE))
  expect_true(grepl("epi-controls_sidebar", html, fixed = TRUE))
})

test_that("the annotation types are named for what they mark, not how", {
  html <- as.character(visualization_epi$ui("epi"))

  expect_true(grepl(">Timestamp<", html, fixed = TRUE))
  expect_true(grepl(">Time period<", html, fixed = TRUE))
  expect_false(grepl("Milestone", html, fixed = TRUE))
  expect_false(grepl("(shaded)", html, fixed = TRUE))
  # The stored type keys are untouched — a saved plot still restores.
  expect_true(grepl("\"milestone\"", html, fixed = TRUE))
})

# --- restore(): the saved mapping --------------------------------------------
# A mapping is reactiveVal state, so restoring one is a plain write rather than
# the renderUI dance the old stratify picker needed (an update*Input() could not
# survive: restoring a plot writes the tab's selection reactiveVals, which
# re-rendered the control in the same flush and replaced whatever had been
# pushed at it). These assert on the layer list, which is what the curve is
# actually drawn from.
#
# They also cover the other half: a plot saved before this rewrite carries no
# `.layers` at all, only the flat epi_stratify / epi_stratify_granularity /
# epi_col_scale keys, and has to come back as a layer anyway.

stratify_meta_fixture <- function() {
  meta <- meta_fixture()
  meta$enrollment_date <- c(
    "2026-01-05",
    "2026-01-06",
    "2026-01-20",
    "2026-01-21",
    "2026-02-01",
    "2026-02-02"
  )
  meta
}

stratify_profiles_fixture <- function(meta) {
  field_profile$field_profiles(
    meta,
    types = c(
      isolate = "text",
      sample_collection_date = "date",
      organism = "category",
      geo_loc_name_country = "category",
      enrollment_date = "date"
    )
  )
}

test_that("restore() brings a saved mapping back", {
  meta <- stratify_meta_fixture()

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(stratify_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      restore(list(.layers = list(list(
        id = "L1",
        field = "geo_loc_name_country",
        title = "Country",
        aesthetic = "bar_fill",
        palette = "Dark2",
        n_levels = 2L,
        auto = FALSE
      ))))
      settle(session)

      expect_identical(length(epi_layers()), 1L)
      expect_identical(epi_layers()[[1]]$field, "geo_loc_name_country")
      expect_identical(epi_layers()[[1]]$palette, "Dark2")
    }
  )
})

test_that("restore() drops a saved layer whose column the database no longer has", {
  meta <- stratify_meta_fixture()

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(stratify_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      # A layer needs a field to be drawn from; one that is gone cannot be
      # rebuilt, and a card claiming otherwise is worse than none.
      restore(list(.layers = list(list(
        id = "L1",
        field = NA_character_,
        aesthetic = "bar_fill"
      ))))
      settle(session)

      expect_identical(length(epi_layers()), 0L)
    }
  )
})

test_that("a restore carrying no mapping leaves the curve unsplit", {
  meta <- stratify_meta_fixture()

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(stratify_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      restore(list(epi_plot_mode = "stacked"))
      settle(session)

      expect_identical(length(epi_layers()), 0L)
    }
  )
})

test_that("a plot saved before the rewrite comes back as a mapping layer", {
  # The flat keys every saved curve carried. Without the migration each one
  # silently reopened unsplit, having lost the stratification it was saved with.
  meta <- stratify_meta_fixture()

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(stratify_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      restore(list(
        epi_stratify = "enrollment_date",
        epi_stratify_granularity = "month",
        epi_col_scale = "Set1"
      ))
      settle(session)

      expect_identical(length(epi_layers()), 1L)
      l <- epi_layers()[[1]]
      expect_identical(l$field, "enrollment_date")
      expect_identical(l$aesthetic, "bar_fill")
      # The saved grouping and palette are the user's own choices, so they are
      # pinned against rebalance_layers() rebuilding the layer from scratch.
      expect_identical(l$granularity, "month")
      expect_identical(l$palette, "Set1")
      expect_false(l$auto)
      # And the grouping reaches the builder: two months, not six dates.
      expect_identical(
        sort(unique(stratified_meta(meta)$enrollment_date)),
        c("2026-01", "2026-02")
      )
    }
  )
})

test_that("a restore with no saved stratifier at all adds nothing", {
  meta <- stratify_meta_fixture()

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(stratify_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      restore(list(epi_stratify = "", epi_col_scale = "Set1"))
      settle(session)

      expect_identical(length(epi_layers()), 0L)
    }
  )
})

# --- Reset settings and Auto-fit ----------------------------------------------

test_that("every control the sidebar renders is in the reset catalogue", {
  # Checked against the panel rather than against itself: the catalogue exists
  # because shinyjs::reset() silently skipped whole widget families, and only
  # the rendered markup says which families the panel actually holds.
  ids <- rendered_control_ids(
    impl$epi_controls(NS("x")),
    drop = c(
      "auto_fit",
      "reset_settings",
      # Buttons, not settings.
      "epi_add_anno",
      "epi_clear_anno",
      "epi_play",
      "epi_step_start_prev",
      "epi_step_start_next",
      "epi_step_end_prev",
      "epi_step_end_next",
      # Clears itself the moment it is picked from.
      "epi_layer_add"
    )
  )
  expect_catalogued(ids, impl$epi_control_defaults())
})

test_that("every catalogued control is filed under exactly one family", {
  families <- control_ids(impl$EPI_CONTROLS)
  expect_identical(anyDuplicated(families), 0L)
  expect_setequal(families, names(impl$epi_control_defaults()))
})

test_that("a reset returns the pickers shinyjs::reset() used to skip", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      sent <- record_input_messages(session)

      session$setInputs(reset_settings_confirm = 1)
      settle(session)

      for (id in c("epi_plot_mode", "epi_moving_avg_align", "epi_anno_type")) {
        expect_true(any(endsWith(names(sent()), id)))
      }
    }
  )
})

test_that("Auto-fit re-fits the interval and leaves the rest alone", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      map_variable(session, "organism")
      settle(session)
      before <- interval_rebuild()

      session$setInputs(auto_fit = 1)
      settle(session)

      expect_gt(interval_rebuild(), before)
      # Only the interval and the window: the mapping is a deliberate choice.
      expect_identical(length(epi_layers()), 1L)
    }
  )
})

test_that("Auto-fit before a curve exists changes nothing", {
  meta <- meta_fixture()
  meta$sample_collection_date <- NA_character_

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      settle(session)
      before <- interval_rebuild()

      session$setInputs(auto_fit = 1)
      settle(session)
      expect_equal(interval_rebuild(), before)
    }
  )
})

# --- the date axis -------------------------------------------------------------

year_meta_fixture <- function(collection = rep(NA_character_, 6)) {
  meta <- meta_fixture()
  meta$sample_collection_date <- collection
  meta$custom_year <- c("2019", "2020", "2020", "2021", NA, "2021")
  meta
}

year_profiles_fixture <- function(meta) {
  field_profile$field_profiles(
    meta,
    types = c(
      isolate = "text",
      sample_collection_date = "date",
      organism = "category",
      geo_loc_name_country = "category",
      custom_year = "year"
    ),
    custom_cols = "custom_year"
  )
}

test_that("the curve opens on the first date variable that holds dates", {
  meta <- year_meta_fixture()

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(year_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      settle(session)

      # The collection date is listed first, but holds nothing to plot.
      expect_identical(date_choices(), c("sample_collection_date", "custom_year"))
      expect_identical(date_field(), "custom_year")
      expect_identical(unname(allowed_intervals()), "year")
      expect_identical(current_interval(), "year")
      expect_false("custom_year" %in% mappable_fields())
    }
  )
})

test_that("a picked date variable wins, and a stale finer interval falls back", {
  meta <- year_meta_fixture(meta_fixture()$sample_collection_date)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(year_profiles_fixture(meta))
    ),
    {
      set_default_inputs(session)
      session$setInputs(epi_interval = "week")
      expect_identical(date_field(), "sample_collection_date")
      expect_identical(current_interval(), "week")

      session$setInputs(epi_date_field = "custom_year")
      expect_identical(date_field(), "custom_year")
      expect_identical(current_interval(), "year")
    }
  )
})

test_that("a curve refused for an empty date axis draws once a dated one is picked", {
  meta <- year_meta_fixture()
  generate <- reactiveVal(0L)

  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta),
      field_profiles = reactive(year_profiles_fixture(meta)),
      generate = generate,
      plot_type = reactive("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(epi_date_field = "sample_collection_date")
      generate(1L)
      settle(session)
      expect_false(generated())

      # The tab keeps Generate locked after the press, so the re-pick must draw.
      session$setInputs(epi_date_field = "custom_year")
      expect_true(generated())
      expect_gt(nrow(epi_data()), 0L)

      # Back to the empty axis: withdrawn again, and redrawn on the next re-pick.
      session$setInputs(epi_date_field = "sample_collection_date")
      expect_false(generated())
      session$setInputs(epi_date_field = "custom_year")
      expect_true(generated())
    }
  )
})

test_that("a reopened curve keeps its aspect ratio and date window", {
  # The Generate that redraws a reopened plot must not put the aspect back on
  # the fit, nor rewind the window to the whole span (PHYL-136).
  generate <- reactiveVal(0L)
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$flushReact()

      restore(list(
        epi_aspect_ratio = 2.2,
        epi_daterange = c("2026-02-02", "2026-02-08")
      ))
      generate(1L)
      settle(session)

      expect_false(aspect_follows_fit())
      expect_equal(aspect_mirror(), 2.2)
      bins <- epi_bins()
      expect_identical(length(bins), 2L)
      # Only the second of the two weeks.
      expect_identical(win_start_idx(), 2L)
      expect_identical(win_end_idx(), 2L)

      generate(2L)
      settle(session)
      expect_true(aspect_follows_fit())
    }
  )
})

test_that("a colour picked for one value is kept on the mapping", {
  testServer(
    visualization_epi$server,
    args = list(
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("Epi")
    ),
    {
      set_default_inputs(session)
      session$setInputs(epi_layer_add = "organism")
      session$setInputs(epi_layer_edit = epi_layers()[[1]]$id)
      session$setInputs(
        epi_layer_palette = "Set1",
        epi_layer_color_mode = "each",
        epi_layer_color_1 = "#D7191C"
      )
      session$setInputs(epi_layer_apply = 1)
      expect_identical(epi_layers()[[1]]$colors, list("E. coli" = "#D7191C"))
      expect_identical(plot_opts()$col_layer, epi_layers()[[1]])
    }
  )
})
