box::use(
  shiny[isolate, reactive, reactiveVal, testServer],
  testthat[
    expect_false,
    expect_identical,
    expect_match,
    expect_null,
    expect_setequal,
    expect_true,
    test_that
  ],
)
box::use(
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_data[parse_record, read_state],
  app / logic / analysis_store,
  app / logic / viz_export,
  app / view / visualization_plot,
)

impl <- attr(visualization_plot, "namespace")

meta_for <- function(isolates) {
  data.frame(
    isolate = isolates,
    host = paste0("host-", isolates),
    stringsAsFactors = FALSE
  )
}

# A tab wired to a metadata table the test controls, standing in for the
# coordinator's shared read. `plot_type = "AMR"` because it needs no distance
# computation and no database file to instantiate.
with_tab <- function(pool, expr) {
  meta <- reactiveVal(meta_for(pool))
  testServer(
    visualization_plot$server,
    args = list(
      plot_type = "AMR",
      viz_metadata = reactive(meta()),
      db_path = reactive(NULL)
    ),
    {
      pool_is <- function(isolates) meta(meta_for(isolates))
      # Settle the module before any test touches it. The Generate observers
      # carry ignoreInit, so without this their first run coincides with the
      # flush that sets `generate` and the click is swallowed as the initial
      # value - the observers fire in the app only because the tab has already
      # flushed by the time anyone can press the button.
      session$flushReact()
      eval(expr)
    }
  )
}

# --- the drawn plot is a snapshot -------------------------------------------

test_that("before the first Generate the live metadata is used", {
  # The engines fill their variable pickers as soon as a database is loaded,
  # which has to keep working before anything has been drawn.
  with_tab(c("A", "B"), quote({
    session$flushReact()
    expect_null(isolate(applied_metadata()))
    expect_identical(isolate(viz_metadata_selected()$isolate), c("A", "B"))
  }))
})

test_that("Generate pins the metadata the plot was drawn from", {
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    expect_identical(isolate(applied_metadata()$isolate), c("A", "B", "C"))
  }))
})

test_that("removing isolates does not change what the plot draws from", {
  # The regression this guards: the distance engines keep the computed topology
  # in a reactiveVal that only Generate replaces, but rebuild the drawing
  # whenever their metadata changes. A live table therefore redrew the old tree
  # against a shorter table - same branches and tips, labels silently gone.
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()

    pool_is(c("A", "B"))
    session$flushReact()

    expect_identical(isolate(viz_metadata_selected()$isolate), c("A", "B", "C"))
  }))
})

test_that("a plot of removed isolates is not saved", {
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    pool_is(c("A", "B"))
    session$flushReact()

    said <- done <- NULL
    assign(
      "showNotification", function(ui, ...) said <<- c(said, ui),
      envir = environment(perform_save)
    )
    isolate(perform_save("analysis:1", function(ok) done <<- ok))
    expect_false(done)
    expect_match(said, "Generate it again", all = FALSE)
  }))
})

test_that("a further Generate picks the change up", {
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    pool_is(c("A", "B"))
    session$flushReact()

    session$setInputs(generate = 2)
    session$flushReact()
    expect_identical(isolate(viz_metadata_selected()$isolate), c("A", "B"))
  }))
})

test_that("a drawn plot follows the stored cluster labels, and only those", {
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()

    # Saved after the plot was drawn, with C removed and a host edited.
    now <- meta_for(c("B", "A"))
    now$host <- "edited"
    now$cluster_t12 <- c("PT-0004", "Unclustered")
    meta(now)
    session$flushReact()
    for (drawn in list(viz_metadata_selected(), viz_metadata_selected_all())) {
      expect_identical(drawn$isolate, c("A", "B", "C"))
      expect_identical(drawn$host, paste0("host-", c("A", "B", "C")))
      expect_identical(drawn$cluster_t12, c("Unclustered", "PT-0004", NA))
    }

    # Run again under other labels.
    now$cluster_t12 <- c("PT-0006", "PT-0006")
    meta(now)
    session$flushReact()
    expect_identical(
      viz_metadata_selected()$cluster_t12,
      c("PT-0006", "PT-0006", NA)
    )
  }))
})

# --- staleness --------------------------------------------------------------

test_that("a freshly generated plot is not stale", {
  with_tab(c("A", "B"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    expect_false(isolate(plot_stale()))
    expect_identical(isolate(plot_missing()), character(0))
  }))
})

test_that("isolates removed from the database are reported as missing", {
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    pool_is(c("A"))
    session$flushReact()

    expect_identical(sort(isolate(plot_missing())), c("B", "C"))
    expect_true(isolate(plot_stale()))
  }))
})

test_that("Generate after a removal redraws without the removed isolates", {
  # Generate is offered (in warning colour) for exactly this case, so a press
  # has to clear it.
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    pool_is(c("A"))
    session$flushReact()
    session$setInputs(generate = 2)
    session$flushReact()

    expect_identical(isolate(plot_missing()), character(0))
    expect_identical(isolate(applied_metadata())$isolate, "A")
  }))
})

test_that("new isolates count as stale for a plot drawn from the whole database", {
  # No explicit selection means "all isolates", so a newly typed isolate would
  # join the plot on the next Generate.
  with_tab(c("A", "B"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    pool_is(c("A", "B", "typed_since"))
    session$flushReact()

    expect_identical(isolate(plot_new()), "typed_since")
    expect_true(isolate(plot_stale()))
  }))
})

test_that("new isolates are not stale for a plot with an explicit selection", {
  # With a selection the user made, an isolate they never picked is simply not
  # part of the plot - no reason to call it out of date.
  with_tab(c("A", "B"), quote({
    selected_isolates(c("A", "B"))
    session$setInputs(generate = 1)
    session$flushReact()
    pool_is(c("A", "B", "typed_since"))
    session$flushReact()

    expect_identical(isolate(plot_new()), character(0))
    expect_false(isolate(plot_stale()))
  }))
})

test_that("a database change alone does not arm Generate", {
  # Reported but not acted on: the plot is still a valid answer for the
  # isolates it was built from, so a redraw stays the user's call.
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    expect_false(isolate(pending_changes()))

    pool_is(c("A", "B"))
    session$flushReact()

    expect_true(isolate(plot_stale()))
    expect_false(isolate(pending_changes()))
  }))
})

test_that("confirming the isolate modal arms Generate", {
  # Even when the confirmation collapses back to the same NULL the plot was
  # generated from. Without this a plot drawn from the whole database could
  # never be rebuilt after new isolates arrived: ticking them and confirming
  # would compare equal to the applied selection and leave Generate disabled.
  with_tab(c("A", "B"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    expect_false(isolate(pending_changes()))

    pool_is(c("A", "B", "typed_since"))
    session$flushReact()
    expect_false(isolate(pending_changes()))

    selection_touched(TRUE)
    session$flushReact()
    expect_null(isolate(selected_isolates()))
    expect_null(isolate(applied_selection()))
    expect_true(isolate(pending_changes()))
  }))
})

test_that("Generate clears the confirmation flag", {
  with_tab(c("A", "B"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    selection_touched(TRUE)
    session$flushReact()
    expect_true(isolate(pending_changes()))

    session$setInputs(generate = 2)
    session$flushReact()
    expect_false(isolate(selection_touched()))
    expect_false(isolate(pending_changes()))
  }))
})

test_that("the applied selection is left alone so the difference stays visible", {
  # Only the sidebar form is reconciled. Reconciling the applied selection too
  # would erase the very difference that marks the plot out of date.
  with_tab(c("A", "B", "C"), quote({
    selected_isolates(c("A", "B", "C"))
    session$setInputs(generate = 1)
    session$flushReact()

    pool_is(c("A"))
    session$flushReact()

    expect_identical(isolate(selected_isolates()), "A")
    expect_identical(isolate(applied_selection()), c("A", "B", "C"))
    expect_true(isolate(pending_changes()))
  }))
})

test_that("a selection wiped out entirely falls back to all isolates", {
  with_tab(c("A", "B"), quote({
    selected_isolates(c("A", "B"))
    session$flushReact()
    pool_is(c("C"))
    session$flushReact()
    expect_null(isolate(selected_isolates()))
  }))
})

# --- the subsetting helper --------------------------------------------------

test_that("a NULL selection subsets to everything", {
  meta <- meta_for(c("A", "B"))
  expect_identical(impl$.subset_meta(meta, NULL)$isolate, c("A", "B"))
})

test_that("a selection keeps only its own rows", {
  meta <- meta_for(c("A", "B", "C"))
  expect_identical(impl$.subset_meta(meta, c("A", "C"))$isolate, c("A", "C"))
})

# --- export -----------------------------------------------------------------

test_that("the sidebar panel holds only the trigger and the download target", {
  # Every setting lives in the modal now. The one thing that must NOT move there
  # is the hidden downloadButton: removeModal() destroys the modal's DOM, and
  # the server clicks this target afterwards — for a widget engine, seconds
  # afterwards, once the browser has finished re-rendering.
  html <- as.character(visualization_plot$ui("t", "AMR"))
  expect_true(grepl("t-export_open", html, fixed = TRUE))
  expect_true(grepl("t-export_file", html, fixed = TRUE))
  expect_false(grepl("t-export_filetype", html, fixed = TRUE))
  expect_false(grepl("t-export_dpi", html, fixed = TRUE))
})

test_that("export_opts() reads size and resolution as separate choices", {
  # Two controls, two questions: how big the figure is made, and how finely it
  # is rasterised. Read directly rather than through an update*Input()
  # round-trip, which testServer cannot simulate anyway (see
  # [[shiny-testing-gotchas]] and the real-browser check this is paired with).
  with_tab(c("A", "B"), quote({
    session$setInputs(export_size = "poster", export_quality = "Journal")
    expect_identical(
      isolate(export_opts()$width_cm),
      viz_export$export_size("poster")$width_cm
    )
    expect_identical(
      isolate(export_opts()$dpi),
      unname(viz_export$export_qualities[["Journal"]])
    )

    # Changing one leaves the other where it was.
    session$setInputs(export_size = "column")
    expect_identical(
      isolate(export_opts()$width_cm),
      viz_export$export_size("column")$width_cm
    )
    expect_identical(
      isolate(export_opts()$dpi),
      unname(viz_export$export_qualities[["Journal"]])
    )
  }))
})

test_that("export_opts() falls back to its controls' own defaults", {
  with_tab(c("A", "B"), quote({
    expect_identical(
      isolate(export_opts()$width_cm),
      viz_export$export_size("double")$width_cm
    )
    expect_identical(
      isolate(export_opts()$dpi),
      unname(viz_export$export_qualities[["Print"]])
    )
  }))
})

test_that("the export defaults to PNG so the button works untouched", {
  with_tab(c("A", "B"), quote({
    expect_identical(isolate(export_format()), "png")
  }))
})

# ---------------------------------------------------------------------------
# The isolate list handed to the distance engines
# ---------------------------------------------------------------------------

test_that("engine_isolates is concrete even when the selection is 'all'", {
  # The invariant behind the leak: NULL must never reach the engines, because
  # load_allele_profile() would resolve it with its own live `mlst` query
  # rather than against what the UI is showing.
  with_tab(c("A", "B", "C"), quote({
    expect_null(isolate(selected_isolates()))
    expect_setequal(isolate(engine_isolates()), c("A", "B", "C"))
  }))
})

test_that("engine_isolates matches the frame the tip labels come from", {
  # Topology and labels agree by construction only if they are derived from
  # one object. This is that claim, checked directly.
  with_tab(c("A", "B", "C"), quote({
    session$setInputs(generate = 1)
    session$flushReact()
    expect_identical(
      isolate(engine_isolates()),
      isolate(viz_metadata_selected_all()$isolate)
    )
  }))
})

test_that("engine_isolates honours an explicit selection", {
  with_tab(c("A", "B", "C"), quote({
    selected_isolates(c("A", "C"))
    session$setInputs(generate = 1)
    session$flushReact()
    expect_setequal(isolate(engine_isolates()), c("A", "C"))
  }))
})

test_that("engine_isolates stays on the generated snapshot when the pool moves", {
  # The mid-typing-run shape: isolates appear in the database that this tab has
  # not been told about. The engines must keep computing from what the plot
  # actually shows, not from whatever `mlst` happens to hold.
  with_tab(c("A", "B"), quote({
    session$setInputs(generate = 1)
    session$flushReact()

    pool_is(c("A", "B", "MID_RUN"))
    session$flushReact()

    expect_false("MID_RUN" %in% isolate(engine_isolates()))
    expect_setequal(isolate(engine_isolates()), c("A", "B"))
  }))
})

test_that("the engines are actually handed engine_isolates, not the raw selection", {
  # Asserted against the source, because the two behavioural tests above pass
  # whether or not the resolved list is the one that reaches the engines -
  # they exercise the reactive, and reverting the hand-off leaves the reactive
  # perfectly correct and simply unused. The wiring is the defect.
  find_named_arg <- function(x, name) {
    if (is.expression(x) || is.list(x)) {
      return(unlist(lapply(as.list(x), find_named_arg, name = name), FALSE))
    }
    if (!is.call(x)) {
      return(list())
    }
    args <- as.list(x)
    hit <- if (name %in% names(args)) list(args[[name]]) else list()
    c(hit, unlist(lapply(args, find_named_arg, name = name), FALSE))
  }

  src <- parse("../../app/view/visualization_plot.R")
  passed <- find_named_arg(src, "selected_isolates")
  # One in the server signature's default, one in engine_args.
  handed_to_engine <- Filter(
    function(e) is.call(e) && identical(as.character(e[[1]]), "gate"),
    passed
  )
  expect_identical(length(handed_to_engine), 1L)
  expect_identical(
    handed_to_engine[[1]],
    quote(gate(engine_isolates))
  )
})

test_that("Generate names the engine stage it puts the loading overlay on", {
  # app/js/plot-reveal.js starts the overlay and the UI hold from a click on
  # whatever carries `data-pt-stage`, so the value has to be the id the
  # engine's plot_area gives its stage: <tab>-engine-plot_stage. The Map may
  # ask about its online lookup first, so a click must not block the UI yet: its
  # server starts the overlay instead (start_plot_loading()).
  for (type in visualization_plot$plot_types) {
    html <- as.character(visualization_plot$ui("tab_1", plot_type = type))
    expect_identical(
      grepl('data-pt-stage="tab_1-engine-plot_stage"', html, fixed = TRUE),
      !identical(type, "Map"),
      info = type
    )
  }
})

test_that("an engine that holds Generate back leaves the tab untouched until it lets go", {
  with_tab(c("A", "B"), quote({
    held <- NULL
    needs <- reactiveVal(FALSE)
    # Stands in for the Map, whose lookup question this is for.
    session$env$eng <- c(eng, list(
      before_generate = function(meta, proceed) held <<- list(meta = meta, proceed = proceed),
      needs_generate = needs
    ))
    selected_isolates("A")

    session$setInputs(generate = 1)
    expect_identical(held$meta$isolate, "A")
    expect_null(isolate(applied_metadata()))
    expect_null(isolate(applied_generate()))
    expect_true(isolate(pending_changes()))

    held$proceed()
    session$flushReact()
    expect_identical(isolate(applied_metadata()$isolate), "A")
    expect_identical(isolate(applied_generate()), 1)
    expect_false(isolate(pending_changes()))

    # The engine can offer Generate again with nothing changed in the sidebar.
    needs(TRUE)
    expect_true(isolate(pending_changes()))
  }))
})

# --- Save to Analysis -------------------------------------------------------

test_that(".save_name trims, collapses and caps a typed name, else the default", {
  expect_identical(impl$.save_name(NULL, "Map"), "Map")
  expect_identical(impl$.save_name("   ", "Map"), "Map")
  expect_identical(impl$.save_name("  My \t  plot ", "Map"), "My plot")
  expect_identical(nchar(impl$.save_name(strrep("x", 300), "Map")), 60L)
})

test_that("the save notification names the plot and the analysis group", {
  expect_identical(
    impl$.save_message("Map - Country", "Outbreak 2026"),
    "Saved \u201cMap - Country\u201d to the analysis group \u201cOutbreak 2026\u201d."
  )
  expect_identical(
    impl$.save_message("Map", "G", overwrite = TRUE),
    "Updated \u201cMap\u201d in the analysis group \u201cG\u201d."
  )
})

# A tab on a real database holding one Analysis, so a save is written.
with_save_tab <- function(expr) {
  dir <- local_tempdir()
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  analysis_store$ensure_schema(path)
  aid <- analysis_store$add_analysis(path, "Outbreak 2026")
  testServer(
    visualization_plot$server,
    args = list(
      plot_type = "AMR",
      name = "AMR 1",
      viz_metadata = reactive(meta_for(c("A", "B"))),
      db_path = reactive(path)
    ),
    {
      session$flushReact()
      saved_names <- function() analysis_store$list_plots(path, aid)$name
      eval(expr)
    }
  )
}

test_that("a blank name saves under the default, not the tab's name", {
  with_save_tab(quote({
    session$setInputs(save_target = paste0("analysis:", aid), save_name = " ")
    session$setInputs(save_plot = 1)
    expect_identical(saved_names(), "AMR")
  }))
})

test_that("a typed name is saved trimmed", {
  with_save_tab(quote({
    session$setInputs(
      save_target = paste0("analysis:", aid),
      save_name = "  Resistance   overview "
    )
    session$setInputs(save_plot = 1)
    expect_identical(saved_names(), "Resistance overview")
  }))
})

test_that("an overwrite keeps the stored plot's name", {
  with_save_tab(quote({
    session$setInputs(save_target = paste0("analysis:", aid), save_name = "First")
    session$setInputs(save_plot = 1)
    pid <- isolate(plot_id())

    session$setInputs(save_target = paste0("plot:", pid), save_name = "Second")
    session$setInputs(save_plot = 2)
    session$setInputs(confirm_overwrite_save = 1)
    expect_identical(saved_names(), "First")
    expect_identical(isolate(plot_id()), pid)
  }))
})

test_that("Save and close without a target reports failure and saves nothing", {
  with_save_tab(quote({
    result <- NULL
    session$returned$save_now(function(ok) result <<- ok)
    expect_false(result)
    expect_identical(saved_names(), character(0))
  }))
})

test_that("a plot drawn from other isolates is not saved into a fixed selection", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  analysis_store$ensure_schema(path)
  aid <- analysis_store$add_analysis(path, "Fixed", isolate_selection = '["A"]')
  testServer(
    visualization_plot$server,
    args = list(
      plot_type = "AMR",
      name = "AMR 1",
      viz_metadata = reactive(meta_for(c("A", "B"))),
      data_state = reactive(read_state(path)),
      db_path = reactive(path)
    ),
    {
      session$flushReact()
      session$setInputs(generate = 1)
      session$setInputs(save_target = paste0("analysis:", aid), save_plot = 1)
      expect_identical(nrow(analysis_store$list_plots(path, aid)), 0L)
      # The selection is offered for drawing, and saves once it is drawn.
      expect_true(isolate(pending_changes()))
      session$setInputs(generate = 2)
      session$setInputs(save_plot = 2)
      saved <- analysis_store$list_plots(path, aid)
      expect_identical(nrow(saved), 1L)
      rec <- parse_record(analysis_store$get_plot(path, saved$id)$data_json)
      expect_identical(rec$isolates, "A")
    }
  )
})
