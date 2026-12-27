# The Clusters panel's own state: which definition is being shown, and which
# of its controls may be typed in.
#
# The panel used to derive the picker's selection from the three controls and
# then write the three controls from the picker's selection. That is a loop,
# and the client closes it: every programmatic re-selection comes back as an
# ordinary `input$definition`, so a distance being typed was overwritten from
# the stored row a debounce later. On screen it showed as a panel that
# disagreed with itself - a distance of 20 beside a summary of 200, a gate of
# 85 beside a summary of 90 - and as a confirmed "Redefine" nobody meant to
# ask for.
#
# Tested through what the module sends and renders rather than through its
# locals: the loop was a loop *because* of what went onto the wire, so that is
# where it has to be shown closed.
box::use(
  shiny[moduleServer, reactive, testServer],
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_null,
    expect_true,
    test_that,
  ],
  withr[local_tempdir],
)
box::use(
  app / logic / cgmlst_overview[load_cgmlst_overview],
  app / logic / clusters[save_clusters],
  app / logic / db_events,
  app / logic / dist_cache[new_dist_cache],
  app / view / database_cgmlst,
  dev / mock_database[mock_database],
)

impl <- attr(database_cgmlst, "namespace")

# A real database, because everything the panel shows is read from one. Small
# and fixed-seed: what is under test is the panel's state machine, not the
# clustering, which test-clusters.R covers. The gate is 0 so every isolate is
# in scope and the figures cannot depend on the mock's completeness.
fixture <- function(thresholds = c(5L, 20L)) {
  # `tempfile()`, not `local_tempdir()`: a directory scoped to this function
  # is removed the moment it returns, and the panel would then be reading a
  # database that no longer exists.
  db <- tempfile("panel", fileext = ".db")
  mock_database(db, n_isolates = 12L, n_loci = 20L, seed = 3L)
  for (thr in thresholds) {
    save_clusters(db, thr, min_completeness = 0)
  }
  db
}

panel <- function(db) {
  # A reactiveVal, so a test can open a second database in the same panel the
  # way the app does - nav_insert keeps the module, only the path moves.
  path <- if (is.function(db)) db else reactiveVal(db)
  bus <- db_events$new_bus()
  function(id) {
    moduleServer(id, function(input, output, session) {
      impl$clusters_server(
        input,
        output,
        session,
        db_path = path,
        db_rev = bus,
        overview = reactive(load_cgmlst_overview(path())),
        dists = new_dist_cache(bus)
      )
    })
  }
}

# A renderUI output comes back as html plus its dependencies, so the link is
# found by its input id rather than by its text.
links <- function(out) paste(as.character(out), collapse = "")

settle <- function(session) {
  session$elapse(600)
  session$flushReact()
}

# Every `update*Input()` the module sent, by unnamespaced id, latest value per
# id. testServer never round-trips through a browser, so what a control was
# told is only observable as the message that went out for it.
recorder <- function(session) {
  root <- .subset2(session, "parent")
  sent <- list()
  original <- root$sendInputMessage
  root$sendInputMessage <- function(inputId, message) {
    sent[[inputId]] <<- message
    original(inputId, message)
  }
  function() sent
}

test_that("picking a saved definition writes all three controls", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    sent <- recorder(session)

    session$setInputs(definition = "20")
    settle(session)

    got <- sent()
    # `updateNumericInput()` formats the value, so it arrives as text.
    expect_identical(as.character(got[["cluster_threshold"]]$value), "20")
    expect_true("cluster_gate" %in% names(got))
    expect_true("cluster_na" %in% names(got))
  })
})

test_that("the module's own echo of a selection writes nothing", {
  # The failure this guards: the picker is refilled whenever the saved
  # definitions change, the client reports the selection back, and without
  # the guard that report runs the pick handler and writes all three controls
  # - over whatever the user was typing.
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 7,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    sent <- recorder(session)

    # Nothing is saved at 7, so "__new__" is what the picker was given; the
    # client reporting it back is this module's own echo.
    session$setInputs(definition = "__new__")
    settle(session)

    expect_false("cluster_threshold" %in% names(sent()))
    expect_false("cluster_gate" %in% names(sent()))
    expect_identical(input$cluster_threshold, 7)
  })
})

test_that("typing a distance a definition is saved at does not move the picker", {
  # The one-directional rule, and the exact keystroke that used to start the
  # loop: 20 has a definition saved at it, so the picker jumped there and the
  # handler wrote the gate and the policy back.
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na",
      definition = "__new__"
    )
    settle(session)
    sent <- recorder(session)

    session$setInputs(cluster_threshold = 20)
    settle(session)

    # No selection pushed, so nothing comes back, so nothing is overwritten.
    expect_false("definition" %in% names(sent()))
    expect_false("cluster_gate" %in% names(sent()))
    expect_identical(input$cluster_threshold, 20)
  })
})

test_that("a shown definition is locked, and unlocking offers a way back", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na",
      definition = "__new__"
    )
    settle(session)
    # Nothing to unlock and nothing to discard while a new definition is being
    # written: both controls are already open.
    expect_null(output$definition_edit)

    session$setInputs(definition = "20")
    settle(session)
    expect_true(grepl("edit_definition", links(output$definition_edit), fixed = TRUE))

    session$setInputs(edit_definition = 1)
    settle(session)
    expect_true(grepl("cancel_edit", links(output$definition_edit), fixed = TRUE))
  })
})

test_that("discarding puts the stored settings back", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    session$setInputs(definition = "20")
    settle(session)
    session$setInputs(edit_definition = 1)
    settle(session)

    sent <- recorder(session)
    session$setInputs(cluster_gate = 55)
    settle(session)
    session$setInputs(cancel_edit = 1)
    settle(session)

    expect_identical(as.character(sent()[["cluster_gate"]]$value), "0")
    expect_true(grepl("edit_definition", links(output$definition_edit), fixed = TRUE))
  })
})

test_that("opening another database drops the shown definition and unlocks", {
  # A definition belongs to its database. Left in place, the picker would sit
  # on a threshold the new database has saved nothing at, with three controls
  # locked against an edit nobody made.
  first <- fixture()
  second <- fixture(thresholds = 30L)
  path <- reactiveVal(first)
  testServer(panel(path), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    session$setInputs(definition = "20")
    settle(session)
    expect_true(grepl("edit_definition", links(output$definition_edit), fixed = TRUE))

    path(second)
    settle(session)
    expect_null(output$definition_edit)
  })
})
