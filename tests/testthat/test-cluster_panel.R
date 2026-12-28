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
    expect_error,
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
  app / view / database_clusters,
  dev / mock_database[mock_database],
)

impl <- attr(database_clusters, "namespace")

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

panel <- function(db, mounted = reactiveVal(0L), auto_max = 500L) {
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
        ui_mounted = mounted,
        dists = new_dist_cache(bus),
        auto_max = auto_max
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
  mounted <- reactiveVal(0L)
  testServer(panel(db, mounted), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    mounted(1L)
    settle(session)
    session$setInputs(edit_definition = 1L, cluster_threshold = 7)
    settle(session)
    sent <- recorder(session)

    # The default definition is what the picker was given; the client
    # reporting it back is this module's own echo.
    session$setInputs(definition = "5")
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

test_that("the picker is filled again once the panel is in the page", {
  # The bug this guards, seen on every first open of a database that had
  # definitions saved in it: these panels are inserted with nav_insert after
  # the module's first flush, the fill carrying the saved definitions was
  # addressed to a control that did not exist yet and was dropped, and the
  # observer - having already recorded that it sent exactly this - never
  # tried again. The picker read "No options found" beside a summary card
  # showing a saved definition, and only a save or a delete woke it up.
  db <- fixture()
  mounted <- reactiveVal(0L)
  testServer(panel(db, mounted), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)

    sent <- recorder(session)
    mounted(1L)
    settle(session)

    fill <- sent()[["definition"]]
    expect_false(is.null(fill))
    # The widget's choices travel as a JSON blob under `options`.
    choices <- as.character(fill$options)
    expect_true(grepl("New definition", choices, fixed = TRUE))
    expect_true(grepl("5 alleles", choices, fixed = TRUE))
    expect_true(grepl("20 alleles", choices, fixed = TRUE))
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

# --- Asking before computing, on a collection too big to keep up ------------

test_that("a small database computes without being asked", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 7,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    # No button at all: the figures follow the controls, as they always have.
    expect_null(output$compute_ui)
    expect_true(grepl("stat-box", links(output$cluster_summary), fixed = TRUE))
  })
})

test_that("a large database waits to be asked, and a saved definition does not", {
  # `auto_max = 1` puts the 12-isolate fixture over the cut.
  db <- fixture()
  testServer(panel(db, auto_max = 1L), {
    session$setInputs(
      cluster_threshold = 7,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)

    # Nothing is stored at 7, so nothing is computed: the tiles keep their
    # place without a figure, so neither card changes height.
    summary <- links(output$cluster_summary)
    expect_true(grepl("No clusters computed yet", summary, fixed = TRUE))
    expect_identical(lengths(regmatches(summary, gregexpr("\u2013", summary))), 5L)
    expect_true(grepl("compute_clusters", links(output$compute_ui), fixed = TRUE))

    session$setInputs(compute_clusters = 1)
    settle(session)
    expect_false(grepl("\u2013", links(output$cluster_summary), fixed = TRUE))

    # A saved definition's figures are read off its run row, so the size of
    # the database never comes into it.
    session$setInputs(definition = "20")
    settle(session)
    summary <- links(output$cluster_summary)
    expect_true(grepl("stat-box", summary, fixed = TRUE))
    expect_false(grepl("No clusters computed yet", summary, fixed = TRUE))
  })
})

test_that("the variable name is on the badge line and nothing repeats it", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 20,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    summary <- links(output$cluster_summary)
    expect_true(grepl("cluster_t20", summary, fixed = TRUE))
    # The sentence that used to sit under the tiles saying the same thing.
    expect_false(grepl("Saved as the variable", summary, fixed = TRUE))
    expect_false(grepl("Not saved:", summary, fixed = TRUE))
  })
})

test_that("the picker marks the default and lines its separators up", {
  # Saved straight through `save_clusters()`, so nothing is pinned and the
  # default falls back to the first saved definition - the case a database
  # written by an earlier release is in.
  db <- fixture()
  mounted <- reactiveVal(0L)
  testServer(panel(db, mounted), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)

    sent <- recorder(session)
    mounted(1L)
    settle(session)

    choices <- as.character(sent()[["definition"]]$options)
    # Exactly one definition is the default, and it is named as such.
    expect_equal(lengths(regmatches(choices, gregexpr("default", choices))), 1L)
    expect_true(grepl("5 alleles", choices, fixed = TRUE))
    # The one-digit distance is padded to the width of the two-digit one with
    # a figure space, so both separators stand in the same column.
    expect_true(grepl("5 alleles\u2007 -", choices, fixed = TRUE))
    expect_true(grepl("20 alleles -", choices, fixed = TRUE))
  })
})

test_that("the panel opens on the default definition, once per database", {
  db <- fixture()
  mounted <- reactiveVal(0L)
  testServer(panel(db, mounted), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)

    sent <- recorder(session)
    mounted(1L)
    settle(session)

    # The default definition is selected and its values are in the controls,
    # rather than an empty "New definition ..." form the user has to leave.
    expect_identical(sent()[["definition"]]$value, "5")
    expect_identical(as.integer(sent()[["cluster_threshold"]]$value), 5L)
    # Shown, not edited: a saved definition arrives locked.
    expect_true(grepl("cancel_edit|edit_definition", links(output$definition_edit)))

    # And it decides only the opening state: picking "New definition ..."
    # afterwards stands, which it could not if an empty selection simply
    # resolved to the default.
    session$setInputs(definition = "__new__")
    settle(session)
    expect_true(grepl("Default: cluster_t5", links(output$distance_source), fixed = TRUE))
    # The widget shows the pick already, so it is not sent back to it.
    expect_identical(sent()[["definition"]]$value, "5")
  })
})

test_that("a panel that was never mounted selects nothing", {
  # The opening selection ends in update*Input(), and the panels are inserted
  # with nav_insert after this module's first flush - so it has to wait, or
  # it addresses controls the page does not hold yet and is dropped unheard.
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    sent <- recorder(session)
    settle(session)
    expect_null(sent()[["definition"]])
  })
})

test_that("the picker starts on nothing, so binding it is not a pick", {
  # A browser reports the widget's starting value after the server has chosen
  # the default definition. Starting on "__new__" made that report undo it.
  ui <- paste(as.character(database_clusters$ui("cg")), collapse = "")
  expect_true(grepl("\"autoSelectFirstOption\":false", ui, fixed = TRUE))
  expect_false(grepl("\"selectedValue\":\"__new__\"", ui, fixed = TRUE))

  db <- fixture()
  mounted <- reactiveVal(0L)
  testServer(panel(db, mounted), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    sent <- recorder(session)
    mounted(1L)
    session$setInputs(definition = "")
    settle(session)
    expect_identical(sent()[["definition"]]$value, "5")
    expect_true(grepl("Current default", links(output$distance_source), fixed = TRUE))
  })
})

test_that("the label history follows the distance and exports it", {
  ui <- paste(as.character(database_clusters$ui("cg")), collapse = "")
  expect_true(
    regexpr("cg-definition_state", ui, fixed = TRUE) <
      regexpr("cg-cg_history", ui, fixed = TRUE)
  )
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    log <- utils::read.csv(output$export_history)
    expect_identical(names(log), c("When", "Event", "Subject", "Detail"))
    expect_true("defined" %in% log$Event)
    expect_true("cluster_t5" %in% log$Subject)

    # Nothing is saved here, so nothing has happened here.
    session$setInputs(cluster_threshold = 7)
    settle(session)
    expect_true(grepl("message-table", links(output$cg_history), fixed = TRUE))
  })
})

test_that("Make Default pins the definition picked, not the distance typed", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 20,
      cluster_gate = 0,
      cluster_na = "ignore_na",
      definition = "20"
    )
    settle(session)
    session$setInputs(edit_definition = 1L, cluster_threshold = 7)
    settle(session)
    session$setInputs(set_local_distance = 1L)
    settle(session)
    expect_true(grepl("Current default", links(output$distance_source), fixed = TRUE))
  })
})

test_that("the retire warning is a banner, and is said in only one card", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      # The saved definition is at gate 0, so this is a redefinition.
      cluster_gate = 90,
      cluster_na = "ignore_na",
      definition = "5"
    )
    settle(session)

    beside_button <- links(output$definition_state)
    expect_true(grepl("alert-warning", beside_button, fixed = TRUE))
    expect_true(grepl("Nothing is written until you do", beside_button, fixed = TRUE))

    # The summary card used to carry the same sentence, which read as two
    # different problems rather than one.
    expect_false(grepl("retires", links(output$cluster_summary), fixed = TRUE))
  })
})

test_that("the default line says which of the four states the panel is in", {
  db <- fixture()
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)

    # Definitions exist and none is picked: the line names the default rather
    # than offering to pin a distance that is not a definition.
    line <- links(output$distance_source)
    expect_true(grepl("Default: cluster_t5", line, fixed = TRUE))
    expect_false(grepl("set_local_distance", line, fixed = TRUE))
    # The sentence that used to appear under every definition.
    expect_false(grepl("No distance is published", line, fixed = TRUE))

    # The default definition, picked: a statement, no link.
    session$setInputs(definition = "5")
    settle(session)
    line <- links(output$distance_source)
    expect_true(grepl("Current default", line, fixed = TRUE))
    expect_false(grepl("set_local_distance", line, fixed = TRUE))

    # Another saved definition: the one way to change the default.
    session$setInputs(definition = "20")
    settle(session)
    expect_true(grepl(
      "set_local_distance",
      links(output$distance_source),
      fixed = TRUE
    ))
  })
})

test_that("a database with nothing saved is told where its distance comes from", {
  db <- fixture(thresholds = integer(0))
  testServer(panel(db), {
    session$setInputs(
      cluster_threshold = 10,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    settle(session)
    # The mock scheme publishes a Complex Type Distance, so the line names
    # that as where the opening distance comes from - and says plainly that
    # no definition stands behind it yet.
    line <- links(output$distance_source)
    expect_true(grepl("No definition is saved yet", line, fixed = TRUE))
    expect_true(grepl("published with the scheme", line, fixed = TRUE))
    expect_false(grepl("set_local_distance", line, fixed = TRUE))
  })
})

test_that("the retire warning renders after the buttons, never above them", {
  # Position is the point of the slot: above the pair it changed height as
  # the distance was typed and walked both buttons down the card.
  ui <- as.character(database_clusters$ui("cg"))
  body <- paste(ui, collapse = "")
  expect_true(grepl("cg-definition_state", body, fixed = TRUE))
  expect_true(
    regexpr("cg-save_clusters", body, fixed = TRUE) <
      regexpr("cg-definition_state", body, fixed = TRUE)
  )
  # The default line is under the picker, above the distance.
  expect_true(
    regexpr("cg-distance_source", body, fixed = TRUE) <
      regexpr("cg-cluster_threshold", body, fixed = TRUE)
  )
})

test_that("Update waits for Change settings, or for isolates that changed", {
  db <- fixture()
  mounted <- reactiveVal(0L)
  testServer(panel(db, mounted), {
    # shinyjs has no browser here, so the last state it sent is what counts.
    enabled <- NULL
    root <- .subset2(session, "parent")
    original <- root$sendCustomMessage
    root$sendCustomMessage <- function(type, message) {
      if (grepl("save_clusters", paste(unlist(message), collapse = " "), fixed = TRUE)) {
        enabled <<- isTRUE(as.logical(message$condition))
      }
      original(type, message)
    }
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    mounted(1L)
    settle(session)
    expect_false(enabled)

    session$setInputs(edit_definition = 1L)
    settle(session)
    expect_true(enabled)
    session$setInputs(cancel_edit = 1L)
    settle(session)
    expect_false(enabled)

    # A new definition is there to be saved.
    session$setInputs(definition = "__new__", cluster_threshold = 7)
    settle(session)
    expect_true(enabled)
  })

  # The run saw other isolates than the database holds now.
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "UPDATE phylotrace_cluster_runs SET isolates_digest = 'other'")
  DBI::dbDisconnect(con)
  again <- reactiveVal(0L)
  testServer(panel(db, again), {
    enabled <- NULL
    root <- .subset2(session, "parent")
    original <- root$sendCustomMessage
    root$sendCustomMessage <- function(type, message) {
      if (grepl("save_clusters", paste(unlist(message), collapse = " "), fixed = TRUE)) {
        enabled <<- isTRUE(as.logical(message$condition))
      }
      original(type, message)
    }
    session$setInputs(
      cluster_threshold = 5,
      cluster_gate = 0,
      cluster_na = "ignore_na"
    )
    again(1L)
    settle(session)
    expect_true(enabled)
  })
})
