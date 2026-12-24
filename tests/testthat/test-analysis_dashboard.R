box::use(
  shiny[isolate, reactive, testServer],
  testthat[expect_false, expect_identical, expect_match, expect_null, expect_setequal, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_store,
  app / view / analysis_dashboard,
)

fixture <- function(dir) {
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  path
}

test_that("an Analysis is created, edited and left alone from the menu", {
  path <- fixture(local_tempdir())
  testServer(analysis_dashboard$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    names_now <- function() analysis_store$list_analyses(path)$name
    # Opening a database makes a first one.
    expect_identical(names_now(), "Analysis 1")

    session$setInputs(pick = "add")
    expect_identical(request_show(), 1L)
    expect_identical(setup()$name, "Analysis 2")
    wiz_checked("B")
    session$setInputs(wiz_name = strrep("x", 200), wiz_desc = "d", wiz_confirm = 1)
    # Pressed twice before the page has followed: still one Analysis.
    session$setInputs(wiz_confirm = 2)
    expect_null(setup())
    expect_identical(nchar(names_now()), c(10L, analysis_store$NAME_MAX_CHARS))
    expect_identical(shown_view(), "2")
    row <- analysis_store$get_analysis(path, 2L)
    expect_identical(row$isolate_selection, '["B"]')

    # Prefilled when edited, and unchanged by leaving through the menu.
    handle_edit_settings(2L)
    expect_identical(setup()$id, 2L)
    expect_identical(wiz_checked(), "B")
    session$setInputs(wiz_name = "Other", pick = "all")
    expect_null(setup())
    expect_identical(shown_view(), "all")
    expect_false("Other" %in% names_now())

    # "Add Analysis" during an edit starts a new one, with nothing ticked.
    handle_edit_settings(2L)
    session$setInputs(pick = "add")
    session$flushReact()
    expect_null(setup()$id)
    expect_identical(setup()$name, "Analysis 3")
    expect_identical(wiz_checked(), character(0))
  })
})

test_that("ticks outlast the time filter, which does not outlast its setup", {
  path <- fixture(local_tempdir())
  testServer(analysis_dashboard$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    session$setInputs(pick = "add", wiz_table_rows_selected = 1:2)
    expect_identical(wiz_checked(), c("A", "B"))
    session$setInputs(wiz_date_field = "sample_collection_date")
    # On its own span, whatever the date fields still hold.
    expect_identical(wiz_filtered()$isolate, c("A", "B"))
    day <- as.Date("2024-01-02")
    session$setInputs(wiz_date_range = c(day, day))
    expect_identical(wiz_filtered()$isolate, "B")
    # The narrowed table only reports the row it shows.
    session$setInputs(wiz_table_rows_selected = 1L)
    expect_setequal(wiz_checked(), c("A", "B"))

    session$setInputs(wiz_cancel = 1)
    session$setInputs(pick = "add")
    expect_identical(wiz_filtered()$isolate, c("A", "B"))
    expect_identical(selected_from_table(), c("A", "B"))
    expect_identical(wiz_checked(), character(0))
  })
})

test_that("a deleted Analysis gives way to all of them", {
  path <- fixture(local_tempdir())
  testServer(analysis_dashboard$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    session$setInputs(pick = "1")
    expect_identical(shown_view(), "1")
    analysis_store$delete_analysis(path, 1L)
    sync_db()
    session$flushReact()
    # sync_db() makes a new first one, under an id of its own.
    expect_identical(shown_view(), "all")
  })
})

test_that("the menu lists the ten latest changed Analyses", {
  path <- fixture(local_tempdir())
  testServer(analysis_dashboard$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    entries <- function() {
      m <- regmatches(
        output$menu$html,
        gregexpr('data-entry="[0-9]+"', output$menu$html)
      )[[1]]
      as.integer(gsub("[^0-9]", "", m))
    }
    for (i in 2:10) analysis_store$add_analysis(path, paste("Analysis", i))
    sync_db()
    session$flushReact()
    expect_identical(entries(), 1:10)
    expect_false(grepl("All Analyses (", output$menu$html, fixed = TRUE))

    for (i in 11:12) analysis_store$add_analysis(path, paste("Analysis", i))
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    DBI::dbExecute(con, "UPDATE phylotrace_analyses SET modified = '2020-01-01'")
    DBI::dbExecute(
      con,
      "UPDATE phylotrace_analyses SET modified = '2021-01-01' WHERE id = 1"
    )
    DBI::dbDisconnect(con)
    sync_db()
    session$flushReact()
    expect_identical(entries(), c(1L, 4:12))
    expect_match(output$menu$html, "All Analyses (12)", fixed = TRUE)
  })
})

test_that("menu entries escape the names in the database", {
  path <- fixture(local_tempdir())
  testServer(analysis_dashboard$server, args = list(db_path = reactive(path)), {
    analysis_store$add_analysis(path, "<img src=x onerror=a()>")
    sync_db()
    session$flushReact()
    html <- as.character(output$menu$html)
    # Bootstrap's `active` in there would leave Shiny without an open tab.
    expect_false(grepl("active", html, fixed = TRUE))
    expect_match(html, "ad-current", fixed = TRUE)
    expect_false(grepl("<img", html, fixed = TRUE))
    expect_match(html, "&lt;img src=x", fixed = TRUE)
  })
})
