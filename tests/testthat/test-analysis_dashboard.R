box::use(
  shiny[isolate, reactive, testServer],
  testthat[expect_false, expect_identical, expect_match, expect_null, test_that],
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

test_that("menu entries escape the names in the database", {
  path <- fixture(local_tempdir())
  testServer(analysis_dashboard$server, args = list(db_path = reactive(path)), {
    analysis_store$add_analysis(path, "<img src=x onerror=a()>")
    sync_db()
    session$flushReact()
    html <- as.character(output$menu$html)
    expect_false(grepl("<img", html, fixed = TRUE))
    expect_match(html, "&lt;img src=x", fixed = TRUE)
  })
})
