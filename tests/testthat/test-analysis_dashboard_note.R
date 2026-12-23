box::use(
  shiny[isolate, reactive, testServer],
  testthat[expect_identical, expect_match, expect_null, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_store,
  app / view / analysis_dashboard / note,
)

fixture <- function(dir) {
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local())
  # A database from before notes existed reads as having none.
  expect_identical(nrow(analysis_store$list_notes(path, 1L)), 0L)
  analysis_store$ensure_schema(path)
  list(
    path = path,
    id = analysis_store$add_analysis(path, "Analysis 1"),
    other = analysis_store$add_analysis(path, "Analysis 2")
  )
}

test_that("a note is added, edited and deleted from the dialog", {
  dir <- local_tempdir()
  fx <- fixture(dir)
  kept <- analysis_store$upsert_note(fx$path, fx$id, NULL, "Kept", "x")

  testServer(
    note$server,
    args = list(analysis_id = fx$id, db_path = reactive(fx$path)),
    {
      session$setInputs(add = 1, title = " Outbreak: ward 3 ", body = "**ü** 'q'")
      session$setInputs(save = 1)
      got <- notes()
      expect_identical(got$title, c("Kept", "Outbreak: ward 3"))
      expect_identical(got$body[2], "**ü** 'q'")

      session$setInputs(open = got$id[2], title = "", body = "new")
      expect_identical(editing(), got$id[2])
      session$setInputs(save = 2)
      expect_identical(notes()$title, c("Kept", "Note"))
      expect_identical(notes()$body, c("x", "new"))

      session$setInputs(open = got$id[2], delete = 1, confirm_delete = 1)
      expect_identical(notes()$id, kept)

      # Neither an empty note nor one that is gone does anything.
      session$setInputs(add = 2, title = " ", body = "\n")
      session$setInputs(save = 3, open = 999L)
      expect_identical(notes()$id, kept)
      expect_null(editing())
    }
  )
})

test_that("deleting an Analysis removes its notes only", {
  dir <- local_tempdir()
  fx <- fixture(dir)
  analysis_store$upsert_note(fx$path, fx$id, NULL, "a", "")
  analysis_store$upsert_note(fx$path, fx$other, NULL, "b", "")
  analysis_store$delete_analysis(fx$path, fx$id)
  expect_identical(nrow(analysis_store$list_notes(fx$path, fx$id)), 0L)
  expect_identical(analysis_store$list_notes(fx$path, fx$other)$title, "b")
})

test_that("cards escape the title and carry the note's id", {
  notes <- data.frame(id = 7L, title = "<i>t</i>", body = "**b**", modified = "now")
  out <- paste(as.character(note$cards("n", notes)[[1]]), collapse = "")
  expect_match(out, "&lt;i&gt;t&lt;/i&gt;", fixed = TRUE)
  expect_match(out, "n-open&#39;, 7,", fixed = TRUE)
  expect_true(grepl("<strong>b</strong>", out, fixed = TRUE))
})
