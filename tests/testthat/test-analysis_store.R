box::use(
  testthat[expect_equal, expect_error, expect_false, expect_identical, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_store,
  app / logic / database_functions[remove_isolates],
  app / logic / db_export[export_analysis, export_database],
)

sql <- function(path, ...) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, ...)
}

fixture <- function(dir) {
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  analysis_store$ensure_schema(path)
  aid <- analysis_store$add_analysis(path, "Outbreak", isolate_universe = '["A","B"]')
  list(
    path = path,
    aid = aid,
    pid = analysis_store$upsert_plot(
      path, aid, NULL, "Tree 1", "Tree", '{"selection_resolved":["A"]}', "img", '{"version":1}'
    ),
    nid = analysis_store$upsert_note(path, aid, NULL, "Methods", "text")
  )
}

test_that("every change is in the history and moves the modification date", {
  fx <- fixture(local_tempdir())
  sql(fx$path, "UPDATE phylotrace_analyses SET modified = 'old'")
  analysis_store$rename_plot(fx$path, fx$pid, "Tree 2")
  expect_true(analysis_store$get_analysis(fx$path, fx$aid)$modified != "old")
  analysis_store$delete_note(fx$path, fx$nid)
  expect_identical(
    analysis_store$analysis_history(fx$path, fx$aid)$event,
    c(
      "Note 'Methods' deleted",
      "Plot 'Tree 1' renamed to 'Tree 2'",
      "Note 'Methods' added",
      "Plot 'Tree 1' saved",
      "Created"
    )
  )
})

test_that("a finalized Analysis refuses every change until it is reopened", {
  fx <- fixture(local_tempdir())
  s <- analysis_store
  s$finalize_analysis(fx$path, fx$aid, "M. Curie")
  writes <- list(
    function() s$update_analysis_settings(fx$path, fx$aid, "x"),
    function() s$delete_analysis(fx$path, fx$aid),
    function() s$upsert_plot(fx$path, fx$aid, NULL, "x", "Tree", "{}", NA_character_),
    function() s$upsert_plot(fx$path, fx$aid, fx$pid, "x", "Tree", "{}", NA_character_),
    function() s$duplicate_plot(fx$path, fx$pid),
    function() s$rename_plot(fx$path, fx$pid, "x"),
    function() s$delete_plot(fx$path, fx$pid),
    function() s$upsert_note(fx$path, fx$aid, NULL, "x", "x"),
    function() s$upsert_note(fx$path, fx$aid, fx$nid, "x", "x"),
    function() s$delete_note(fx$path, fx$nid),
    function() s$duplicate_note(fx$path, fx$nid),
    function() s$rename_note(fx$path, fx$nid, "x"),
    function() s$finalize_analysis(fx$path, fx$aid, "x")
  )
  for (w in writes) expect_error(w(), "finalized")
  expect_true(s$seal_intact(fx$path, fx$aid))

  s$reopen_analysis(fx$path, fx$aid)
  s$rename_plot(fx$path, fx$pid, "x")
  expect_identical(s$get_plot(fx$path, fx$pid)$name, "x")
  expect_identical(
    s$analysis_history(fx$path, fx$aid)$event[2:3],
    c("Reopened", "Finalized by M. Curie")
  )
})

test_that("an edit past the app breaks the seal", {
  for (edit in c(
    "UPDATE phylotrace_notes SET body = 'other'",
    "UPDATE phylotrace_plots SET thumb_b64 = 'other'",
    "DELETE FROM phylotrace_plots",
    "UPDATE phylotrace_analyses SET finalized_by = 'other'"
  )) {
    fx <- fixture(local_tempdir())
    analysis_store$finalize_analysis(fx$path, fx$aid, "me")
    sql(fx$path, edit)
    expect_false(analysis_store$seal_intact(fx$path, fx$aid))
  }
})

test_that("a stored figure is copied, sealed and preferred to the preview", {
  fx <- fixture(local_tempdir())
  s <- analysis_store
  png <- "iVBORw0KGgoFIGURE"
  thumb <- "iVBORw0KGgoTHUMB"
  save <- function(figure) {
    s$upsert_plot(fx$path, fx$aid, fx$pid, "T", "Tree", "{}", thumb, figure_b64 = figure)
  }
  # The fixture's "img" is no image.
  expect_identical(s$get_figure(fx$path, fx$pid), NULL)
  save(NULL)
  expect_identical(s$get_figure(fx$path, fx$pid), list(b64 = thumb, preview = TRUE))
  save(png)
  copy <- s$duplicate_plot(fx$path, fx$pid)
  expect_identical(s$get_figure(fx$path, copy), list(b64 = png, preview = FALSE))
  expect_identical(s$plot_images(fx$path, fx$aid)$figure, c(TRUE, TRUE))

  s$finalize_analysis(fx$path, fx$aid, "me")
  expect_true(s$seal_intact(fx$path, fx$aid))
  sql(fx$path, "UPDATE phylotrace_plots SET figure_b64 = 'other'")
  expect_false(s$seal_intact(fx$path, fx$aid))
})

test_that("a figure is dropped once an older PhyloTrace overwrote its plot", {
  fx <- fixture(local_tempdir())
  s <- analysis_store
  figure <- paste0("iVBORw0KGgo", "figure")
  s$upsert_plot(fx$path, fx$aid, fx$pid, "T", "Tree", "{}", "iVBORw0KGgoOLD", figure_b64 = figure)
  expect_identical(s$get_figure(fx$path, fx$pid)$b64, figure)
  # Which knows neither of the figure's columns.
  sql(fx$path, "UPDATE phylotrace_plots SET thumb_b64 = 'iVBORw0KGgoNEW'")
  expect_identical(
    s$get_figure(fx$path, fx$pid),
    list(b64 = "iVBORw0KGgoNEW", preview = TRUE)
  )
  expect_identical(s$plot_images(fx$path, fx$aid)$figure, FALSE)
})

test_that("storing figures leaves the seal of an older Analysis intact", {
  fx <- fixture(local_tempdir())
  s <- analysis_store
  sql(fx$path, "ALTER TABLE phylotrace_plots DROP COLUMN figure_b64")
  row <- s$get_plot(fx$path, fx$pid)
  # The checksum as it was computed before the column existed.
  sql(fx$path, "UPDATE phylotrace_analyses SET finalized = 'f', finalized_by = 'me'")
  con <- DBI::dbConnect(RSQLite::SQLite(), fx$path)
  part <- function(q) {
    x <- as.character(unlist(DBI::dbGetQuery(con, q), use.names = FALSE))
    paste0(nchar(x, "bytes"), ":", x, collapse = "|")
  }
  seal <- as.character(openssl::sha256(paste(
    part("SELECT name, description, isolate_selection, created, finalized,
                 finalized_by FROM phylotrace_analyses"),
    part("SELECT name, plot_type, inputs_json, thumb_b64, created, modified,
                 data_json FROM phylotrace_plots"),
    part("SELECT title, body, created, modified FROM phylotrace_notes"),
    sep = "#"
  )))
  DBI::dbDisconnect(con)
  sql(fx$path, "UPDATE phylotrace_analyses SET seal = ?", params = list(seal))

  expect_true(s$seal_intact(fx$path, fx$aid))
  expect_identical(s$plot_images(fx$path, fx$aid)$figure, FALSE)
  s$ensure_schema(fx$path)
  expect_true(s$seal_intact(fx$path, fx$aid))
})

test_that("a database from before records and locking still works", {
  dir <- local_tempdir()
  path <- file.path(dir, "old.db")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  sql(path, "CREATE TABLE phylotrace_analyses (id INTEGER PRIMARY KEY AUTOINCREMENT,
               name TEXT NOT NULL, created TEXT NOT NULL, modified TEXT NOT NULL)")
  sql(path, "CREATE TABLE phylotrace_plots (id INTEGER PRIMARY KEY AUTOINCREMENT,
               analysis_id INTEGER NOT NULL, name TEXT NOT NULL, plot_type TEXT NOT NULL,
               inputs_json TEXT, thumb_b64 TEXT, created TEXT NOT NULL, modified TEXT NOT NULL)")
  sql(path, "INSERT INTO phylotrace_analyses VALUES (1, 'Old', 'c', 'm')")
  sql(path, "INSERT INTO phylotrace_plots VALUES (1, 1, 'P', 'Tree', '{}', NULL, 'c', 'm')")
  analysis_store$ensure_schema(path)
  expect_true(is.na(analysis_store$get_plot(path, 1)$data_json))
  expect_equal(nrow(analysis_store$analysis_history(path, 1)), 0)
  analysis_store$finalize_analysis(path, 1, "me")
  expect_true(analysis_store$seal_intact(path, 1))
})

test_that("an exported Analysis arrives whole, sealed, and with nobody else's data", {
  dir <- local_tempdir()
  fx <- fixture(dir)
  other <- analysis_store$add_analysis(fx$path, "Private")
  analysis_store$upsert_note(fx$path, other, NULL, "PRIVATENOTE", "PRIVATENOTE")
  analysis_store$finalize_analysis(fx$path, fx$aid, "me")

  dest <- file.path(dir, "out.db")
  export_analysis(fx$path, dest, fx$aid, "A")

  expect_identical(analysis_store$list_analyses(dest)$name, "Outbreak")
  expect_identical(analysis_store$list_notes(dest, fx$aid)$title, "Methods")
  expect_true(analysis_store$seal_intact(dest, fx$aid))
  expect_equal(nrow(analysis_store$analysis_history(dest, fx$aid)), 4)
  expect_identical(analysis_store$get_analysis(dest, fx$aid)$isolate_universe, '["A"]')
  bytes <- readBin(dest, "raw", file.size(dest))
  expect_equal(length(grepRaw("PRIVATENOTE", bytes)), 0)

  plain <- file.path(dir, "plain.db")
  export_database(fx$path, plain, "A")
  expect_equal(nrow(analysis_store$list_analyses(plain)), 0)
})

test_that("deleted text does not stay readable in the file", {
  fx <- fixture(local_tempdir())
  has <- function(x) {
    length(grepRaw(x, readBin(fx$path, "raw", file.size(fx$path)))) > 0
  }
  nid <- analysis_store$upsert_note(fx$path, fx$aid, NULL, "n", "SECRETNOTE")
  expect_true(has("SECRETNOTE"))
  analysis_store$delete_note(fx$path, nid)
  expect_false(has("SECRETNOTE"))
})

test_that("a crafted notes table can neither crash nor freeze the app", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  analysis_store$ensure_schema(path)
  sql(path, "DROP TABLE phylotrace_notes")
  sql(path, "CREATE TABLE phylotrace_notes (id, analysis_id, title, body, created, modified)")
  sql(path, "INSERT INTO phylotrace_notes VALUES
    (7, 1, 'a', 'x', 'c', CAST(x'ff41' AS TEXT)),
    (7, 1, NULL, NULL, NULL, NULL),
    ('1);alert(1)', 1, x'ff', x'ff', 1, 2),
    (1099511627776, 1, 'b', printf('%.*c', 300000, 'y'), 'c', 'm')")
  notes <- analysis_store$list_notes(path, 1)
  expect_identical(notes$id, 1:4)
  expect_true(all(validUTF8(unlist(notes[c("title", "body", "created", "modified")]))))
  expect_identical(notes$cut, c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(nchar(notes$body[4]), analysis_store$NOTE_MAX_CHARS)

  sql(path, "INSERT INTO phylotrace_analyses (name, created, modified)
               VALUES (CAST(x'ff41' AS TEXT), 'c', 'm')")
  expect_true(all(validUTF8(analysis_store$list_analyses(path)$name)))
})

test_that("a note beyond the limit is refused, not cut", {
  fx <- fixture(local_tempdir())
  expect_error(
    analysis_store$upsert_note(fx$path, fx$aid, NULL, "n", strrep("x", 100001)),
    "too long"
  )
})

test_that("names are cut to their limit, copies stay apart", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local())
  long <- strrep("x", 200)
  max <- analysis_store$NAME_MAX_CHARS
  a <- analysis_store$add_analysis(path, long)
  analysis_store$upsert_note(path, a, NULL, long, "")
  p <- analysis_store$upsert_plot(path, a, NULL, long, "MST", "{}", NA)
  analysis_store$duplicate_plot(path, p)
  analysis_store$duplicate_plot(path, p)
  plots <- analysis_store$list_plots(path, a)$name
  expect_identical(nchar(analysis_store$get_analysis(path, a)$name), max)
  expect_identical(nchar(analysis_store$list_notes(path, a)$title), max)
  expect_identical(nchar(plots[1]), max)
  expect_true(all(nchar(plots) <= max))
  expect_identical(anyDuplicated(plots), 0L)
})
