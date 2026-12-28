box::use(
  testthat[expect_identical, expect_length, expect_match, expect_null, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_data[
    data_changes,
    describe_changes,
    parse_record,
    plot_changes,
    read_state,
    record_data,
  ],
  app / logic / database_functions[remove_isolates],
)

sql <- function(path, ...) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, ...)
}

fixture <- function(dir) {
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  path
}

test_that("an untouched database shows no change", {
  path <- fixture(local_tempdir())
  rec <- parse_record(record_data(read_state(path), c("A", "B")))
  expect_identical(rec$isolates, c("A", "B"))
  expect_null(data_changes(rec, read_state(path)))
})

test_that("each kind of change is found for the isolates it concerns", {
  path <- fixture(local_tempdir())
  rec <- parse_record(record_data(read_state(path), c("A", "B")))

  sql(path, "UPDATE metadata SET sample_collection_date = '1999-01-01' WHERE isolate = 'B'")
  ch <- data_changes(rec, read_state(path))
  expect_identical(ch$fields, list(sample_collection_date = "B"))
  expect_length(ch$alleles, 0)

  # Typed again: same alleles, new rows.
  sql(path, "INSERT INTO mlst (souche, gene, seqid)
               SELECT 'A', gene, seqid FROM mlst WHERE souche = 'A'")
  expect_identical(data_changes(rec, read_state(path))$alleles, "A")

  remove_isolates(path, "B")
  ch <- data_changes(rec, read_state(path))
  expect_identical(ch$removed, "B")
  expect_length(ch$fields, 0)
  expect_match(describe_changes(ch), "1 isolate removed", all = FALSE)
})

test_that("changes to other isolates and new variables are none of the plot's", {
  path <- fixture(local_tempdir())
  rec <- parse_record(record_data(read_state(path), "A"))
  sql(path, "UPDATE metadata SET sample_collection_date = 'x' WHERE isolate = 'B'")
  sql(path, "ALTER TABLE metadata ADD COLUMN extra TEXT DEFAULT 'v'")
  expect_null(data_changes(rec, read_state(path)))
})

test_that("a deleted variable counts as a change", {
  path <- fixture(local_tempdir())
  rec <- parse_record(record_data(read_state(path), c("A", "B")))
  sql(path, "ALTER TABLE metadata DROP COLUMN sample_collection_date")
  expect_identical(
    names(data_changes(rec, read_state(path))$fields),
    "sample_collection_date"
  )
})

test_that("the record names no value", {
  path <- fixture(local_tempdir())
  sql(path, "UPDATE metadata SET sample_collection_date = 'SECRETVALUE'")
  json <- record_data(read_state(path), c("A", "B"))
  expect_true(!grepl("SECRETVALUE", json, fixed = TRUE))
})

test_that("plots without a record are compared by their isolates alone", {
  old <- list(
    data_json = NA_character_,
    inputs_json = '{"selection":null,"selection_resolved":["A","B"]}'
  )
  never <- function() stop("must not be read")
  expect_length(plot_changes(old, c("B", "A"), never), 0)
  expect_identical(
    plot_changes(old, c("A", "C"), never),
    c("1 isolate added", "1 isolate no longer selected")
  )
  expect_length(plot_changes(list(data_json = NA, inputs_json = "junk"), "A"), 0)
})

test_that("a plot narrowed by hand is judged against its own selection", {
  narrowed <- list(
    data_json = NA_character_,
    inputs_json = '{"selection":["A","B"],"selection_resolved":["A","B"]}'
  )
  never <- function() stop("must not be read")
  # A new isolate C belongs to the Analysis but never to this plot (PB-122).
  expect_length(plot_changes(narrowed, c("A", "B", "C"), never), 0)
  # A fixed Analysis keeps the old reading.
  expect_identical(
    plot_changes(narrowed, c("A", "B", "C"), never, fixed_selection = TRUE),
    "1 isolate added"
  )
  # An isolate the plot does show, gone from the database, still counts.
  expect_identical(
    plot_changes(narrowed, c("A", "C"), never),
    "1 isolate no longer selected"
  )
  # A plot of everything still reports new isolates.
  all_of <- list(
    data_json = NA_character_,
    inputs_json = '{"selection":null,"selection_resolved":["A","B"]}'
  )
  expect_identical(plot_changes(all_of, c("A", "B", "C"), never), "1 isolate added")
})

test_that("a damaged record is treated as none", {
  expect_null(parse_record("{"))
  expect_null(parse_record("[1]"))
  expect_null(parse_record('{"version":2}'))
  expect_null(parse_record(NA_character_))
})
