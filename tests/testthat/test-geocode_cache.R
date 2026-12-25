box::use(
  testthat[expect_equal, expect_false, expect_identical, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_store,
  app / logic / geocode_cache,
)

test_that("places round-trip through the database and a repeat replaces", {
  db <- file.path(local_tempdir(), "t.db")
  build_db(db, default_local(), metadata = meta_df(c("A", "B")))
  expect_identical(nrow(geocode_cache$read_geocodes(db)), 0L)

  geocode_cache$write_geocodes(db, data.frame(
    place = c("Berlin, Germany", "Nowhere"),
    latitude = c(52.52, NA),
    longitude = c(13.4, NA)
  ))
  got <- geocode_cache$read_geocodes(db)
  expect_identical(got$place, "Berlin, Germany")

  geocode_cache$write_geocodes(db, data.frame(
    place = "Berlin, Germany", latitude = 52.5, longitude = 13.3
  ))
  got <- geocode_cache$read_geocodes(db)
  expect_identical(nrow(got), 1L)
  expect_equal(got$latitude, 52.5)

  expect_true(geocode_cache$clear_geocodes(db))
  expect_identical(nrow(geocode_cache$read_geocodes(db)), 0L)
})

test_that("no database means an empty cache and no writes", {
  expect_identical(nrow(geocode_cache$read_geocodes(NULL)), 0L)
  expect_false(geocode_cache$write_geocodes(
    NULL, data.frame(place = "x", latitude = 1, longitude = 2)
  ))
  expect_false(geocode_cache$clear_geocodes(file.path(tempdir(), "missing.db")))
})

test_that("consent to online lookups is kept per database and can be revoked", {
  dir <- local_tempdir()
  db <- file.path(dir, "a.db")
  other <- file.path(dir, "b.db")
  build_db(db, default_local(), metadata = meta_df(c("A", "B")))
  build_db(other, default_local(), metadata = meta_df(c("A", "B")))
  expect_false(geocode_cache$read_geocode_consent(db))
  # Without the id the app gives a database when it loads it, there is no
  # telling it from another one: nothing is remembered.
  expect_false(geocode_cache$write_geocode_consent(db, TRUE))
  analysis_store$ensure_schema(db)
  analysis_store$ensure_schema(other)

  expect_true(geocode_cache$write_geocode_consent(db, TRUE))
  expect_true(geocode_cache$read_geocode_consent(db))
  expect_false(geocode_cache$read_geocode_consent(other))

  expect_true(geocode_cache$write_geocode_consent(db, FALSE))
  expect_false(geocode_cache$read_geocode_consent(db))
})

test_that("without a database there is no consent to keep", {
  expect_false(geocode_cache$read_geocode_consent(NULL))
  expect_false(geocode_cache$write_geocode_consent(NULL, TRUE))
  expect_false(geocode_cache$write_geocode_consent(file.path(tempdir(), "missing.db"), TRUE))
})
