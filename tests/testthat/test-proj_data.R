box::use(
  testthat[expect_false, expect_identical, expect_true, test_that],
  withr[local_envvar, local_tempdir],
)
box::use(
  app / logic / proj_data[ensure_proj_data],
)

fake_prefix <- function(env = parent.frame()) {
  prefix <- local_tempdir(.local_envir = env)
  dir.create(file.path(prefix, "lib", "R"), recursive = TRUE)
  dir.create(file.path(prefix, "share", "proj"), recursive = TRUE)
  normalizePath(prefix)
}

test_that("PROJ_DATA is filled in from the running R's prefix", {
  local_envvar(PROJ_DATA = NA, PROJ_LIB = NA)
  prefix <- fake_prefix()
  home <- file.path(prefix, "lib", "R")
  # No database there: nothing to point at.
  expect_false(ensure_proj_data(home))
  expect_identical(Sys.getenv("PROJ_DATA"), "")

  file.create(file.path(prefix, "share", "proj", "proj.db"))
  expect_true(ensure_proj_data(home))
  expect_identical(Sys.getenv("PROJ_DATA"), file.path(prefix, "share", "proj"))
})

test_that("a PROJ location already set is left alone", {
  prefix <- fake_prefix()
  file.create(file.path(prefix, "share", "proj", "proj.db"))
  local_envvar(PROJ_DATA = NA, PROJ_LIB = "/elsewhere")
  expect_false(ensure_proj_data(file.path(prefix, "lib", "R")))
  expect_identical(Sys.getenv("PROJ_DATA"), "")
})
