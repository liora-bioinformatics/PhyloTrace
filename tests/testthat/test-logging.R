box::use(
  testthat[expect_identical, expect_match, expect_null, expect_silent, test_that],
  withr[local_envvar, local_tempdir],
)
box::use(
  app / logic / logging,
)

test_that("or_log logs the error and returns the default", {
  lines <- character(0)
  out <- withCallingHandlers(
    tryCatch(stop("disk full"), error = logging$or_log("Reading the sites", 0L)),
    message = function(m) {
      lines <<- c(lines, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(out, 0L)
  expect_match(paste(lines, collapse = ""), "WARN.*Reading the sites failed.*disk full")
})

test_that("or_log stays quiet about shiny::req()", {
  expect_silent(
    out <- tryCatch(shiny::req(FALSE), error = logging$or_log("Reading the sites"))
  )
  expect_null(out)
})
