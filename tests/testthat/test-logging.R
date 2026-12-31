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

test_that("old dated logs are removed, recent and other files kept", {
  dir <- local_tempdir()
  old <- c("session_1.log", "typing_1_ab.log", "scheme_download_1_cd.log")
  kept <- c("session_new.log", "last_session.log", "notes.txt")
  file.create(file.path(dir, c(old, kept)))
  Sys.setFileTime(file.path(dir, c(old, kept[-1])), Sys.time() - 40 * 86400)

  removed <- logging$prune_logs(dir, days = 30)

  expect_identical(sort(basename(removed)), sort(old))
  expect_identical(sort(list.files(dir)), sort(kept))
})
