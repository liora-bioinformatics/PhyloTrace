# Run the test files in parallel, each in its own R process and with its own
# time limit, so one hanging test cannot block the run (PHYL-166).
#
#   Rscript dev/run_tests.R                 every file
#   Rscript dev/run_tests.R main db_        files whose name matches any of these
#
# TEST_JOBS sets how many run at once, TEST_TIMEOUT the seconds each may take.
# Exits with status 1 when a file fails, errors or runs out of time.

patterns <- commandArgs(trailingOnly = TRUE)
jobs <- as.integer(Sys.getenv("TEST_JOBS", max(1L, parallel::detectCores() - 1L)))
timeout <- as.numeric(Sys.getenv("TEST_TIMEOUT", "600"))

files <- list.files("tests/testthat", pattern = "^test-.*\\.R$", full.names = TRUE)
if (length(patterns)) {
  files <- files[grepl(paste(patterns, collapse = "|"), basename(files))]
}
if (!length(files)) {
  stop("No test file matches. Run this from the repository root.")
}
# The largest files take longest: starting them first keeps the run short.
queue <- files[order(-file.size(files))]

runner <- tempfile(fileext = ".R")
writeLines(
  c(
    # Set again here: a profile may point box at another checkout.
    "options(box.path = getwd(), testthat.progress.max_fails = Inf)",
    "testthat::test_file(",
    "  commandArgs(trailingOnly = TRUE)[[1]],",
    "  reporter = testthat::CheckReporter$new(),",
    "  stop_on_failure = TRUE",
    ")"
  ),
  runner
)
rscript <- file.path(R.home("bin"), "Rscript")

running <- list()
failed <- character(0)
while (length(queue) || length(running)) {
  while (length(queue) && length(running) < jobs) {
    file <- queue[[1]]
    queue <- queue[-1]
    log <- tempfile(fileext = ".log")
    process <- processx::process$new(
      rscript,
      c("--no-init-file", runner, file),
      stdout = log,
      stderr = "2>&1",
      cleanup_tree = TRUE
    )
    running[[file]] <- list(process = process, log = log, started = Sys.time())
  }

  Sys.sleep(0.2)
  for (file in names(running)) {
    job <- running[[file]]
    seconds <- as.numeric(difftime(Sys.time(), job$started, units = "secs"))
    timed_out <- job$process$is_alive() && seconds > timeout
    if (job$process$is_alive() && !timed_out) {
      next
    }
    if (timed_out) {
      job$process$kill_tree()
    }
    ok <- !timed_out && identical(job$process$get_exit_status(), 0L)
    cat(sprintf(
      "%-8s %5.0f s  %s\n",
      if (ok) "ok" else if (timed_out) "TIMEOUT" else "FAILED",
      seconds,
      basename(file)
    ))
    if (!ok) {
      failed <- c(failed, basename(file))
      cat(readLines(job$log, warn = FALSE), sep = "\n")
      cat("\n")
    }
    running[[file]] <- NULL
  }
}

cat(sprintf("\n%d of %d test files passed.\n", length(files) - length(failed), length(files)))
if (length(failed)) {
  cat("Not passed:", paste(sort(failed), collapse = ", "), "\n")
  quit(status = 1L)
}
