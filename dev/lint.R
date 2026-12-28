# Lint the app, several files at a time (PHYL-166).
#
#   Rscript dev/lint.R                 everything
#   Rscript dev/lint.R app/main.R      only these files
#
# TEST_JOBS sets how many run at once. Exits with status 1 when anything is found.

files <- commandArgs(trailingOnly = TRUE)
if (!length(files)) {
  files <- list.files("app", pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
}
files <- files[order(-file.size(files))]
jobs <- as.integer(Sys.getenv("TEST_JOBS", max(1L, parallel::detectCores() - 1L)))

cluster <- parallel::makeCluster(min(jobs, length(files)))
root <- getwd()
invisible(parallel::clusterCall(cluster, function(dir) {
  setwd(dir)
  options(box.path = dir)
}, root))
found <- parallel::parLapplyLB(cluster, files, function(file) {
  as.data.frame(lintr::lint(file))
}, chunk.size = 1L)
parallel::stopCluster(cluster)

found <- do.call(rbind, found)
if (NROW(found)) {
  cat(sprintf(
    "%s:%d:%d: [%s] %s\n",
    found$filename, found$line_number, found$column_number, found$linter, found$message
  ), sep = "")
}
cat(sprintf("%d finding(s) in %d file(s)\n", NROW(found), length(files)))
quit(status = as.integer(NROW(found) > 0L))
