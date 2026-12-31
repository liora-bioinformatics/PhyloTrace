# app/logic/logging.R
#
# Central application logging sink.
# Manages session log file creation, structured event logging to file and console,
# and typing module log file generation. Dated logs (session, typing run, scheme
# download) older than LOG_RETENTION_DAYS are removed when the app starts.

box::use(
  app / logic / paths[app_local_share_path],
)

#' Directory path for application log files.
#' @export
logdir <- file.path(app_local_share_path, "logs")

if (!dir.exists(logdir)) {
  dir.create(logdir, recursive = TRUE)
}

# Environment container for active session log state
.state <- new.env(parent = emptyenv())
.state$file <- NULL

# Write formatted entry to active log file (if initialized) and console
write_line <- function(line) {
  f <- .state$file
  if (!is.null(f)) {
    tryCatch(
      cat(line, "\n", sep = "", file = f, append = TRUE),
      # expected: logging never fails the work it reports on; the console still gets the line
      error = function(e) NULL
    )
  }
  message(line)
}

#' Log Application Event
#'
#' Writes a timestamped log entry formatted as `<time> | <tag> | <event>[ | <detail>]`
#' to the active log file and system console.
#'
#' @param tag Category identifier for grouping events (e.g., "DB", "TYPING").
#' @param event Short description of the event.
#' @param detail Optional detailed string or metadata payload.
#' @export
log_event <- function(tag, event, detail = NULL) {
  write_line(paste0(
    format(Sys.time(), digits = 3L),
    " | ",
    tag,
    " | ",
    event,
    if (!is.null(detail)) paste0(" | ", detail)
  ))
}

#' Error Handler That Logs the Error and Returns a Default
#'
#' For `tryCatch(..., error = or_log("Reading X", NULL))`: the caller goes on
#' with `default`, and the log says why. A handler that returns a default
#' without logging needs an `# expected:` comment on the line above saying why
#' that is no failure; `quiet_error_linter` in .lintr checks this. A write is
#' not to be caught here: its error belongs to [guard_db()] or the caller.
#'
#' Shiny's silent errors (`req()`, `validate()`) are control flow and are not
#' logged.
#'
#' @param what What was being done, e.g. `"Reading the scheme overview"`.
#' @param default Value returned in place of the failed expression's.
#' @return A function of one condition.
#' @export
or_log <- function(what, default = NULL) {
  function(e) {
    if (!inherits(e, "shiny.silent.error")) {
      log_event("WARN", paste(what, "failed"), conditionMessage(e))
    }
    default
  }
}

#' Initialize Session Log File
#'
#' Opens a new timestamped log file in `logdir` for a loaded database,
#' writes header metadata, and sets it as the target sink for future events.
#'
#' @param db_path File path of the loaded SQLite database.
#' @return Invisible character path to the initialized log file.
#' @export
start_session_log <- function(db_path) {
  db <- if (length(db_path) == 1 && !is.na(db_path) && nzchar(db_path)) {
    db_path
  } else {
    "(none)"
  }
  path <- file.path(logdir, format(Sys.time(), "session_%Y%m%d_%H%M%S.log"))
  header <- c(
    "# PhyloTrace session log",
    paste("# database :", db),
    paste("# opened   :", format(Sys.time(), digits = 3L)),
    strrep("-", 72)
  )
  # expected: as in write_line()
  tryCatch(writeLines(header, path), error = function(e) NULL)
  .state$file <- path
  log_event("DB", "Database loaded", db)
  invisible(path)
}

#' Active Session Log File
#'
#' @return Path of the log opened by [start_session_log()], or NULL before one.
#' @export
session_log_file <- function() .state$file

#' Write to an Existing Session Log
#'
#' For a background R process doing work for the session (the integrity
#' check), so its steps land in the same log as the session's own.
#'
#' @param path Path from [session_log_file()], or NULL for the console only.
#' @export
use_session_log <- function(path) {
  .state$file <- path
  invisible(path)
}

#' Generate Path for Typing Run Process Log
#'
#' Creates a unique timestamped file path in `logdir` to capture stdout/stderr
#' streams from typing pipeline execution.
#'
#' @return Absolute file path string for typing log output.
#' @export
typing_log_file <- function() {
  tempfile(
    pattern = format(Sys.time(), "typing_%Y%m%d_%H%M%S_"),
    tmpdir = logdir,
    fileext = ".log"
  )
}

#' Days a dated log (session, typing run, scheme download) is kept.
#' @export
LOG_RETENTION_DAYS <- 30

#' Remove Old Dated Logs
#'
#' Deletes `session_*`, `typing_*` and `scheme_download_*` logs last written
#' more than `days` days ago. Every other file, such as the output of the last
#' launch, is left alone.
#'
#' @param dir Log directory.
#' @param days Age limit in days.
#' @return Invisible character vector of the removed files.
#' @export
prune_logs <- function(dir = logdir, days = LOG_RETENTION_DAYS) {
  files <- list.files(
    dir,
    pattern = "^(session|typing|scheme_download)_.*[.]log$",
    full.names = TRUE
  )
  old <- files[file.mtime(files) < Sys.time() - days * 86400]
  unlink(old)
  invisible(old)
}

# expected: a log that cannot be removed must not keep the app from starting
tryCatch(prune_logs(), error = function(e) NULL)
