# app/logic/dialog_memory.R
#
# Remembers, across app restarts, the folder each file dialog was last used
# in, so that it reopens there. Kept per dialog (assemblies and databases
# usually live in different places) in a small JSON file in the user's config
# folder, which survives app updates. Every read is defensive: a missing or
# corrupt file, an entry from another OS or a folder that is gone never
# raises, it only yields nothing to recall.

box::use(
  jsonlite[fromJSON, toJSON],
  processx[process],
  tools[R_user_dir],
  utils[tail],
)

box::use(
  app / logic / file_browser,
  app / logic / logging[or_log],
)

# Seconds a remembered folder may take to answer before it is given up on
# (a disconnected network share or a hanging mount).
PROBE_TIMEOUT <- 1.5

# Walk-up steps at most from a remembered folder to an existing parent.
MAX_WALK_UP <- 32L

# Dialogs remembered at most.
MAX_ENTRIES <- 100L

FILE_NAME <- "file-dialogs.json"

#' Folder Holding the Remembered Locations
#'
#' @description The R option `phylotrace.config_dir` or the environment
#'   variable `PHYLOTRACE_CONFIG_DIR`, else the per-user config folder
#'   (`tools::R_user_dir("PhyloTrace", "config")`: `~/.config/R/PhyloTrace` on
#'   Linux, `%APPDATA%/R/config/R/PhyloTrace` on Windows).
#'
#' @return Character path, or `NA` when locations are not remembered: on a
#'   shared server (dialogs confined by `PHYLOTRACE_FILE_ROOT`) all users share
#'   one OS account, and one user's folders must not show up for another.
#' @export
config_dir <- function() {
  dir <- getOption("phylotrace.config_dir", Sys.getenv("PHYLOTRACE_CONFIG_DIR"))
  if (is.character(dir) && length(dir) == 1L && !is.na(dir) && nzchar(dir)) {
    return(dir)
  }
  if (!is.na(file_browser$file_root())) {
    return(NA_character_)
  }
  R_user_dir("PhyloTrace", "config")
}

# The platform a path was written on. Paths do not carry over between them:
# `C:/...` means nothing on Linux, and `/home/...` on Windows names a folder
# on the current drive.
platform <- function() {
  if (file_browser$on_windows()) {
    "windows"
  } else if (file_browser$on_wsl()) {
    "wsl"
  } else {
    "unix"
  }
}

# Whether a path has the shape of an absolute path on this platform.
plausible_path <- function(path) {
  if (file_browser$on_windows()) {
    grepl("^([A-Za-z]:/|//[^/]+/[^/]+)", path)
  } else {
    startsWith(path, "/")
  }
}

store_path <- function() {
  dir <- config_dir()
  if (is.na(dir)) NA_character_ else file.path(dir, FILE_NAME)
}

# All remembered entries, a list keyed by dialog; empty on any problem.
read_store <- function() {
  path <- store_path()
  if (is.na(path) || !file.exists(path)) {
    return(list())
  }
  data <- tryCatch(
    fromJSON(path, simplifyVector = FALSE),
    error = or_log("Reading the remembered folders"),
    warning = function(w) NULL
  )
  dirs <- if (is.list(data)) data$dirs
  if (is.list(dirs) && (!length(dirs) || !is.null(names(dirs)))) dirs else list()
}

#' Write a JSON File in the Config Folder
#'
#' @description Written next to the target and renamed over it, so an app
#'   closed mid-write never leaves a half-written file behind.
#'
#' @param data List to store.
#' @param path Character file path; its folder is created when missing.
#'
#' @return `TRUE` when stored, `FALSE` on any failure (read-only config folder,
#'   full disk).
#' @export
write_config <- function(data, path) {
  tryCatch(
    {
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      tmp <- tempfile(basename(path), tmpdir = dirname(path))
      writeLines(toJSON(data, auto_unbox = TRUE, pretty = TRUE), tmp)
      if (!file.rename(tmp, path)) {
        unlink(tmp)
        stop("rename failed")
      }
      TRUE
    },
    error = or_log("Writing a settings file", FALSE),
    warning = function(w) FALSE
  )
}

#' Remember a Dialog's Folder
#'
#' @param key Character dialog key (its module id).
#' @param dir Character folder path.
#'
#' @return Invisible `TRUE` when stored; failures (read-only config folder,
#'   full disk) are swallowed, since remembering is a convenience.
#' @export
remember <- function(key, dir) {
  path <- store_path()
  ok <- !is.na(path) && is.character(key) && length(key) == 1L && nzchar(key) &&
    is.character(dir) && length(dir) == 1L && !is.na(dir) && nzchar(dir)
  if (!ok) {
    return(invisible(FALSE))
  }
  dirs <- read_store()
  # The entry used last goes to the end; the oldest are dropped beyond
  # MAX_ENTRIES, so dialogs with generated ids cannot grow the file.
  dirs[[key]] <- NULL
  dirs[[key]] <- list(path = dir, platform = platform())
  invisible(write_config(list(version = 1L, dirs = tail(dirs, MAX_ENTRIES)), path))
}

#' The Remembered Folder of a Dialog, as Stored
#'
#' @param key Character dialog key.
#'
#' @return Character path, or `NA` when nothing usable is stored: no entry, a
#'   malformed one, or one written on another platform.
#' @export
stored <- function(key) {
  entry <- read_store()[[key]]
  path <- if (is.list(entry)) entry$path
  ok <- is.character(path) && length(path) == 1L && !is.na(path) && nzchar(path) &&
    identical(entry$platform, platform()) && validUTF8(path) && plausible_path(path)
  if (ok) path else NA_character_
}

#' Does a Folder Exist, Without Hanging?
#'
#' @description `dir.exists()` on a disconnected network share or a hanging
#'   mount waits for a network timeout, and R, which serves the whole app,
#'   would freeze meanwhile. A Windows drive letter the background drive probe
#'   did not find is taken as gone straight away; the system drive is checked
#'   directly; anything else is checked by a child process that is given up on
#'   after `timeout` seconds.
#'
#' @param path Character absolute path.
#' @param timeout Numeric seconds.
#'
#' @return `TRUE` or `FALSE`, or `NA` when the check did not finish in time.
#' @export
probe_dir <- function(path, timeout = PROBE_TIMEOUT) {
  if (file_browser$on_windows()) {
    if (grepl("^[A-Za-z]:", path)) {
      drive <- toupper(substr(path, 1L, 1L))
      if (identical(drive, toupper(substr(Sys.getenv("SystemDrive", "C:"), 1L, 1L)))) {
        return(dir.exists(path))
      }
      if (!paste0(drive, ":/") %in% file_browser$known_drives()) {
        return(FALSE)
      }
    }
    cmd <- file.path(R.home("bin"), "Rscript.exe")
    args <- c("--vanilla", "-e", "q(status = if (dir.exists(commandArgs(TRUE))) 0 else 1)", path)
  } else {
    cmd <- "test"
    args <- c("-d", path)
  }
  proc <- tryCatch(
    process$new(
      cmd,
      args,
      stdout = NULL,
      stderr = NULL,
      cleanup = TRUE,
      windows_hide_window = TRUE
    ),
    # expected: no process to ask; the folder is checked directly
    error = function(e) NULL
  )
  if (is.null(proc)) {
    return(dir.exists(path))
  }
  proc$wait(timeout * 1000)
  if (proc$is_alive()) {
    # A process stuck on a dead mount may not even die; it is left behind.
    # expected: a process stuck on a dead mount cannot be killed
    tryCatch(proc$kill(), error = function(e) NULL)
    return(NA)
  }
  identical(proc$get_exit_status(), 0L)
}

#' The Nearest Usable Folder
#'
#' @description A folder that was deleted or renamed gives way to its nearest
#'   existing parent, and so does one that cannot be listed (permission
#'   denied). A folder that cannot be reached in time (see [probe_dir()]) or
#'   lies outside the dialogs' root gives nothing, as does a parent that is
#'   only the file system root, which says nothing about where the user works.
#'
#' @param path Character path, or `NA`.
#' @param probe Function telling whether a folder exists (see [probe_dir()]).
#'
#' @return The folder as [file_browser$normalize_dir()] gives it, or `NA`.
#' @export
nearest_dir <- function(path, probe = probe_dir) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(NA_character_)
  }
  # A stored folder outside the root is ignored, not walked up towards it.
  if (!file_browser$within_root(path)) {
    return(NA_character_)
  }
  for (i in seq_len(MAX_WALK_UP)) {
    exists <- probe(path)
    if (is.na(exists)) {
      return(NA_character_)
    }
    if (isTRUE(exists)) {
      if (i > 1L && identical(dirname(path), path)) {
        return(NA_character_)
      }
      dir <- file_browser$normalize_dir(path)
      if (!is.na(dir) && file.access(dir, 4L) == 0L) {
        return(dir)
      }
    }
    # Gone or not listable: try the folder above.
    parent <- dirname(path)
    if (identical(parent, path) || identical(parent, ".")) {
      return(NA_character_)
    }
    path <- parent
  }
  NA_character_
}

#' The Folder to Reopen a Dialog In
#'
#' @param key Character dialog key.
#'
#' @return The remembered folder or its nearest existing parent, or `NA`.
#' @export
recall <- function(key) {
  tryCatch(nearest_dir(stored(key)), error = or_log("Finding the remembered folder", NA_character_))
}
