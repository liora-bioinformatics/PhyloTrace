# app/logic/paths.R
#
# Global system path definitions and state initialization.
# Resolves application configuration directories and loads persistent application state.

box::use(
  fs[path_home],
  jsonlite[fromJSON, write_json],
)

#' Base directory path for local application data storage
#' (`~/.local/share/phylotrace`, unless `PHYLOTRACE_DATA` names another folder).
#' @export
app_local_share_path <- Sys.getenv(
  "PHYLOTRACE_DATA",
  file.path(path_home(), ".local", "share", "phylotrace")
)

if (!dir.exists(file.path(app_local_share_path))) {
  dir.create(file.path(app_local_share_path), recursive = TRUE)
}

# Check for state.json in the local share directory and load JSON content if present.
#
# Read while the modules load, so an error here ends the start before anything
# can report it - and the desktop launcher shows no terminal, so the app would
# simply not come up (PB-107). A file left empty or cut off by a crash, a full
# disk or an interrupted write therefore falls back to the defaults. The note
# goes through warning() rather than log_event(): app/logic/logging.R is built
# on this module, so importing it here would be a cycle.
check_status_available <- function(local_share) {
  state_file <- file.path(local_share, "state.json")
  if (!file.exists(state_file)) {
    return(NULL)
  }

  tryCatch(
    fromJSON(state_file),
    error = function(e) {
      warning(
        "state.json could not be read (", conditionMessage(e),
        "); starting with the defaults.",
        call. = FALSE
      )
      NULL
    }
  )
}

#' Write the Application State
#'
#' Through a temporary file in the same directory, renamed into place, so a
#' crash or a full disk leaves the state.json that was there rather than a
#' cut-off one the next start cannot read (PB-107).
#'
#' @param state The state to store, as a list.
#' @param local_share Directory holding state.json.
#' @return Invisibly `TRUE`; raises an error when the file could not be written.
#' @export
write_state <- function(state, local_share = app_local_share_path) {
  target <- file.path(local_share, "state.json")
  tmp <- paste0(target, ".tmp")
  write_json(state, tmp, pretty = TRUE, auto_unbox = TRUE)
  if (!file.rename(tmp, target)) {
    unlink(tmp)
    stop("state.json could not be replaced.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Active application state object loaded from state.json, or NULL if uninitialized.
#' @export
stat_json <- check_status_available(app_local_share_path)
