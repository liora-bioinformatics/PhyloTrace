# app/logic/session_restart.R
#
# Returning to the start screen replaces the Shiny session with a new one rather
# than resetting the old one, so the next database opens in a session that has
# never seen another. This module owns that hand-over and the R-process state
# that has to be cleared between the two sessions.
#
# Why a new session rather than a reset signal: the module servers live for the
# whole session, and each holds state of its own - reactiveVals, cached
# reactive values, registered DT data, observers. A reset that is only as
# complete as every module's handler is never quite complete. Worse, the
# browser keeps the last value of every output and draws it again the moment
# an element with the same id is bound (shiny.js `bindOutput()`), so a rebuilt
# panel showed the previous database's tables until the server caught up. A
# page reload discards both sides at once and leaves nothing to forget.
#
# What it cannot discard is the R process itself, which serves every session.
# Anything a module keeps at box-module level (a top-level environment, an
# option, a file in tempdir()) survives the restart; database-derived state of
# that kind is cleared in purge_process_state().

box::use(
  later[later],
  shiny[isolate, onStop, stopApp, withReactiveDomain],
  shinyjs[runjs],
)
box::use(
  app / logic / mst_plot[clear_layout_cache],
)

# How long the server waits, once the last session has ended, for a page to
# connect before concluding the window was closed and stopping the app. A
# restart reloads the page; a page whose connection dropped (the machine slept,
# PB-86) reloads itself (app/js/reconnect.js). Counted in awake seconds: see
# wait_for_session(). The desktop launcher sets a longer wait through
# PHYLOTRACE_RESTART_TIMEOUT: it stops R itself when its window closes, so there
# the countdown is only a backstop, and a machine that dozes off again while
# waking must not run it out.
RESTART_TIMEOUT_S <- 30

restart_timeout <- function() {
  set <- suppressWarnings(as.numeric(Sys.getenv("PHYLOTRACE_RESTART_TIMEOUT")))
  if (is.na(set) || set <= 0) RESTART_TIMEOUT_S else set
}

.state <- new.env(parent = emptyenv())
.state$active <- 0L
# Bumped whenever the last session ends, so a countdown left over from an
# earlier end gives way to the newest one.
.state$epoch <- 0L
# TRUE once the app this session belongs to has stopped. R can outlive it: a
# console starts the next app in the same process.
.state$stopped <- FALSE
.state$notice <- NULL
.state$tab <- NULL
# The database the app has open and the tab it shows, kept for a session that
# ends without the user closing the database (PB-88): see remember_open_db().
.state$open_db <- NULL
.state$open_tab <- NULL
# How often that database was handed on without having finished loading.
.state$reopens <- 0L
MAX_REOPENS <- 5L

#' Run Something on a Later Tick, if the Session Still Exists
#'
#' `later()` for work that belongs to a session. The connection can drop before
#' the tick comes (a machine that dozes off again while waking); the session's
#' reactives are destroyed by then, and an error in a `later()` callback stops
#' the whole app, not just that session.
#'
#' @param session The Shiny session the work belongs to.
#' @param fun Function without arguments, run isolated in that session.
#' @param delay Seconds to wait.
#' @return Called for its side effect.
#' @export
later_in_session <- function(session, fun, delay = 0) {
  later(
    function() {
      if (!session$isClosed()) {
        withReactiveDomain(session, isolate(fun()))
      }
    },
    delay = delay
  )
  invisible(NULL)
}

#' Restart the Shiny Session
#'
#' Reloads the page. The new session starts on the landing page with every
#' module in its initial state; `notice`, if given, is shown there as a modal
#' (the old session's own modals and notifications go with the page).
#'
#' The colour theme survives through sessionStorage, which the restore script
#' in [theme_restore_script()] reads back before the new page paints.
#'
#' @param notice A `modalDialog()` to show in the new session, or NULL.
#' @param tab Character value of the navbar tab the new session opens on, or
#'   NULL for the landing page.
#' @return Called for its side effect.
#' @export
restart_session <- function(notice = NULL, tab = NULL) {
  .state$notice <- notice
  .state$tab <- tab
  # Every deliberate way off a database ends here (closing it, a failed load,
  # the file vanishing, leaving a damaged one), so it is never reopened against
  # the user's will.
  forget_open_db()
  runjs(
    "try {
       sessionStorage.setItem(
         'phylotrace-theme',
         document.documentElement.dataset.bsTheme || 'light'
       );
     } catch (e) {}
     location.reload();"
  )
  invisible(NULL)
}

#' Register a Session
#'
#' Called once at the start of every session.
#'
#' @param on_app_stop Function registering a callback for when the app stops.
#' @return The notice a restart left for this session, or NULL.
#' @export
begin_session <- function(on_app_stop = function(f) onStop(f, session = NULL)) {
  .state$active <- .state$active + 1L
  .state$stopped <- FALSE
  on_app_stop(function() .state$stopped <- TRUE)
  notice <- .state$notice
  .state$notice <- NULL
  notice
}

#' Take the Tab a Restart Asked For
#'
#' Called once at the start of a session, after `begin_session()`.
#'
#' @return The navbar tab value the restart named, or NULL; cleared on read.
#' @export
take_start_tab <- function() {
  tab <- .state$tab
  .state$tab <- NULL
  tab
}

#' Remember the Open Database
#'
#' Called when a database has finished loading. A session can end without the
#' user closing the database - standby drops the page's connection (PB-86) -
#' and the page then reloads into a new session. The path kept here lets that
#' session open the same database again (PB-88). Closing the database on
#' purpose always goes through [restart_session()], which forgets it.
#'
#' @param path Path of the loaded database.
#' @return Called for its side effect.
#' @export
remember_open_db <- function(path) {
  .state$open_db <- path
  .state$open_tab <- NULL
  .state$reopens <- 0L
  invisible(NULL)
}

#' Remember the Tab Shown With the Open Database
#'
#' A plain copy of the navbar selection, kept so a reopened database comes back
#' on the same tab; reactives cannot be read once the session has ended.
#'
#' @param tab Character value of the selected navbar tab.
#' @return Called for its side effect.
#' @export
remember_open_tab <- function(tab) {
  .state$open_tab <- tab
  invisible(NULL)
}

forget_open_db <- function() {
  .state$open_db <- NULL
  .state$open_tab <- NULL
  .state$reopens <- 0L
}

#' Give Back a Database That Was Not Reopened
#'
#' For a session that ends before it has loaded what [take_open_db()] gave it:
#' the next one tries again. Only a few times in a row, as the load itself may
#' be what ends the session.
#'
#' @param open What `take_open_db()` returned.
#' @return Called for its side effect.
#' @export
return_open_db <- function(open) {
  tries <- .state$reopens + 1L
  if (is.null(.state$open_db) && tries < MAX_REOPENS) {
    .state$open_db <- open$path
    .state$open_tab <- open$tab
    .state$reopens <- tries
  }
  invisible(NULL)
}

#' Take the Database a Dropped Session Had Open
#'
#' Called once at the start of a session, after `begin_session()`. Hands the
#' database over only to a session that is the only one live: a second window
#' opened next to the first must not open it as well. A file that is no longer
#' there is not handed over.
#'
#' @return `list(path, tab)`, or NULL; cleared on read.
#' @export
take_open_db <- function() {
  if (.state$active > 1L || is.null(.state$open_db)) {
    return(NULL)
  }
  open <- list(path = .state$open_db, tab = .state$open_tab)
  tries <- .state$reopens
  forget_open_db()
  .state$reopens <- tries
  if (!file.exists(open$path)) {
    return(NULL)
  }
  open
}

#' Deregister a Session
#'
#' Called from `session$onSessionEnded()`. When the last session ends the app
#' keeps running for `restart_timeout()` seconds and stops only if no page connects in
#' that time. A restart reloads the page, and a page whose connection dropped
#' while the machine slept reloads itself on waking (PB-86); both open a new
#' session within the grace period. A closed window never does. Counting live
#' sessions keeps this correct whichever order the old session's end and the
#' new session's start arrive in.
#'
#' @param stop Function stopping the app.
#' @param schedule Function with the signature of `later::later()`.
#' @return Called for its side effect.
#' @export
end_session <- function(stop = stopApp, schedule = later) {
  .state$active <- max(.state$active - 1L, 0L)
  if (.state$active > 0L) {
    return(invisible(NULL))
  }
  .state$epoch <- .state$epoch + 1L
  # The callbacks are built at module level rather than inside the session: a
  # closure from the session would keep the old session reachable through its
  # enclosing environment, and the collection would free nothing.
  schedule(purge_process_state, delay = 0)
  if (.state$stopped) {
    return(invisible(NULL))
  }
  wait_for_session(restart_timeout(), .state$epoch, stop, schedule)
  invisible(NULL)
}

# Counts the grace period down in one-second steps rather than one long timer.
# Over a standby a timer that fell due fires the moment the machine wakes,
# before the page has noticed its dropped connection and reloaded; a chain of
# short steps loses at most one step to the sleep.
wait_for_session <- function(remaining, epoch, stop, schedule) {
  schedule(
    function() {
      # Nor once the app has stopped by other means: `stop()` would then end
      # whichever app the same R process has started since.
      if (.state$active > 0L || .state$epoch != epoch || .state$stopped) {
        return(invisible(NULL))
      }
      if (remaining <= 1) {
        stop()
      } else {
        wait_for_session(remaining - 1, epoch, stop, schedule)
      }
    },
    delay = 1
  )
}

#' Clear R-Process State Between Two Sessions
#'
#' Empties the process-level caches that hold database-derived data, then runs
#' a full garbage collection so the old session's memory goes back to the OS
#' instead of sitting in R's heap.
#'
#' Caches of static, database-independent data (species metadata, the world
#' map, the fork probe) are left alone; reloading those would only cost time.
#'
#' @return Called for its side effect.
#' @export
purge_process_state <- function() {
  clear_layout_cache()
  gc(full = TRUE)
  invisible(NULL)
}

#' Restore the Colour Theme Across a Restart
#'
#' Runs as the page loads, before the first paint, so a session restarted from
#' dark mode does not flash light. The stored value is consumed, so it carries
#' over this one reload only.
#'
#' @return The script source.
#' @export
theme_restore_script <- function() {
  "(function () {
     try {
       var theme = sessionStorage.getItem('phylotrace-theme');
       if (theme) {
         document.documentElement.dataset.bsTheme = theme;
         sessionStorage.removeItem('phylotrace-theme');
       }
     } catch (e) {}
   })();"
}
