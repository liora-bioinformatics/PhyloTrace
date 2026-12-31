# app/logic/ui_hold.R
#
# Server side of the UI hold (app/js/busy-shield.js): the whole page blocked,
# with a wait cursor, while a heavy operation runs. Controls marked
# `.pt-shield-passthrough` (Terminate) stay live.
#
# Two ways in:
#
# * `hold_on_click()` marks a button so the browser takes out the hold itself,
#   synchronously on the click. Use it for a click whose handler runs seconds of
#   work before it sends anything back: a hold sent from that handler would only
#   reach the browser once the work is done. The handler must then call
#   `release_ui()` on every exit, most simply with
#   `on.exit(release_ui(key), add = TRUE)` as its first line. A lost release is
#   bounded by `max_ms`.
# * `hold_ui()` / `release_ui()` / `with_ui_hold()` hold from the server, for an
#   operation that starts after the server has already answered (a phase driven
#   by later() or invalidateLater()).
#
# The rule for every handler: the gesture shield (busy-shield.js) only lasts
# until R goes idle. A handler that returns before its work is done (it hands
# off to the browser, to later() or to a background process) must hold under
# its own key until that work ends. `hold_until()` makes that one line: it
# holds now and returns the release for the completion callback to call.
#
# Every operation uses its own key. Holds are counted per key in the browser, so
# one operation's release cannot end another's hold.

box::use(
  htmltools[tagAppendAttributes],
  shiny[getDefaultReactiveDomain],
)

#' Failsafe for a click-armed hold, in ms. A click hold only covers the gap
#' between the click and the handler's first response, so it is short: if the
#' release is lost (the handler errored before its on.exit was registered, the
#' session is reconnecting) the UI frees itself within seconds.
#' @export
CLICK_HOLD_MS <- 20000L

#' Mark a button so a click on it holds the UI at once, under `key`.
#'
#' @param tag The button tag (e.g. from `actionButton()`, also when wrapped in
#'   `shinyjs::disabled()`).
#' @param key The hold's key; the click's handler releases it with
#'   `release_ui(key)`.
#' @param max_ms Failsafe for the hold, in ms.
#' @export
hold_on_click <- function(tag, key, max_ms = CLICK_HOLD_MS) {
  tagAppendAttributes(
    tag,
    `data-pt-hold` = key,
    `data-pt-hold-max` = as.integer(max_ms)
  )
}

send_hold <- function(session, key, hold, max_ms = NULL) {
  if (is.null(session)) {
    return(invisible(NULL))
  }
  msg <- list(key = key, hold = hold)
  if (!is.null(max_ms)) msg$max <- as.integer(max_ms)
  session$sendCustomMessage("pt-shield-hold", msg)
  invisible(NULL)
}

#' Hold the UI under `key` from the server. With `max_ms = NULL` the browser's
#' default failsafe (ten minutes) applies.
#' @export
hold_ui <- function(key, max_ms = NULL, session = getDefaultReactiveDomain()) {
  send_hold(session, key, TRUE, max_ms)
}

#' Release the hold under `key`. Releasing a key that is not held does nothing.
#' @export
release_ui <- function(key, session = getDefaultReactiveDomain()) {
  send_hold(session, key, FALSE)
}

#' Evaluate `expr` with the UI held under `key`; the hold ends however `expr`
#' ends (value, error, interrupt).
#' @export
with_ui_hold <- function(
  key,
  expr,
  max_ms = NULL,
  session = getDefaultReactiveDomain()
) {
  hold_ui(key, max_ms, session)
  on.exit(release_ui(key, session), add = TRUE)
  expr
}

#' Hold the UI under `key` and return a function that releases it. For work
#' that finishes after the handler has returned: call the result from the
#' completion callback. The session is captured here, so the release also works
#' from a later() callback, which has no default reactive domain.
#' @export
hold_until <- function(
  key,
  max_ms = NULL,
  session = getDefaultReactiveDomain()
) {
  hold_ui(key, max_ms, session)
  function() release_ui(key, session)
}

#' Hold the UI under `key` until the current flush is over: every observer and
#' output it invalidated has run, or failed. For work done by reactives the
#' handler only triggers. An output must not do the release itself: one that
#' failed early the last time may not depend on what changed, and never re-runs.
#' @export
hold_until_flushed <- function(key, session = getDefaultReactiveDomain()) {
  session$onFlushed(hold_until(key, session = session), once = TRUE)
}
