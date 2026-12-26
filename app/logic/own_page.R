# app/logic/own_page.R
#
# Which connections main.R opens a session for: only those of the page this app
# served itself.

box::use(
  rlang[`%||%`],
  shiny[isolate, parseQueryString],
)

# This computer, as a browser names it, with or without a port.
LOCAL_HOST <- "(127\\.0\\.0\\.1|localhost|\\[::1\\])(:[0-9]+)?"

#' Does a Connection Come From the App's Own Page?
#'
#' The page and the address it asked for must both be local. A launcher that
#' sets `PHYLOTRACE_TOKEN` and opens the app with `?token=<value>` also has the
#' token required, for as long as the app runs: a page that reloads after
#' standby keeps its address, and with it the token.
#'
#' @param request The session's request: `HTTP_HOST` and `HTTP_ORIGIN`.
#' @param search The query string of the page's address.
#' @param token The token to require, `""` for none.
#' @return `TRUE` or `FALSE`.
#' @export
is_own_page <- function(request, search = "", token = Sys.getenv("PHYLOTRACE_TOKEN")) {
  matches <- function(x, pattern) {
    is.character(x) && length(x) == 1L && grepl(paste0("^", pattern, "$"), x)
  }
  matches(request$HTTP_HOST, LOCAL_HOST) &&
    matches(request$HTTP_ORIGIN, paste0("https?://", LOCAL_HOST)) &&
    (!nzchar(token) || identical(parseQueryString(search)$token, token))
}

#' Does a Session Belong to the App's Own Page?
#'
#' @param session Shiny session.
#' @return `TRUE` or `FALSE`, see [is_own_page()].
#' @export
from_own_page <- function(session) {
  is_own_page(session$request, isolate(session$clientData$url_search) %||% "")
}
