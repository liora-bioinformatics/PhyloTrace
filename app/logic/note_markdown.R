# app/logic/note_markdown.R
#
# Renders the Markdown of an Analysis's notes. A note is stored in the
# database file, and those are passed between labs, so its text is untrusted:
# it must not be able to bring markup, scripts or remote content into the page.

box::use(
  commonmark[markdown_html],
  shiny[HTML],
)

# Stands in for "<" while the Markdown is parsed (a private-use character), so
# no HTML is ever recognised in the text, yet "<" still reads right in code.
LT <- "\uE000"

#' Render a Note's Markdown as Safe HTML
#'
#' HTML in the text is shown as typed. Links are kept for web and mail
#' addresses only and open outside the app; images are reduced to their
#' description.
#'
#' @param text Markdown source, a single string.
#' @return Marked HTML, for use in a tag list.
#' @export
note_html <- function(text) {
  # The one use of "<" Markdown itself has, <https://...>, works without it.
  text <- gsub(
    "<((?:https?://|mailto:)[^<>\\s]*)>",
    "\\1",
    enc2utf8(text),
    perl = TRUE,
    ignore.case = TRUE
  )
  html <- markdown_html(
    gsub("<", LT, text, fixed = TRUE),
    hardbreaks = TRUE,
    extensions = c("table", "strikethrough", "autolink")
  )
  html <- gsub(LT, "&lt;", html, fixed = TRUE)
  html <- gsub('<img src="[^"]*" alt="([^"]*)"[^>]*>', "\\1", html, perl = TRUE)
  html <- gsub(
    '<a href="(?!https?://|mailto:)[^"]*"',
    "<a",
    html,
    perl = TRUE,
    ignore.case = TRUE
  )
  # The tooltip is the true address, never one the author wrote: the text of a
  # link can already claim to lead somewhere else.
  html <- gsub(
    '<a href="([^"]*)"[^>]*>',
    '<a target="_blank" rel="noopener noreferrer" href="\\1" title="\\1">',
    html,
    perl = TRUE
  )
  HTML(html)
}
