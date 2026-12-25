# app/logic/functions.R
#
# Shared UI component generators and helper utilities for Shiny modules.

box::use(
  bslib[
    as_fill_carrier,
    card,
    card_body,
    card_header,
    value_box,
    value_box_theme
  ],
  htmltools[htmlEscape],
  jsonlite[toJSON],
  shiny[div, icon, p, tagList],
  shinyjs[runjs],
)

#' Create Titled Container Card
#'
#' Used for stacked UI sections such as the database Import and Export panels.
#'
#' @param title Card header text string.
#' @param ... Card body contents.
#' @param fill Logical indicating if the card should grow to fill vertical space.
#'   Defaults to `FALSE` to fit content dimensions.
#' @return A `bslib::card()` UI element.
#' @export
panel_card <- function(title, ..., fill = FALSE) {
  card(
    fill = fill,
    card_header(title),
    card_body(...)
  )
}

#' Create Fillable Layout Container for Transfer Cards
#'
#' Wraps elements in `bslib::as_fill_carrier()` to maintain vertical fill CSS
#' inheritance down the DOM tree in Import and Export summary views.
#'
#' @param ... Content elements, typically `transfer_row()` calls and panel cards.
#' @return A `div.transfer-cards` fill carrier element.
#' @export
transfer_cards <- function(...) {
  as_fill_carrier(div(class = "transfer-cards", ...))
}

#' Build Headline Metric Value Box
#'
#' Renders a compact summary tile for key metrics. Icons are embedded in the header
#' label rather than the showcase slot to prevent line breaks at small widths.
#'
#' @param label Display title for the metric.
#' @param value Pre-formatted character or numeric value.
#' @param icon_name Optional Font Awesome icon name.
#' @return A `bslib::value_box()` UI element with fixed height (`fill = FALSE`).
#' @export
stat_tile <- function(label, value, icon_name = NULL) {
  value_box(
    title = if (is.null(icon_name)) {
      label
    } else {
      tagList(icon(icon_name), label)
    },
    value = value,
    theme = value_box_theme(
      bg = "var(--bs-tertiary-bg)",
      fg = "var(--bs-body-color)"
    ),
    fill = FALSE,
    class = "stat-box"
  )
}

#' Log UI Rendering Execution
#'
#' Prints a formatted timestamped log message to the console when rendering outputs.
#'
#' @param output String identifier of the UI output being rendered.
#' @export
render_info <- function(output) {
  message(
    format(Sys.time(), digits = 3L),
    " | ",
    "----- Rendering '",
    output,
    "' UI"
  )
}

# The spinner and message the table loading overlays centre.
loading_inner <- function(label) {
  div(
    class = "loci-loading-inner",
    div(class = "loci-spinner"),
    p(label, class = "loci-loading_text")
  )
}

#' Table Loading Overlay
#'
#' @description A dark overlay with a spinner and a message, laid over a
#'   DataTable until its first draw. Positioned absolutely against the nearest
#'   positioned ancestor, so it never disturbs the table's fill layout.
#'
#' @param label Character loading message.
#' @return A `div.loci-table-loading`.
#' @export
table_loading <- function(label) {
  div(class = "loci-table-loading", loading_inner(label))
}

#' Color a Nucleotide Sequence
#'
#' Wraps each run of one nucleotide in a span so the sequence viewers can color
#' it via SCSS; a run takes one element instead of one per base.
#'
#' @param sequence Character scalar nucleotide sequence.
#' @return Character scalar of HTML markup.
#' @export
color_sequence <- function(sequence) {
  # Text from the database. The entities hold no capital A, T, G or C.
  sequence <- htmlEscape(sequence)
  sequence <- gsub("(A+)", "<span class='base-a'>\\1</span>", sequence, perl = TRUE)
  sequence <- gsub("(T+)", "<span class='base-t'>\\1</span>", sequence, perl = TRUE)
  sequence <- gsub("(G+)", "<span class='base-g'>\\1</span>", sequence, perl = TRUE)
  sequence <- gsub("(C+)", "<span class='base-c'>\\1</span>", sequence, perl = TRUE)
  sequence
}

#' Copy Text to the Clipboard
#'
#' Pushes text to the client-side clipboard of the current session.
#'
#' @param text Character scalar to copy.
#' @param confirm_input Optional namespaced input id. When given, the browser sets it
#'   once the clipboard write has succeeded, so an observer can confirm the copy; a
#'   refused write (e.g. no clipboard permission) leaves it untouched.
#' @export
copy_to_clipboard <- function(text, confirm_input = NULL) {
  confirm <- if (is.null(confirm_input)) {
    ""
  } else {
    sprintf(
      ".then(function() { Shiny.setInputValue(%s, Date.now(), {priority: 'event'}); })",
      toJSON(confirm_input, auto_unbox = TRUE)
    )
  }
  runjs(sprintf(
    "navigator.clipboard.writeText(%s)%s;",
    toJSON(text, auto_unbox = TRUE),
    confirm
  ))
}
