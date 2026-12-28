# app/view/help.R
#
# "?" button that opens a help page in a portrait, paper-like dialog: floating
# at the bottom right of a module or at the end of its tab row for that module's
# page, or in the navbar for the general Help page (how to get help, support,
# the database check).
# `topic` may also be a reactive, so a single instance can later follow
# whichever module is open.

box::use(
  shiny,
  shinyjs[disabled],
)

box::use(
  app / logic / help_content[help_page],
  app / logic / overview_ui[hint_icon],
)

#' @param variant `"fab"` floats the button over its module (`.help-fab`),
#'   `"tab"` is a small one for the end of a tab row (`.help-tab`),
#'   `"navbar"` is a bare button for the navbar's utility cluster.
#' @export
ui <- function(id, variant = c("fab", "tab", "navbar")) {
  ns <- shiny$NS(id)

  shiny$actionButton(
    ns("open"),
    label = NULL,
    icon = shiny$icon("question"),
    class = switch(
      match.arg(variant),
      fab = "help-fab",
      tab = "help-tab"
    ),
    title = "Help",
    `aria-label` = "Help"
  )
}

# The database check on the general Help page. `blocked` is NULL when the
# check can run, otherwise why it cannot.
diagnosis_section <- function(ns, blocked) {
  check <- shiny$actionButton(
    ns("check_integrity"),
    "Check Database Integrity",
    icon = shiny$icon("stethoscope")
  )
  shiny$tagList(
    shiny$tags$h2(
      "Check the database",
      hint_icon(
        "the database check",
        paste(
          "Looks for damage in the file, e.g. when isolates are missing from a",
          "view. Can take minutes on a large database."
        )
      )
    ),
    if (is.null(blocked)) check else disabled(check),
    if (!is.null(blocked)) shiny$tags$p(class = "help-note mt-2", blocked)
  )
}

#' @param topic Help topic key (see `help_page()`), or a reactive giving one.
#' @param diagnose Optional, for the general Help page: a list with `run`, a
#'   function starting the database integrity check, and `blocked`, a function
#'   returning NULL when the check can run or the reason it cannot.
#' @export
server <- function(id, topic, diagnose = NULL) {
  shiny$moduleServer(id, function(input, output, session) {
    # Shows the help page of the current topic.
    shiny$observeEvent(input$open, {
      current <- if (shiny$is.reactive(topic)) topic() else topic
      shiny$showModal(shiny$div(
        # A short page shrink-wraps like the About dialog (.about-modal).
        class = if (is.null(diagnose)) "help-modal" else "help-modal about-modal",
        shiny$modalDialog(
          title = NULL,
          shiny$div(
            class = "help-page",
            help_page(current),
            if (!is.null(diagnose)) diagnosis_section(session$ns, diagnose$blocked())
          ),
          footer = shiny$modalButton("Close"),
          easyClose = TRUE
        )
      ))
    })

    # The check closes this dialog itself and shows its progress overlay.
    if (!is.null(diagnose)) {
      shiny$observeEvent(input$check_integrity, diagnose$run())
    }
  })
}
