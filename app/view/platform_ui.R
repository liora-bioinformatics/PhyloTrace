# app/view/platform_ui.R
#
# The parts of the page a build may show differently: the start-up splash, the
# name, version and power-off button in the navigation bar, and the check
# before a tool runs.
#
# A build adds the file app/view/desktop_ui.R; each function in it replaces the
# default of the same name below. The desktop app does this, so its own look
# stays in its own files. Keep build-specific code out of this file.

box::use(
  shiny[actionButton, div, icon, tags],
  waiter[waiterShowOnLoad],
)
box::use(
  app / logic / app_meta[
    APP_RELEASE_STAGE_NOTE,
    app_version_label,
    release_stage_badge
  ],
)

desktop <- if (file.exists(box::file("desktop_ui.R"))) {
  box::use(app / view / desktop_ui, )
  desktop_ui
}

hook <- function(name, default) {
  if (is.null(desktop)) {
    return(default)
  }
  get0(name, desktop, ifnotfound = default, inherits = FALSE)
}

#' Extra Tags for the Page's Head
#' @export
page_head <- hook("page_head", function() NULL)

#' Start-up Splash, Shown Until Shiny Is Idle
#' @export
splash <- hook("splash", function() {
  waiterShowOnLoad(
    html = div(
      class = "waiter-splash",
      tags$img(
        src = "static/images/PhyloTrace_flat_256.png",
        width = "200px",
        height = "200px"
      ),
      div(class = "waiter-splash-title", "PhyloTrace"),
      release_stage_badge(class = "mt-3 fs-6")
    )
  )
})

#' Logo and Name in the Navigation Bar
#' @export
navbar_title <- hook("navbar_title", function() {
  div(
    id = "navbar-title",
    tags$img(
      src = "static/images/PhyloTrace_flat_128.png",
    ),
    div("PhyloTrace"),
    release_stage_badge(class = "align-self-center ms-2", style = "font-size: 0.6em;")
  )
})

#' Version in the Navigation Bar
#' @export
version_label <- hook("version_label", function() {
  tags$span(
    class = "navbar-version",
    title = paste("PhyloTrace version.", APP_RELEASE_STAGE_NOTE),
    app_version_label()
  )
})

#' Power-off Button in the Navigation Bar
#'
#' @param id Character string. Namespaced input id.
#' @export
quit_button <- hook("quit_button", function(id) {
  actionButton(
    inputId = id,
    label = NULL,
    icon = icon("power-off"),
    title = "Turn Off",
    `aria-label` = "Turn off PhyloTrace"
  )
})

#' Are the Typing Tools Ready?
#'
#' @description Asked before pyMLST or AMR screening starts. A build whose tools
#'   need setting up first can offer that here and return `FALSE`.
#'
#' @param session The Shiny session.
#' @param amr Logical. Whether AMR screening is wanted too.
#' @param context Character string. `"typing"` or `"database"`.
#' @return Logical. `FALSE` stops the run.
#' @export
require_tools <- hook("require_tools", function(session, amr = FALSE, context = "typing") TRUE)
