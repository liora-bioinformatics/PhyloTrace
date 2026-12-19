# app/logic/app_meta.R
#
# Identity of the running application: the single place its version is written
# down, so the badge in the navigation bar and the version stamped into every
# typing provenance row can never drift apart.

box::use(
  htmltools[tags],
)

#' PhyloTrace Version
#'
#' @description Version of the running application, as shown in the navigation
#'   bar and recorded on every isolate typed by it.
#'
#' @return Character string, without a leading "v".
#' @export
APP_VERSION <- "2.0.0"

#' PhyloTrace Release Stage
#'
#' @description Maturity of this release, shown beside the name in the
#'   navigation bar, on the start-up splash and in the About dialog, so nobody
#'   mistakes a pre-release for a finished product. `NULL` once PhyloTrace
#'   leaves beta: every label then disappears.
#' @export
APP_RELEASE_STAGE <- "Beta"

#' Release Stage Explanation
#'
#' @description Tooltip and About dialog text for `APP_RELEASE_STAGE`.
#' @export
APP_RELEASE_STAGE_NOTE <- "Pre-release: features, results and stored data formats may still change."

#' Version Label
#'
#' @description "v2.0.0 (Beta)" while there is a release stage, "v2.0.0"
#'   without one.
#'
#' @param version Character string, without a leading "v".
#' @param stage Character string or `NULL`.
#' @return Character string.
#' @export
app_version_label <- function(version = APP_VERSION, stage = APP_RELEASE_STAGE) {
  label <- paste0("v", version)
  if (length(stage) && nzchar(stage)) label <- paste0(label, " (", stage, ")")
  label
}

#' Release Stage Badge
#'
#' @description Small "Beta" pill, with `APP_RELEASE_STAGE_NOTE` as its
#'   tooltip, or `NULL` when there is no release stage.
#'
#' @param stage Character string or `NULL`.
#' @param class Extra CSS classes for placement.
#' @param ... Further attributes for the pill, such as `style`.
#' @return A `shiny.tag` or `NULL`.
#' @export
release_stage_badge <- function(stage = APP_RELEASE_STAGE, class = NULL, ...) {
  if (!length(stage) || !nzchar(stage)) return(NULL)
  tags$span(
    class = paste(c("badge rounded-pill text-bg-warning pt-release-stage", class), collapse = " "),
    title = APP_RELEASE_STAGE_NOTE,
    `aria-label` = paste0(stage, ". ", APP_RELEASE_STAGE_NOTE),
    ...,
    stage
  )
}
