# app/logic/proj_data.R
#
# Points PROJ, the projection library behind sf, at its database. Activating the conda
# environment does this through PROJ_DATA, but an R session started without activation (from
# Positron or RStudio, or by calling the environment's Rscript directly) lacks it. PROJ then
# cannot resolve any coordinate reference system, and the map's spatial joins fail.

#' Make Sure PROJ Finds Its Database
#'
#' @description Sets `PROJ_DATA` to the `share/proj` folder belonging to the running R when
#'   neither `PROJ_DATA` nor `PROJ_LIB` is set. Takes effect even when sf is already loaded.
#'
#' @param r_home Home directory of the running R, `<prefix>/lib/R`.
#' @return Invisible `TRUE` when `PROJ_DATA` was set, `FALSE` when it was left alone.
#' @export
ensure_proj_data <- function(r_home = R.home()) {
  if (any(nzchar(Sys.getenv(c("PROJ_DATA", "PROJ_LIB"))))) {
    return(invisible(FALSE))
  }
  dir <- file.path(r_home, "..", "..", "share", "proj")
  if (!file.exists(file.path(dir, "proj.db"))) {
    return(invisible(FALSE))
  }
  Sys.setenv(PROJ_DATA = normalizePath(dir))
  invisible(TRUE)
}
