# What a figure really puts on paper.
#
# The print target (app/logic/viz_fit.R) is a promise about points on the page,
# so it is checked on a page: the figure is drawn to an uncompressed PDF and the
# type sizes and stroke widths are read back out of its drawing operators.
# Nothing here knows how the engine arrived at them.

#' Points of type and of line a figure draws.
#'
#' @param draw Function of no arguments that draws to the open device.
#' @param width_in,height_in Numeric. The page.
#' @return list(text_pt, line_pt, shown, off): the distinct sizes found,
#'   ascending, the strings drawn, and those that start or end over a point
#'   outside the page.
page_marks <- function(draw, width_in, height_in) {
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file))
  # Kerned strings are written in pieces.
  grDevices::pdf(
    file,
    width = width_in,
    height = height_in,
    compress = FALSE,
    useKerning = FALSE
  )
  tryCatch(draw(), finally = grDevices::dev.off())
  ops <- readLines(file, warn = FALSE, encoding = "latin1")

  # "/F2 1 Tf a b c d x y Tm (..) Tj": the length of the glyph's own x axis.
  text <- regmatches(ops, regexpr("Tf [-0-9. ]+ Tm", ops, useBytes = TRUE))
  nums <- lapply(
    strsplit(gsub("Tf | Tm", "", text), " +"),
    as.numeric
  )
  text_pt <- vapply(nums, function(v) sqrt(v[[1]]^2 + v[[2]]^2), numeric(1))

  shown <- regmatches(ops, regexpr("Tm \\(.*\\) Tj", ops, useBytes = TRUE))
  shown <- gsub("^Tm \\(|\\) Tj$|\\\\", "", shown, useBytes = TRUE)
  Encoding(shown) <- "latin1"
  grDevices::pdf(NULL)
  graphics::plot.new()
  em <- graphics::strwidth(shown, units = "inches") * 72 / graphics::par("ps")
  grDevices::dev.off()
  at <- vapply(
    seq_along(nums),
    function(i) {
      v <- nums[[i]]
      c(v[5:6], v[5:6] + v[1:2] * em[[i]])
    },
    numeric(4)
  )
  off <- at[1, ] < -1 | at[3, ] < -1 | at[2, ] < -1 | at[4, ] < -1 |
    pmax(at[1, ], at[3, ]) > 72 * width_in + 1 |
    pmax(at[2, ], at[4, ]) > 72 * height_in + 1

  # "0.75 w" sets the pen; a path ending in S, s or B draws with it.
  pen <- NA_real_
  line_pt <- numeric(0)
  for (op in ops) {
    if (grepl("(^| )[0-9.]+ w( |$)", op, useBytes = TRUE)) {
      pen <- as.numeric(sub(".*?([0-9.]+) w( .*|$)", "\\1", op, perl = TRUE))
    }
    if (grepl("(^| )(S|s|B|b)$", op, useBytes = TRUE)) {
      line_pt <- c(line_pt, pen)
    }
  }
  list(
    text_pt = sort(unique(text_pt)),
    line_pt = sort(unique(line_pt)),
    shown = unique(shown),
    off = unique(shown[off & nzchar(trimws(shown))])
  )
}
