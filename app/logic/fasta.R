# app/logic/fasta.R

#' Split FASTA Lines Into Records
#'
#' The part every FASTA reader of the app shares. What a header or a sequence
#' may look like is up to the caller, as is what to do with lines before the
#' first header, which belong to no record and are left out here.
#'
#' @param lines Character vector, the lines of a FASTA file.
#' @return Data frame with one row per header line: `header` without its ">",
#'   and `sequence`, the lines below it joined, "" when there are none.
#' @export
fasta_records <- function(lines) {
  is_header <- startsWith(lines, ">")
  record <- cumsum(is_header)
  body <- !is_header & record > 0L
  data.frame(
    header = substring(lines[is_header], 2L),
    sequence = vapply(
      split(lines[body], factor(record[body], levels = seq_len(sum(is_header)))),
      paste,
      character(1),
      collapse = "",
      USE.NAMES = FALSE
    )
  )
}
