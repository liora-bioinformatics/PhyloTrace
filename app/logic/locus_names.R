# app/logic/locus_names.R
#
# The two rules by which locus names from different sources are compared.
# pyMLST's clean_geneid() turns underscores into hyphens, so a name never
# matches its source file's as written.

#' cgMLST Locus Names With `-` and `_` Alike
#'
#' For cgMLST loci, whose names differ in nothing else ("PA0195_1",
#' "PA0195-1"). Everything but the separator counts: two loci of a scheme with
#' thousands may differ only in case or in where the separator stands.
#'
#' @param x Character vector of locus names.
#' @return `x` with every underscore a hyphen.
#' @export
norm_locus <- function(x) gsub("_", "-", x, fixed = TRUE)

#' Classical MLST Locus Names, Letters and Digits Only
#'
#' For the handful of loci of a classical scheme, which profile tables, allele
#' files and claMLST also write in different case ("Oxf_gltA", "oxf-glta").
#'
#' @param x Character vector of locus names.
#' @return `x` in lower case without any other character.
#' @export
bare_locus <- function(x) gsub("[^[:alnum:]]", "", tolower(x))
