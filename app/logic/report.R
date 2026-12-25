# app/logic/report.R
#
# Standalone HTML reports: the building blocks, the file writer and the stepped
# run. Knows nothing about what a report is about; see report_analysis.R for
# that and app/view/report.R for the dialog.
#
# A report is one file that opens in any browser without a server or a network
# and prints to PDF. Its text comes from database files that are passed between
# labs, so everything goes through esc(), and the page's own policy forbids any
# script but the one written here.

box::use(
  htmltools[htmlEscape],
  later[later],
  openssl[base64_encode, sha256],
  shiny[isolate],
)
box::use(
  app / logic / analysis_store[is_image],
)

# Embedded into every report. box::file() resolves against this folder.
ASSETS <- box::file("..", "static", "report")
LOGO <- box::file("..", "static", "images", "PhyloTrace_flat_128.png")

# Columns from which on a table gets a landscape page of its own.
WIDE_FROM <- 8L

#' Escape Text for a Report
#'
#' @param x Vector.
#' @return Character vector safe as HTML text and attribute value, `NA` and
#'   empty values as an en dash.
#' @export
esc <- function(x) {
  x <- iconv(as.character(x), "UTF-8", "UTF-8", sub = "?")
  blank <- is.na(x) | !nzchar(trimws(x))
  x <- as.character(htmlEscape(x, attribute = TRUE))
  x[blank] <- "\u2013"
  x
}

#' A Warning or Remark
#'
#' @param text Character vector, one paragraph each.
#' @param tone `"info"` or `"warning"`.
#' @return HTML string.
#' @export
remark_html <- function(text, tone = "info") {
  if (!length(text)) {
    return("")
  }
  sprintf(
    '<div class="rp-remark rp-%s">%s</div>',
    tone,
    paste0("<p>", esc(text), "</p>", collapse = "")
  )
}

#' A List of Labelled Values
#'
#' @param facts Named character vector or list of single values.
#' @return HTML string.
#' @export
facts_html <- function(facts) {
  if (!length(facts)) {
    return("")
  }
  paste0(
    '<table class="rp-facts"><tbody>',
    paste0(
      "<tr><th scope=\"row\">",
      esc(names(facts)),
      "</th><td>",
      esc(unlist(facts, use.names = FALSE)),
      "</td></tr>",
      collapse = ""
    ),
    "</tbody></table>"
  )
}

#' A Data Table
#'
#' @param df Data frame.
#' @param labels Character vector of column headers.
#' @return HTML string.
#' @export
table_html <- function(df, labels = names(df)) {
  if (!nrow(df)) {
    return("")
  }
  cells <- lapply(df, function(x) paste0("<td>", esc(x), "</td>"))
  paste0(
    sprintf(
      '<div class="rp-table%s"><table><thead><tr>',
      if (ncol(df) >= WIDE_FROM) " rp-wide" else ""
    ),
    paste0("<th scope=\"col\">", esc(labels), "</th>", collapse = ""),
    "</tr></thead><tbody>",
    paste0("<tr>", do.call(paste0, unname(cells)), "</tr>", collapse = "\n"),
    "</tbody></table></div>"
  )
}

#' Terms and Their Definitions
#'
#' @param terms Named character vector.
#' @return HTML string.
#' @export
terms_html <- function(terms) {
  if (!length(terms)) {
    return("")
  }
  paste0(
    '<dl class="rp-terms">',
    paste0("<dt>", esc(names(terms)), "</dt><dd>", esc(terms), "</dd>", collapse = ""),
    "</dl>"
  )
}

#' A Titled Block within a Section
#'
#' @param title Character title.
#' @param ... HTML strings.
#' @return HTML string.
#' @export
block_html <- function(title, ...) {
  paste0('<div class="rp-block"><h3>', esc(title), "</h3>", ..., "</div>")
}

#' A Figure
#'
#' @param b64 Base64 of a PNG or JPEG.
#' @param title Character title.
#' @param caption Character vector, one paragraph each.
#' @param ... HTML strings placed below the caption.
#' @return HTML string.
#' @export
figure_html <- function(b64, title, caption = NULL, ...) {
  # Nothing but base64 can leave the attribute it is written into.
  b64 <- gsub("\\s", "", b64)
  if (!isTRUE(is_image(b64)) || !grepl("^[A-Za-z0-9+/]+=*$", b64)) {
    stop("the stored image is damaged.", call. = FALSE)
  }
  paste0(
    '<figure class="rp-figure"><h3>',
    esc(title),
    '</h3><button type="button" class="rp-zoom" title="Enlarge or fit to page">',
    sprintf(
      '<img alt="%s" src="data:image/%s;base64,',
      esc(title),
      if (startsWith(b64, "/9j/")) "jpeg" else "png"
    ),
    b64,
    '"></button><figcaption>',
    if (length(caption)) paste0("<p>", esc(caption), "</p>", collapse = ""),
    ...,
    "</figcaption></figure>"
  )
}

# An asset as text. readLines() also evens out line endings, which the browser
# does as well before it checks the script against its hash.
asset <- function(name) {
  paste(
    readLines(file.path(ASSETS, name), encoding = "UTF-8", warn = FALSE),
    collapse = "\n"
  )
}

cover_html <- function(title, kind, meta) {
  logo <- readBin(LOGO, "raw", file.size(LOGO))
  paste0(
    '<header class="rp-cover"><div class="rp-brand"><img alt="" src="data:image/png;base64,',
    base64_encode(logo),
    '">PhyloTrace</div><p class="rp-kind">',
    esc(kind),
    "</p><h1>",
    esc(title),
    '</h1><p class="rp-meta">',
    paste0("<span>", esc(meta), "</span>", collapse = ""),
    '</p><button type="button" id="rp-print">Print / Save as PDF</button></header>'
  )
}

toc_html <- function(sections) {
  paste0(
    '<nav class="rp-toc" aria-label="Contents"><ol>',
    paste0(
      vapply(
        sections,
        function(s) sprintf('<li><a href="#%s">%s</a></li>', s$id, esc(s$title)),
        character(1)
      ),
      collapse = ""
    ),
    "</ol></nav>"
  )
}

#' Write a Report
#'
#' Streams the parts to the file one by one: with images of several MB, joining
#' them into one string first is what would take the time.
#'
#' @param file Path to write to.
#' @param title Character title.
#' @param kind What kind of report it is, shown above the title.
#' @param meta Character vector of facts for the cover.
#' @param sections List of sections, each a list with `id` (a plain identifier),
#'   `title` and `html` (character vector). Empty ones are left out.
#' @return `file`, invisibly.
#' @export
write_report <- function(file, title, kind, meta, sections) {
  sections <- Filter(function(s) any(nzchar(s$html)), sections)
  js <- asset("report.js")
  con <- file(file, "wb")
  on.exit(close(con))
  # Bytes, not writeLines(): UTF-8 whatever the locale.
  put <- function(...) writeBin(charToRaw(enc2utf8(paste0(...))), con)

  put(
    '<!DOCTYPE html>\n<html lang="en"><head><meta charset="utf-8">',
    '<meta http-equiv="Content-Security-Policy" content="default-src \'none\'; ',
    "img-src data:; style-src 'unsafe-inline'; base-uri 'none'; ",
    "form-action 'none'; script-src 'sha256-",
    base64_encode(unclass(sha256(charToRaw(enc2utf8(js))))),
    "'\">",
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>",
    esc(title),
    "</title><style>",
    asset("report.css"),
    "</style></head><body>"
  )
  put(cover_html(title, kind, meta))
  put('<div class="rp-body">', toc_html(sections), "<main>")
  for (s in sections) {
    put('<section id="', s$id, '"><h2>', esc(s$title), "</h2>")
    for (part in s$html) {
      put(part)
    }
    put("</section>")
  }
  put("</main></div><script>", js, "</script></body></html>")
  invisible(file)
}

#' Run the Steps of a Report
#'
#' Each step gets its own turn of the event loop, so the session stays
#' responsive: progress is shown, and `active()` can end the run between steps.
#' A step that fails leaves a remark in its place and the rest goes on.
#'
#' The callbacks run outside of any reactive domain; pass the session on where
#' they need one.
#'
#' @param steps List of steps, each a list with `section` and `section_title`
#'   (where its HTML goes), `title` (what it adds) and `run` (function returning
#'   the HTML).
#' @param active Function returning `FALSE` once the run is to stop.
#' @param progress Function of a percentage and a label.
#' @param done Function of the sections, as [write_report()] takes them, and
#'   the titles of the steps that failed.
#' @return `NULL`, invisibly.
#' @export
run_steps <- function(steps, active, progress, done) {
  sections <- list()
  failed <- character(0)

  run_one <- function(step) {
    html <- tryCatch(
      paste(isolate(step$run()), collapse = ""),
      error = function(e) {
        failed <<- c(failed, step$title)
        why <- conditionMessage(e)
        remark_html(
          sprintf(
            "%s could not be added%s",
            step$title,
            if (nzchar(why)) paste0(": ", why) else "."
          ),
          "warning"
        )
      }
    )
    old <- sections[[step$section]]
    sections[[step$section]] <<- list(
      id = step$section,
      title = step$section_title,
      html = c(old$html, html)
    )
  }

  advance <- function(i) {
    if (!active()) {
      return(invisible(NULL))
    }
    if (i > length(steps)) {
      progress(100, "Writing the file")
      later(function() if (active()) done(sections, failed), 0)
      return(invisible(NULL))
    }
    # Shown before the step starts, which may take a while.
    progress(round(100 * (i - 1) / length(steps)), steps[[i]]$title)
    later(
      function() {
        if (active()) {
          run_one(steps[[i]])
          advance(i + 1L)
        }
      },
      0
    )
    invisible(NULL)
  }
  advance(1L)
}
