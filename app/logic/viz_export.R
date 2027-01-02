# app/logic/viz_export.R
#
# Plot export: the shared "Export Plot" panel, the devices behind each file
# format, and the size/resolution arithmetic every visualization engine writes
# its file through.
#
# Two kinds of plot are exported by two different routes, which is what the
# `kind` argument threaded through this file distinguishes.
#
# "ggplot" — the Tree, the Epi curve and the AMR views. The plot object lives on
# the server, so the export re-renders it at whatever physical size and
# resolution the user asks for. This is the route that reaches publication
# quality trivially: a vector PDF/SVG has no resolution at all, and a raster is
# drawn at the requested DPI rather than scraped off the screen.
#
# "widget" — the MST and the Map. Both are drawn by the browser, so there is no
# server-side plot object and the image has to come back from the client. The
# capture is NOT a screenshot of the on-screen pixels: app/view/visualization.R's
# `phylotrace_capture` handler makes the widget redraw itself into a larger
# buffer first (see the notes there), so a 4x export is a genuine re-render at
# four times the linear resolution rather than an upscale. Both widget engines
# also offer self-contained interactive HTML, which is the lossless option.

box::use(
  base64enc[base64decode, base64encode],
  digest[digest],
  ggplot2[calc_element, ggplot_build, ggplot_gtable, ggsave, theme_get],
  grDevices[cairo_pdf, dev.cur, dev.off, dev.set, jpeg, png, tiff],
  grid[deviceLoc, grid.draw, grid.layout, grid.newpage, pushViewport, unit, viewport],
  shiny[
    actionButton,
    div,
    downloadButton,
    icon,
    modalDialog,
    reactive,
    span,
    tagList,
    uiOutput,
  ],
  rlang[`%||%`],
  shinyWidgets[pickerInput, sliderTextInput],
  stats[setNames],
  svglite[svglite],
  htmlwidgets[saveWidget],
  tools[file_ext],
)
box::use(
  app / logic / viz_fit[PLOT_MAX_PX, PLOT_RES, canvas_px],
)

# --- Format definitions ------------------------------------------------------

#' File formats offered per engine kind.
#'
#' The widget engines have no server-side plot object, so they offer the two
#' raster formats their canvas can produce plus the interactive HTML that is
#' their lossless export. The ggplot engines add the two vector formats and
#' TIFF, which is what journals ask for when they do not take vector art.
#' @export
export_formats <- list(
  ggplot = c(
    "PNG" = "png",
    "JPEG" = "jpeg",
    "TIFF" = "tiff",
    "PDF (vector)" = "pdf",
    "SVG (vector)" = "svg"
  ),
  widget = c(
    "PNG" = "png",
    "JPEG" = "jpeg",
    "Interactive HTML" = "html"
  )
)

#' Formats with no resolution of their own, so DPI does not apply to them.
#' @export
vector_formats <- c("pdf", "svg")

#' Formats written by the browser rather than by a device on the server.
#' @export
raster_formats <- c("png", "jpeg", "tiff")

# Upper bound on either side of an exported raster, in pixels. A 60 cm wide
# figure at 1200 dpi is 28000 px across and would allocate ~3 GB; the DPI is
# reduced to fit rather than letting the device fail on allocation.
MAX_EXPORT_PX <- 20000L

#' Centimetres per inch. Exported because the plot modules size their exports
#' in inches and the export panel asks for centimetres.
#' @export
CM_PER_IN <- 2.54

# --- Sizes and resolutions ---------------------------------------------------
#' @export
export_sizes <- list(
  list(id = "column", label = "Journal column", width_cm = 8.9),
  list(id = "double", label = "Journal double column", width_cm = 18),
  list(id = "slide", label = "Slide", width_cm = 25),
  list(id = "poster", label = "Poster", width_cm = 50)
)

#' The size record for an id, or NULL.
#' @param id Character.
#' @return A list, or NULL.
#' @export
export_size <- function(id) {
  for (sz in export_sizes) {
    if (identical(sz$id, id)) {
      return(sz)
    }
  }
  NULL
}

#' Raster resolutions offered, coarsest first.
#'
#' Three, not a free number: dpi only decides how finely the *same* figure is
#' rasterised, so the useful range is "screen", "print" and "journal" and
#' anything between them is a distinction without a difference. Vector formats
#' take none of it.
#' Target pixel widths for the widget engines, which have no physical size of
#' their own — an interactive network is rendered at whatever width it is asked
#' for, so "how detailed" is the only question it can answer.
#' @export
export_widget_px <- c(
  `Screen` = 1600L,
  `Print` = 4000L,
  `Poster` = 6000L
)

#' @export
export_qualities <- c(
  `Screen` = 150L,
  `Print` = 300L,
  `Journal` = 600L
)

#' Width of the figure a widget engine stores with a saved plot, and of its
#' thumbnail on the dashboard, in pixels. A report prints the figure across an
#' A4 page, where this is about 280 dpi.
#' @export
FIGURE_PX <- 2000L

#' @rdname FIGURE_PX
#' @export
THUMB_PX <- 960L

#' Longest side of the figure a ggplot engine stores with a saved plot, in
#' pixels. Larger than [FIGURE_PX], as a report can enlarge a figure on screen
#' and a dense heatmap's labels need it.
#' @export
FIGURE_MAX_PX <- 4000L

# Failsafe for the UI hold an export takes out. Save blocks the UI from the
# click until the server reports the file handed over (or the export failed).
# The server always releases it; this bound only matters if that release is
# lost, and is set well past the slowest real export (a poster-width browser
# capture of a dense map).
export_hold_ms <- 120000L

# Starts the export hold; see `export_hold_ms`.
# Under its own key (app/logic/ui_hold.R), so an overlapping hold - a plot
# still being revealed, a typing check - neither ends it nor is ended by it.
export_hold_key <- "viz-export"

hold_js <- sprintf(
  "if (window.__ptHoldShield) window.__ptHoldShield(%d, '%s');",
  export_hold_ms,
  export_hold_key
)

#' JavaScript that ends the export hold.
#' @export
export_release_js <- sprintf(
  "if (window.__ptReleaseShieldHold) window.__ptReleaseShieldHold('%s');",
  export_hold_key
)


# --- UI ----------------------------------------------------------------------

#' Shared Visualization Export Panel UI
#'
#' The sidebar's "Export Plot" panel: a single button that opens the settings
#' modal. The settings themselves live in `export_modal()` rather than here,
#' since a sidebar column is a poor place to lay out a form and the export is a
#' deliberate, one-off action rather than a live control.
#'
#' The hidden `downloadButton` stays in the sidebar and must not move into the
#' modal: `removeModal()` destroys the modal's DOM, and the server clicks this
#' target *after* the modal is gone — for the widget engines, several seconds
#' after, once the browser has finished re-rendering.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param prefix Character. ID prefix unique to the calling module.
#' @return A `div` holding the trigger and the download target.
#' @export
export_panel <- function(ns, prefix) {
  id <- function(suffix) ns(paste0(prefix, "_", suffix))
  div(
    class = "viz-export",
    actionButton(
      id("open"),
      "Save plot",
      icon = icon("download"),
      width = "100%"
    ),
    # Clicked from the server once the file is ready to be handed over.
    div(
      class = "d-none",
      downloadButton(id("file"), "Download")
    )
  )
}

#' Export Settings Modal
#'
#' Two questions, and only two: what file to write, and — for a raster — how
#' finely to rasterise it.
#'
#' There used to be a third, a "Figure size" preset naming a journal column or
#' a slide. It has no place on an engine that already draws its plot at a size
#' the reader set: the aspect ratio, the type sizes and the room beside the
#' tree are all fitted to one canvas, and asking for the figure again at
#' another width means either rebuilding it (a different figure from the one on
#' screen) or stretching it (the same figure, wrongly proportioned). Engines
#' that know their own physical size say so (`width_cm` on their export
#' contract) and the picker is dropped for them; the rest still get it.
#'
#' File format is its own control rather than part of a preset: it is a
#' decision about the destination (a document, a print shop, a browser), and
#' most formats make sense for most destinations.
#'
#' Re-created on each open, so the caller passes the values the controls last
#' held — Shiny keeps an input's value after its UI is removed, but re-rendering
#' the control resets it to whatever the declaration says. Seeding them is what
#' stops the modal from forgetting the last choice between exports, however it
#' was dismissed.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param prefix Character. ID prefix unique to the calling module.
#' @param kind Character. "ggplot" or "widget"; see the file header.
#' @param values Named list of previously held control values.
#' @param sizes Logical. Offer the figure-size picker. FALSE for an engine that
#'   exports at the size it is already drawn at.
#' @return A `modalDialog` wrapped in its styling container.
#' @export
export_modal <- function(
  ns,
  prefix,
  kind = "ggplot",
  values = list(),
  sizes = TRUE
) {
  id <- function(suffix) ns(paste0(prefix, "_", suffix))
  held <- function(name, default) values[[name]] %||% default

  div(
    class = "export-modal",
    modalDialog(
      title = "Export plot",
      pickerInput(
        id("filetype"),
        "File format",
        choices = as.list(export_formats[[kind]]),
        selected = held("filetype", "png"),
        width = "100%"
      ),
      # Size is how big the figure is *made* — it decides how much type fits
      # beside the drawing, so it changes the figure. Quality is only how
      # finely that figure is rasterised, and a vector file has no such
      # question. Offered only to engines that do not already know their own
      # physical size; see `sizes`.
      if (identical(kind, "ggplot") && isTRUE(sizes)) {
        pickerInput(
          id("size"),
          "Figure size",
          choices = setNames(
            vapply(export_sizes, `[[`, character(1), "id"),
            vapply(
              export_sizes,
              function(s) sprintf("%s (%g cm)", s$label, s$width_cm),
              character(1)
            )
          ),
          selected = held("size", "double"),
          width = "100%"
        )
      },
      # Rendered hidden when the remembered format has no resolution: the
      # caller's toggle observer only fires when the format *changes*, so a
      # modal reopened on HTML would otherwise show the slider.
      div(
        id = id("quality_wrap"),
        class = if (!held("filetype", "png") %in% raster_formats) "d-none",
        if (identical(kind, "ggplot")) {
          sliderTextInput(
            id("quality"),
            "Resolution",
            choices = names(export_qualities),
            selected = held("quality", "Print"),
            grid = TRUE,
            width = "100%"
          )
        } else {
          sliderTextInput(
            id("quality"),
            "Detail",
            choices = names(export_widget_px),
            selected = held("quality", names(export_widget_px)[[2]]),
            grid = TRUE,
            width = "100%"
          )
        }
      ),
      uiOutput(id("hint"), class = "viz-export-hint small text-muted"),
      footer = tagList(
        actionButton(id("cancel"), "Cancel"),
        # Rendered by the caller (see `export_save_button()`), since whether
        # Save is allowed depends on the format picked and the engine's state.
        uiOutput(id("save"), inline = TRUE)
      ),
      easyClose = TRUE
    )
  )
}

#' Export Save Button
#'
#' The modal's Save button, disabled with a hover title when `reason` says why
#' the chosen format cannot be written. The title sits on a wrapper because
#' Bootstrap gives a disabled button `pointer-events: none`, so it never sees
#' the hover. The click starts the UI hold in the browser: a server-sent one
#' would only arrive once a synchronous export had already finished.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param prefix Character. ID prefix unique to the calling module.
#' @param reason Character or NULL. Why the chosen format is blocked.
#' @return A `span` wrapping the `actionButton`.
#' @export
export_save_button <- function(ns, prefix, reason = NULL) {
  span(
    class = "d-inline-block",
    title = reason,
    actionButton(
      ns(paste0(prefix, "_download")),
      "Save",
      icon = icon("download"),
      class = "btn-primary",
      onclick = hold_js,
      disabled = !is.null(reason)
    )
  )
}

#' Describe what the current export settings will actually produce.
#'
#' The two numbers that decide the file and nothing else: how big the figure
#' is, and how finely it is rasterised. The pixel count they multiply out to
#' was a third way of saying the same thing, and "Exactly as displayed" was a
#' promise the modal keeps by construction — an engine that knows its own size
#' is not offered another one (see `sizes`).
#'
#' @param kind Character. "ggplot" or "widget".
#' @param format Character. Selected file format.
#' @param width_cm Numeric. Requested width in centimetres (ggplot only).
#' @param quality Numeric. DPI (ggplot) or target pixel width (widget).
#' @param aspect Numeric. Height-to-width ratio of the plot.
#' @param page List with `width_in` and `aspect`, for a widget drawn for a
#'   printed page; NULL for one with no physical size.
#' @return A single-line character description.
#' @export
export_hint <- function(kind, format, width_cm, quality, aspect = 0.62, page = NULL) {
  if (identical(format, "html")) {
    return("Interactive HTML file.")
  }
  if (identical(kind, "widget")) {
    px <- round(as.numeric(quality))
    if (!is.null(page)) {
      return(sprintf(
        "%.0f \u00d7 %.0f mm \u00b7 %d \u00d7 %d px \u00b7 %.0f dpi \u00b7 %s",
        page$width_in * 25.4,
        page$width_in * page$aspect * 25.4,
        as.integer(px),
        as.integer(round(px * page$aspect)),
        px / page$width_in,
        raster_compression(format)
      ))
    }
    return(sprintf(
      "%s px wide \u00b7 %s",
      prettyNum(px, big.mark = ","),
      raster_compression(format)
    ))
  }
  # A vector file is the same drawing at any size, so what it is described by
  # is the size it is *drawn* at — the figure width a journal asks for — and
  # there is nothing about resolution to report: saying "600 dpi" of a PDF is
  # not a detail, it is wrong.
  if (format %in% vector_formats) {
    return(sprintf(
      "%.1f \u00d7 %.1f cm \u00b7 vector",
      width_cm,
      width_cm * aspect
    ))
  }
  # A raster file is a pixel count, and that is what a reader checks it
  # against — a submission limit, a slide, a screen. The centimetres are only
  # the width control restated, and the dpi says how the two relate.
  dpi <- resolved_dpi(width_cm, aspect, quality)
  sprintf(
    "%d \u00d7 %d px \u00b7 %d dpi \u00b7 %s",
    as.integer(round(width_cm / 2.54 * dpi)),
    as.integer(round(width_cm * aspect / 2.54 * dpi)),
    as.integer(dpi),
    raster_compression(format)
  )
}

#' Whether a raster format keeps every pixel as drawn.
#'
#' PNG (deflate) and TIFF (LZW) are lossless: the exported pixels are identical
#' to the uncompressed render. JPEG is lossy at any quality, so the hint says
#' so and the user can pick PNG or TIFF when exact pixels matter.
#'
#' @param format Character. Raster file format.
#' @return "lossless" or "lossy".
#' @export
raster_compression <- function(format) {
  if (identical(format, "jpeg")) "lossy" else "lossless"
}

# --- Server-side rendering ---------------------------------------------------

#' Largest DPI that keeps both sides of the image under `MAX_EXPORT_PX`.
#'
#' @param width_cm Numeric. Requested width in centimetres.
#' @param aspect Numeric. Height-to-width ratio.
#' @param dpi Numeric. Requested resolution.
#' @return Numeric DPI, reduced only when the request would not fit.
#' @export
resolved_dpi <- function(width_cm, aspect, dpi) {
  longest_in <- max(width_cm / CM_PER_IN, width_cm / CM_PER_IN * aspect)
  max(48, min(as.numeric(dpi), floor(MAX_EXPORT_PX / longest_in)))
}

# The device ggsave opens for a given format, already carrying the settings that
# separate a publication-quality file from a merely correct one: cairo
# rasterisation (properly antialiased text and hairlines), JPEG at a quality
# that does not ring around thin edges, LZW-compressed TIFF, and a cairo PDF so
# text is embedded as text rather than outlines.
#
# ggsave calls a function device as dev(filename=, width=, height=, bg=, ...)
# with the size in inches and no resolution, so `dpi` is closed over here.
.device_for <- function(format, dpi) {
  raster <- function(fun, ...) {
    args <- list(...)
    function(filename, width, height, bg = "white", ...) {
      do.call(
        fun,
        c(
          list(
            filename = filename,
            width = width,
            height = height,
            units = "in",
            res = dpi,
            bg = bg
          ),
          args
        )
      )
    }
  }
  switch(
    format,
    png = raster(png, type = "cairo-png"),
    jpeg = raster(jpeg, type = "cairo", quality = 100),
    tiff = raster(tiff, type = "cairo", compression = "lzw"),
    pdf = function(filename, width, height, bg = "white", ...) {
      cairo_pdf(filename, width = width, height = height, bg = bg)
    },
    svg = function(filename, width, height, bg = "white", ...) {
      svglite(filename, width = width, height = height, bg = bg)
    },
    stop("Unsupported export format: ", format)
  )
}

#' Write a ggplot to disk at a requested physical size and resolution.
#'
#' `bg` is left to ggsave, which derives it from the plot's own
#' `plot.background` — the engines set that from their background colour
#' picker, and the letterboxing around a fixed-aspect panel has to take the same
#' colour as the plot it surrounds.
#'
#' @param plot ggplot (or ggdraw) object.
#' @param file Character. Destination path.
#' @param format Character. One of `export_formats$ggplot`.
#' @param width_cm Numeric. Output width in centimetres.
#' @param aspect Numeric. Height-to-width ratio.
#' @param dpi Numeric. Requested resolution; ignored for vector formats.
#' @export
save_plot_export <- function(
  plot,
  file,
  format,
  width_cm = 25,
  aspect = 0.62,
  dpi = 300
) {
  width_in <- max(1, width_cm) / CM_PER_IN
  if (!format %in% vector_formats) {
    dpi <- resolved_dpi(width_cm, aspect, dpi)
  }
  ggsave(
    filename = file,
    plot = plot,
    device = .device_for(format, dpi),
    width = width_in,
    height = width_in * aspect,
    limitsize = FALSE
  )
  # png(res=) sizes the pixel grid correctly but writes no record of what that
  # resolution *was* — verified against a stock ggsave PNG with both
  # `identify -verbose` (reports "Units: Undefined") and Pillow
  # (`Image.info["dpi"]` absent). JPEG and TIFF do not have this gap: their own
  # devices already write it (checked against the JFIF APP0 segment and the
  # TIFF XResolution/YResolution tags respectively), so only PNG needs help.
  if (identical(format, "png")) {
    .write_png_dpi(file, dpi)
  }
}

# Insert a pHYs chunk recording pixels-per-metre, so the file itself carries
# the resolution a viewer, print shop or journal submission checker would
# otherwise have no way to read. Written by hand rather than pulled from a
# package: pHYs is nine bytes laid out by a decades-stable spec (two
# big-endian pixels-per-unit uint32s plus a unit byte, 1 = metre), and the only
# non-trivial part — the chunk's CRC32 — is exactly what `digest`'s "crc32"
# algorithm computes (verified against the RFC 1952 test vector, CRC-32("123456789")
# == 0xCBF43926, before relying on it here).
#
# Spliced in right after IHDR, which is always the PNG's first chunk. The PNG
# spec allows an ancillary chunk anywhere between IHDR and IDAT, so this does
# not need to know or care what else — gAMA, sRGB — the encoder already wrote.
.write_png_dpi <- function(file, dpi) {
  raw <- readBin(file, "raw", file.info(file)$size)
  ihdr_len <- .be_u32(raw[9:12])
  # 8 (signature) + 4 (length field) + 4 (type field) + IHDR's own data + 4 (CRC field).
  ihdr_end <- 8L + 12L + ihdr_len

  ppm <- as.integer(round(dpi / 0.0254)) # pixels per metre; 1 in = 0.0254 m
  type <- charToRaw("pHYs")
  data <- c(.u32_be(ppm), .u32_be(ppm), as.raw(1L))
  chunk <- c(.u32_be(length(data)), type, data, .crc32_be(c(type, data)))

  writeBin(
    c(raw[seq_len(ihdr_end)], chunk, raw[(ihdr_end + 1L):length(raw)]),
    file
  )
}

# The same for a JPEG the browser encoded. Its JFIF header opens the file and
# already has the fields: a unit byte (1 = per inch), then two big-endian
# uint16 densities.
.write_jpeg_dpi <- function(file, dpi) {
  raw <- readBin(file, "raw", file.info(file)$size)
  if (length(raw) < 18L || !identical(raw[7:10], charToRaw("JFIF"))) {
    return(invisible(NULL))
  }
  density <- .u32_be(round(dpi))[3:4]
  raw[14:18] <- c(as.raw(1L), density, density)
  writeBin(raw, file)
}

#' Record the resolution a browser capture prints at, so it opens at its size.
#'
#' @param file Character. A PNG or JPEG.
#' @param format Character. `"png"` or `"jpeg"`.
#' @param dpi Numeric. Pixels per inch.
#' @export
write_image_dpi <- function(file, format, dpi) {
  switch(format, png = .write_png_dpi(file, dpi), jpeg = .write_jpeg_dpi(file, dpi))
  invisible(file)
}

.be_u32 <- function(b4) {
  as.integer(sum(as.numeric(b4) * 256^(3:0)))
}

.u32_be <- function(x) {
  x <- as.integer(x)
  as.raw(c(
    bitwAnd(bitwShiftR(x, 24L), 255L),
    bitwAnd(bitwShiftR(x, 16L), 255L),
    bitwAnd(bitwShiftR(x, 8L), 255L),
    bitwAnd(x, 255L)
  ))
}

.crc32_be <- function(bytes) {
  hex <- digest(bytes, algo = "crc32", serialize = FALSE)
  as.raw(strtoi(
    substring(hex, c(1L, 3L, 5L, 7L), c(2L, 4L, 6L, 8L)),
    base = 16L
  ))
}

#' Write an htmlwidget to one self-contained HTML file, without pandoc.
#'
#' `saveWidget(selfcontained = TRUE)` hands the inlining to pandoc, which ships
#' with RStudio but not with the desktop builds, so there it failed outright
#' (PHYL-138). This does what pandoc did: save the page with its library
#' folder beside it, then replace every reference into that folder, and every
#' `url()` inside its stylesheets, with a data URI.
#'
#' @param widget htmlwidget.
#' @param file Character. Destination path.
#' @param background Character. Page background colour.
#' @export
save_widget_html <- function(widget, file, background = "white") {
  dir <- tempfile("widget")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  page <- file.path(dir, "index.html")
  saveWidget(widget, page, selfcontained = FALSE, libdir = "lib", background = background)
  html <- paste(readLines(page, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  # "<!--" in an isolate's name would make the browser read past the end of the
  # widget's JSON, leaving the page blank. The same character, escaped for JSON.
  html <- gsub("<!--", "<\\u0021--", html, fixed = TRUE)
  html <- .gsub_fn('(src|href)="(lib/[^"]+)"', html, function(m, g) {
    paste0(g[2], '="', .data_uri(file.path(dir, g[3])), '"')
  })
  writeLines(html, file, useBytes = TRUE)
  invisible(file)
}

.MIME <- c(
  js = "application/javascript",
  css = "text/css",
  json = "application/json",
  png = "image/png",
  gif = "image/gif",
  jpg = "image/jpeg",
  jpeg = "image/jpeg",
  svg = "image/svg+xml",
  woff = "font/woff",
  woff2 = "font/woff2",
  ttf = "font/ttf",
  eot = "application/vnd.ms-fontobject"
)

# A file as a data URI; a stylesheet has its own relative url()s inlined first.
.data_uri <- function(path) {
  ext <- tolower(file_ext(path))
  if (identical(ext, "css")) {
    css <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    css <- .gsub_fn("url\\((['\"]?)([^'\")]+)\\1\\)", css, function(m, g) {
      target <- file.path(dirname(path), sub("[?#].*$", "", g[3]))
      if (grepl("^(data:|[a-z]+:|//|#)", g[3]) || !file.exists(target)) {
        return(m)
      }
      paste0('url("', .data_uri(target), '")')
    })
    bytes <- charToRaw(enc2utf8(css))
  } else {
    bytes <- readBin(path, "raw", file.size(path))
  }
  mime <- unname(.MIME[ext])
  if (is.na(mime)) mime <- "application/octet-stream"
  paste0("data:", mime, ";base64,", base64encode(bytes))
}

# gsub() with a function: `fn(match, groups)` returns each replacement, where
# `groups` is the match followed by its capture groups.
.gsub_fn <- function(pattern, x, fn) {
  m <- gregexpr(pattern, x, perl = TRUE)
  regmatches(x, m) <- list(vapply(
    regmatches(x, m)[[1]],
    function(s) fn(s, regmatches(s, regexec(pattern, s, perl = TRUE))[[1]]),
    character(1)
  ))
  x
}

#' Decode a browser-captured data URI into an image file.
#'
#' @param uri Character. `data:image/...;base64,...` string from the client.
#' @param file Character. Destination path.
#' @return TRUE when bytes were written, FALSE for an empty or malformed URI.
#' @export
write_data_uri <- function(uri, file) {
  if (is.null(uri) || length(uri) != 1 || is.na(uri) || !nzchar(uri)) {
    return(FALSE)
  }
  payload <- sub("^data:[^;]*;base64,", "", uri)
  if (identical(payload, uri) && !grepl("^[A-Za-z0-9+/=\\s]+$", payload)) {
    return(FALSE)
  }
  writeBin(base64decode(payload), file)
  TRUE
}

# --- Fixed-canvas plots ------------------------------------------------------
#
# The ggplot engines draw on a canvas of known inches (see app/logic/viz_fit.R),
# so the on-screen image, a saved Analysis's thumbnail and the exported file are
# one drawing at three resolutions. These are the three writers.

#' Rasterise a fixed-canvas plot to PNG.
#'
#' Through the same cairo device the PNG export uses, so the preview is the
#' export at screen resolution rather than a second renderer's idea of it. The
#' resolution is lowered only where the canvas would pass `PLOT_MAX_PX`.
#'
#' @param plot ggplot object.
#' @param file Character. Destination path.
#' @param width_in,height_in Numeric. Canvas size in inches.
#' @param res Numeric. Pixels per inch.
#' @return `file`, invisibly.
#' @export
render_canvas_png <- function(plot, file, width_in, height_in, res = PLOT_RES) {
  res <- .canvas_res(width_in, height_in, res)
  ggsave(
    filename = file,
    plot = plot,
    device = .device_for("png", res),
    width = width_in,
    height = height_in,
    limitsize = FALSE
  )
  invisible(file)
}

# The resolution a canvas is rasterised at: `res`, lowered only where the canvas
# would pass `PLOT_MAX_PX`.
.canvas_res <- function(width_in, height_in, res) {
  longest <- max(width_in, height_in, 1e-3)
  max(12, min(res, floor(PLOT_MAX_PX / longest)))
}

#' Rasterise a fixed-canvas ggplot to PNG and report where its panel landed.
#'
#' The same drawing as `render_canvas_png()`: the same device, resolution and
#' theme background, so the two write the same pixels. It also records the
#' panel's horizontal extent and the x data range across it, which is what lets
#' the browser cut the image at a data value (the Epi curve's playback wipe).
#'
#' A drawn gtable pops its viewports, so the panel cannot be looked up after
#' drawing, and adding a probe grob to the table changes how every edge is
#' anti-aliased. Instead the table's own layout is pushed again on the same
#' device once it is drawn (pushing a viewport draws nothing) and the panel's
#' cell measured in it.
#'
#' @param plot ggplot object with a single panel.
#' @param file Character. Destination path.
#' @param width_in,height_in Numeric. Canvas size in inches.
#' @param res Numeric. Pixels per inch.
#' @return List: `panel` (the panel's left and right edge, as fractions of the
#'   image width), `panel_y` (its top and bottom edge, as fractions of the
#'   image height from the top), `x_range` and `y_range` (the data ranges the
#'   panel spans, as numbers), `res` (the pixels per inch drawn at),
#'   `colour_of` (a function mapping values through the plot's colour scale,
#'   NULL without one).
#' @export
render_canvas_png_panel <- function(plot, file, width_in, height_in, res = PLOT_RES) {
  res <- .canvas_res(width_in, height_in, res)
  # As ggsave() picks it: the plot's own background, which the letterbox around
  # a fixed-aspect panel has to share.
  bg <- calc_element("plot.background", theme_get() + plot$theme)$fill %||%
    "transparent"
  old_dev <- dev.cur()
  .device_for("png", res)(filename = file, width = width_in, height = height_in, bg = bg)
  built <- NULL
  panel_in <- tryCatch(
    {
      # Built only once the device is open: the table sizes its text with the
      # current device's font metrics.
      built <- ggplot_build(plot)
      table <- ggplot_gtable(built)
      cell <- table$layout[grepl("^panel", table$layout$name), , drop = FALSE][1, ]
      grid.newpage()
      grid.draw(table)
      pushViewport(viewport(layout = grid.layout(
        length(table$heights),
        length(table$widths),
        widths = table$widths,
        heights = table$heights,
        respect = table$respect
      )))
      pushViewport(viewport(layout.pos.row = cell$t:cell$b, layout.pos.col = cell$l:cell$r))
      deviceLoc(unit(c(0, 1), "npc"), unit(c(1, 0), "npc"), valueOnly = TRUE)
    },
    finally = {
      dev.off()
      if (old_dev > 1) dev.set(old_dev)
    }
  )
  params <- built$layout$panel_params[[1]]
  colour <- built$plot$scales$get_scales("colour")
  list(
    panel = panel_in$x / width_in,
    panel_y = 1 - panel_in$y / height_in,
    x_range = as.numeric(params$x.range),
    y_range = as.numeric(params$y.range),
    res = res,
    colour_of = if (!is.null(colour)) function(values) colour$map(values)
  )
}

#' A `renderImage()` payload for a fixed-canvas plot.
#'
#' The image's pixel size comes from the canvas, never from the width the
#' browser reports, so no size report from the client can trigger a redraw;
#' the stage's CSS scales it to fit or shows it full size under Zoom.
#'
#' @param plot ggplot object.
#' @param width_in,height_in Numeric. Canvas size in inches.
#' @param alt Character. Alternative text.
#' @return List for `renderImage()`, with a temporary `src` it may delete.
#' @export
canvas_image <- function(plot, width_in, height_in, alt) {
  file <- tempfile(fileext = ".png")
  render_canvas_png(plot, file, width_in, height_in)
  list(
    src = file,
    width = canvas_px(width_in),
    height = canvas_px(height_in),
    alt = alt
  )
}

#' The export contract of an engine that draws on a fixed canvas.
#'
#' The file is the figure on screen, at the size it is on screen: `width_cm`
#' tells the export panel to drop its figure-size picker, and only the file
#' format and, for a raster, the resolution are left to choose. Resolution
#' changes no geometry, so a 600 dpi PNG and a PDF of the same plot are the
#' same picture.
#'
#' @param label Character, or a reactive returning one. File-name stem.
#' @param ready Reactive. TRUE once there is a plot to write.
#' @param canvas Reactive returning a list with `width_in` and `height_in`.
#' @param plot Function of no arguments returning the ggplot to write.
#' @param note Function of no arguments returning a warning sentence or NULL.
#' @return The export contract `visualization_plot.R` consumes.
#' @export
canvas_export <- function(label, ready, canvas, plot, note = NULL) {
  aspect <- reactive({
    size <- canvas()
    size$height_in / size$width_in
  })
  list(
    kind = "ggplot",
    label = label,
    ready = ready,
    aspect = aspect,
    width_cm = reactive(canvas()$width_in * CM_PER_IN),
    note = function(width_cm) if (is.function(note)) note() else NULL,
    save = function(file, format, opts) {
      size <- canvas()
      save_plot_export(
        plot(),
        file,
        format,
        width_cm = size$width_in * CM_PER_IN,
        aspect = size$height_in / size$width_in,
        dpi = opts$dpi
      )
    }
  )
}

#' Default file name for an exported plot.
#'
#' @param label Character. Plot-type label, e.g. "MST".
#' @param format Character. File extension.
#' @return Character file name, date-stamped.
#' @export
export_filename <- function(label, format) {
  slug <- gsub("[^A-Za-z0-9]+", "_", label)
  paste0(Sys.Date(), "_", slug, ".", format)
}
