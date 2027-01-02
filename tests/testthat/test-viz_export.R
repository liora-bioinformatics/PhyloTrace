box::use(
  app / logic / viz_export,
  ggplot2[aes, element_rect, geom_col, ggplot, theme, theme_minimal],
)

impl <- attr(viz_export, "namespace")

fixture_plot <- function(bg = "#fdf6e3") {
  ggplot(
    data.frame(x = LETTERS[1:6], y = c(3, 7, 2, 9, 4, 6)),
    aes(.data$x, .data$y)
  ) +
    geom_col(fill = "#1f4e5d") +
    theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = bg, colour = NA))
}

# The first byte triple of a PNG's first scanline, which is the top-left pixel.
# Read straight out of the file rather than through an image library, since none
# of the ones that could do it are dependencies here.
png_corner <- function(file) {
  raw_bytes <- readBin(file, "raw", file.size(file))
  i <- 9L
  idat <- raw()
  while (i < length(raw_bytes)) {
    len <- sum(as.integer(raw_bytes[i:(i + 3)]) * 256^(3:0))
    type <- rawToChar(raw_bytes[(i + 4):(i + 7)])
    if (len > 0 && identical(type, "IDAT")) {
      idat <- c(idat, raw_bytes[(i + 8):(i + 7 + len)])
    }
    i <- i + 12L + len
  }
  # Scanline 0 is prefixed with its filter byte; for a flat background the
  # filter is "none", so the raw bytes after it are the pixel itself.
  as.integer(memDecompress(idat, "gzip")[2:(1 + 3)])
}

# Reads a PNG's own pHYs chunk (if any) and reports it as DPI, independent of
# save_plot_export()'s own chunk-writing code — a test that called the same
# helper the implementation uses to build the chunk would only prove the two
# agree with each other, not that either is right against the PNG spec (unit
# 1 = pixels/metre; 1 in = 0.0254 m). NULL means no pHYs chunk was found,
# which is exactly the state a stock ggsave() PNG is in.
png_dpi <- function(file) {
  raw_bytes <- readBin(file, "raw", file.size(file))
  i <- 9L
  while (i < length(raw_bytes)) {
    len <- sum(as.integer(raw_bytes[i:(i + 3)]) * 256^(3:0))
    type <- rawToChar(raw_bytes[(i + 4):(i + 7)])
    if (identical(type, "pHYs")) {
      data <- raw_bytes[(i + 8):(i + 7 + len)]
      ppux <- sum(as.integer(data[1:4]) * 256^(3:0))
      ppuy <- sum(as.integer(data[5:8]) * 256^(3:0))
      unit <- as.integer(data[9])
      if (unit != 1L) {
        return(NULL) # not metres; DPI is not what this chunk records
      }
      return(list(x = round(ppux * 0.0254), y = round(ppuy * 0.0254)))
    }
    i <- i + 12L + len
  }
  NULL
}

test_that("every offered format is written by a device that can produce it", {
  plot <- fixture_plot()
  for (format in viz_export$export_formats$ggplot) {
    file <- withr::local_tempfile(fileext = paste0(".", format))
    viz_export$save_plot_export(
      plot,
      file,
      format,
      width_cm = 12,
      aspect = 0.6,
      dpi = 150
    )
    expect_true(file.exists(file), info = format)
    expect_gt(file.size(file), 0)
  }
})

test_that("a raster is written at the requested physical size and resolution", {
  file <- withr::local_tempfile(fileext = ".png")
  viz_export$save_plot_export(
    fixture_plot(),
    file,
    "png",
    width_cm = 10,
    aspect = 0.5,
    dpi = 300
  )
  # 10 cm at 300 dpi is 1181 px; the device rounds, so allow a pixel either way.
  header <- readBin(file, "raw", 33)
  width <- sum(as.integer(header[17:20]) * 256^(3:0))
  height <- sum(as.integer(header[21:24]) * 256^(3:0))
  expect_lt(abs(width - 1181), 2)
  expect_lt(abs(height - 591), 2)
})

test_that("the plot's own background reaches the file", {
  # Not cosmetic: the engines set plot.background from their colour picker, and
  # the letterbox around a fixed-aspect panel has to take the same colour as the
  # plot it surrounds. Leaving bg to ggsave is what keeps that true.
  file <- withr::local_tempfile(fileext = ".png")
  viz_export$save_plot_export(
    fixture_plot(bg = "#fdf6e3"),
    file,
    "png",
    width_cm = 6,
    aspect = 0.5,
    dpi = 72
  )
  expect_identical(png_corner(file), c(253L, 246L, 227L))
})

test_that("vector formats really are vector", {
  file <- withr::local_tempfile(fileext = ".svg")
  viz_export$save_plot_export(fixture_plot(), file, "svg", width_cm = 12)
  head <- paste(readLines(file, n = 2, warn = FALSE), collapse = "")
  expect_true(grepl("<svg", head, fixed = TRUE))
})

test_that("a PNG records its own resolution, not just its pixel count", {
  # png(res=)/ggsave() size the pixel grid correctly but write no pHYs chunk at
  # all — confirmed independently with ImageMagick's `identify -verbose`
  # ("Units: Undefined") and Pillow (`Image.info["dpi"]` absent) before this
  # existed. Without it, a raster's physical size is implied only by comparing
  # pixel count to a size no one downstream is told — a print shop, a journal
  # submission checker, or a generic "what DPI is this" tool reads exactly this
  # chunk and nothing else.
  for (dpi in c(150, 300, 600)) {
    file <- withr::local_tempfile(fileext = ".png")
    viz_export$save_plot_export(
      fixture_plot(),
      file,
      "png",
      width_cm = 12,
      aspect = 0.6,
      dpi = dpi
    )
    found <- png_dpi(file)
    expect_false(is.null(found), info = dpi)
    # The pHYs chunk only stores an integer pixels-per-metre value, so the
    # round trip back to DPI is exact to within rounding, not bit-for-bit.
    expect_lt(abs(found$x - dpi), 1)
    expect_lt(abs(found$y - dpi), 1)
  }
})

test_that("a PNG's resolution chunk survives real-world readers", {
  skip_if_not(nzchar(Sys.which("identify")), "ImageMagick not installed")
  file <- withr::local_tempfile(fileext = ".png")
  viz_export$save_plot_export(
    fixture_plot(),
    file,
    "png",
    width_cm = 10,
    aspect = 0.6,
    dpi = 300
  )
  out <- system2("identify", c("-format", "%x", file), stdout = TRUE)
  # ImageMagick reports in its own default unit (pixels/cm here); 300 dpi is
  # 300/2.54 px/cm.
  expect_lt(abs(as.numeric(out) - 300 / 2.54), 0.5)
})

test_that("vector and non-PNG raster formats are left untouched", {
  # The pHYs fix is PNG-specific: JPEG/TIFF already write their own resolution
  # metadata (JFIF density, XResolution/YResolution — confirmed independently),
  # and vector formats have no pixel grid to attach one to.
  for (format in c("jpeg", "tiff", "pdf", "svg")) {
    file <- withr::local_tempfile(fileext = paste0(".", format))
    viz_export$save_plot_export(fixture_plot(), file, format, width_cm = 10, dpi = 300)
    expect_true(file.exists(file) && file.size(file) > 0, info = format)
  }
})

# A PNG's IHDR bit depth and colour type. Colour type 3 is a palette image,
# which would mean the figure's colours had been quantised on the way out.
png_header <- function(file) {
  raw_bytes <- readBin(file, "raw", 33L)
  list(bit_depth = as.integer(raw_bytes[25]), colour_type = as.integer(raw_bytes[26]))
}

# The Compression tag (259) of a TIFF's first image, read from the file's own
# IFD: 1 = none, 5 = LZW (lossless), 7 = JPEG (lossy).
tiff_compression <- function(file) {
  raw_bytes <- readBin(file, "raw", file.size(file))
  big <- identical(rawToChar(raw_bytes[1:2]), "MM")
  uint <- function(at, n) {
    b <- as.integer(raw_bytes[at:(at + n - 1L)])
    if (!big) b <- rev(b)
    sum(b * 256^((n - 1L):0))
  }
  ifd <- uint(5L, 4L) + 1L
  for (k in seq_len(uint(ifd, 2L))) {
    entry <- ifd + 2L + (k - 1L) * 12L
    if (uint(entry, 2L) == 259) {
      return(uint(entry + 8L, 2L))
    }
  }
  NA_integer_
}

test_that("PNG and TIFF exports are compressed losslessly", {
  png_file <- withr::local_tempfile(fileext = ".png")
  viz_export$save_plot_export(fixture_plot(), png_file, "png", width_cm = 8, dpi = 150)
  header <- png_header(png_file)
  expect_identical(header$bit_depth, 8L)
  expect_true(header$colour_type %in% c(2L, 6L)) # truecolour, not a palette

  tiff_file <- withr::local_tempfile(fileext = ".tiff")
  viz_export$save_plot_export(fixture_plot(), tiff_file, "tiff", width_cm = 8, dpi = 150)
  expect_identical(tiff_compression(tiff_file), 5) # LZW
})

test_that("the hint says whether a raster format is lossless", {
  expect_match(viz_export$export_hint("ggplot", "png", 10, 300), "lossless")
  expect_match(viz_export$export_hint("ggplot", "tiff", 10, 300), "lossless")
  expect_match(viz_export$export_hint("ggplot", "jpeg", 10, 300), "lossy")
  expect_match(viz_export$export_hint("widget", "png", NA, 4000), "lossless")
  expect_match(viz_export$export_hint("widget", "jpeg", NA, 4000), "lossy")
  expect_false(grepl("loss", viz_export$export_hint("ggplot", "pdf", 10, 300)))
})

test_that("resolved_dpi caps a request that would not fit in memory", {
  # 60 cm at 1200 dpi is ~28000 px across; the DPI comes down to fit rather than
  # letting the device fail on allocation.
  expect_lt(viz_export$resolved_dpi(60, 1, 1200), 1200)
  expect_identical(viz_export$resolved_dpi(60, 1, 1200) * 60 / 2.54 <= 20000, TRUE)
  # A request that already fits is passed through untouched.
  expect_identical(viz_export$resolved_dpi(12, 0.6, 300), 300)
})

test_that("write_data_uri refuses an empty or absent capture", {
  file <- withr::local_tempfile(fileext = ".png")
  expect_false(viz_export$write_data_uri(NULL, file))
  expect_false(viz_export$write_data_uri("", file))
  expect_false(viz_export$write_data_uri(NA_character_, file))
})

test_that("write_data_uri decodes a data URI to its bytes", {
  file <- withr::local_tempfile(fileext = ".png")
  # "hello" in base64.
  expect_true(viz_export$write_data_uri("data:image/png;base64,aGVsbG8=", file))
  expect_identical(rawToChar(readBin(file, "raw", 5)), "hello")
})

test_that("the hint states what each format will actually produce", {
  # A raster file is a pixel count — that is what a submission limit or a
  # slide is stated in — plus the dpi that says how it relates to the width
  # asked for. 10 cm at 300 dpi is 1181 px; half that aspect, 591.
  raster <- viz_export$export_hint("ggplot", "png", 10, 300, 0.5)
  expect_match(raster, "1181 . 591 px")
  expect_match(raster, "300 dpi")
  expect_false(grepl("cm", raster, fixed = TRUE))

  # A vector file is the same drawing at any size, so it is described by the
  # size it is drawn at — the figure width a journal asks for — and quoting a
  # DPI for a PDF is not a detail, it is wrong.
  pdf <- viz_export$export_hint("ggplot", "pdf", 10, 300)
  expect_match(pdf, "vector")
  expect_match(pdf, "10.0 . 6.2 cm")
  expect_false(grepl("dpi", pdf, fixed = TRUE))

  expect_match(viz_export$export_hint("widget", "png", NA, 4000), "4,000")
  expect_match(viz_export$export_hint("widget", "html", NA, 4000), "Interactive")
})

test_that("export file names are date-stamped and filesystem-safe", {
  name <- viz_export$export_filename("amr class", "png")
  expect_identical(name, paste0(Sys.Date(), "_amr_class.png"))
})

test_that("each engine kind offers only formats it can actually write", {
  # The widget engines have no server-side plot object, so no vector format can
  # be offered for them; HTML is their lossless export instead.
  expect_length(intersect(
    viz_export$export_formats$widget,
    viz_export$vector_formats
  ), 0L)
  expect_true("html" %in% viz_export$export_formats$widget)
  expect_false("html" %in% viz_export$export_formats$ggplot)
})

test_that("an unknown format is refused rather than silently written", {
  expect_error(impl$.device_for("webp", 300), "Unsupported export format")
})

test_that("the sizes offered are the pages a figure is actually made for", {
  ids <- vapply(viz_export$export_sizes, `[[`, character(1), "id")
  expect_identical(anyDuplicated(ids), 0L)
  for (sz in viz_export$export_sizes) {
    expect_true(sz$width_cm >= 4 && sz$width_cm <= 60, info = sz$id)
    expect_true(nzchar(sz$label), info = sz$id)
  }
  # A journal column is the tight one, so it has to be there: it is the size at
  # which a figure's type is most likely to end up too small to read.
  expect_true("column" %in% ids)
})

test_that("export_size looks a size up by id, or returns NULL", {
  expect_identical(viz_export$export_size("double")$width_cm, 18)
  expect_null(viz_export$export_size("no-such-size"))
})

test_that("size and resolution are separate choices in the modal", {
  # They answer different questions — how big the figure is *made*, and how
  # finely that figure is rasterised — and the four bundled presets named it
  # after neither.
  ggplot_modal <- as.character(viz_export$export_modal(identity, "e", "ggplot"))
  widget_modal <- as.character(viz_export$export_modal(identity, "e", "widget"))

  expect_true(grepl("e_size", ggplot_modal, fixed = TRUE))
  expect_true(grepl("e_quality", ggplot_modal, fixed = TRUE))
  # A widget has no physical size of its own, only a pixel width.
  expect_false(grepl("e_size", widget_modal, fixed = TRUE))
  expect_true(grepl("e_quality", widget_modal, fixed = TRUE))
  # The resolution control is wrapped so it can be hidden for vector output.
  expect_true(grepl("e_quality_wrap", ggplot_modal, fixed = TRUE))
})

test_that("every size is offered as a choice in the modal", {
  html <- as.character(viz_export$export_modal(identity, "e", "ggplot"))
  for (sz in viz_export$export_sizes) {
    expect_true(grepl(sz$label, html, fixed = TRUE), info = sz$id)
  }
})

test_that("the format picker spans the same width as the preset row", {
  # pickerInput's own container is a fixed-width form-group by default
  # (bootstrap-select's stock CSS caps it at 220px) unless told otherwise, so
  # without an explicit width it renders narrower than the preset buttons
  # beneath it — the two rows visibly disagreeing on how wide "full width"
  # is. `width=` here reaches the same .form-group wrapper the preset row's
  # own `width=` reaches on its outer div, so both actually agree.
  html <- as.character(viz_export$export_modal(identity, "e", "ggplot"))
  # Newer shinyWidgets versions add a class of their own to the wrapper.
  expect_match(
    html,
    '<div class="form-group shiny-input-container[^"]*" style="width:100%;">'
  )
})

test_that("the modal footer commits or abandons the export", {
  html <- as.character(viz_export$export_modal(identity, "e", "ggplot"))
  expect_true(grepl("e_save", html, fixed = TRUE))
  expect_true(grepl("e_cancel", html, fixed = TRUE))
  # The download target belongs to the sidebar, not here — removeModal() would
  # destroy it before the server ever clicks it. Matched on the exact id, since
  # "e_filetype" contains "e_file".
  expect_false(grepl("id=\"e_file\"", html, fixed = TRUE))
})

test_that("reopening the modal restores the choices last made", {
  # Shiny keeps an input's value after its UI is removed, but re-rendering the
  # control resets it to its declaration — so the values have to be handed back
  # in, or every export would start from the defaults again.
  html <- as.character(viz_export$export_modal(
    identity,
    "e",
    "ggplot",
    values = list(filetype = "svg", size = "poster", quality = "Journal")
  ))
  expect_true(grepl("<option value=\"svg\" selected>", html, fixed = TRUE))
  expect_true(grepl("<option value=\"poster\" selected>", html, fixed = TRUE))
  expect_true(grepl("Journal", html, fixed = TRUE))
})

test_that("a modal reopened on a format without resolution hides the slider", {
  # The server-side toggle only reacts to a format *change*, so the held format
  # has to decide the slider's initial visibility in the markup itself.
  wrap <- function(fmt) {
    html <- as.character(viz_export$export_modal(
      identity,
      "e",
      "widget",
      values = list(filetype = fmt)
    ))
    regmatches(html, regexpr("<div[^>]*e_quality_wrap[^>]*>", html))
  }
  expect_true(grepl("d-none", wrap("html"), fixed = TRUE))
  expect_false(grepl("d-none", wrap("png"), fixed = TRUE))
  expect_false(grepl("d-none", wrap("jpeg"), fixed = TRUE))
})

test_that("Save holds the UI from the click itself, with a short failsafe", {
  # A hold sent from the server would only arrive after a synchronous export
  # had finished, so the button starts it in the browser.
  html <- as.character(viz_export$export_save_button(identity, "e"))
  expect_true(grepl("__ptHoldShield(120000, ", html, fixed = TRUE))
  # Under its own key, which the release names too.
  expect_true(grepl("viz-export", html, fixed = TRUE))
  expect_true(grepl("'viz-export'", viz_export$export_release_js, fixed = TRUE))
})

test_that("Save is disabled, with its reason on hover, only when blocked", {
  blocked <- as.character(
    viz_export$export_save_button(identity, "e", "No HTML here.")
  )
  expect_true(grepl("disabled", blocked, fixed = TRUE))
  # The title sits on the wrapper: a disabled button never receives the hover.
  expect_true(grepl("<span class=\"d-inline-block\" title=\"No HTML here.\">",
                    blocked, fixed = TRUE))

  open <- as.character(viz_export$export_save_button(identity, "e"))
  expect_false(grepl("disabled", open, fixed = TRUE))
  expect_false(grepl("title=", open, fixed = TRUE))
})

test_that("the sidebar panel is just a trigger plus the download target", {
  html <- as.character(viz_export$export_panel(identity, "e"))
  expect_true(grepl("e_open", html, fixed = TRUE))
  expect_true(grepl("e_file", html, fixed = TRUE))
  expect_false(grepl("e_filetype", html, fixed = TRUE))
})

test_that("an engine that knows its own size is not asked for one", {
  # The tree draws on a canvas that already has a physical width, and every
  # type size on it was fitted to that canvas. Offering a second width means
  # either rebuilding the design — a different figure from the one on screen —
  # or printing this one at a size it was not designed for.
  fixed <- as.character(
    viz_export$export_modal(identity, "e", "ggplot", sizes = FALSE)
  )
  expect_false(grepl("e_size", fixed, fixed = TRUE))
  # What is left is still asked for: the file format and, for a raster, how
  # finely that one figure is rasterised.
  expect_true(grepl("e_filetype", fixed, fixed = TRUE))
  expect_true(grepl("e_quality", fixed, fixed = TRUE))
})

test_that("a fixed-size export describes the figure on screen", {
  # "Exactly as displayed" was a promise the modal keeps by construction: an
  # engine that knows its own size is never offered another one, so the hint
  # has nothing left to say beyond the size itself.
  raster <- viz_export$export_hint("ggplot", "png", 14, 300, 0.5)
  vector <- viz_export$export_hint("ggplot", "pdf", 14, 300, 0.5)

  expect_match(raster, "1654 . 827 px")
  expect_match(raster, "300 dpi", fixed = TRUE)
  expect_match(vector, "14.0", fixed = TRUE)
  expect_match(vector, "vector", fixed = TRUE)
  expect_false(grepl("Exactly as displayed", raster, fixed = TRUE))
})

test_that("an HTML export is one self-contained file and needs no pandoc", {
  # The desktop builds ship no pandoc (PHYL-138): hide any installed one.
  withr::local_envvar(RSTUDIO_PANDOC = "", PATH = "")
  file <- withr::local_tempfile(fileext = ".html")
  viz_export$save_widget_html(leaflet::addMarkers(leaflet::leaflet(), 0, 0), file)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_false(grepl('(src|href)="lib/', html))
  expect_match(html, 'src="data:application/javascript;base64,', fixed = TRUE)
  # leaflet.css's images are inlined too, not left pointing at a folder.
  css <- regmatches(html, regexpr('href="data:text/css;base64,[^"]+', html))
  expect_false(grepl("url\\((['\"]?)images/", rawToChar(base64enc::base64decode(
    sub('^href="data:text/css;base64,', "", css)
  ))))
})

test_that("a browser capture is stamped with the resolution it prints at", {
  png <- withr::local_tempfile(fileext = ".png")
  grDevices::png(png, 40, 24)
  grid::grid.newpage()
  grDevices::dev.off()
  viz_export$write_image_dpi(png, "png", 598)
  expect_equal(png_dpi(png)$x, 598)

  # As Chromium opens a JPEG: a JFIF header with no physical density.
  jpeg <- withr::local_tempfile(fileext = ".jpeg")
  head <- as.raw(c(0xff, 0xd8, 0xff, 0xe0, 0, 16, 0x4a, 0x46, 0x49, 0x46, 0, 1, 1, 0, 0, 1, 0, 1, 0, 0))
  writeBin(head, jpeg)
  viz_export$write_image_dpi(jpeg, "jpeg", 598)
  out <- readBin(jpeg, "raw", 99)
  expect_identical(out[14:18], as.raw(c(1, 598 %/% 256, 598 %% 256, 598 %/% 256, 598 %% 256)))
  expect_identical(out[-(14:18)], head[-(14:18)])
})

test_that("a widget drawn for a page is described by its size on paper", {
  hint <- viz_export$export_hint("widget", "png", 18, 4000, page = list(width_in = 170 / 25.4, aspect = 0.6))
  expect_match(hint, "170 \u00d7 102 mm \u00b7 4000 \u00d7 2400 px \u00b7 598 dpi", fixed = TRUE)
})
