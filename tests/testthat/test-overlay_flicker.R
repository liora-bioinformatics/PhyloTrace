box::use(
  processx[run],
  testthat[expect_gt, expect_identical, skip_if, test_that],
)

# A loading overlay on a panel whose height is not a whole number of pixels used
# to make both window scrollbars blink for as long as it was up (PB-90, PB-117;
# see .waiter-local in app/styles/main.scss). It shows only at some window
# sizes, so looking at the app once does not prove it gone. This draws the
# overlay with waiter's own script and the app's compiled CSS in headless Chrome,
# and counts how often the scrollbars come and go.

find_chrome <- function() {
  names <- c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser", "chrome")
  found <- c(Sys.getenv("CHROMOTE_CHROME"), Sys.which(names))
  found <- found[nzchar(found)]
  if (length(found)) found[[1]] else ""
}

read_text <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

# The page: a navbar 57.5px high, as in the app, and a panel filling the rest.
page <- function(css) {
  library_file <- function(...) system.file(..., package = "shiny", mustWork = TRUE)
  paste0(
    "<!DOCTYPE html><html><head><meta charset='utf-8'><style>", css, "</style>",
    "<style>html, body { height: 100%; margin: 0; }
      body { display: flex; flex-direction: column; }
      .bar { flex: 0 0 57.5px; } #panel { flex: 1 1 0; min-height: 0; }</style>",
    "<script>", read_text(library_file("www", "shared", "jquery.min.js")), "</script>",
    "<script>var handlers = {}; window.Shiny = {
      addCustomMessageHandler: function(name, f) { handlers[name] = f; },
      setInputValue: function() {} };</script></head>",
    "<body><div class='bar'></div><div id='panel'></div>",
    "<script>",
    read_text(system.file("packer", "waiter.js", package = "waiter", mustWork = TRUE)),
    "</script><script>
      // Whether the page is too tall for the window. A change resizes the panels,
      // which the page answers with a resize event (bslib's sidebar layout sends
      // one), and on that waiter measures again: with the fault, for ever.
      var root = document.documentElement, changes = 0, shown = false;
      function scrollbars() { return window.innerHeight > root.clientHeight; }
      window.addEventListener('load', function() {
        handlers['waiter-show']({ id: 'panel', html: '<h5>Loading</h5>', color: '#333e48' });
        while (scrollbars() !== shown && changes < 20) {
          shown = !shown;
          changes++;
          window.dispatchEvent(new Event('resize'));
        }
        var overlay = document.querySelector('.waiter-local').getBoundingClientRect();
        var panel = document.getElementById('panel').getBoundingClientRect();
        document.title = 'changes=' + changes + ' covers=' +
          ['top', 'left', 'right', 'bottom'].every(function(side) {
            return Math.abs(overlay[side] - panel[side]) < 0.1;
          });
      });
    </script></body></html>"
  )
}

measure <- function(chrome, css) {
  file <- tempfile(fileext = ".html")
  profile <- tempfile("chrome")
  on.exit(unlink(c(file, profile), recursive = TRUE))
  writeLines(enc2utf8(page(css)), file, useBytes = TRUE)
  out <- run(
    chrome,
    c(
      "--headless=new", "--no-sandbox", "--disable-gpu", "--no-first-run",
      paste0("--user-data-dir=", profile), "--window-size=1279,800",
      "--dump-dom",
      paste0("file://", normalizePath(file, winslash = "/"))
    ),
    timeout = 60
  )$stdout
  title <- regmatches(out, regexpr("<title>changes=[^<]*", out))
  if (!length(title)) {
    stop("Chrome did not finish the measurement.")
  }
  list(
    changes = as.integer(sub(".*changes=([0-9]+).*", "\\1", title)),
    covers = grepl("covers=true", title, fixed = TRUE)
  )
}

test_that("a panel's loading overlay does not make the scrollbars blink", {
  chrome <- find_chrome()
  # The GitHub runners have Chrome, so there a missing one is a failure.
  skip_if(!nzchar(chrome) && !nzchar(Sys.getenv("CI")), "no Chrome found")

  css <- read_text(testthat::test_path("..", "..", "app", "static", "css", "app.min.css"))
  fixed <- measure(chrome, css)
  expect_identical(fixed$changes, 0L)
  # The panel and nothing else: the navbar stays free.
  expect_identical(fixed$covers, TRUE)

  # Without the rule the same page blinks, so the measurement does see it.
  without <- gsub("[^{}]*\\.waiter-local[^{}]*\\{[^{}]*\\}", "", css)
  expect_gt(measure(chrome, without)$changes, 2L)
})
