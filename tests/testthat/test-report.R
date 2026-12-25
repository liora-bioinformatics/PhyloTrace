box::use(
  later[later, run_now],
  shiny[reactive, reactiveVal, testServer],
  testthat[expect_equal, expect_false, expect_identical, expect_match, expect_true, test_that],
  withr[local_tempfile],
)
box::use(
  app / logic / report,
  app / view / report[dialog = server],
)

PAYLOAD <- "<img src=x onerror=alert(1)>\"'</script>"

read_file <- function(path) {
  x <- rawToChar(readBin(path, "raw", file.size(path)))
  Encoding(x) <- "UTF-8"
  x
}

# Runs the event loop until nothing is left to do.
drain <- function() while (run_now(0)) NULL

step <- function(title, run, section = "s") {
  list(section = section, section_title = "Section", title = title, run = run)
}

test_that("every block escapes what it is given", {
  p <- stats::setNames(PAYLOAD, PAYLOAD)
  html <- c(
    report$esc(PAYLOAD),
    report$remark_html(PAYLOAD),
    report$facts_html(p),
    report$table_html(data.frame(a = PAYLOAD), PAYLOAD),
    report$terms_html(p),
    report$block_html(PAYLOAD),
    report$figure_html("iVBORw0KGgoAAA", PAYLOAD, PAYLOAD)
  )
  expect_false(any(grepl("<img src=x|</script>|\"'", html)))
  expect_identical(report$esc(c(NA, "", "a")), c("\u2013", "\u2013", "a"))
  expect_true(validUTF8(report$esc("a\xff")))
})

test_that("only an image can become a figure", {
  for (b64 in list("data:,", NA_character_, NULL, 'iVBORw0KGgo" onload="x', "PHN2Zz4=")) {
    expect_true(inherits(try(report$figure_html(b64, "t"), silent = TRUE), "try-error"))
  }
  expect_match(report$figure_html("/9j/4AAQ", "t"), "data:image/jpeg;base64,/9j/4AAQ", fixed = TRUE)
})

test_that("the file stands alone, drops empty sections and allows its own script only", {
  file <- local_tempfile(fileext = ".html")
  report$write_report(file, "T\u00fcbingen", "Kind", c("a", PAYLOAD), list(
    list(id = "one", title = "One \u00e4", html = c("<p>", "</p>")),
    list(id = "none", title = "None", html = "")
  ))
  html <- read_file(file)
  expect_match(html, "T\u00fcbingen", fixed = TRUE)
  expect_false(grepl('"#none"', html, fixed = TRUE))
  expect_false(grepl("<img src=x", html, fixed = TRUE))
  # Nothing is loaded from anywhere.
  expect_false(grepl('(src|href)="(?!data:|#)', html, perl = TRUE))

  js <- sub(".*<script>(.*)</script>.*", "\\1", html)
  hash <- openssl::base64_encode(as.raw(openssl::sha256(charToRaw(enc2utf8(js)))))
  expect_match(html, paste0("script-src 'sha256-", hash, "'"), fixed = TRUE)
})

test_that("a failing step leaves a remark and the rest is run", {
  seen <- NULL
  shown <- character(0)
  report$run_steps(
    list(
      step("a", function() "A"),
      step("b", function() stop("no <b>")),
      step("c", function() "C", "other")
    ),
    active = function() TRUE,
    progress = function(value, label) shown <<- c(shown, paste(value, label)),
    done = function(sections, failed) seen <<- list(sections, failed)
  )
  # Nothing has run yet: each step waits for its turn.
  expect_identical(shown, "0 a")
  drain()
  expect_identical(shown, c("0 a", "33 b", "67 c", "100 Writing the file"))
  expect_identical(seen[[2]], "b")
  expect_identical(names(seen[[1]]), c("s", "other"))
  expect_identical(seen[[1]]$s$html[1], "A")
  expect_match(seen[[1]]$s$html[2], "b could not be added: no &lt;b&gt;", fixed = TRUE)
})

test_that("a run ends at the step where it is cancelled", {
  ran <- character(0)
  on <- TRUE
  report$run_steps(
    list(
      step("a", function() ran <<- c(ran, "a")),
      step("b", function() {
        on <<- FALSE
        ran <<- c(ran, "b")
      }),
      step("c", function() ran <<- c(ran, "c"))
    ),
    active = function() on,
    progress = function(value, label) NULL,
    done = function(sections, failed) ran <<- c(ran, "done")
  )
  drain()
  expect_identical(ran, c("a", "b"))
})

test_that("the dialog's marks decide what is built, and a run can be repeated", {
  asked <- NULL
  reset <- reactiveVal(0)
  els <- data.frame(
    id = c("a", "b", "c", "d"),
    group = "G",
    label = "L",
    hint = "",
    default = c(TRUE, TRUE, FALSE, TRUE),
    unavailable = c(NA, NA, NA, "gone")
  )
  testServer(
    dialog,
    args = list(
      title = "T",
      elements = function() els,
      build = function(selected, input) {
        asked <<- selected
        list(title = "T", kind = "K", meta = "m", steps = list(step("x", function() "<p>x</p>")))
      },
      filename = function() "r.html",
      reset = reset
    ),
    {
      session$setInputs(open = 1)
      session$setInputs(create = 1)
      expect_identical(asked, c("a", "b"))
      drain()
      first <- output$file
      expect_match(read_file(first), "<p>x</p>", fixed = TRUE)
      expect_identical(basename(first), "r.html")

      session$setInputs(mark = list(id = "b", on = FALSE))
      session$setInputs(mark = list(id = "c", on = TRUE))
      expect_match(as.character(session$getReturned()$toggle("b")), 'aria-pressed="false"')
      old <- current$file
      session$setInputs(create = 2)
      expect_identical(asked, c("a", "c"))
      # Cancelled before its first step: the finished report stays.
      session$setInputs(cancel = 1)
      drain()
      expect_identical(current$file, old)

      session$setInputs(create = 3)
      drain()
      expect_false(file.exists(old))
      expect_true(file.exists(current$file))

      reset(1)
      session$flushReact()
      session$setInputs(create = 4)
      expect_identical(asked, c("a", "b"))
      drain()
    }
  )
})
