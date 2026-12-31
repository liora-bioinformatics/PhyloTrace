box::use(
  app / logic / ui_hold,
  shiny[actionButton],
  shinyjs[disabled],
)

# A stand-in session that records the custom messages sent through it.
recording_session <- function() {
  sent <- list()
  list(
    sendCustomMessage = function(type, message) {
      sent[[length(sent) + 1L]] <<- list(type = type, message = message)
    },
    sent = function() sent
  )
}

test_that("hold_on_click marks the button with its key and failsafe", {
  html <- as.character(ui_hold$hold_on_click(actionButton("go", "Go"), "k1"))
  expect_true(grepl('data-pt-hold="k1"', html, fixed = TRUE))
  expect_true(grepl(
    sprintf('data-pt-hold-max="%d"', ui_hold$CLICK_HOLD_MS),
    html,
    fixed = TRUE
  ))

  short <- as.character(
    ui_hold$hold_on_click(actionButton("go", "Go"), "k1", max_ms = 5000)
  )
  expect_true(grepl('data-pt-hold-max="5000"', short, fixed = TRUE))
})

test_that("hold_on_click keeps a disabled button disabled", {
  html <- as.character(
    ui_hold$hold_on_click(disabled(actionButton("go", "Go")), "k1")
  )
  expect_true(grepl("disabled", html, fixed = TRUE))
  expect_true(grepl('data-pt-hold="k1"', html, fixed = TRUE))
})

test_that("hold_ui and release_ui send keyed messages", {
  s <- recording_session()
  ui_hold$hold_ui("k1", session = s)
  ui_hold$hold_ui("k2", max_ms = 3000, session = s)
  ui_hold$release_ui("k1", session = s)

  sent <- s$sent()
  expect_length(sent, 3L)
  expect_true(all(vapply(sent, `[[`, "", "type") == "pt-shield-hold"))
  expect_identical(sent[[1]]$message, list(key = "k1", hold = TRUE))
  expect_identical(
    sent[[2]]$message,
    list(key = "k2", hold = TRUE, max = 3000L)
  )
  expect_identical(sent[[3]]$message, list(key = "k1", hold = FALSE))
})

test_that("without a session, hold and release do nothing", {
  expect_silent(ui_hold$hold_ui("k1", session = NULL))
  expect_silent(ui_hold$release_ui("k1", session = NULL))
})

test_that("with_ui_hold releases however the expression ends", {
  s <- recording_session()
  expect_identical(ui_hold$with_ui_hold("k1", 42, session = s), 42)

  expect_error(
    ui_hold$with_ui_hold("k2", stop("boom"), session = s),
    "boom"
  )

  holds <- vapply(s$sent(), function(m) m$message$hold, logical(1))
  keys <- vapply(s$sent(), function(m) m$message$key, "")
  expect_identical(holds, c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(keys, c("k1", "k1", "k2", "k2"))
})

test_that("hold_until holds now and returns the release for its key", {
  s <- recording_session()
  release <- ui_hold$hold_until("k1", max_ms = 3000, session = s)
  ui_hold$hold_ui("k2", session = s)
  expect_length(s$sent(), 2L)

  release()
  sent <- s$sent()
  expect_identical(sent[[1]]$message, list(key = "k1", hold = TRUE, max = 3000L))
  expect_identical(sent[[3]]$message, list(key = "k1", hold = FALSE))
})

test_that("hold_until_flushed holds now and releases once the flush is over", {
  s <- recording_session()
  flushed <- NULL
  s$onFlushed <- function(fun, once) flushed <<- fun
  ui_hold$hold_until_flushed("k1", session = s)
  expect_length(s$sent(), 1L)

  flushed()
  expect_identical(s$sent()[[2]]$message, list(key = "k1", hold = FALSE))
})
