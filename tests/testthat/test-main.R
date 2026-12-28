box::use(
  shiny[MockShinySession, testServer],
  testthat[expect_identical, expect_null, expect_true, test_that],
)
box::use(
  app / logic / session_restart,
  app/main[server],
)

# Shiny's mock session has no Host or Origin header; these come from `origin`.
page_from <- function(origin) {
  session <- MockShinySession$new()
  unlockBinding("request", session)
  rm("request", envir = session)
  makeActiveBinding(
    "request",
    function(value) list(HTTP_HOST = "127.0.0.1:4321", HTTP_ORIGIN = origin),
    session
  )
  session
}

test_that("main server works", {
  testServer(server, session = page_from("http://127.0.0.1:4321"), {
    # No database is loaded and no typing run is active, so the navbar
    # spinner renders nothing (see output$typing_indicator's definition).
    expect_null(output$typing_indicator$html)
  })
})

test_that("a page from elsewhere gets no session", {
  state <- environment(session_restart$begin_session)$.state
  active <- state$active
  foreign <- page_from("https://evil.example")
  testServer(server, session = foreign, {
    expect_true(session$isClosed())
    # Not counted: the app stops when the last session it counts has ended.
    expect_identical(state$active, active)
  })
})
