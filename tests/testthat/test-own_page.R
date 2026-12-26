box::use(
  testthat[expect_false, expect_true, test_that],
)
box::use(
  app / logic / own_page[is_own_page],
)

req <- function(host = "127.0.0.1:4321", origin = paste0("http://", host)) {
  list(HTTP_HOST = host, HTTP_ORIGIN = origin)
}

test_that("the app's own page is let in", {
  expect_true(is_own_page(req(), token = ""))
  expect_true(is_own_page(req("localhost:4321"), token = ""))
  expect_true(is_own_page(req("[::1]:4321"), token = ""))
})

test_that("a page from elsewhere is refused", {
  for (origin in c(
    "https://evil.example", "null", "file://", "http://127.0.0.1.evil.example",
    "http://localhost.evil.example:4321", "http://evil.example/http://localhost",
    "http://localhost:4321@evil.example"
  )) {
    expect_false(is_own_page(req(origin = origin), token = ""))
  }
  expect_false(is_own_page(req("evil.example:4321", "http://localhost:4321"), token = ""))
  # Browsers always send both.
  expect_false(is_own_page(list(HTTP_HOST = "localhost:4321"), token = ""))
  expect_false(is_own_page(list(HTTP_ORIGIN = "http://localhost:4321"), token = ""))
})

test_that("a launcher's token is required", {
  expect_true(is_own_page(req(), "?token=abc", "abc"))
  expect_true(is_own_page(req(), "?x=1&token=abc", "abc"))
  expect_false(is_own_page(req(), "", "abc"))
  expect_false(is_own_page(req(), "?token=ab", "abc"))
  expect_false(is_own_page(req(origin = "https://evil.example"), "?token=abc", "abc"))
})
