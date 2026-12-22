box::use(
  bslib[page_navbar],
  testthat[expect_true, test_that],
)
box::use(
  app / view / database,
)

impl <- attr(database, "namespace")

test_that("the Database Browser is a navbar menu with one tab per interface", {
  html <- as.character(page_navbar(id = "tabs", database$ui("database")))
  # main.R inserts the other tabs after the menu, by this value.
  expect_true(grepl('<a[^>]*dropdown-toggle[^>]*data-value="database_panel"', html))
  for (item in impl$db_menu) {
    tab <- sprintf('data-bs-toggle="tab" data-value="%s"', item$value)
    expect_true(grepl(tab, html, fixed = TRUE))
    expect_true(grepl(sprintf('id="database-%s', item$value), html, fixed = TRUE))
  }
})
