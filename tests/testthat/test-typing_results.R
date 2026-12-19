# The cgMLST badge of the Typing Results table carries the reason a strain was
# not (or only partly) added, now that the table has no Detail column (PHYL-129).

box::use(
  testthat[expect_false, expect_identical, expect_match, expect_true, test_that],
)
box::use(
  app / view / typing,
)

impl <- attr(typing, "namespace")

test_that("the results table has no Detail column", {
  names <- vapply(impl$results_columns, function(col) col$name, character(1))
  expect_false("Detail" %in% names)
})

test_that("an Error badge carries its reason, escaped, with an info icon", {
  html <- impl$cg_badge("Error", "Error: <bad> & \"quoted\"")
  expect_match(html, "text-bg-danger", fixed = TRUE)
  expect_match(html, 'data-bs-toggle="tooltip"', fixed = TRUE)
  expect_match(
    html,
    'title="Error: &lt;bad&gt; &amp; &quot;quoted&quot;"',
    fixed = TRUE
  )
  expect_match(html, "circle-info", fixed = TRUE)
  expect_false(grepl("<bad>", html, fixed = TRUE))
})

test_that("Incompatible, Duplicate and terminated Added rows carry a reason", {
  for (status in c("Incompatible", "Duplicate", "Added")) {
    expect_true(grepl("tooltip", impl$cg_badge(status, "why"), fixed = TRUE))
  }
})

test_that("badges that say it all get no tooltip", {
  for (status in c("Pending", "Running", "Stopped")) {
    expect_identical(
      impl$cg_badge(status, "Run terminated."),
      impl$status_badge(status)
    )
  }
  expect_identical(impl$cg_badge("Added", ""), impl$status_badge("Added"))
  expect_identical(
    impl$cg_badge("Error", NA_character_),
    impl$status_badge("Error")
  )
})
