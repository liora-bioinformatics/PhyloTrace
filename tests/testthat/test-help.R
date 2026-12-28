box::use(
  shiny[NS, testServer],
  testthat[expect_equal, expect_false, expect_true, test_that],
)
box::use(
  app / logic / help_content[help_page],
  app / view / help,
)

impl <- attr(help, "namespace")

has <- function(tag, text) grepl(text, as.character(tag), fixed = TRUE)

test_that("the general Help page points to support", {
  page <- help_page("getting_help")
  expect_true(has(page, "data-report-issue"))
  expect_true(has(page, "mailto:info@phylotrace.com"))
})

test_that("the Clusters page carries what the card hints no longer say", {
  page <- help_page("cgmlst_clusters")
  # The three settings, each named where the tooltip now only gestures.
  expect_true(has(page, "Allelic distance"))
  expect_true(has(page, "Completeness gate"))
  expect_true(has(page, "Missing values"))
  # The two names and the promise each one makes.
  expect_true(has(page, "Label"))
  expect_true(has(page, "Anchor"))
  # And the caveat a bare threshold invites.
  expect_true(has(page, "not a conclusion"))
})

test_that("an unregistered topic says so rather than failing", {
  expect_true(has(help_page("no_such_topic"), "no help for this part"))
})

test_that("only the module variant of the button floats", {
  expect_true(has(help$ui("h"), "help-fab"))
  expect_false(has(help$ui("h", variant = "navbar"), "help-fab"))
  expect_true(has(help$ui("h", variant = "tab"), "help-tab"))
})

test_that("the database check is disabled with the reason it cannot run", {
  ns <- NS("h")
  expect_false(has(impl$diagnosis_section(ns, NULL), "disabled"))
  blocked <- impl$diagnosis_section(ns, "Load a database first.")
  expect_true(has(blocked, "disabled"))
  expect_true(has(blocked, "Load a database first."))
})

test_that("the Help page starts the database check", {
  runs <- 0L
  asked <- 0L
  diagnose <- list(
    run = function() runs <<- runs + 1L,
    blocked = function() {
      asked <<- asked + 1L
      NULL
    }
  )
  testServer(help$server, args = list(topic = "getting_help", diagnose = diagnose), {
    session$setInputs(open = 1)
    expect_equal(asked, 1L)
    session$setInputs(check_integrity = 1)
    expect_equal(runs, 1L)
  })
})
