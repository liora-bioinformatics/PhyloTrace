box::use(
  testthat[expect_equal, expect_match, expect_null, expect_s3_class, test_that],
)
box::use(
  app / logic / app_meta[
    APP_RELEASE_STAGE,
    APP_RELEASE_STAGE_NOTE,
    APP_VERSION,
    app_version_label,
    release_stage_badge
  ],
)

test_that("PhyloTrace is labelled as a beta release", {
  expect_equal(APP_RELEASE_STAGE, "Beta")
  expect_equal(app_version_label(), paste0("v", APP_VERSION, " (Beta)"))
})

test_that("the version label drops the stage once there is none", {
  expect_equal(app_version_label("2.0.0", NULL), "v2.0.0")
  expect_equal(app_version_label("2.0.0", ""), "v2.0.0")
  expect_equal(app_version_label("2.0.0", "Beta"), "v2.0.0 (Beta)")
})

test_that("the stage badge carries its explanation and disappears without a stage", {
  badge <- release_stage_badge("Beta", class = "ms-2")
  expect_s3_class(badge, "shiny.tag")
  html <- as.character(badge)
  expect_match(html, ">Beta</span>", fixed = TRUE)
  expect_match(html, "ms-2", fixed = TRUE)
  expect_match(html, APP_RELEASE_STAGE_NOTE, fixed = TRUE)
  expect_null(release_stage_badge(NULL))
  expect_null(release_stage_badge(""))
})
