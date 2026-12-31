box::use(
  testthat[expect_false, expect_identical, expect_match, expect_null, expect_true, test_that],
  withr[defer, local_envvar, local_tempdir],
)

# Load a copy of app/logic/platform.R, or of app/view/platform_ui.R, from a
# folder of its own: with or without the file a build adds, whatever this
# checkout has.
load_hooks <- function(module, addition = NULL, env = parent.frame()) {
  root <- local_tempdir(.local_envir = env)
  sources <- c("app/logic/platform.R", "app/logic/app_meta.R", "app/view/platform_ui.R")
  for (file in sources) {
    dir.create(dirname(file.path(root, file)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(getOption("box.path")[[1]], file), file.path(root, file))
  }
  if (!is.null(addition)) {
    file <- c(platform = "logic/desktop_tools.R", platform_ui = "view/desktop_ui.R")[[module]]
    writeLines(addition, file.path(root, "app", file))
  }
  old <- options(box.path = root)
  defer(options(old), envir = env)
  if (module == "platform") {
    box::use(app / logic / platform)
    platform
  } else {
    box::use(app / view / platform_ui)
    platform_ui
  }
}

test_that("without a build's own file, tools run through conda and bash", {
  local_envvar(CONDA_EXE = "/opt/conda/bin/conda")
  hooks <- load_hooks("platform")

  cmd <- hooks$pymlst_command("wgMLST", c("create", "x.db"), env = "PhyloTrace")
  expect_identical(cmd$command, "/opt/conda/bin/conda")
  expect_identical(
    cmd$args,
    c("run", "--no-capture-output", "-n", "PhyloTrace", "wgMLST", "create", "x.db")
  )

  script <- file.path(local_tempdir(), "typing.sh")
  file.create(script)
  cmd <- hooks$typing_command(c("--", "g.fa"), "g.fa", "a log", script, "/wd", "/bin/bash")
  expect_identical(cmd$command, "/bin/bash")
  expect_match(cmd$args[[2]], ">> 'a log' 2>&1", fixed = TRUE)
  expect_identical(cmd$args[-(1:2)], c(normalizePath(script), "--", "g.fa"))
  expect_identical(cmd$wd, "/wd")

  # Nothing is handed over: every step takes what new_staging() returned.
  staging <- hooks$new_staging()
  expect_null(staging)
  expect_null(hooks$open_staging(staging))
  expect_null(hooks$merge_staged(staging, "x.db", "S1", retry = FALSE, log = stop))
  expect_null(hooks$close_staging(staging))
  expect_null(hooks$kill_tools(NULL))
})

test_that("a build's own file replaces only the functions it has", {
  hooks <- load_hooks(
    "platform",
    c("#' @export", "pymlst_command <- function(tool, args, env) \"own\"")
  )
  expect_identical(hooks$pymlst_command("wgMLST", "create", env = "x"), "own")
  expect_null(hooks$new_staging())
})

test_that("without a build's own file, the page shows PhyloTrace's own look", {
  hooks <- load_hooks("platform_ui")
  expect_null(hooks$page_head())
  expect_match(as.character(hooks$navbar_title()), "navbar-title")
  expect_match(as.character(hooks$version_label()), "navbar-version")
  expect_match(as.character(hooks$quit_button("app-quit")), "id=\"app-quit\"")
  expect_match(paste(as.character(hooks$splash()), collapse = ""), "waiter-splash")
  expect_true(hooks$require_tools(NULL, amr = TRUE, context = "database"))
})

test_that("a build can take parts of the page away", {
  hooks <- load_hooks(
    "platform_ui",
    c(
      "#' @export", "quit_button <- function(id) NULL",
      "#' @export", "require_tools <- function(session, amr = FALSE, context = \"typing\") FALSE"
    )
  )
  expect_null(hooks$quit_button("app-quit"))
  expect_false(hooks$require_tools(NULL))
  expect_match(as.character(hooks$navbar_title()), "navbar-title")
})
