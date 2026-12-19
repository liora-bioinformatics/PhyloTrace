box::use(
  jsonlite[toJSON],
  shiny[testServer],
  testthat[expect_false, expect_identical, expect_true, skip, skip_on_os, test_that],
  withr[local_options, local_tempdir],
)
box::use(
  app / logic / dialog_memory,
  app / view / file_dialog,
)

norm <- function(path) normalizePath(path, winslash = "/")

# A config folder of its own for each test, so nothing touches the user's.
local_config <- function(env = parent.frame()) {
  dir <- local_tempdir(.local_envir = env)
  local_options(phylotrace.config_dir = dir, phylotrace.file_root = "", .local_envir = env)
  dir
}

test_that("a remembered folder is recalled after the app restarts", {
  local_config()
  work <- norm(local_tempdir())
  expect_identical(dialog_memory$recall("app-typing-genome_file"), NA_character_)
  expect_true(dialog_memory$remember("app-typing-genome_file", work))
  expect_identical(dialog_memory$recall("app-typing-genome_file"), work)
  # Each dialog keeps its own folder.
  expect_identical(dialog_memory$recall("app-landing-db_pick"), NA_character_)
})

test_that("a deleted or renamed folder gives way to its nearest existing parent", {
  local_config()
  work <- norm(local_tempdir())
  gone <- file.path(work, "run1", "assemblies")
  dialog_memory$remember("d", gone)
  expect_identical(dialog_memory$recall("d"), work)
})

test_that("an unreachable folder is given up on, not walked up", {
  probe <- function(path) NA
  expect_identical(dialog_memory$nearest_dir("/mnt/share/data", probe), NA_character_)
})

test_that("walking up never ends at the bare file system root", {
  skip_on_os("windows")
  expect_identical(
    dialog_memory$nearest_dir("/no-such-folder-phylotrace/a/b"),
    NA_character_
  )
})

test_that("a folder that cannot be listed gives way to its parent", {
  skip_on_os("windows")
  work <- norm(local_tempdir())
  locked <- file.path(work, "locked")
  dir.create(locked)
  Sys.chmod(locked, "000")
  on.exit(Sys.chmod(locked, "755"), add = TRUE)
  # root reads anything, so the case only holds for an ordinary user.
  if (file.access(locked, 4L) == 0L) {
    skip("running as a user who can read any folder")
  }
  expect_identical(dialog_memory$nearest_dir(locked), work)
})

test_that("a folder outside the dialogs' root is ignored", {
  local_config()
  root <- norm(local_tempdir())
  outside <- norm(local_tempdir())
  dialog_memory$remember("d", outside)
  local_options(phylotrace.file_root = root)
  expect_identical(dialog_memory$recall("d"), NA_character_)
})

test_that("an entry written on another platform is ignored", {
  dir <- local_config()
  work <- norm(local_tempdir())
  other <- if (.Platform$OS.type == "windows") "unix" else "windows"
  entry <- list(path = work, platform = other)
  writeLines(
    toJSON(list(version = 1L, dirs = list(d = entry)), auto_unbox = TRUE),
    file.path(dir, "file-dialogs.json")
  )
  expect_identical(dialog_memory$recall("d"), NA_character_)
  # A Windows path is not a path here, whatever the entry claims.
  if (.Platform$OS.type != "windows") {
    dialog_memory$remember("w", "C:/Users/someone/Documents")
    expect_identical(dialog_memory$recall("w"), NA_character_)
  }
})

test_that("a corrupt or odd settings file is read as empty and then replaced", {
  dir <- local_config()
  store <- file.path(dir, "file-dialogs.json")
  work <- norm(local_tempdir())
  for (junk in c("{not json", "[1, 2]", '{"dirs": "x"}', '{"dirs": {"d": 5}}', "")) {
    writeLines(junk, store)
    expect_identical(dialog_memory$recall("d"), NA_character_, info = junk)
  }
  expect_true(dialog_memory$remember("d", work))
  expect_identical(dialog_memory$recall("d"), work)
})

test_that("a config folder that cannot be written is not an error", {
  dir <- local_config()
  blocker <- file.path(dir, "a-file")
  file.create(blocker)
  local_options(phylotrace.config_dir = file.path(blocker, "sub"))
  expect_false(dialog_memory$remember("d", norm(local_tempdir())))
})

test_that("only the most recently used dialogs are kept", {
  local_config()
  work <- norm(local_tempdir())
  for (i in 1:105) dialog_memory$remember(paste0("d", i), work)
  expect_identical(dialog_memory$recall("d1"), NA_character_)
  expect_identical(dialog_memory$recall("d105"), work)
})

test_that("the dialog reopens where it was last used, unless the caller's start wins", {
  local_config()
  first <- norm(local_tempdir())
  db_dir <- norm(local_tempdir())
  file.create(file.path(first, "genome.fasta"))

  testServer(file_dialog$server, args = list(mode = "file"), {
    session$setInputs(open = 1)
    session$setInputs(path = file.path(first, "genome.fasta"))
    expect_identical(session$returned(), file.path(first, "genome.fasta"))
  })
  # A new session, as after a restart: the folder of the picked file.
  testServer(file_dialog$server, args = list(mode = "file"), {
    session$setInputs(open = 1)
    expect_identical(current(), first)
  })
  # A caller's start folder still wins over the remembered one.
  testServer(file_dialog$server, args = list(mode = "file", start = function() db_dir), {
    session$setInputs(open = 1)
    expect_identical(current(), db_dir)
  })
  # Not remembered when the caller opts out.
  testServer(file_dialog$server, args = list(mode = "file", remember = FALSE), {
    session$setInputs(open = 1)
    expect_false(identical(current(), first))
  })
})
