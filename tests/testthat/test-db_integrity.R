# Damaged databases are built by overwriting one page of a healthy one, the way
# a torn write leaves it: one leaf page of the `ix_souche_gene_seqid` index, or
# one leaf page of the `mlst` table.

box::use(
  DBI[dbConnect, dbDisconnect, dbExecute, dbGetQuery, dbWriteTable],
  RSQLite[SQLite],
  testthat[expect_equal, expect_false, expect_gt, expect_identical, expect_length],
  testthat[expect_match, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / db_integrity,
)

GENES <- sprintf("g%03d", 1:40)
ISOLATES <- sprintf("ISO%03d", 1:200)

healthy_db <- function(dir) {
  set.seed(1)
  alleles <- lapply(c("ref", ISOLATES), function(s) {
    setNames(vapply(GENES, function(g) seqv(paste0(g, sample(4, 1))), ""), GENES)
  })
  names(alleles) <- c("ref", ISOLATES)
  path <- file.path(dir, "db.db")
  build_db(path, alleles, metadata = meta_df(ISOLATES))
  path
}

# Overwrites the middle of one page matching `kind` (0x0D table leaf, 0x0A
# index leaf) whose printable text matches `pattern`.
smash_page <- function(path, kind, pattern) {
  ps <- 4096
  raw <- readBin(path, "raw", file.size(path))
  pages <- Filter(function(i) {
    b <- raw[((i - 1) * ps + 1):(i * ps)]
    b[1] == as.raw(kind) && grepl(pattern, rawToChar(b[b >= as.raw(32) & b < as.raw(127)]))
  }, 2:(length(raw) / ps))
  page <- pages[ceiling(length(pages) / 2)]
  f <- file(path, "r+b")
  seek(f, (page - 1) * ps + 8, rw = "write")
  writeBin(as.raw(rep(0xAB, 200)), f)
  close(f)
  invisible(page)
}

counts_of <- function(d) setNames(d$after$isolates, d$after$table)

test_that("corruption errors are told apart from other database errors", {
  expect_true(db_integrity$is_corruption("database disk image is malformed"))
  expect_true(db_integrity$is_corruption("disk I/O error"))
  expect_true(db_integrity$is_corruption("file is not a database"))
  expect_false(db_integrity$is_corruption("database is locked"))
  expect_false(db_integrity$is_corruption("no such table: mlst"))
})

test_that("a database locked by another writer is not reported as damaged", {
  path <- healthy_db(local_tempdir())
  holder <- dbConnect(SQLite(), path)
  on.exit(dbDisconnect(holder))
  dbExecute(holder, "BEGIN EXCLUSIVE")
  dbExecute(holder, "DELETE FROM metadata WHERE isolate = 'ISO001'")
  withr::local_options(phylotrace.integrity_busy_ms = 50L)
  expect_length(db_integrity$routine_check(path), 0)
  d <- db_integrity$diagnose(path)
  expect_identical(d$kind, "busy")
  expect_true(is.null(d$candidate))
  dbExecute(holder, "ROLLBACK")
})

test_that("a healthy database passes and is not offered a repair", {
  path <- healthy_db(local_tempdir())
  expect_length(db_integrity$routine_check(path), 0)
  d <- db_integrity$diagnose(path)
  expect_identical(d$kind, "ok")
  expect_true(is.null(d$candidate))
  expect_equal(d$counts$isolates[d$counts$table == "mlst"], 200)
})

test_that("a file shorter than its header is caught by the routine check", {
  path <- healthy_db(local_tempdir())
  bytes <- readBin(path, "raw", file.size(path))
  writeBin(bytes[seq_len(length(bytes) - 8 * 4096)], path)
  expect_true(db_integrity$header_check(path)$truncated)
  expect_match(db_integrity$routine_check(path)[1], "cut off")
})

test_that("index-only damage is named and rebuilt without losing an isolate", {
  dir <- local_tempdir()
  path <- healthy_db(dir)
  smash_page(path, 0x0A, "g0[0-9]{2}ISO")

  expect_gt(length(db_integrity$routine_check(path)), 0)
  d <- db_integrity$diagnose(path)
  expect_identical(d$kind, "index")
  expect_true("ix_souche_gene_seqid" %in% d$objects$name)
  expect_length(d$retype, 0)
  expect_true(file.exists(d$candidate))

  kept <- db_integrity$apply_repair(d)
  expect_true(file.exists(kept))
  expect_match(basename(kept), "^db\\.db\\.corrupt-[0-9]{8}-[0-9]{6}$")
  expect_length(db_integrity$routine_check(path), 0)
  con <- dbConnect(SQLite(), path)
  on.exit(dbDisconnect(con))
  expect_equal(dbGetQuery(con, "SELECT count(DISTINCT souche) FROM mlst")[[1]], 201)
})

test_that("table damage is rebuilt, and isolates that lost allele rows are listed for retyping", {
  dir <- local_tempdir()
  path <- healthy_db(dir)
  smash_page(path, 0x0D, "ISO[0-9]{3}g0")

  d <- db_integrity$diagnose(path)
  expect_identical(d$kind, "table")
  expect_true("mlst" %in% d$objects$name)
  expect_gt(length(d$retype), 0)
  expect_identical(d$after_check, "ok")
  # Every table agrees on what is left.
  n <- counts_of(d)
  expect_equal(unname(n[["mlst"]]), 200 - length(d$retype))
  expect_equal(unname(n[["metadata"]]), unname(n[["mlst"]]))

  report <- db_integrity$format_report(d)
  expect_true(any(grepl("mlst", report)))
  expect_true(all(paste0("  ", d$retype) %in% report))

  db_integrity$apply_repair(d)
  expect_length(db_integrity$routine_check(path), 0)
  expect_identical(db_integrity$diagnose(path)$kind, "ok")
})

test_that("records of an isolate without allele calls are flagged and dropped", {
  path <- healthy_db(local_tempdir())
  con <- dbConnect(SQLite(), path)
  dbWriteTable(con, "metadata", meta_df(c("GHOST1", "GHOST2")), append = TRUE)
  dbExecute(con, "CREATE TABLE genome_hashes (isolate TEXT PRIMARY KEY, genome_digest TEXT)")
  dbExecute(con, "INSERT INTO genome_hashes VALUES ('GHOST1', 'x'), ('ISO001', 'y')")
  dbDisconnect(con)

  d <- db_integrity$diagnose(path)
  expect_identical(d$kind, "orphans")
  expect_identical(d$retype, c("GHOST1", "GHOST2"))
  n <- counts_of(d)
  expect_equal(unname(n[c("mlst", "metadata")]), c(200, 200))
  db_integrity$apply_repair(d)
  expect_identical(db_integrity$diagnose(path)$kind, "ok")
})

test_that("a database changed after its diagnosis is not swapped", {
  path <- healthy_db(local_tempdir())
  con <- dbConnect(SQLite(), path)
  dbWriteTable(con, "metadata", meta_df("GHOST"), append = TRUE)
  dbDisconnect(con)
  d <- db_integrity$diagnose(path)
  Sys.sleep(1.1)
  con <- dbConnect(SQLite(), path)
  dbExecute(con, "CREATE TABLE touched (x)")
  dbDisconnect(con)
  expect_match(
    tryCatch(db_integrity$apply_repair(d), error = conditionMessage),
    "changed since"
  )
  db_integrity$discard_candidate(d)
})

test_that("a background check can be cancelled and leaves nothing behind", {
  path <- healthy_db(local_tempdir())
  job <- db_integrity$start_diagnosis(path)
  expect_true(job$proc$is_alive())
  db_integrity$cancel_diagnosis(job)
  Sys.sleep(0.5)
  expect_false(job$proc$is_alive())
  expect_identical(list.files(dirname(path), all.files = TRUE, no.. = TRUE), "db.db")
})

test_that("a background check returns the same diagnosis", {
  path <- healthy_db(local_tempdir())
  smash_page(path, 0x0A, "g0[0-9]{2}ISO")
  job <- db_integrity$start_diagnosis(path)
  job$proc$wait(60000)
  d <- db_integrity$diagnosis_result(job)
  expect_identical(d$kind, "index")
  expect_true(file.exists(d$candidate))
  db_integrity$discard_candidate(d)
})

test_that("the modal flow diagnoses, repairs on confirmation and leaves", {
  integrity_view <- box::use(app / view / db_integrity)
  path <- healthy_db(local_tempdir())
  smash_page(path, 0x0D, "ISO[0-9]{3}g0")
  left <- 0L
  shiny::testServer(
    integrity_view$server,
    args = list(leave = function() left <<- left + 1L),
    {
      api <- session$returned
      api$set_path(path)
      api$flag("Loading the isolate list failed: database disk image is malformed")
      expect_match(api$damaged(), "malformed")
      # A second report does not stack another modal or replace the reason.
      api$flag("something else")
      expect_match(api$damaged(), "malformed")

      session$setInputs(diagnose = 1)
      expect_false(is.null(job()))
      # The diagnosis runs in a background R process, polled once a second.
      for (i in 1:600) {
        Sys.sleep(0.1)
        session$elapse(1000)
        if (is.null(job())) break
      }
      expect_true(is.null(job()))
      expect_true(file.exists(file.path(dirname(path), ".db.db.repair")))
      session$setInputs(repair = 1, confirm_repair = 1)
      expect_length(list.files(dirname(path), "^db\\.db\\.corrupt-"), 1)
      expect_length(db_integrity$routine_check(path), 0)
      session$setInputs(leave_repaired = 1)
      expect_equal(left, 1L)
    }
  )
})
