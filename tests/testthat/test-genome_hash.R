box::use(
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_null,
    expect_true,
    test_that
  ],
  withr[local_tempdir, with_envvar, with_options],
)
box::use(
  app / logic / genome_hash[
    GENOME_HASH_ALGORITHM,
    check_genomes,
    genome_digest,
    genome_check_alive,
    genome_digests,
    genome_hash_map,
    hash_genomes_to,
    read_genome_check,
    resolve_hash_workers,
    sha512t24u,
    start_genome_check,
    stop_genome_check,
    store_genome_hash
  ],
  app / logic / database_functions[remove_isolates],
  app / logic / db_export[export_database],
  app / logic / db_import[
    classify_isolate_collisions,
    default_resolutions,
    merge_databases
  ],
)

# Two records whose content is fixed across every fixture below; only their
# presentation (headers, wrapping, case, order) varies.
C1 <- "ACGTACGTNNNNGGGGCCCCAAAATTTT"
C2 <- "TTTTGGGGCCCCAAAACGTACGTAGGCA"

fasta <- function(dir, name, lines) {
  path <- file.path(dir, name)
  writeLines(lines, path)
  path
}

# An empty database file, so store_genome_hash() has something to attach to.
scratch_db <- function(dir) {
  path <- file.path(dir, "scratch.db")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "CREATE TABLE placeholder (a)")
  DBI::dbDisconnect(con)
  path
}

test_that("sha512t24u reproduces the GA4GH specification test vector", {
  # ga4gh:SQ.aKF498dAxcJAqme6QYQ7EZ07-fiw8Kw2 — if this ever changes, our
  # per-contig digests have stopped being refget identifiers.
  expect_identical(sha512t24u(charToRaw("ACGT")), "aKF498dAxcJAqme6QYQ7EZ07-fiw8Kw2")
  expect_identical(sha512t24u("ACGT"), "aKF498dAxcJAqme6QYQ7EZ07-fiw8Kw2")
  expect_identical(nchar(sha512t24u(charToRaw("ACGT"))), 32L)
})

test_that("the digest ignores headers, wrapping, case and contig order", {
  dir <- local_tempdir()

  plain <- fasta(dir, "plain.fa", c(">c1", C1, ">c2", C2))

  # Same sequences: different headers, reversed order, lowercase, re-wrapped,
  # and a blank line thrown in.
  dressed <- fasta(dir, "dressed.fa", c(
    ">NODE_2_length_28_cov_11.7 whatever",
    tolower(substr(C2, 1, 10)),
    tolower(substr(C2, 11, 28)),
    "",
    ">NODE_1_length_28_cov_9.3",
    tolower(C1)
  ))

  a <- genome_digest(plain)
  b <- genome_digest(dressed)

  expect_identical(a$genome_digest, b$genome_digest)
  expect_identical(a$n_contigs, 2L)
  expect_identical(b$n_contigs, 2L)
  expect_equal(a$total_length, nchar(C1) + nchar(C2))

  # ...but the raw file bytes did change, which is the point of keeping both.
  expect_false(identical(a$file_sha256, b$file_sha256))
  expect_identical(a$algorithm, GENOME_HASH_ALGORITHM)
})

test_that("normalization pins the digest across case, N, CRLF and stray characters", {
  # The expected value was computed before .normalize() switched regex engines
  # (PHYL-146). Any change here silently re-identifies every stored assembly.
  dir <- local_tempdir()
  pinned <- "o1i4kUBxHB8Cf8YJ_rlAEycCBmyW4GOO"

  plain <- fasta(dir, "plain.fa", c(">c1", C1, ">c2", C2))

  messy <- file.path(dir, "messy.fa")
  writeBin(charToRaw(paste0(paste(c(
    ">x",
    "acgt-acgt nnnn*GGGG",
    "cccc1aaaa.tttt",
    ">y",
    "tttt\tGGGGCCCC",
    "aaaacgtacgtaggca"
  ), collapse = "\r\n"), "\r\n")), messy)

  expect_identical(genome_digest(plain)$genome_digest, pinned)
  expect_identical(genome_digest(messy)$genome_digest, pinned)
})

test_that("a single changed base changes the digest", {
  dir <- local_tempdir()
  mutated <- paste0(substr(C1, 1, 27), "A")

  a <- genome_digest(fasta(dir, "a.fa", c(">c1", C1, ">c2", C2)))
  b <- genome_digest(fasta(dir, "b.fa", c(">c1", mutated, ">c2", C2)))

  expect_false(identical(a$genome_digest, b$genome_digest))
})

test_that("empty records are dropped rather than changing identity", {
  dir <- local_tempdir()

  a <- genome_digest(fasta(dir, "a.fa", c(">c1", C1, ">c2", C2)))
  b <- genome_digest(fasta(dir, "b.fa", c(">c1", C1, ">empty", "", ">c2", C2)))

  expect_identical(a$genome_digest, b$genome_digest)
  expect_identical(b$n_contigs, 2L)
})

test_that("duplicate contigs are part of the identity", {
  # `sorted_sequences` keeps duplicates, so an assembly carrying the same contig
  # twice must not collapse onto the one-copy assembly.
  dir <- local_tempdir()

  once <- genome_digest(fasta(dir, "once.fa", c(">c1", C1)))
  twice <- genome_digest(fasta(dir, "twice.fa", c(">c1", C1, ">c1_dup", C1)))

  expect_false(identical(once$genome_digest, twice$genome_digest))
  expect_identical(twice$n_contigs, 2L)
})

test_that("unreadable or non-FASTA input yields NULL, not an error", {
  dir <- local_tempdir()

  expect_null(genome_digest(file.path(dir, "absent.fa")))
  expect_null(genome_digest(fasta(dir, "notes.txt", c("just", "text"))))
  expect_null(genome_digest(fasta(dir, "headers.fa", c(">c1", ">c2"))))
  expect_null(genome_digest(NULL))
  expect_null(genome_digest(NA_character_))
})

test_that("store_genome_hash creates the table and re-typing replaces the row", {
  dir <- local_tempdir()
  db <- scratch_db(dir)
  file <- fasta(dir, "S1.fa", c(">c1", C1, ">c2", C2))

  expect_true(store_genome_hash(db, "S1", file))

  row <- qdf(db, "SELECT * FROM genome_hashes")
  expect_identical(nrow(row), 1L)
  expect_identical(row$isolate, "S1")
  expect_identical(row$algorithm, GENOME_HASH_ALGORITHM)
  expect_identical(row$n_contigs, 2L)
  expect_identical(nchar(row$genome_digest), 32L)
  expect_identical(nchar(row$file_sha256), 64L)

  # `isolate` is the primary key: a second run must replace, not accumulate.
  expect_true(store_genome_hash(db, "S1", file))
  expect_identical(q1(db, "SELECT COUNT(*) FROM genome_hashes"), 1L)
})

test_that("store_genome_hash is best-effort on bad input", {
  dir <- local_tempdir()
  db <- scratch_db(dir)
  file <- fasta(dir, "S1.fa", c(">c1", C1))

  expect_false(store_genome_hash(file.path(dir, "no.db"), "S1", file))
  expect_false(store_genome_hash(db, NA_character_, file))
  expect_false(store_genome_hash(db, "S1", file.path(dir, "absent.fa")))
  expect_identical(
    q1(db, "SELECT COUNT(*) FROM sqlite_master WHERE name = 'genome_hashes'"),
    0L
  )
})

test_that("store_genome_hash accepts a precomputed digest without re-reading", {
  dir <- local_tempdir()
  db <- scratch_db(dir)
  file <- fasta(dir, "S1.fa", c(">c1", C1))
  digest <- genome_digest(file)

  # File removed first: if it were re-read, this could not succeed.
  unlink(file)
  expect_true(store_genome_hash(db, "S1", file, digest = digest))
  expect_identical(
    q1(db, "SELECT genome_digest FROM genome_hashes"),
    digest$genome_digest
  )
})

test_that("genome_digest can skip the raw-file checksum", {
  dir <- local_tempdir()
  file <- fasta(dir, "S1.fa", c(">c1", C1, ">c2", C2))

  full <- genome_digest(file)
  lean <- genome_digest(file, with_file_sha256 = FALSE)

  # Only file_sha256 differs; the content digest and measures are untouched.
  expect_true(is.na(lean$file_sha256))
  expect_identical(nchar(full$file_sha256), 64L)
  expect_identical(lean$genome_digest, full$genome_digest)
  expect_identical(lean$n_contigs, full$n_contigs)
  expect_equal(lean$total_length, full$total_length)
})

test_that("store_genome_hash backfills a checksum-less precomputed digest", {
  # The pre-run check hands over a digest computed with_file_sha256 = FALSE; the
  # stored row must still carry the same real file checksum a full hash writes.
  dir <- local_tempdir()
  db <- scratch_db(dir)
  file <- fasta(dir, "S1.fa", c(">c1", C1))
  lean <- genome_digest(file, with_file_sha256 = FALSE)
  expect_true(is.na(lean$file_sha256))

  store_genome_hash(db, "LEAN", file, digest = lean)
  store_genome_hash(db, "FULL", file)

  rows <- qdf(db, "SELECT isolate, file_sha256 FROM genome_hashes ORDER BY isolate")
  expect_identical(nchar(rows$file_sha256), c(64L, 64L))
  expect_identical(rows$file_sha256[[1]], rows$file_sha256[[2]])
})

test_that("genome_digests matches the serial path whatever the worker count", {
  dir <- local_tempdir()
  files <- c(
    fasta(dir, "A.fa", c(">c1", C1, ">c2", C2)),
    fasta(dir, "B.fa", c(">c1", paste0(substr(C1, 1, 27), "A"))),
    file.path(dir, "gone.fa"),
    fasta(dir, "notes.txt", c("plain", "text"))
  )

  serial <- genome_digests(files, workers = 1L)
  parcel <- genome_digests(files, workers = 3L)

  expect_identical(parcel, serial)
  # Unreadable / non-FASTA inputs come back as NULL, keeping the list aligned.
  expect_null(serial[[3]])
  expect_null(serial[[4]])
  expect_identical(
    vapply(serial[1:2], `[[`, character(1), "genome_digest"),
    vapply(files[1:2], function(f) genome_digest(f)$genome_digest, character(1),
      USE.NAMES = FALSE)
  )
})

test_that("the background check's file reproduces genome_digests", {
  dir <- local_tempdir()
  files <- c(
    fasta(dir, "A.fa", c(">c1", C1, ">c2", C2)),
    file.path(dir, "gone.fa"),
    fasta(dir, "B.fa", c(">c1", C2))
  )
  out <- file.path(dir, "out.tsv")
  hash_genomes_to(files, out, workers = 1L)

  expected <- genome_digests(files, with_file_sha256 = FALSE)
  expect_identical(read_genome_check(out), expected)
  # Only the digests after `from` come back.
  expect_identical(read_genome_check(out, from = 2L), expected[3])
  expect_identical(read_genome_check(out, from = 3L), list())

  # A line the worker is still writing is left for the next read.
  cat("abc\t1", file = out, append = TRUE)
  expect_identical(read_genome_check(out), expected)

  expect_identical(read_genome_check(file.path(dir, "not-yet.tsv")), list())
  hash_genomes_to(character(0), out, workers = 1L)
  expect_identical(read_genome_check(out), list())
})

test_that("start_genome_check hashes in a background R process", {
  dir <- local_tempdir()
  files <- c(
    fasta(dir, "A.fa", c(">c1", C1, ">c2", C2)),
    file.path(dir, "gone.fa")
  )
  job <- start_genome_check(files)
  job$procs[[1]]$wait(60000)

  expect_identical(job$procs[[1]]$get_exit_status(), 0L)
  expect_identical(
    read_genome_check(job$out),
    genome_digests(files, with_file_sha256 = FALSE)
  )
  stop_genome_check(job)
  expect_false(any(file.exists(c(job$files, job$out, job$stderr))))
  expect_identical(stop_genome_check(NULL), character(0))
})

test_that("a check split over several processes keeps the file order", {
  dir <- local_tempdir()
  files <- vapply(1:7, function(i) {
    fasta(dir, paste0(i, ".fa"), c(">c1", strrep(C1, i)))
  }, character(1))
  files[4] <- file.path(dir, "gone.fa")
  expected <- genome_digests(files, with_file_sha256 = FALSE)

  job <- start_genome_check(files, processes = 3L)
  expect_identical(length(job$procs), 3L)
  for (p in job$procs) p$wait(60000)
  expect_false(genome_check_alive(job))
  expect_identical(read_genome_check(job$out), expected)
  expect_identical(read_genome_check(job$out, from = 5L), expected[6:7])

  # The second process (files 2 and 5) is behind: nothing past file 4 counts.
  writeLines(readLines(job$out[2])[1], job$out[2])
  expect_identical(read_genome_check(job$out), expected[1:4])
  stop_genome_check(job)
  expect_false(any(file.exists(c(job$files, job$out, job$stderr))))
})

test_that("a check is over once one of its processes has failed", {
  dir <- local_tempdir()
  files <- vapply(1:2, function(i) {
    fasta(dir, paste0(i, ".fa"), c(">c1", C1))
  }, character(1))
  job <- start_genome_check(files, processes = 2L)
  expect_true(genome_check_alive(job))
  job$procs[[2]]$kill()
  job$procs[[2]]$wait(5000)
  expect_false(genome_check_alive(job))
  stop_genome_check(job)
})

test_that("only a check without fork() is split over processes", {
  env <- environment(start_genome_check)
  fork_state <- env$.fork_state
  saved <- fork_state$ok
  on.exit(fork_state$ok <- saved, add = TRUE)

  with_options(list(phylotrace.hash_workers = 6L), {
    fork_state$ok <- FALSE
    expect_identical(env$.check_processes(1L), 1L)
    expect_identical(env$.check_processes(7L), 1L)
    expect_identical(env$.check_processes(8L), 2L)
    expect_identical(env$.check_processes(500L), 6L)
    fork_state$ok <- TRUE
    expect_identical(env$.check_processes(500L), 1L)
  })
})

test_that("resolve_hash_workers leaves headroom and never over-forks", {
  # Assumes fork() is available, which the ambient session may not agree
  # with - RStudio and Positron both make .can_fork() probe FALSE (see
  # .can_fork()'s hostile_frontend check), which would otherwise clamp every
  # call below to 1 regardless of n_items/override and make this test a
  # tautology when run from either front-end. Force the cached verdict so the
  # test exercises the actual headroom/cap/override arithmetic everywhere.
  fork_state <- environment(resolve_hash_workers)$.fork_state
  saved <- fork_state$ok
  on.exit(fork_state$ok <- saved, add = TRUE)
  fork_state$ok <- TRUE

  expect_identical(resolve_hash_workers(1L), 1L)
  expect_identical(resolve_hash_workers(0L), 1L)
  expect_identical(resolve_hash_workers(NA_integer_), 1L)

  # Never more workers than items, and never every core.
  w <- resolve_hash_workers(3L)
  expect_true(w >= 1L && w <= 3L)

  # A bigger reserve can only ever hand back the same count or fewer.
  big_n <- 1000L
  expect_true(
    resolve_hash_workers(big_n, reserve = 4L, cap = big_n) <=
      resolve_hash_workers(big_n, reserve = 1L, cap = big_n)
  )
  # The cap is a hard ceiling.
  expect_true(resolve_hash_workers(big_n, cap = 3L) <= 3L)

  with_options(list(phylotrace.hash_workers = 2L), {
    expect_identical(resolve_hash_workers(50L), 2L)
    expect_identical(resolve_hash_workers(1L), 1L)
  })
  with_options(list(phylotrace.hash_workers = 99L), {
    expect_identical(resolve_hash_workers(4L), 4L)
  })
})

test_that("resolve_hash_workers stays serial where fork() is unavailable", {
  # Positron / RStudio hard-error on fork rather than degrading, so mclapply
  # must never be reached there - not even when an override asks for workers.
  fork_state <- environment(resolve_hash_workers)$.fork_state
  saved <- fork_state$ok
  on.exit(fork_state$ok <- saved, add = TRUE)

  fork_state$ok <- NULL # force a re-probe against the faked environment
  with_envvar(c(POSITRON = "1"), {
    expect_identical(resolve_hash_workers(500L), 1L)
    with_options(list(phylotrace.hash_workers = 8L), {
      expect_identical(resolve_hash_workers(500L), 1L)
    })
  })
  fork_state$ok <- NULL # don't leak the faked verdict to later tests
})

test_that("genome_hash_map is empty for databases without the table", {
  dir <- local_tempdir()
  expect_identical(length(genome_hash_map(scratch_db(dir))), 0L)
  expect_identical(length(genome_hash_map(file.path(dir, "absent.db"))), 0L)
})

test_that("check_genomes separates the four interesting outcomes", {
  dir <- local_tempdir()
  db <- scratch_db(dir)

  s1 <- fasta(dir, "S1.fa", c(">c1", C1, ">c2", C2))
  renamed <- file.path(dir, "S1_copy.fa")
  file.copy(s1, renamed)
  s2 <- fasta(dir, "S2.fa", c(">c1", paste0(substr(C1, 1, 27), "A")))

  store_genome_hash(db, "S1", s1)

  out <- check_genomes(
    db,
    strains = c("S1", "S1_copy", "S2", "S1"),
    files = c(s1, renamed, s2, s2),
    known_strains = c("S1")
  )

  # Same name, same assembly - a genuine re-run.
  expect_identical(out$status[1], "retype")
  # Free name, but the assembly is already stored under S1. The name is what
  # decides typeability, so this stays "new"; the twin is reported in `other`.
  expect_identical(out$status[2], "new")
  expect_identical(out$other[2], "S1")
  # Neither the name nor the assembly is on record.
  expect_identical(out$status[3], "new")
  expect_true(is.na(out$other[3]))
  # The name exists but was typed from a different assembly - pyMLST would
  # reject this file and its data would vanish silently.
  expect_identical(out$status[4], "name_conflict")
})

test_that("a taken name is never masked by a content match elsewhere", {
  # Regression test: the content check used to run first and win, so a file
  # that was BOTH a name conflict and a copy of some third isolate came back as
  # a content duplicate - which reads as typeable. Those files were queued and
  # then rejected one by one by `wgMLST add`, burning a full cgMLST + classical
  # MLST + AMR pass each. The name axis has to be decided on its own.
  dir <- local_tempdir()
  db <- scratch_db(dir)

  taken <- fasta(dir, "TAKEN.fa", c(">c1", C1))
  third <- fasta(dir, "THIRD.fa", c(">c1", C2))
  store_genome_hash(db, "TAKEN", taken)
  store_genome_hash(db, "THIRD", third)

  # Name "TAKEN" is in use, and the file offered for it holds THIRD's assembly.
  out <- check_genomes(
    db,
    strains = "TAKEN",
    files = third,
    known_strains = c("TAKEN", "THIRD")
  )

  expect_identical(out$status, "name_conflict")
  # The content match is still reported - it just does not override the verdict.
  expect_identical(out$other, "THIRD")
})

test_that("check_genomes reports 'name_untracked' for isolates predating digests", {
  # The majority state for existing databases: the isolate is on record but its
  # assembly never was. This must never be reported as a mismatch.
  dir <- local_tempdir()
  db <- scratch_db(dir)
  file <- fasta(dir, "OLD.fa", c(">c1", C1))

  out <- check_genomes(db, "OLD", file, known_strains = c("OLD"))
  expect_identical(out$status, "name_untracked")
  expect_true(is.na(out$other))
})

test_that("digests survive an export / import round trip", {
  # The whole point of recording a digest is that it travels: a receiving lab
  # must be able to check an isolate came from the assembly it thinks it did.
  dir <- local_tempdir()

  src <- file.path(dir, "src.db")
  build_db(src, default_local(), metadata = meta_df(c("A", "B")))
  store_genome_hash(src, "A", fasta(dir, "A.fa", c(">c1", C1, ">c2", C2)))
  store_genome_hash(src, "B", fasta(dir, "B.fa", c(">c1", C2)))
  before <- genome_hash_map(src)

  # Export carries genome_hashes unconditionally, filtered to the selection.
  shared <- file.path(dir, "shared.db")
  export_database(src, shared, "A", "sample_collection_date")

  expect_identical(genome_hash_map(shared)[["A"]], before[["A"]])
  expect_identical(length(genome_hash_map(shared)), 1L)

  # ...and import merges it into a database that has never seen the table.
  local <- file.path(dir, "local.db")
  build_db(local, list(ref = ref_alleles()), metadata = NULL)

  suppressMessages(merge_databases(
    local,
    shared,
    default_resolutions(classify_isolate_collisions(local, shared)),
    metadata_cols = "sample_collection_date",
    backup = FALSE
  ))

  expect_identical(genome_hash_map(local)[["A"]], before[["A"]])
})

test_that("importing the same isolate twice leaves one digest row", {
  # `isolate` is the primary key, so an overwritten isolate must end up with the
  # peer's digest on a single row rather than two rows or a PK error.
  dir <- local_tempdir()

  peer <- file.path(dir, "peer.db")
  build_db(peer, default_local(), metadata = meta_df(c("A", "B")))
  store_genome_hash(peer, "A", fasta(dir, "A.fa", c(">c1", C1)))

  local <- file.path(dir, "local.db")
  build_db(local, default_local(), metadata = meta_df(c("A", "B")))
  store_genome_hash(local, "A", fasta(dir, "A_old.fa", c(">c1", C2)))

  suppressMessages(merge_databases(
    local,
    peer,
    data.frame(
      ext_isolate = "A",
      action = "overwrite",
      final_isolate = "A",
      stringsAsFactors = FALSE
    ),
    metadata_cols = "sample_collection_date",
    backup = FALSE
  ))

  expect_identical(q1(local, "SELECT COUNT(*) FROM genome_hashes"), 1L)
  expect_identical(genome_hash_map(local)[["A"]], genome_hash_map(peer)[["A"]])
})

test_that("removing an isolate removes its digest", {
  # A stale row would make a later isolate of the same name read as a re-type of
  # the deleted one, which is exactly the confusion this feature exists to end.
  dir <- local_tempdir()
  db <- file.path(dir, "db.db")
  build_db(db, default_local(), metadata = meta_df(c("A", "B")))

  store_genome_hash(db, "A", fasta(dir, "A.fa", c(">c1", C1)))
  store_genome_hash(db, "B", fasta(dir, "B.fa", c(">c1", C2)))

  remove_isolates(db, "A")

  expect_identical(names(genome_hash_map(db)), "B")
})

test_that("check_genomes tolerates unreadable files and empty input", {
  dir <- local_tempdir()
  db <- scratch_db(dir)

  out <- check_genomes(db, "GONE", file.path(dir, "absent.fa"))
  expect_identical(nrow(out), 1L)
  expect_true(is.na(out$digest))

  expect_identical(nrow(check_genomes(db, character(0), character(0))), 0L)
})
