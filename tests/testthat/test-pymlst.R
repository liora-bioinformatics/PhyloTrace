box::use(
  DBI[dbConnect, dbDisconnect, dbExecute, dbGetQuery],
  RSQLite[SQLite],
  processx[run],
  testthat[expect_false, expect_identical, expect_true, test_that],
  utils[tail],
  withr[local_tempdir],
)
box::use(
  app / logic / pymlst,
)

impl <- attr(pymlst, "namespace")

SCRIPT <- normalizePath(file.path("..", "..", "app", "logic", "loop-pymlst.sh"))

# The exact shape `claMLST search` prints for a genome whose gapA never got
# called: the ST column holds every ST compatible with the six remaining loci.
AMBIGUOUS_STS <- "1953;3684;5029;5510;6853;1384;11;2193;5809;690;3348;1460;7123;7252;6843"

test_that("typing_args asks for classical MLST only with a materialized scheme", {
  args <- function(...) {
    impl$typing_args("/db/x.db", "/genomes/a.fna", 0.95, 0.9, ...)
  }

  # Both halves are needed: the reference path to build into and the folder
  # holding the stored scheme's files. No species is required.
  with_scheme <- args(cla_db = "/tmp/c.db", cla_dir = "/tmp/c.db.scheme")
  expect_true(all(c("-m", "/tmp/c.db", "-M", "/tmp/c.db.scheme") %in% with_scheme))
  expect_false(any(c("-s", "-V") %in% with_scheme))

  no_dir <- args(cla_db = "/tmp/c.db", cla_species = "Enterococcus faecium")
  expect_false(any(c("-m", "-M", "-s") %in% no_dir))

  # Genome paths always sit behind the separator so they cannot be read as flags.
  expect_identical(tail(with_scheme, 2), c("--", "/genomes/a.fna"))
})

test_that("typing_args strips shell syntax from the scheme species and version", {
  # `conda run` rebuilds a command line from its arguments; a database from
  # elsewhere may hold anything in these two stored values.
  args <- impl$typing_args(
    "/db/x.db",
    "/genomes/a.fna",
    0.95,
    0.9,
    cla_db = "/tmp/c.db",
    cla_dir = "/tmp/c.db.scheme",
    cla_species = "Foo $(rm -rf ~) `id` \\ \"bar\" 'baz'\nqux",
    cla_version = "'$'"
  )
  expect_identical(args[match("-s", args) + 1L], "Foo (rm -rf ~) id  bar bazqux")
  # Nothing left of the version, so no flag at all.
  expect_false("-V" %in% args)
})

test_that("typing_args passes the classical search its own thresholds", {
  args <- impl$typing_args(
    "/db/x.db",
    "/genomes/a.fna",
    0.95,
    0.9,
    cla_identity = 0.9,
    cla_coverage = 0.85,
    cla_db = "/tmp/c.db",
    cla_dir = "/tmp/c.db.scheme"
  )

  # The allele-calling pair and the classical pair travel under separate flags,
  # so the script can search the seven classical loci at its own cutoffs.
  expect_identical(args[match("-i", args) + 1L], "0.95")
  expect_identical(args[match("-c", args) + 1L], "0.9")
  expect_identical(args[match("-I", args) + 1L], "0.9")
  expect_identical(args[match("-C", args) + 1L], "0.85")
})

test_that("typing_args defaults the classical thresholds to pyMLST's own", {
  args <- impl$typing_args(
    "/db/x.db",
    "/genomes/a.fna",
    0.95,
    0.9,
    cla_db = "/tmp/c.db",
    cla_dir = "/tmp/c.db.scheme"
  )
  expect_identical(
    args[match("-I", args) + 1L],
    as.character(pymlst$CLA_IDENTITY_DEFAULT)
  )
  expect_identical(
    args[match("-C", args) + 1L],
    as.character(pymlst$CLA_COVERAGE_DEFAULT)
  )
  # pyMLST's own CLI defaults: looser identity for the classical search than for
  # allele calling, same coverage.
  expect_identical(pymlst$CLA_IDENTITY_DEFAULT, 0.9)
  expect_identical(pymlst$CG_IDENTITY_DEFAULT, 0.95)
})

test_that("typing_args omits classical thresholds when no scheme is built", {
  # Nothing to search, so the flags would be meaningless - and their absence is
  # what makes the script fall back to the allele-calling pair.
  args <- impl$typing_args(
    "/db/x.db",
    "/genomes/a.fna",
    0.95,
    0.9
  )
  expect_false(any(c("-I", "-C") %in% args))
})

test_that("clamlst_status reports a single ST with a complete profile as known", {
  expect_identical(
    pymlst$clamlst_status(
      "11",
      "gapA=3,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"
    ),
    "known"
  )
})

test_that("clamlst_status treats an uncalled locus as partial, not a call", {
  expect_identical(
    pymlst$clamlst_status(NA_character_, "gapA=,infB=3,mdh=1"),
    "partial"
  )
  # An ST candidate list next to a missing locus must never read as "known".
  expect_identical(
    pymlst$clamlst_status(
      AMBIGUOUS_STS,
      "gapA=,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"
    ),
    "partial"
  )
})

test_that("clamlst_status flags several STs over a complete profile as ambiguous", {
  expect_identical(
    pymlst$clamlst_status(
      "11;12",
      "gapA=3,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"
    ),
    "ambiguous"
  )
  # Two alleles at one locus leave the profile undecided as well.
  expect_identical(
    pymlst$clamlst_status(
      "",
      "gapA=3;5,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"
    ),
    "ambiguous"
  )
})

test_that("clamlst_status reports a complete but unregistered profile as novel", {
  expect_identical(
    pymlst$clamlst_status("", "gapA=3,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"),
    "novel"
  )
  expect_identical(
    pymlst$clamlst_status(NA_character_, "gapA=new,infB=3,mdh=1"),
    "novel"
  )
})

test_that("clamlst_status returns NA when nothing was called", {
  expect_identical(
    pymlst$clamlst_status(NA_character_, "gapA=,infB=,mdh="),
    NA_character_
  )
  expect_identical(
    pymlst$clamlst_status(NA_character_, NA_character_),
    NA_character_
  )
})

# Two Enterococcus faecium profile rows sharing every allele but pstS, one of
# them carrying the scheme's "locus absent" marker.
EFM_PROFILES <- data.frame(
  ST = c("386", "1421", "17"),
  atpA = c("1", "1", "1"),
  ddl = c("1", "1", "1"),
  gdh = c("1", "1", "1"),
  purK = c("1", "1", "1"),
  gyd = c("1", "1", "1"),
  pstS = c("6", "0", "1"),
  adk = c("1", "1", "1"),
  stringsAsFactors = FALSE
)

test_that("cg_outcome reports allele calling before the strain is finished", {
  # A strain sits at "Running" all through classical MLST and the AMR screen,
  # yet the mother database has already accepted it - which is what decides
  # whether its results may be written.
  results <- data.frame(
    strain = c("a", "b", "c", "d"),
    status = c("Running", "Running", "Pending", "Duplicate"),
    cg_done = c(TRUE, FALSE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
  expect_identical(
    pymlst$cg_outcome(results),
    c("Added", "Running", "Pending", "Duplicate")
  )
})

test_that("cg_outcome never pre-empts a failure verdict", {
  results <- data.frame(
    strain = c("a", "b"),
    status = c("Incompatible", "Error"),
    cg_done = c(TRUE, TRUE),
    stringsAsFactors = FALSE
  )
  expect_identical(pymlst$cg_outcome(results), c("Incompatible", "Error"))
  expect_identical(pymlst$cg_outcome(NULL), character(0))
})

# One strain's allele calling as pyMLST logs it, plus whatever follows.
cg_log <- function(...) {
  c(
    "Processing Strain: s1",
    "[INFO: 2026-12-18 19:03:30,000] found 2350 genes",
    "[INFO: 2026-12-18 19:03:42,810] DONE",
    ...
  )
}

test_that("allele calling is only over once wgMLST add has exited (PHYL-121)", {
  # pyMLST prints DONE before it commits the strain: until the exit line is
  # out, nothing may be keyed to the isolate.
  in_flight <- pymlst$parse_typing_log(cg_log(), "s1")
  expect_false(in_flight$cg_done)
  expect_identical(pymlst$cg_outcome(in_flight), "Running")

  exited <- pymlst$parse_typing_log(cg_log("cgMLST exit: 0"), "s1")
  expect_true(exited$cg_done)
  expect_identical(pymlst$cg_outcome(exited), "Added")
})

test_that("a save that fails after DONE is an error, not an added isolate", {
  # The 2026-12-18 run: DONE, then the commit dies on the shared file.
  failed <- cg_log(
    "sqlite3.OperationalError: disk I/O error",
    "cgMLST exit: 1",
    "Strain elapsed: 12",
    "Strain finished: 19:03:43"
  )
  res <- pymlst$parse_typing_log(failed, "s1")
  expect_identical(res$status, "Error")
  expect_false(res$cg_done)
  expect_true(grepl("status 1", res$detail, fixed = TRUE))

  # Same verdict whichever signal arrives first: a database error while the
  # strain is still running already rules out an early "Added" ...
  live <- pymlst$parse_typing_log(
    cg_log("sqlite3.OperationalError: disk I/O error", "cgMLST exit: 0"),
    "s1"
  )
  expect_false(live$cg_done)
  # ... and one pyMLST swallowed (exit 0) still fails the strain.
  swallowed <- pymlst$parse_typing_log(
    cg_log("database is locked", "cgMLST exit: 0", "Done!"),
    "s1"
  )
  expect_identical(swallowed$status, "Error")

  # A clean run is unaffected.
  clean <- pymlst$parse_typing_log(cg_log("cgMLST exit: 0", "Done!"), "s1")
  expect_identical(clean$status, "Added")
})

test_that("a killed run without an exit line is never called added early", {
  # Killed between DONE and the end of pyMLST's commit: the strain stays
  # "Running", so the stop handler retires it as Stopped, not Added.
  res <- pymlst$parse_typing_log(cg_log(), c("s1", "s2"))
  expect_identical(res$status, c("Running", "Pending"))
  expect_identical(res$cg_done, c(FALSE, FALSE))
})

test_that("strains_with_calls reports only isolates with rows in mlst", {
  db <- file.path(local_tempdir(), "x.db")
  con <- dbConnect(SQLite(), db)
  dbExecute(
    con,
    "CREATE TABLE mlst (id INTEGER PRIMARY KEY, souche TEXT, gene TEXT, seqid INTEGER)"
  )
  dbExecute(
    con,
    "INSERT INTO mlst (souche, gene, seqid) VALUES ('ref', 'g1', 1), ('A', 'g1', 1)"
  )
  dbDisconnect(con)

  expect_identical(pymlst$strains_with_calls(db, c("A", "B")), "A")
  expect_identical(pymlst$strains_with_calls(db, character(0)), character(0))
})

test_that("st_from_profile reads an absent locus as the scheme's zero allele", {
  # pstS is deleted in a large part of the E. faecium population, so the scheme
  # records those STs with pstS = 0 - and claMLST cannot call them at all.
  expect_identical(
    pymlst$st_from_profile(
      "adk=1,atpA=1,ddl=1,gdh=1,gyd=1,pstS=,purK=1",
      EFM_PROFILES
    ),
    "1421"
  )
  # A called pstS still decides on its own.
  expect_identical(
    pymlst$st_from_profile(
      "adk=1,atpA=1,ddl=1,gdh=1,gyd=1,pstS=6,purK=1",
      EFM_PROFILES
    ),
    "386"
  )
})

test_that("st_from_profile refuses anything but a single matching row", {
  # Two loci uncalled: no row carries a zero for both.
  expect_identical(
    pymlst$st_from_profile(
      "adk=1,atpA=1,ddl=1,gdh=1,gyd=,pstS=,purK=1",
      EFM_PROFILES
    ),
    NA_character_
  )
  # An unregistered allele has no profile to match.
  expect_identical(
    pymlst$st_from_profile(
      "adk=99,atpA=1,ddl=1,gdh=1,gyd=1,pstS=,purK=1",
      EFM_PROFILES
    ),
    NA_character_
  )
  expect_identical(
    pymlst$st_from_profile(
      "adk=new,atpA=1,ddl=1,gdh=1,gyd=1,pstS=1,purK=1",
      EFM_PROFILES
    ),
    NA_character_
  )
  # A locus the profile table does not describe.
  expect_identical(
    pymlst$st_from_profile("xyzA=1", EFM_PROFILES),
    NA_character_
  )
  expect_identical(pymlst$st_from_profile("adk=1", NULL), NA_character_)
})

test_that("resolve_clamlst_call keeps the search's own call authoritative", {
  complete <- "adk=1,atpA=1,ddl=1,gdh=1,gyd=1,pstS=6,purK=1"
  expect_identical(
    pymlst$resolve_clamlst_call("386", complete, EFM_PROFILES),
    list(st = "386", status = "known")
  )
  # Undetermined by the search, settled by the profile table.
  expect_identical(
    pymlst$resolve_clamlst_call(
      "386;1421;17",
      "adk=1,atpA=1,ddl=1,gdh=1,gyd=1,pstS=,purK=1",
      EFM_PROFILES
    ),
    list(st = "1421", status = "inferred")
  )
  # Without the profile table the call stays what the search made of it.
  expect_identical(
    pymlst$resolve_clamlst_call(
      "386;1421;17",
      "adk=1,atpA=1,ddl=1,gdh=1,gyd=1,pstS=,purK=1"
    ),
    list(st = NA_character_, status = "partial")
  )
})

test_that("parse_typing_log resolves the ST it can and drops candidate lists", {
  log <- c(
    "Processing Strain: efm1",
    "Classical MLST ST: 386;1421;17",
    "Classical MLST alleles: adk=1,atpA=1,ddl=1,gdh=1,gyd=1,pstS=,purK=1",
    "Strain elapsed: 3",
    "Strain finished: 08:58:03",
    "Done!"
  )

  with_profiles <- pymlst$parse_typing_log(log, "efm1", EFM_PROFILES)
  expect_identical(with_profiles$st, "1421")
  expect_identical(with_profiles$cla_status, "inferred")

  without <- pymlst$parse_typing_log(log, "efm1")
  expect_identical(without$st, NA_character_)
  expect_identical(without$cla_status, "partial")
})

test_that("store_clamlst_results persists an ST only for an unambiguous call", {
  db <- file.path(local_tempdir(), "db.sqlite")
  con <- dbConnect(SQLite(), db)
  dbExecute(con, "CREATE TABLE mlst_type (name TEXT)")
  dbDisconnect(con)

  results <- data.frame(
    strain = c("clean", "gapA_missing"),
    st = c("11", AMBIGUOUS_STS),
    alleles = c(
      "gapA=3,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4",
      "gapA=,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"
    ),
    stringsAsFactors = FALSE
  )
  expect_true(pymlst$store_clamlst_results(db, results))

  con <- dbConnect(SQLite(), db)
  on.exit(dbDisconnect(con), add = TRUE)
  stored <- dbGetQuery(
    con,
    "SELECT DISTINCT isolate, st, status FROM classical_mlst ORDER BY isolate"
  )

  expect_identical(stored$isolate, c("clean", "gapA_missing"))
  expect_identical(stored$st, c("11", NA_character_))
  expect_identical(stored$status, c("known", "partial"))

  # The uncalled locus is dropped, the six that worked are still recorded.
  n_loci <- dbGetQuery(
    con,
    "SELECT COUNT(*) AS n FROM classical_mlst WHERE isolate = 'gapA_missing'"
  )
  expect_identical(n_loci$n, 6L)
  expect_false(any(grepl(";", stored$st, fixed = TRUE), na.rm = TRUE))
})

test_that("store_clamlst_results keeps calls with alleles the reference lacks", {
  # With reference sequences loaded, an allele the reference does not hold - a
  # novel "new" or a multi-hit "3;7" - used to abort the isolate's whole write.
  db <- file.path(local_tempdir(), "db.sqlite")
  con <- dbConnect(SQLite(), db)
  dbExecute(con, "CREATE TABLE mlst_type (name TEXT)")
  dbDisconnect(con)

  results <- data.frame(
    strain = c("novel", "multi"),
    st = c(NA_character_, NA_character_),
    alleles = c("adk=1,sodA=new", "adk=1,sodA=3;7"),
    cla_status = c("novel", "ambiguous"),
    stringsAsFactors = FALSE
  )
  refs <- list(
    sequences = c("adk\t1" = "ACGT", "sodA\t3" = "GGCC", "sodA\t7" = "TTAA"),
    alembic = NA_character_
  )
  expect_true(pymlst$store_clamlst_results(db, results, refs = refs))

  con <- dbConnect(SQLite(), db)
  on.exit(dbDisconnect(con), add = TRUE)
  stored <- dbGetQuery(
    con,
    "SELECT isolate, gene, allele, sequence, status FROM classical_mlst
      ORDER BY isolate, gene"
  )
  expect_identical(stored$isolate, c("multi", "multi", "novel", "novel"))
  expect_identical(stored$allele, c("1", "3;7", "1", "new"))
  expect_identical(stored$sequence, c("ACGT", NA, "ACGT", NA))
  expect_identical(stored$status, c("ambiguous", "ambiguous", "novel", "novel"))
})

test_that("storing one isolate at a time matches storing them in one batch", {
  # Results are banked isolate by isolate while the run is live and swept again
  # at the end, so a strain can be written more than once - it must land as if
  # it had been written once.
  results <- data.frame(
    strain = c("s1", "s2"),
    st = c("11", "42"),
    alleles = rep("gapA=3,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4", 2),
    cla_status = c("known", "known"),
    stringsAsFactors = FALSE
  )

  dir <- local_tempdir()
  fresh_db <- function(name) {
    db <- file.path(dir, name)
    con <- dbConnect(SQLite(), db)
    dbExecute(con, "CREATE TABLE mlst_type (name TEXT)")
    dbDisconnect(con)
    db
  }
  rows <- function(db) {
    con <- dbConnect(SQLite(), db)
    on.exit(dbDisconnect(con), add = TRUE)
    dbGetQuery(
      con,
      "SELECT isolate, gene, allele, st, status FROM classical_mlst
       ORDER BY isolate, gene"
    )
  }

  batch <- fresh_db("batch.sqlite")
  pymlst$store_clamlst_results(batch, results)

  incremental <- fresh_db("incremental.sqlite")
  for (i in seq_len(nrow(results))) {
    pymlst$store_clamlst_results(incremental, results[i, , drop = FALSE])
  }
  # The closing sweep runs over strains that were already written.
  for (i in seq_len(nrow(results))) {
    pymlst$store_clamlst_results(incremental, results[i, , drop = FALSE])
  }

  expect_identical(rows(incremental), rows(batch))
  expect_identical(nrow(rows(incremental)), 14L)
})

test_that("the script builds the reference from the scheme folder it is given", {
  # A stand-in for conda records every command and fakes the reference build,
  # so the script's own argument handling is what is under test.
  dir <- local_tempdir()
  calls <- file.path(dir, "calls.txt")
  fake_conda <- file.path(dir, "conda")
  writeLines(
    c(
      "#!/bin/bash",
      sprintf("echo \"$*\" >> '%s'", calls),
      "[[ \"$4\" == claMLST && \"$5\" == create ]] && touch \"$CLA_TARGET\"",
      "exit 0"
    ),
    fake_conda
  )
  Sys.chmod(fake_conda, "0755")

  scheme_dir <- file.path(dir, "c.db.scheme")
  dir.create(file.path(scheme_dir, "locus"), recursive = TRUE)
  writeLines("ST\tadk\tfumC", file.path(scheme_dir, "profiles.tsv"))
  for (locus in c("adk", "fumC")) {
    writeLines(
      c(paste0(">", locus, "_1"), "ATGTAA"),
      file.path(scheme_dir, "locus", paste0(locus, ".fasta"))
    )
  }
  genome <- file.path(dir, "g1.fna")
  writeLines(c(">c1", "ACGT"), genome)
  cla_db <- file.path(dir, "c.db")

  out <- run(
    pymlst$bash_exe(),
    c(
      SCRIPT,
      impl$typing_args(
        file.path(dir, "x.db"),
        genome,
        0.95,
        0.9,
        cla_db = cla_db,
        cla_dir = scheme_dir,
        cla_species = "Testus organismus",
        cla_version = "2026-11-18"
      )
    ),
    wd = dir,
    env = c("current", CONDA_DEFAULT_ENV = "", CONDA_EXE = fake_conda, CLA_TARGET = cla_db),
    error_on_status = FALSE
  )
  create <- grep("claMLST create", readLines(calls), value = TRUE)
  expect_identical(
    create,
    paste(
      "run -n PhyloTrace claMLST create -f -s Testus organismus -V 2026-11-18",
      cla_db,
      file.path(scheme_dir, "profiles.tsv"),
      file.path(scheme_dir, "locus", "adk.fasta"),
      file.path(scheme_dir, "locus", "fumC.fasta")
    )
  )
  expect_true(grepl("Classical MLST: reference built (2 loci)", out$stdout, fixed = TRUE))
  # The ST search ran against the reference, and the script reports no scheme
  # details of its own - R records those from the stored scheme.
  expect_true(any(grepl("claMLST search", readLines(calls), fixed = TRUE)))
  expect_false(grepl("Classical MLST scheme:", out$stdout, fixed = TRUE))
})

test_that("the script reports wgMLST add's exit status after allele calling", {
  dir <- local_tempdir()
  genome <- file.path(dir, "g1.fna")
  writeLines(c(">c1", "ACGT"), genome)
  # pyMLST logs DONE, then fails to save the strain.
  fake_conda <- file.path(dir, "conda")
  writeLines(
    c(
      "#!/bin/bash",
      "if [[ \"$4\" == wgMLST && \"$5\" == add ]]; then",
      "  echo '[INFO: 2026-12-18 19:03:42,810] DONE'",
      "  echo 'sqlite3.OperationalError: disk I/O error'",
      "  exit 1",
      "fi",
      "exit 0"
    ),
    fake_conda
  )
  Sys.chmod(fake_conda, "0755")

  out <- run(
    pymlst$bash_exe(),
    c(SCRIPT, impl$typing_args(file.path(dir, "x.db"), genome, 0.95, 0.9)),
    wd = dir,
    env = c("current", CONDA_DEFAULT_ENV = "", CONDA_EXE = fake_conda),
    error_on_status = FALSE
  )
  lines <- strsplit(out$stdout, "\n", fixed = TRUE)[[1]]
  expect_true("cgMLST exit: 1" %in% lines)
  expect_true(which(lines == "cgMLST exit: 1") > grep("DONE", lines)[1])
  res <- pymlst$parse_typing_log(lines, "g1")
  expect_identical(res$status, "Error")
})

test_that("a strain pyMLST did not add skips classical MLST and AMR (PB-62)", {
  dir <- local_tempdir()
  genome <- file.path(dir, "g1.fna")
  writeLines(c(">c1", "ACGT"), genome)
  cla_db <- file.path(dir, "c.db")
  file.create(cla_db)
  calls <- file.path(dir, "calls")
  fake_conda <- file.path(dir, "conda")
  writeLines(
    c(
      "#!/bin/bash",
      sprintf("echo \"$*\" >> '%s'", calls),
      "if [[ \"$4\" == wgMLST && \"$5\" == add ]]; then",
      "  echo 'Error: No path was found for the core genome'",
      "  exit 1",
      "fi",
      "exit 0"
    ),
    fake_conda
  )
  Sys.chmod(fake_conda, "0755")

  out <- run(
    pymlst$bash_exe(),
    c(
      SCRIPT,
      impl$typing_args(
        file.path(dir, "x.db"),
        genome,
        0.95,
        0.9,
        cla_db = cla_db,
        amr_env = "amr",
        amr_out = file.path(dir, "amr")
      )
    ),
    wd = dir,
    env = c("current", CONDA_DEFAULT_ENV = "", CONDA_EXE = fake_conda),
    error_on_status = FALSE
  )
  expect_false(any(grepl("claMLST search|abritamr run", readLines(calls))))
  lines <- strsplit(out$stdout, "\n", fixed = TRUE)[[1]]
  res <- pymlst$parse_typing_log(lines, "g1")
  expect_identical(res$status, "Incompatible")
  expect_true(is.na(res$cla_status))
  expect_true(is.na(res$amr_status))
})

test_that("abritamr logs land in the AMR dir, not the database folder (PB-53)", {
  dir <- local_tempdir()
  amr_out <- file.path(dir, "amr")
  dir.create(amr_out)
  genome <- file.path(dir, "g1.fna")
  writeLines(c(">c1", "ACGT"), genome)
  # Like abritamr, every AMR env call drops a log into its working directory.
  fake_conda <- file.path(dir, "conda")
  writeLines(
    c(
      "#!/bin/bash",
      "[[ \" $* \" == *' -n amrenv '* ]] && touch abritamr.log",
      "exit 0"
    ),
    fake_conda
  )
  Sys.chmod(fake_conda, "0755")

  run(
    pymlst$bash_exe(),
    c(
      SCRIPT,
      impl$typing_args(
        file.path(dir, "x.db"),
        "g1.fna",
        0.95,
        0.9,
        amr_env = "amrenv",
        amr_out = amr_out
      )
    ),
    wd = dir,
    env = c("current", CONDA_DEFAULT_ENV = "", CONDA_EXE = fake_conda),
    error_on_status = FALSE
  )
  expect_false(file.exists(file.path(dir, "abritamr.log")))
  expect_true(file.exists(file.path(amr_out, "abritamr.log")))
})

test_that("AMR screening takes paths with spaces and reports a silent failure (PB-129)", {
  dir <- file.path(local_tempdir(), "with space")
  release <- file.path(dir, "site packages", "2026-05-15.1")
  amr_out <- file.path(dir, "amr out")
  bin <- file.path(dir, "bin")
  for (d in c(release, amr_out, bin)) dir.create(d, recursive = TRUE)
  file.create(file.path(release, "version.txt"))
  genomes <- file.path(dir, c("good one.fna", "bad one.fna"))
  writeLines(c(">c1", "ACGT"), genomes[1])
  writeLines(c(">c1", "NNNN"), genomes[2])
  tool <- function(name, ...) {
    path <- file.path(bin, name)
    writeLines(c("#!/bin/bash", ..., "exit 0"), path)
    Sys.chmod(path, "0755")
  }
  for (name in c("wgMLST", "blat", "mafft", "amrfinder")) tool(name)
  # Asked for the database abritamr brings.
  tool("python", sprintf("echo '%s'", release))
  # Like abritamr: its paths go to a shell unquoted, and it exits 0 even when
  # AMRFinderPlus failed. The database must keep its release name.
  tool(
    "abritamr",
    "[[ \"$1\" == run ]] || exit 0",
    "while (( $# )); do case \"$1\" in -c) c=$2 ;; -px) px=$2 ;; -d) d=$2 ;; esac; shift; done",
    "[[ \"$d\" == */2026-05-15.1 ]] || exit 0",
    paste0(
      "sh -c \"grep -q ACGT $c && test -f $d/version.txt && ",
      "printf 'head\\nhit\\n' > $px/amrfinder.out\""
    )
  )

  out <- run(
    pymlst$bash_exe(),
    c(
      SCRIPT,
      impl$typing_args(
        file.path(dir, "x.db"), genomes, 0.95, 0.9,
        amr_env = pymlst$conda_env, amr_out = amr_out
      )
    ),
    wd = dir,
    env = c(
      "current",
      PATH = paste(bin, Sys.getenv("PATH"), sep = .Platform$path.sep),
      CONDA_DEFAULT_ENV = pymlst$conda_env
    ),
    error_on_status = FALSE
  )
  lines <- strsplit(out$stdout, "\n", fixed = TRUE)[[1]]
  expect_true("AMR database version: 2026-05-15.1" %in% lines)
  expect_true("AMR: done good one (1 elements)" %in% lines)
  expect_true(file.exists(file.path(amr_out, "good one", "amrfinder.out")))
  expect_true("AMR: failed bad one" %in% lines)
  expect_false(any(grepl("AMR: done bad one", lines, fixed = TRUE)))
  expect_false(any(dir.exists(Sys.glob("/tmp/phylotrace-amr.*"))))
})

test_that("tools of the active environment are run directly, others through conda", {
  dir <- local_tempdir()
  genome <- file.path(dir, "g1.fna")
  writeLines(c(">c1", "ACGT"), genome)
  calls <- file.path(dir, "calls")
  dir.create(file.path(dir, "amr"))
  bin <- file.path(dir, "bin")
  dir.create(bin)
  for (tool in c("conda", "wgMLST", "blat", "mafft")) {
    path <- file.path(bin, tool)
    writeLines(c("#!/bin/bash", sprintf("echo \"%s $*\" >> '%s'", tool, calls)), path)
    Sys.chmod(path, "0755")
  }
  run(
    pymlst$bash_exe(),
    c(
      SCRIPT,
      impl$typing_args(
        file.path(dir, "x.db"), "g1.fna", 0.95, 0.9,
        amr_env = "amrenv", amr_out = file.path(dir, "amr")
      )
    ),
    wd = dir,
    env = c(
      "current",
      PATH = paste(bin, Sys.getenv("PATH"), sep = .Platform$path.sep),
      CONDA_DEFAULT_ENV = pymlst$conda_env,
      CONDA_EXE = file.path(bin, "conda")
    ),
    error_on_status = FALSE
  )
  calls <- readLines(calls)
  expect_true(any(startsWith(calls, "wgMLST add ")))
  through_conda <- grep("^conda run", calls, value = TRUE)
  expect_true(length(through_conda) > 0L)
  expect_true(all(grepl("-n amrenv ", through_conda, fixed = TRUE)))
})

test_that("read_new_lines returns the whole log while reading each part once", {
  path <- file.path(local_tempdir(), "run.log")
  log <- pymlst$new_log_reader()
  expect_identical(pymlst$read_new_lines(log, path), character(0))
  # As bytes: cat() to a file name would write other line ends on Windows.
  write <- function(text, mode = "ab") {
    con <- file(path, mode)
    on.exit(close(con))
    writeBin(charToRaw(text), con)
  }
  write("one\ntw")
  # The last line is not complete yet, but shown like the others.
  expect_identical(pymlst$read_new_lines(log, path), c("one", "tw"))
  write("o\r\n\nthr\u00e9e\n")
  expect_identical(pymlst$read_new_lines(log, path), readLines(path))
  expect_identical(pymlst$read_new_lines(log, path), readLines(path))
  # A new, shorter file under the same name is read from its start.
  write("new\n", "wb")
  expect_identical(pymlst$read_new_lines(log, path), "new")
})

test_that("a scheme folder without allele files builds nothing", {
  dir <- local_tempdir()
  scheme_dir <- file.path(dir, "c.db.scheme")
  dir.create(file.path(scheme_dir, "locus"), recursive = TRUE)
  writeLines("ST\tadk", file.path(scheme_dir, "profiles.tsv"))
  genome <- file.path(dir, "g1.fna")
  writeLines(c(">c1", "ACGT"), genome)
  fake_conda <- file.path(dir, "conda")
  writeLines(c("#!/bin/bash", "exit 0"), fake_conda)
  Sys.chmod(fake_conda, "0755")

  out <- run(
    pymlst$bash_exe(),
    c(
      SCRIPT,
      impl$typing_args(
        file.path(dir, "x.db"),
        genome,
        0.95,
        0.9,
        cla_db = file.path(dir, "c.db"),
        cla_dir = scheme_dir
      )
    ),
    wd = dir,
    env = c("current", CONDA_DEFAULT_ENV = "", CONDA_EXE = fake_conda),
    error_on_status = FALSE
  )
  expect_true(grepl("Classical MLST: incomplete scheme files.", out$stdout, fixed = TRUE))
  expect_false(grepl("Classical MLST ST:", out$stdout, fixed = TRUE))
})

test_that("clamlst_alembic reads the reference's schema marker", {
  db <- file.path(local_tempdir(), "cla.db")
  con <- dbConnect(SQLite(), db)
  dbExecute(con, "CREATE TABLE alembic_version (version_num TEXT)")
  dbExecute(con, "INSERT INTO alembic_version VALUES ('c0f871a99d96')")
  dbDisconnect(con)

  expect_identical(pymlst$clamlst_alembic(db), "c0f871a99d96")
  expect_identical(pymlst$clamlst_alembic(file.path(dirname(db), "missing.db")), NA_character_)
  expect_identical(pymlst$clamlst_alembic(NA_character_), NA_character_)
})

test_that("a cached parse of a growing log matches a fresh one (PB-68)", {
  section <- function(name, closed = TRUE) {
    c(
      paste("Processing Strain:", name),
      "[INFO: 2026-12-18 19:03:30,000] found 2350 genes",
      "[INFO: 2026-12-18 19:03:42,810] DONE",
      "cgMLST exit: 0",
      paste0("AMR: done ", name, " (2 elements)"),
      if (closed) "Strain finished: 19:03:50"
    )
  }
  strains <- c("s1", "s2", "s3", "s4")
  cache <- new.env(parent = emptyenv())
  # Each poll sees the same log with more appended: the open section grows,
  # then closes, then the next one starts.
  polls <- list(
    character(0),
    section("s1", closed = FALSE)[1:2],
    section("s1", closed = FALSE),
    c(section("s1"), section("s2", closed = FALSE)[1:3]),
    c(section("s1"), section("s2"), section("s3"), "Done!")
  )
  for (lines in polls) {
    expect_identical(
      pymlst$parse_typing_log(lines, strains, cache = cache),
      pymlst$parse_typing_log(lines, strains)
    )
  }
  final <- pymlst$parse_typing_log(polls[[5]], strains)
  expect_identical(final$status, c("Added", "Added", "Added", "Pending"))
})
