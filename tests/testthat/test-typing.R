# Drives the typing module's per-isolate persistence through its real reactive
# graph and a real database, rather than calling the logic layer directly.

box::use(
  shiny[reactive, reactiveVal, testServer],
  testthat[
    expect_false,
    expect_identical,
    expect_match,
    expect_no_error,
    expect_no_match,
    expect_null,
    expect_setequal,
    expect_true,
    test_that
  ],
  withr[local_tempdir],
)
box::use(
  app / logic / db_connect[BUSY_TIMEOUT_MS, LIVE_BUSY_TIMEOUT_MS],
  app / logic / db_events,
  app / logic / genome_hash[store_genome_hash],
  app / logic / mlst_scheme,
  app / logic / provenance[scheme_provenance],
  app / logic / pymlst[cg_outcome, parse_typing_log],
  app / view / typing,
  app / view / typing[later_duplicate],
)

impl <- attr(typing, "namespace")

ALLELES <- "gapA=3,infB=3,mdh=1,pgi=1,phoE=1,rpoB=1,tonB=4"

test_that("only the first file of an isolate name is queued (PB-112)", {
  # A.fasta and A.fa both strip to "A".
  expect_identical(
    later_duplicate(c("A", "B", "A", "C")),
    c(FALSE, FALSE, TRUE, FALSE)
  )
  # A file that is not being typed claims no name, so the next one keeps it.
  expect_identical(
    later_duplicate(c("A", "A"), out = c(TRUE, FALSE)),
    c(FALSE, FALSE)
  )
  expect_identical(later_duplicate(character(0)), logical(0))
})

test_that("a skip notice stays short however many files were skipped (PB-132)", {
  notice <- function(n) {
    as.character(impl$skip_notice(sprintf("iso<%d>", seq_len(n)), "why", "hint"))
  }
  expect_match(notice(1), "1 genome skipped, why:", fixed = TRUE)
  expect_no_match(notice(5), "more, see", fixed = TRUE)
  long <- notice(300)
  expect_match(long, "300 genomes skipped", fixed = TRUE)
  expect_match(long, "iso&lt;5&gt;", fixed = TRUE)
  expect_no_match(long, "iso&lt;6&gt;", fixed = TRUE)
  expect_match(long, "and 295 more, see \"Duplicate Check\"", fixed = TRUE)
})

test_that("the duplicate report gives each skipped file its own reason", {
  df <- impl$build_dup_report_df(data.frame(
    strain = c("A", "B", "C"),
    status = c("name_taken", "name_repeated", "new"),
    other = c(NA, NA, "D")
  ))
  expect_match(df$Outcome[1:2], "Skipped")
  expect_match(df$Outcome[3], "Will be typed")
  expect_match(df$Why[1], "already exists", fixed = TRUE)
  expect_match(df$Why[2], "Another selected file", fixed = TRUE)
  expect_match(df$Why[3], "stored as \"D\"", fixed = TRUE)
})

# The tool versions the script reports once per run, before the first genome.
RUN_PREAMBLE <- c(
  "pyMLST version: 2.2.2",
  "BLAT version: 35",
  "MAFFT version: v7.525",
  "AMR abritamr version: 1.0.19",
  "AMR finder version: 4.0.19",
  "AMR database version: 2026-01-01.1"
)

# The stored classical scheme a run types against, as begin_typing_run() keeps
# it from materialize_mlst_scheme().
RUN_SCHEME <- list(
  resolved = TRUE,
  scheme = "Klebsiella (MLST)",
  version = "2026-07-28",
  repository = "pasteur",
  sequences = c("gapA\t3" = "ATGGAATAA", "tonB\t4" = "ATGTTTTAA")
)

# A two-locus scheme in the shape scheme_files$assemble_mlst_scheme() returns.
toy_mlst_scheme <- function() {
  list(
    loci = c("adk", "fumC"),
    profiles = data.frame(
      st = c(1L, 1L, 2L, 2L),
      locus = c("adk", "fumC", "adk", "fumC"),
      allele = c(1L, 1L, 1L, 2L)
    ),
    alleles = data.frame(
      locus = c("adk", "fumC", "fumC"),
      allele = c(1L, 1L, 2L),
      sequence = c("ATGAAATAA", "ATGCCCTAA", "ATGCCGTAA")
    )
  )
}

# scheme_overview as the cgMLST download leaves it.
OVERVIEW <- data.frame(
  key = c("Database", "Version", "Seed Genome", "Genus", "Species",
          "Locus Count", "Complex Type Distance", "Complex Type Count"),
  value = c("cgMLST.org Nomenclature Server (h25)", "1.0", "NTUH-K2044",
            "Klebsiella", "pneumoniae/variicola/quasipneumoniae", "2,358",
            "15", "23,933"),
  stringsAsFactors = FALSE
)

# One strain's section of a run log: allele calling through to the AMR screen.
strain_section <- function(name, cla = TRUE, amr = TRUE, closed = TRUE) {
  c(
    paste("Processing Strain:", name),
    "[INFO: 2026-08-05 09:00:00,000] found 2350 genes",
    "[INFO: 2026-08-05 09:00:00,000] Added 3 new MLST genes to database",
    "[INFO: 2026-08-05 09:00:00,000] DONE",
    "cgMLST exit: 0",
    if (cla) c(
      "Classical MLST ST: 11",
      paste("Classical MLST alleles:", ALLELES)
    ),
    if (amr) paste0("AMR: done ", name, " (1 elements)"),
    if (closed) c("Strain elapsed: 10", "Strain finished: 09:00:10")
  )
}

# A minimal amrfinder.out, the file store_amr_results() reads a screen back from.
seed_amr_dir <- function(root, strain) {
  dir.create(file.path(root, strain), recursive = TRUE, showWarnings = FALSE)
  writeLines(
    c(
      paste(
        c(
          "Protein identifier", "Contig id", "Start", "Stop", "Strand",
          "Gene symbol", "Sequence name", "Scope", "Element type",
          "Element subtype", "Class", "Subclass", "Method", "Target length",
          "Reference sequence length", "% Coverage of reference sequence",
          "% Identity to reference sequence", "Alignment length",
          "Accession of closest sequence", "Name of closest sequence"
        ),
        collapse = "\t"
      ),
      paste(
        c(
          "NA", "contig1", "100", "900", "+", "blaTEST", "beta-lactamase TEST",
          "core", "AMR", "AMR", "BETA-LACTAM", "CEPHALOSPORIN", "BLASTX",
          "266", "266", "100.00", "99.62", "266", "WP_000027057.1",
          "beta-lactamase TEST"
        ),
        collapse = "\t"
      )
    ),
    file.path(root, strain, "amrfinder.out")
  )
}

isolates_in <- function(path, table) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!table %in% DBI::dbListTables(con)) {
    return(character(0))
  }
  DBI::dbGetQuery(con, sprintf("SELECT DISTINCT isolate FROM %s", table))$isolate
}

test_that("a finished isolate is written while the rest of the run is still going", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genomes <- vapply(
    c("A", "B"),
    function(s) {
      f <- file.path(dir, paste0(s, ".fna"))
      writeLines(c(paste0(">", s, "_contig1"), "ATGCATGCATGCATGCATGC"), f)
      f
    },
    character(1)
  )
  amr_out <- file.path(dir, "amr")
  seed_amr_dir(amr_out, "A")

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- c("A", "B")
    Typing$queued_files <- unname(genomes)
    Typing$cla_enabled <- TRUE
    Typing$amr_enabled <- TRUE
    Typing$amr_out <- amr_out

    # A is through its whole pipeline; B has only just started.
    lines <- c(
      strain_section("A"),
      "Processing Strain: B",
      "[INFO: 2026-08-05 09:00:11,000] Search coregene with BLAT"
    )
    persist_results(parse_typing_log(lines, Typing$queued_strains), lines)

    # Everything A produced is in the database before the run is over, and
    # nothing of B's is - it has no results yet.
    expect_identical(isolates_in(path, "classical_mlst"), "A")
    expect_identical(isolates_in(path, "amr_results"), "A")
    expect_identical(isolates_in(path, "genome_hashes"), "A")
    expect_setequal(persisted$done$cla, "A")
    expect_setequal(persisted$done$amr, "A")
    expect_setequal(persisted$done$hash, "A")
  })
})

test_that("nothing is keyed to an isolate whose allele calls never landed (PHYL-121)", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  # A is in `mlst`; C's save failed after pyMLST printed DONE and exited 0.
  build_db(path, default_local())

  genomes <- vapply(
    c("A", "C"),
    function(s) {
      f <- file.path(dir, paste0(s, ".fna"))
      writeLines(c(paste0(">", s, "_contig1"), "ATGCATGCATGCATGCATGC"), f)
      f
    },
    character(1)
  )

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- c("A", "C")
    Typing$queued_files <- unname(genomes)
    Typing$cla_enabled <- TRUE

    lines <- c(strain_section("A"), strain_section("C"), "Done!")
    results <- parse_typing_log(lines, Typing$queued_strains)

    # A live poll leaves C undecided: its rows may simply not be visible yet.
    persist_results(results, lines)
    expect_identical(persisted$missing, character(0))

    persist_results(results, lines, retry = TRUE)
    expect_identical(isolates_in(path, "genome_hashes"), "A")
    expect_identical(isolates_in(path, "typing_provenance"), "A")
    expect_identical(isolates_in(path, "classical_mlst"), "A")
    expect_identical(persisted$missing, "C")
  })
})

test_that("the closing sweep picks up the last isolate without rewriting the rest", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genomes <- vapply(
    c("A", "B"),
    function(s) {
      f <- file.path(dir, paste0(s, ".fna"))
      writeLines(c(paste0(">", s, "_contig1"), "ATGCATGCATGCATGCATGC"), f)
      f
    },
    character(1)
  )

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- c("A", "B")
    Typing$queued_files <- unname(genomes)
    Typing$cla_enabled <- TRUE

    mid_run <- c(
      strain_section("A"),
      "Processing Strain: B",
      "[INFO: 2026-08-05 09:00:11,000] Search coregene with BLAT"
    )
    persist_results(parse_typing_log(mid_run, Typing$queued_strains), mid_run)
    expect_identical(isolates_in(path, "classical_mlst"), "A")

    # The run ends: B's steps finished after the last poll, and the sweep runs
    # over both strains.
    final <- c(strain_section("A"), strain_section("B"), "Done!")
    results <- parse_typing_log(final, Typing$queued_strains)
    persist_results(results, final, retry = TRUE)

    expect_setequal(isolates_in(path, "classical_mlst"), c("A", "B"))
    # Seven loci each, so A was not written a second time.
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    rows <- DBI::dbGetQuery(
      con,
      "SELECT isolate, COUNT(*) AS n FROM classical_mlst GROUP BY isolate"
    )
    expect_identical(rows$n, c(7L, 7L))
  })
})

test_that("a database that cannot be read mid-run defers the isolate, it does not error", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  intact <- file.path(dir, "intact.db")
  file.copy(path, intact)

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)
  amr_out <- file.path(dir, "amr")
  seed_amr_dir(amr_out, "A")

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    Typing$cla_enabled <- TRUE
    Typing$amr_enabled <- TRUE
    Typing$amr_organism <- "Klebsiella_pneumoniae"
    Typing$amr_out <- amr_out

    lines <- c(strain_section("A"), "Done!")
    results <- parse_typing_log(lines, Typing$queued_strains)

    # Every database call this poll makes can fail while pyMLST holds the write
    # lock through a genome's allele inserts. Standing in for that lock here: a
    # file no query gets anything out of. This has to stay survivable - the poll
    # runs inside an observer, and an error escaping one ends the session, which
    # kills the typing process and with it a run that may be hours in.
    writeLines("not a database", path)
    # Warnings suppressed: RSQLite grumbles about the pragmas it cannot set on
    # the stand-in file, which a genuinely locked database would take fine.
    expect_no_error(suppressWarnings(persist_results(results, lines)))
    expect_identical(persisted$done$cla, character(0))
    expect_identical(persisted$done$amr, character(0))
    expect_identical(persisted$done$hash, character(0))
    expect_identical(persisted$done$prov, character(0))

    # The closing sweep runs once the pyMLST process, and its lock, are gone.
    file.copy(intact, path, overwrite = TRUE)
    persist_results(results, lines, retry = TRUE)
    expect_identical(isolates_in(path, "classical_mlst"), "A")
    expect_identical(isolates_in(path, "amr_results"), "A")
    expect_identical(isolates_in(path, "genome_hashes"), "A")
    expect_identical(isolates_in(path, "typing_provenance"), "A")
  })
})

test_that("a live pass gives up on the lock quickly, the closing sweep waits", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)

  # Every store asks for the database path first, so the accessor doubles as a
  # probe of the wait in force at the moment the connection is opened.
  probe <- new.env(parent = emptyenv())
  probe$seen <- integer(0)
  db_path <- function() {
    probe$seen <- c(probe$seen, getOption("phylotrace.busy_timeout", BUSY_TIMEOUT_MS))
    path
  }

  testServer(typing$server, args = list(db_path = db_path), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    Typing$cla_enabled <- TRUE

    lines <- c(strain_section("A", amr = FALSE), "Done!")
    results <- parse_typing_log(lines, Typing$queued_strains)

    # Mid-run: pyMLST holds the lock, and every second spent waiting on it is a
    # second the whole UI is frozen for nothing the sweep could not redo.
    persist_results(results, lines)
    expect_true(length(probe$seen) > 0)
    expect_true(all(probe$seen == LIVE_BUSY_TIMEOUT_MS))
    # And the interactive wait is back the moment the pass is over.
    expect_null(getOption("phylotrace.busy_timeout"))

    # The sweep runs once the process is gone and is each step's last chance, so
    # it waits rather than giving up.
    probe$seen <- integer(0)
    persist_results(results, lines, retry = TRUE)
    expect_true(all(probe$seen == BUSY_TIMEOUT_MS))
  })
})

test_that("nothing is written for an isolate the database did not accept", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    Typing$cla_enabled <- TRUE

    # pyMLST refused the assembly, so no isolate exists to key rows to - even
    # though the classical MLST search that followed did return a call.
    lines <- c(
      "Processing Strain: A",
      "Error: No path was found for the core genome",
      "Classical MLST ST: 11",
      paste("Classical MLST alleles:", ALLELES),
      "Strain elapsed: 3",
      "Strain finished: 09:00:03",
      "Done!"
    )
    results <- parse_typing_log(lines, Typing$queued_strains)
    expect_identical(cg_outcome(results), "Incompatible")

    persist_results(results, lines, retry = TRUE)
    expect_identical(isolates_in(path, "classical_mlst"), character(0))
    expect_identical(isolates_in(path, "genome_hashes"), character(0))
  })
})

test_that("every isolate gets a provenance row as it is typed", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbWriteTable(con, "scheme_overview", OVERVIEW, overwrite = TRUE)
  DBI::dbDisconnect(con)

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)
  amr_out <- file.path(dir, "amr")
  seed_amr_dir(amr_out, "A")

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    Typing$cla_enabled <- TRUE
    Typing$cla_scheme <- RUN_SCHEME
    Typing$amr_enabled <- TRUE
    Typing$amr_out <- amr_out
    Typing$log_file <- file.path(dir, "typing_20260805_090000_ab.log")
    Typing$scheme_context <- scheme_provenance(path)

    lines <- c(RUN_PREAMBLE, strain_section("A"), "Done!")
    results <- parse_typing_log(lines, Typing$queued_strains)
    persist_results(results, lines, retry = TRUE)

    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    row <- DBI::dbGetQuery(con, "SELECT * FROM typing_provenance")

    expect_identical(nrow(row), 1L)
    expect_identical(row$isolate, "A")
    expect_identical(row$run_id, "typing_20260805_090000_ab.log")

    # The scheme the isolate was typed against, snapshotted from the database.
    expect_identical(row$cg_scheme_database, "cgMLST.org Nomenclature Server (h25)")
    expect_identical(row$cg_locus_count, 2358L)
    expect_identical(row$cg_complex_type_count, 23933L)

    # What allele calling made of this assembly, and the assembly it read.
    expect_identical(row$cg_loci_found, 2350L)
    expect_identical(row$cg_alleles_added, 3L)
    expect_identical(row$cg_completeness, 99.7)
    expect_true(nzchar(row$genome_digest))
    expect_identical(row$n_contigs, 1L)

    # Every tool that touched it, and the reference data they used.
    expect_identical(row$pymlst_version, "2.2.2")
    expect_identical(row$blat_version, "35")
    expect_identical(row$mafft_version, "v7.525")
    expect_identical(row$cla_scheme, "Klebsiella (MLST)")
    expect_identical(row$cla_scheme_version, "2026-07-28")
    expect_identical(row$cla_repository, "pasteur")
    expect_identical(row$amr_abritamr_version, "1.0.19")
    expect_identical(row$amr_elements, 1L)
    expect_identical(row$elapsed_seconds, 10)

    # Called alleles carry their sequence from the stored scheme, keyed by the
    # gene id claMLST reports; an allele the scheme lacks is stored without.
    cla <- DBI::dbGetQuery(
      con,
      "SELECT gene, sequence, scheme, scheme_version, repository, pymlst_version
         FROM classical_mlst WHERE gene IN ('gapA', 'mdh') ORDER BY gene"
    )
    expect_identical(cla$sequence, c("ATGGAATAA", NA))
    expect_identical(unique(cla$scheme_version), "2026-07-28")
    expect_identical(unique(cla$repository), "pasteur")
    expect_identical(unique(cla$pymlst_version), "2.2.2")
  })
})

test_that("the two searches record their own thresholds, not one shared pair", {
  # The classical search runs at its own cutoffs (pyMLST defaults it looser than
  # allele calling), so provenance has to keep the two pairs apart - reading
  # cg_identity off a classical row would misreport how the ST was called.
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    Typing$cla_enabled <- TRUE
    Typing$scheme_context <- scheme_provenance(path)
    session$setInputs(
      identity = 0.99,
      coverage = 0.95,
      cla_identity = 0.9,
      cla_coverage = 0.8
    )

    lines <- c(RUN_PREAMBLE, strain_section("A", amr = FALSE), "Done!")
    results <- parse_typing_log(lines, Typing$queued_strains)
    persist_results(results, lines, retry = TRUE)

    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    row <- DBI::dbGetQuery(con, "SELECT * FROM typing_provenance")

    expect_identical(row$cg_identity, 0.99)
    expect_identical(row$cg_coverage, 0.95)
    expect_identical(row$cla_identity, 0.9)
    expect_identical(row$cla_coverage, 0.8)

    # The classical_mlst rows carry the classical pair too - they describe that
    # search, not allele calling.
    cla <- DBI::dbGetQuery(
      con,
      "SELECT DISTINCT identity, coverage FROM classical_mlst"
    )
    expect_identical(cla$identity, 0.9)
    expect_identical(cla$coverage, 0.8)
  })
})

test_that("a provenance row says which steps failed, ran, or never ran", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    Typing$cla_enabled <- TRUE
    Typing$cla_scheme <- RUN_SCHEME
    Typing$amr_enabled <- TRUE
    Typing$amr_out <- file.path(dir, "amr")

    # Allele calling worked; the ST search returned nothing usable and the AMR
    # screen fell over. Both leave their result tables empty, so without a
    # status the run-level scheme and version fields would be all the row shows.
    lines <- c(
      RUN_PREAMBLE,
      "Processing Strain: A",
      "[INFO: 2026-08-05 09:00:00,000] found 2350 genes",
      "[INFO: 2026-08-05 09:00:00,000] DONE",
      "Classical MLST ST: NA",
      "AMR: failed A",
      "Strain elapsed: 10",
      "Strain finished: 09:00:10",
      "Done!"
    )
    results <- parse_typing_log(lines, Typing$queued_strains)
    persist_results(results, lines, retry = TRUE)

    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    row <- DBI::dbGetQuery(con, "SELECT * FROM typing_provenance")

    expect_identical(nrow(row), 1L)
    expect_identical(row$cla_status, "failed")
    expect_identical(row$amr_status, "failed")
    # The scheme searched against is still recorded - it is what the failed
    # search ran on - but no result was produced by either step.
    expect_identical(row$cla_scheme, "Klebsiella (MLST)")
    expect_identical(row$amr_elements, NA_integer_)
    expect_identical(isolates_in(path, "classical_mlst"), character(0))
    expect_identical(isolates_in(path, "amr_results"), character(0))
  })
})

test_that("steps switched off for a run are recorded as skipped", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genome <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGC"), genome)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- genome
    # No classical scheme resolved, AMR screening opted out.
    Typing$cla_enabled <- FALSE
    Typing$amr_enabled <- FALSE

    lines <- c(
      "pyMLST version: 2.2.2",
      "BLAT version: 35",
      "Processing Strain: A",
      "[INFO: 2026-08-05 09:00:00,000] found 2350 genes",
      "[INFO: 2026-08-05 09:00:00,000] DONE",
      "Strain elapsed: 10",
      "Strain finished: 09:00:10",
      "Done!"
    )
    results <- parse_typing_log(lines, Typing$queued_strains)
    persist_results(results, lines, retry = TRUE)

    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    row <- DBI::dbGetQuery(con, "SELECT * FROM typing_provenance")

    expect_identical(row$cla_status, "skipped")
    expect_identical(row$amr_status, "skipped")
    # Allele calling still recorded everything it knows.
    expect_identical(row$cg_loci_found, 2350L)
    expect_identical(row$pymlst_version, "2.2.2")
  })
})

test_that("a large skip list pauses for confirmation before anything is hashed", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")

  # Six isolates already in the database, so six of the selected files below
  # are skipped on their name alone - one over name_conflict_gate_min.
  taken <- paste0("S", 1:6)
  alleles <- lapply(taken, function(s) {
    c(g1 = seqv(paste0(s, "1")), g2 = seqv(paste0(s, "2")), g3 = seqv(paste0(s, "3")))
  })
  names(alleles) <- taken
  build_db(path, c(list(ref = ref_alleles()), alleles))

  all_strains <- c(taken, "NEW1", "NEW2")
  genomes <- vapply(
    all_strains,
    function(s) {
      f <- file.path(dir, paste0(s, ".fna"))
      writeLines(c(paste0(">", s, "_contig1"), paste0("ATGCATGCATGC", s)), f)
      f
    },
    character(1)
  )

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- unname(genomes)
    Typing$strains <- all_strains
    session$setInputs(start = 1)

    # The gate is raised straight out of the Start click: the skip verdict is a
    # name lookup, so it needs no digests and nothing has been hashed yet.
    expect_identical(Typing$status, "idle")
    expect_identical(chk$n, NULL)

    # The queue is settled before the gate opens, so confirming can only ever
    # send the typeable files on - never a name pyMLST would reject.
    expect_setequal(Typing$queued_strains, c("NEW1", "NEW2"))
    expect_setequal(Typing$skipped_strains, taken)
    expect_identical(nrow(Typing$dup_report), 6L)

    # begin_typing_run() was never reached - it is the first thing that would
    # set Typing$log_file.
    expect_identical(Typing$log_file, NULL)

    # Cancelling backs out without ever hashing or starting a process.
    session$setInputs(cancel_typing_gate = 1)
    expect_identical(Typing$status, "idle")
    expect_identical(Typing$log_file, NULL)
    expect_identical(chk$n, NULL)
  })
})

test_that("a file repeating another one's isolate name lands in the duplicate report", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  files <- file.path(dir, c("NEW.fasta", "NEW.fa", "NEW.fna"))
  for (f in files) writeLines(c(">c1", "ATGCATGCATGC"), f)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- files
    Typing$strains <- rep("NEW", 3)
    session$setInputs(start = 1)
    expect_identical(Typing$queued_files, files[1])
    expect_identical(Typing$dup_report$status, rep("name_repeated", 2))
    expect_identical(Typing$dup_report$strain, rep("NEW", 2))
  })
})

test_that("confirming the gate hashes only the typeable files", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")

  taken <- paste0("S", 1:6)
  alleles <- lapply(taken, function(s) {
    c(g1 = seqv(paste0(s, "1")), g2 = seqv(paste0(s, "2")), g3 = seqv(paste0(s, "3")))
  })
  names(alleles) <- taken
  build_db(path, c(list(ref = ref_alleles()), alleles))

  all_strains <- c(taken, "NEW1", "NEW2")
  genomes <- vapply(
    all_strains,
    function(s) {
      f <- file.path(dir, paste0(s, ".fna"))
      writeLines(c(paste0(">", s, "_contig1"), paste0("ATGCATGCATGC", s)), f)
      f
    },
    character(1)
  )

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- unname(genomes)
    Typing$strains <- all_strains
    session$setInputs(start = 1)
    session$setInputs(confirm_typing_gate = 1)

    # Only the two typeable genomes are hashed - the six skipped ones are never
    # read, which is the whole point of deciding typeability by name first.
    expect_identical(chk$n, 2L)
    expect_setequal(chk$out$strain, c("NEW1", "NEW2"))
  })
})

test_that("a database without an MLST scheme says so in the run's own transcript", {
  # Classical MLST is typed against the scheme stored in the database; without
  # one it is skipped, and the transcript a user inspects has to say why rather
  # than leaving an empty ST column unexplained.
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  repo_root <- normalizePath(file.path(getwd(), "..", ".."))

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- character(0)
    Typing$queued_files <- character(0)

    withr::with_dir(repo_root, begin_typing_run())
    on.exit(
      if (!is.null(Typing$proc)) Typing$proc$wait(timeout = 5000),
      add = TRUE
    )

    expect_false(is.null(Typing$log_file))
    expect_null(Typing$cla_db)
    lines <- readLines(Typing$log_file)
    # It leads the transcript, ahead of anything the subprocess itself writes -
    # append mode preserves it rather than racing the child's own first write.
    expect_identical(
      lines[2],
      paste(
        "Classical MLST: this database carries no classical MLST scheme",
        "(skipping ST calls for this run)."
      )
    )
  })
})

test_that("a stored MLST scheme is handed to the script as its folder and recorded by R", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  mlst_scheme$store_mlst_scheme(path, toy_mlst_scheme(), list(
    name = "Toy MLST",
    source_label = "Institut Pasteur",
    version = "2026-11-18",
    species = "Testus organismus"
  ))
  repo_root <- normalizePath(file.path(getwd(), "..", ".."))

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- character(0)
    Typing$queued_files <- character(0)

    withr::with_dir(repo_root, begin_typing_run())
    on.exit(
      if (!is.null(Typing$proc)) Typing$proc$wait(timeout = 5000),
      add = TRUE
    )

    # The scheme as read at launch: files for claMLST create in a private
    # folder, profiles and sequences in memory, details for provenance.
    expect_true(file.exists(file.path(Typing$cla_scheme$dir, "profiles.tsv")))
    expect_true(file.exists(file.path(Typing$cla_scheme$dir, "locus", "adk.fasta")))
    expect_identical(Typing$cla_scheme$profiles$ST, c("1", "2"))
    expect_identical(unname(Typing$cla_scheme$sequences["fumC\t2"]), "ATGCCGTAA")
    expect_identical(cla_field("version"), "2026-11-18")
    expect_identical(cla_field("repository"), "Institut Pasteur")
    expect_identical(
      readLines(Typing$log_file)[2],
      "Classical MLST for this run: Toy MLST (version 2026-11-18) from Institut Pasteur, 2 loci"
    )

    # Reload Database drops the run's scheme files along with its state.
    scheme_dir <- Typing$cla_scheme$dir
    Typing$proc$wait(timeout = 5000)
    cleanup_cla_db(Typing$cla_db)
    expect_false(dir.exists(scheme_dir))
  })
})

test_that("a stored MLST scheme that cannot be written out stops the run", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  mlst_scheme$store_mlst_scheme(path, toy_mlst_scheme(), list(name = "Toy MLST"))
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "UPDATE cla_scheme_loci SET locus = '../escaped' WHERE locus = 'adk'")
  DBI::dbDisconnect(con)
  repo_root <- normalizePath(file.path(getwd(), "..", ".."))

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$queued_strains <- "A"
    Typing$queued_files <- file.path(dir, "A.fna")

    withr::with_dir(repo_root, begin_typing_run())

    expect_identical(Typing$status, "failed")
    expect_null(Typing$proc)
    expect_null(Typing$cla_db)
    expect_null(Typing$cla_scheme)
  })
})

test_that("a name already in the database is skipped without being hashed", {
  # The isolate name alone decides typeability - pyMLST keys on it and rejects
  # a name the database already holds - so a file it rules out is never read.
  # Reaching pyMLST with such a file cost a full cgMLST + classical MLST + AMR
  # pass per file before it was rejected; hashing it would cost less but still
  # buy nothing the run acts on.
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())   # isolates A, B already fully in `mlst`

  # Named after an existing isolate, and not even readable: if the run tried to
  # hash it, genome_digest() would have to touch a file that is not there.
  a_conflict <- file.path(dir, "A.fna")
  writeLines(c(">A_contig1", "TTTTGGGGCCCCAAAATTTTGGGGCCCC"), a_conflict)

  fresh <- file.path(dir, "FRESH.fna")
  writeLines(c(">F_contig1", "GGGGCCCCAAAATTTTGGGGCCCC"), fresh)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- c(a_conflict, fresh)
    Typing$strains <- c("A", "FRESH")
    session$setInputs(start = 1)
    for (i in 1:5) session$elapse(50)

    # Only the free name is queued, and only it is hashed.
    expect_identical(Typing$queued_strains, "FRESH")
    expect_identical(Typing$skipped_strains, "A")
    expect_identical(chk$out$strain, "FRESH")

    # The skip still reaches the panel the user reads afterwards.
    expect_true("A" %in% Typing$dup_report$strain)
  })
})

test_that("nothing is typed or hashed when every selected name is taken", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())   # isolates A, B already in `mlst`

  genomes <- vapply(
    c("A", "B"),
    function(s) {
      f <- file.path(dir, paste0(s, ".fna"))
      writeLines(c(paste0(">", s, "_contig1"), "ATGCATGCATGCATGCATGC"), f)
      f
    },
    character(1)
  )

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- unname(genomes)
    Typing$strains <- c("A", "B")
    session$setInputs(start = 1)

    # Bails out at the Start click: no queue, no hashing phase, no run.
    expect_identical(Typing$queued_strains, character(0))
    expect_identical(Typing$status, "idle")
    expect_identical(chk$n, NULL)
    expect_identical(Typing$log_file, NULL)
    # The panel still explains why, rather than leaving a silent no-op.
    expect_setequal(Typing$dup_report$strain, c("A", "B"))
  })
})

test_that("a typed genome whose assembly is already stored is reported, not blocked", {
  # The content axis: a free name whose assembly matches an isolate already on
  # record. Legitimate (a re-deposit or a rename), so it is typed - but the
  # duplication is surfaced, since only the metadata can settle whether the two
  # records are the same epidemiological isolate.
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  a_asm <- file.path(dir, "A_asm.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGCAAAA"), a_asm)
  store_genome_hash(path, "A", a_asm)

  # A free name holding A's exact assembly.
  renamed <- file.path(dir, "A_RENAMED.fna")
  writeLines(c(">A_contig1", "ATGCATGCATGCATGCATGCAAAA"), renamed)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- renamed
    Typing$strains <- "A_RENAMED"
    session$setInputs(start = 1)
    # The check hashes in a background process: let it finish, then let the
    # next poll read its result.
    chk$job$procs[[1]]$wait(60000)
    session$elapse(1000)

    # Typed, because the name is free.
    expect_identical(Typing$queued_strains, "A_RENAMED")
    expect_identical(chk$out$other, "A")

    # And reported, so the duplication is not silent.
    row <- Typing$dup_report[Typing$dup_report$strain == "A_RENAMED", ]
    expect_identical(nrow(row), 1L)
    expect_identical(row$other, "A")
  })
})

test_that("Terminate during the genome check stops its background process", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  genome <- file.path(dir, "NEW.fna")
  writeLines(c(">NEW_contig1", "ATGCATGCATGCATGCATGC"), genome)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- genome
    Typing$strains <- "NEW"
    session$setInputs(start = 1)
    expect_identical(Typing$status, "checking")
    job <- chk$job

    session$setInputs(terminate = 1)

    expect_identical(Typing$status, "idle")
    expect_null(chk$job)
    expect_false(job$procs[[1]]$is_alive())
    expect_false(any(file.exists(c(job$files, job$out, job$stderr))))
  })
})

# ---------------------------------------------------------------------------
# typing_active: the navbar spinner's signal (see app/main.R)
# ---------------------------------------------------------------------------

test_that("typing_active is FALSE before any run starts", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  testServer(typing$server, args = list(db_path = reactive(path)), {
    expect_identical(Typing$status, "idle")
    expect_false(typing_active())
  })
})

test_that("typing_active turns true while the run is checking genomes", {
  # "checking" is reached by the app's own path (Start), not by poking
  # Typing$status directly - setting that field to values the run's own
  # observers watch for (running/done/...) fires the real poller and finalize
  # logic, which expect a fully populated run rather than this fixture's bare
  # queue. Checking is reachable safely because it is driven by input$start
  # alone; the run proper (which would need a live process) is not exercised
  # here - see the persistence tests above for that.
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())

  # A name the database does not hold: anything already named is skipped at the
  # Start click and never reaches the checking phase this test is about.
  genome <- file.path(dir, "NEW.fna")
  writeLines(c(">NEW_contig1", "ATGCATGCATGCATGCATGC"), genome)

  testServer(typing$server, args = list(db_path = reactive(path)), {
    Typing$files <- genome
    Typing$strains <- "NEW"
    session$setInputs(start = 1)

    expect_identical(Typing$status, "checking")
    expect_true(typing_active())
  })
})

# The accordion messages the typing module sends for its sidebar steps.
capture_step_messages <- function(session) {
  sent <- list()
  # The module's session is a proxy; its messages reach the root one.
  root <- session$rootScope()
  root$sendInputMessage <- function(inputId, message) {
    if (grepl("(^|-)steps$", inputId)) {
      sent[[length(sent) + 1L]] <<- message
    }
    invisible()
  }
  function() sent
}

test_that("Classical MLST collapses on a database without a scheme", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, default_local())
  mounted <- reactiveVal(0L)
  bus <- db_events$new_bus()

  testServer(
    typing$server,
    args = list(db_path = reactive(path), ui_mounted = mounted, db_rev = bus),
    {
      sent <- capture_step_messages(session)
      mounted(1L)
      # bslib sends from an onFlush() callback, which the mock session runs at
      # the start of the next flush.
      session$flushReact()
      session$flushReact()
      expect_identical(
        sent(),
        list(list(method = "close", values = list("Classical MLST")))
      )
      shown <- paste(unlist(output$cla_scheme_status), collapse = "")
      expect_match(shown, "No classical MLST scheme in this database", fixed = TRUE)
      expect_match(shown, "Set one up", fixed = TRUE)

      # A schema change that leaves the database without a scheme does not
      # undo a panel the user opened again.
      db_events$bump(bus, "schema")
      session$flushReact()
      session$flushReact()
      expect_identical(length(sent()), 1L)

      # The link is handed to main.R, which opens Scheme Setup.
      session$setInputs(open_scheme_setup = 1)
      expect_identical(session$returned$open_scheme_setup(), 1)
    }
  )
})

test_that("Classical MLST stays open on a database with a scheme", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, default_local())
  mlst_scheme$store_mlst_scheme(
    path,
    list(
      loci = "adk",
      profiles = data.frame(st = 1L, locus = "adk", allele = 1L),
      alleles = data.frame(locus = "adk", allele = 1L, sequence = "ATGAAATAA")
    ),
    # A stored name that repeats its leading phrase, as some imports do.
    list(name = "Toy spp Toy spp MLST", source = "own", source_label = "Own / in-house scheme")
  )
  mounted <- reactiveVal(0L)

  testServer(
    typing$server,
    args = list(db_path = reactive(path), ui_mounted = mounted),
    {
      sent <- capture_step_messages(session)
      mounted(1L)
      # bslib sends from an onFlush() callback, which the mock session runs at
      # the start of the next flush.
      session$flushReact()
      session$flushReact()
      expect_identical(
        sent(),
        list(list(method = "open", values = list("Classical MLST")))
      )
      # One muted line: name without the repeat, loci, STs; no provider.
      shown <- paste(unlist(output$cla_scheme_status), collapse = "")
      expect_match(shown, "Toy spp MLST \u00b7 1 loci \u00b7 1 STs", fixed = TRUE)
      expect_no_match(shown, "Toy spp Toy", fixed = TRUE)
      expect_no_match(shown, "in-house", fixed = TRUE)
    }
  )
})
