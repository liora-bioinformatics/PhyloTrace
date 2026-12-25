box::use(
  jsonlite[fromJSON, toJSON],
  shiny[reactiveVal, testServer],
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_match,
    expect_no_match,
    expect_null,
    expect_true,
    test_that,
  ],
  withr[local_tempdir],
)
box::use(
  app / logic / assembly,
  app / logic / database_functions[ISOLATE_KEYED_TABLES, remove_isolates],
  app / logic / db_export,
  app / logic / db_import,
  app / logic / pymlst[parse_typing_log],
  app / view / assembly[assembly_server = server],
  app / view / typing,
)

view_impl <- environment(assembly_server)

# Writes a few reads of one length under every name; names may hold folders.
write_reads <- function(dir, names, length = 150L, header = "@read%d") {
  for (name in names) {
    path <- file.path(dir, name)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    con <- if (grepl("gz$", name)) gzfile(path, "wt") else file(path, "wt")
    record <- c("%s", strrep("A", length), "+", strrep("I", length))
    writeLines(unlist(lapply(1:4, function(i) sub("%s", sprintf(header, i), record, fixed = TRUE))), con)
    close(con)
  }
  dir
}

# An assembly with its manifest, as assemble.py leaves them.
write_assembly <- function(dir, isolate = "A", edit = identity) {
  fasta <- file.path(dir, paste0(isolate, ".fasta"))
  con <- file(fasta, "wb")
  writeLines(c(">contig_1", "ACGT"), con)
  close(con)
  con <- file(fasta, "rb")
  sum <- paste(openssl::sha256(con))
  close(con)
  manifest <- edit(list(
    isolate = isolate,
    pipeline_version = "1",
    read_type = "ont",
    reads = list(list(file = "Jane_Doe.fastq.gz", role = "long", bytes = 10, sha256 = "ab12")),
    tools = list(flye = "2.9.7", minimap2 = "2.30"),
    qc = list(nanopore_depth = 61.5, contigs = 1, total_length = 4, n50 = 4, gc = 50),
    warnings = list("first", "second"),
    fasta = list(file = basename(fasta), sha256 = sum),
    started_at = "2026-12-24T10:00:00+0100"
  ))
  writeLines(toJSON(manifest, auto_unbox = TRUE), file.path(dir, paste0(isolate, ".assembly.json")))
  fasta
}

test_that("Illumina pairs are found under the usual names, lanes joined", {
  dir <- write_reads(local_tempdir(), c(
    "S1_S5_L001_R1_001.fastq.gz", "S1_S5_L001_R2_001.fastq.gz",
    "S1_S5_L002_R1_001.fastq.gz", "S1_S5_L002_R2_001.fastq.gz",
    "SRR123_1.fastq", "SRR123_2.fastq", "sub/x.y.R1.fq.gz", "sub/x.y.R2.fq.gz"
  ))
  sets <- assembly$find_read_sets(dir)
  expect_identical(sets$isolate, c("S1", "SRR123", "x.y"))
  expect_identical(sets$kind, rep("illumina", 3))
  expect_identical(basename(sets$r1[[1]]), sprintf("S1_S5_L00%d_R1_001.fastq.gz", 1:2))
  expect_identical(basename(sets$r2[[1]]), sprintf("S1_S5_L00%d_R2_001.fastq.gz", 1:2))
  expect_true(all(is.na(sets$problem)))
})

test_that("Nanopore files group by barcode folder and join their Illumina pair", {
  dir <- local_tempdir()
  write_reads(dir, c("fastq_pass/barcode01/a_0.fastq.gz", "fastq_pass/barcode01/a_1.fastq.gz"), 2000L)
  write_reads(dir, c("fastq_fail/barcode01/b_0.fastq.gz", "fastq_pass/unclassified/c.fastq.gz"), 2000L)
  write_reads(dir, "K1_ont.fastq.gz", 2000L)
  write_reads(dir, c("K1_R1.fastq.gz", "K1_R2.fastq.gz", "Undetermined_S0_R1_001.fastq.gz"))
  sets <- assembly$find_read_sets(dir)
  expect_identical(sets$isolate, c("barcode01", "K1"))
  expect_identical(sets$kind, c("ont", "hybrid"))
  expect_identical(sets$files, c(2L, 3L))
})

test_that("isolates with similar names stay apart", {
  dir <- local_tempdir()
  write_reads(dir, c("farm_S1_R1.fastq", "farm_S1_R2.fastq", "farm_S2_R1.fastq", "farm_S2_R2.fastq"))
  write_reads(dir, c("KP_1.fastq", "KP_2.fastq", "unclassified.fastq", "SQK-RBK114-24_unclassified.fastq"), 2000L)
  # One flow cell without barcodes: a single isolate in many files.
  write_reads(dir, sprintf("FBA1_pass_abcd1234_0f12ab34_%d.fastq", 0:11), 2000L)
  sets <- assembly$find_read_sets(dir)
  expect_identical(sets$isolate, c("farm_S1", "farm_S2", "FBA1_pass_abcd1234_0f12ab34", "KP_1", "KP_2"))
  expect_identical(sets$files, c(2L, 2L, 12L, 1L, 1L))
  expect_true(all(is.na(sets$problem)))
})

test_that("equal names in several folders are not joined silently", {
  dir <- local_tempdir()
  write_reads(dir, c("run1/barcode01/a.fastq", "run2/barcode01/b.fastq", "x.fastq", "x.fastq.gz"), 2000L)
  write_reads(dir, c("raw/A_R1.fastq", "raw/A_R2.fastq", "trimmed/A_R1.fastq", "trimmed/A_R2.fastq"))
  write_reads(dir, c("L1/B_L001_R1_001.fastq", "L1/B_L001_R2_001.fastq", "L2/B_L002_R1_001.fastq", "L2/B_L002_R2_001.fastq"))
  sets <- assembly$find_read_sets(dir)
  expect_identical(sets$isolate, c("A", "B", "barcode01", "x"))
  expect_identical(grepl("several times", sets$problem), c(TRUE, FALSE, TRUE, TRUE))
  expect_identical(sets$kind, c(NA, "illumina", NA, NA))
})

test_that("reads that cannot be assembled say why", {
  dir <- local_tempdir()
  write_reads(dir, c("lone_R1.fastq.gz", "single.fastq.gz"))
  write_reads(dir, "hifi.fastq.gz", 2000L, "@m64011_190830_220126/%d/ccs")
  writeLines("not reads", file.path(dir, "text.fastq"))
  con <- gzfile(file.path(dir, "revio.bam"), "wb")
  writeLines(c("BAM", "@RG\tID:1\tPL:PACBIO"), con)
  close(con)
  sets <- assembly$find_read_sets(dir)
  problem <- stats::setNames(sets$problem, sets$isolate)
  expect_match(problem[["lone"]], "do not match up")
  expect_match(problem[["single"]], "Single-end")
  expect_match(problem[["hifi"]], "PacBio")
  expect_match(problem[["revio"]], "PacBio")
  expect_match(problem[["text"]], "no readable reads")
  expect_true(all(is.na(sets$kind)))
  expect_identical(nrow(assembly$find_read_sets(local_tempdir())), 0L)
})

test_that("names must work as a file and be unique whatever their case", {
  bad <- c("", "a/b", "../a", ".a", "a.", "a:b", "\u00e4", "x", "X", "a\nb")
  expect_false(anyNA(assembly$name_problems(bad)))
  expect_true(all(is.na(assembly$name_problems(c("K-1", "a.b", "a b_2", "1")))))
})

test_that("a name the database has gets the next free number", {
  expect_identical(assembly$free_names(c("A", "b", "C"), c("a", "B")), c("A_2", "b_2", "C"))
  # Neither the database nor the other reads may have the new name either.
  expect_identical(assembly$free_names(c("A", "A_3"), c("A", "A_2")), c("A_4", "A_3"))
  expect_identical(assembly$free_names(c("A", "B"), c("A", "B"), 2L), c("A", "B_2"))
  expect_identical(assembly$free_names(character(0), "A"), character(0))
  expect_null(view_impl$rename_note(c("A", "B"), c(NA, NA)))
  expect_match(view_impl$rename_note(c("A_2", "B"), c("A", NA)), "^A was renamed to A_2, because the database already has")
  expect_match(view_impl$rename_note(c("A_2", "B_2"), c("A", "B")), "^2 isolates were renamed \\(for example A to A_2\\)")
  table <- view_impl$sets_table(
    data.frame(kind = c("ont", "ont"), problem = NA, files = 1, bytes = 1), c("A_2", "B"), c("<A>", NA)
  )
  expect_match(table$Reads[1], "^Nanopore \\(renamed, was &lt;A&gt;\\)")
  expect_identical(table$Reads[2], "Nanopore")
})

test_that("names are freed when the reads are read and when one is typed in", {
  dir <- write_reads(local_tempdir(), c("A_R1.fastq.gz", "A_R2.fastq.gz", "B_R1.fastq.gz", "B_R2.fastq.gz"))
  testServer(assembly_server, args = list(taken = shiny::reactive(c("A", "X"))), {
    sets(assembly$find_read_sets(dir))
    set_names(sets()$isolate, 1:2)
    expect_identical(isolate_names(), c("A_2", "B"))
    expect_identical(old_names(), c("A", NA))
    edit <- function(row, value) session$setInputs(sets_cell_edit = list(row = row, col = 0L, value = value))
    edit(2L, "x")
    expect_identical(isolate_names(), c("A_2", "x_2"))
    expect_identical(old_names(), c("A", "x"))
    edit(1L, "New")
    expect_identical(isolate_names(), c("New", "x_2"))
    expect_identical(old_names(), c(NA, "x"))
  })
})

test_that("species limits cover complexes and genera, and miss politely", {
  sa <- assembly$species_limits("Staphylococcus aureus")
  expect_true(sa$size_min < 2.8e6 && sa$size_max > 2.8e6)
  expect_true(all(c("gc_min", "gc_max", "n50_min", "contigs_max") %in% names(sa)))
  expect_true(length(assembly$species_limits("Klebsiella pneumoniae/variicola/quasipneumoniae")) == 6L)
  expect_true(length(assembly$species_limits("Clostridioides difficile")) == 6L)
  expect_identical(assembly$species_limits("Neisseria"), assembly$species_limits("Neisseria spp"))
  # A genus is not judged by the only one of its species QualiBact covers.
  expect_true(assembly$species_limits("Bordetella")$size_max > 5.4e6)
  expect_true(assembly$species_limits("Mycobacterium chimaera")$size_max > 6.6e6)
  expect_identical(names(assembly$species_limits("Burkholderia pseudomallei")), c("size_min", "size_max"))
  for (unknown in list("Nosuch species", NA_character_, character(0), NULL, "")) {
    expect_identical(assembly$species_limits(unknown), list())
  }
})

test_that("every species of the catalogue has sane limits or none", {
  table <- utils::read.csv(box::file("../../app/logic/data/assembly_qc.csv"))
  index <- utils::read.csv(box::file("../../app/logic/data/scheme_index.csv"))
  expect_true(all(table$species %in% index$species))
  expect_false(anyDuplicated(table$species) > 0)
  expect_true(all(table$size_min > 4e5 & table$size_min < table$size_max & table$size_max < 2e7))
  has_gc <- !is.na(table$gc_min)
  expect_true(all(table$gc_min[has_gc] < table$gc_max[has_gc]))
})

test_that("the job keeps single files as lists and maps every path", {
  dir <- write_reads(local_tempdir(), c("A_R1.fastq.gz", "A_R2.fastq.gz"))
  sets <- assembly$find_read_sets(dir)
  job_file <- assembly$write_assembly_job(
    sets, file.path(dir, "out"), file.path(dir, "job.json"),
    genome_size = 2.8e6, limits = list(size_min = 1), map_path = function(x) paste0("/mnt", x)
  )
  job <- fromJSON(job_file, simplifyVector = FALSE)
  expect_equal(job$genome_size, 2800000)
  expect_equal(job$limits$size_min, 1)
  one <- job$isolates[[1]]
  expect_true(is.list(one$r1) && length(one$r1) == 1L && length(one$long) == 0L)
  expect_true(all(startsWith(unlist(c(job$out, one$r1, one$r2)), "/mnt")))
  assembly$write_assembly_job(sets, dir, job_file)
  expect_identical(names(fromJSON(job_file)), c("out", "isolates"))
})

test_that("the log gives each isolate its state, a half-written line included", {
  event <- function(...) paste("@assembly", toJSON(list(...), auto_unbox = TRUE))
  lines <- c(
    "tool noise",
    event(isolate = "A", event = "start", kind = "ont"),
    event(
      isolate = "A", event = "done", fasta = "/x/A.fasta", warnings = c("w1", "w2"),
      qc = list(contigs = 3, n50 = 9, total_length = 10, gc = 50.1, illumina_depth = 90, nanopore_depth = 60)
    ),
    event(isolate = "B", event = "failed", reason = "Too few"),
    event(isolate = "C", event = "start"),
    event(isolate = "C", event = "step", step = "assemble", at = 0.05),
    event(isolate = "C", event = "progress", at = 0.27),
    event(isolate = "other", event = "failed", reason = "?"),
    "@assembly {\"isolate\": \"D\", \"eve"
  )
  got <- assembly$parse_assembly_log(lines, c("A", "B", "C", "D"))
  expect_identical(got$status, c("Assembled", "Failed", "Running", "Pending"))
  expect_identical(got$step[3], "assemble")
  expect_equal(got$at, c(0, 0, 0.27, 0))
  expect_equal(got$depth[1], 60)
  expect_identical(got$warnings[1], "w1\nw2")
  expect_identical(got$reason[2], "Too few")
  expect_identical(nrow(assembly$parse_assembly_log(lines, character(0))), 0L)
})

test_that("provenance is stored once, without names that could identify a patient", {
  dir <- local_tempdir()
  db <- file.path(dir, "a.db")
  file.create(db)
  fasta <- write_assembly(dir)
  expect_true(assembly$store_assembly_provenance(db, "A", fasta))
  expect_true(assembly$store_assembly_provenance(db, "A", fasta))
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(con))
  row <- DBI::dbReadTable(con, "assembly_provenance")
  expect_identical(nrow(row), 1L)
  expect_identical(row$assembler, "Flye 2.9.7")
  expect_equal(row$depth, 61.5)
  expect_identical(row$warnings, "first\nsecond")
  expect_no_match(row$manifest, "Jane|A\\.fasta")
  expect_match(row$manifest, "ab12")
  expect_true("assembly_provenance" %in% ISOLATE_KEYED_TABLES)
})

test_that("a genome without a matching manifest gets no provenance", {
  dir <- local_tempdir()
  db <- file.path(dir, "a.db")
  fasta <- write_assembly(dir)
  cat("ACGT\n", file = fasta, append = TRUE)
  expect_null(assembly$read_manifest(fasta))
  expect_false(assembly$store_assembly_provenance(db, "A", fasta))
  other <- write_assembly(dir, "B")
  writeLines("{broken", file.path(dir, "B.assembly.json"))
  expect_null(assembly$read_manifest(other))
  file.remove(file.path(dir, "B.assembly.json"))
  expect_null(assembly$read_manifest(other))
})

test_that("results are escaped, and warnings stand out", {
  results <- assembly$parse_assembly_log(character(0), c("<b>", "B"))
  results$status <- c("Failed", "Assembled")
  results$reason[1] <- "<script>"
  results$warnings[2] <- "one\ntwo"
  table <- view_impl$results_table(results)
  expect_identical(table$Isolate[1], "&lt;b&gt;")
  expect_match(table$Notes[1], "&lt;script&gt;", fixed = TRUE)
  expect_identical(table$Notes[2], "one<br>two")
  expect_match(table$Status[2], "text-bg-warning")
})

test_that("the module runs a job and hands over what was assembled", {
  dir <- write_reads(local_tempdir(), c("A_R1.fastq.gz", "A_R2.fastq.gz", "B_R1.fastq.gz", "B_R2.fastq.gz"))
  log <- tempfile(fileext = ".log")
  alive <- TRUE
  started <- NULL
  # What the module imports sits in the parent of its namespace.
  imports <- parent.env(view_impl)
  original <- imports$start_assembly
  put <- function(value) {
    unlockBinding("start_assembly", imports)
    assign("start_assembly", value, envir = imports)
  }
  withr::defer(put(original))
  put(function(sets, out_dir, log_file, genome_size, limits) {
    started <<- list(sets = sets, out = out_dir, size = genome_size, limits = limits)
    log <<- log_file
    list(is_alive = function() alive, kill_tree = function() alive <<- FALSE)
  })

  testServer(
    assembly_server,
    args = list(species = shiny::reactive("Staphylococcus aureus")),
    {
      sets(assembly$find_read_sets(dir))
      isolate_names(c("A", "bad/name"))
      chosen_out(file.path(dir, "out"))
      session$setInputs(size = 9, own_size = FALSE, type_after = TRUE, sets_rows_selected = integer(0))
      expect_match(setup_problem(), "at least one")
      session$setInputs(sets_rows_selected = 1:2)
      expect_match(setup_problem(), "another name")
      isolate_names(c("A", "C"))
      # The size is the species' own until another one is asked for.
      expect_equal(genome_size(), usual_size())
      session$setInputs(own_size = TRUE, size = 0)
      expect_match(setup_problem(), "genome size")
      session$setInputs(size = 2.8)
      expect_null(setup_problem())

      session$setInputs(start = 1)
      expect_true(active())
      expect_identical(progress()$text, "Preparing the assembly ...")
      cat("@assembly {\"isolate\":\"A\",\"event\":\"start\"}\n@assembly {\"isolate\":\"A\",\"event\":\"step\",\"step\":\"trim\",\"at\":0.02}\ntool output\n", file = log)
      session$elapse(1100)
      expect_identical(progress()$text, "A (1 of 2): Trimming Illumina reads")
      expect_equal(progress()$percent, 2)
      expect_identical(queue()$input, c("Illumina", "Illumina"))
      expect_identical(c(progress()$done, progress()$total), c(0L, 2L))
      expect_identical(log_text(), "tool output")
      expect_identical(started$sets$isolate, c("A", "C"))
      expect_equal(started$size, 2.8e6)
      expect_equal(started$limits$size_min, 2600000)

      cat("@assembly {\"isolate\":\"A\",\"event\":\"done\",\"fasta\":\"/mnt/c/A.fasta\",\"qc\":{},\"warnings\":[]}\n", file = log)
      alive <<- FALSE
      session$elapse(1000)
      expect_true(active())
      expect_identical(c(progress()$percent, progress()$done), c(100, 1))
      session$elapse(1500)
      expect_false(active())
      expect_identical(Run$results$status, c("Assembled", "Failed"))
      expect_match(Run$results$reason[2], "unexpectedly")
      expect_identical(finished()$files, file.path(dir, "out", "A.fasta"))
      expect_true(finished()$type)
      expect_match(progress()$text, "finished: 1 of 2")
      expect_identical(progress()$done, 2L)
      expect_true(progress()$warn)

      # A stopped run hands over what is done, but types nothing by itself.
      alive <<- TRUE
      session$setInputs(start = 2)
      cat("@assembly {\"isolate\":\"A\",\"event\":\"reused\",\"fasta\":\"/mnt/c/A.fasta\",\"qc\":{},\"warnings\":[]}\n", file = log)
      session$returned$terminate()
      session$elapse(1500)
      expect_identical(Run$results$status, c("Reused", "Stopped"))
      expect_false(finished()$type)
      expect_identical(finished()$n, 2L)
    }
  )
})

test_that("the progress bar follows one isolate until it was shown finished", {
  look <- function(...) data.frame(status = c(...))
  next_shown <- view_impl$next_shown
  expect_null(next_shown(look("Pending", "Pending"), NULL, NULL))
  before <- look("Running", "Running", "Pending")
  expect_identical(next_shown(before, NULL, look("Pending", "Pending", "Pending")), 1L)
  now <- look("Assembled", "Running", "Running")
  expect_identical(next_shown(now, 1L, before), 1L)
  expect_identical(next_shown(now, 1L, now), 2L)
  expect_identical(next_shown(look("Assembled", "Failed", "Assembled"), 2L, now), 2L)
})

test_that("the record of an assembly follows its isolate", {
  dir <- local_tempdir()
  stored <- function(db) {
    con <- DBI::dbConnect(RSQLite::SQLite(), db)
    on.exit(DBI::dbDisconnect(con))
    if (!"assembly_provenance" %in% DBI::dbListTables(con)) return(character(0))
    DBI::dbGetQuery(con, "SELECT isolate FROM assembly_provenance ORDER BY isolate")$isolate
  }
  peer <- file.path(dir, "peer.db")
  build_db(peer, default_peer())
  local <- file.path(dir, "local.db")
  build_db(local, default_local(), metadata = meta_df(c("A", "B")))
  for (isolate in c("A", "B")) {
    assembly$store_assembly_provenance(local, isolate, write_assembly(dir, isolate))
  }
  assembly$store_assembly_provenance(peer, "C", write_assembly(dir, "C"))

  out <- file.path(dir, "out.db")
  db_export$export_database(local, out, "A")
  expect_identical(stored(out), "A")

  # A local database that has never seen the table gets it from the import.
  bare <- file.path(dir, "bare.db")
  build_db(bare, default_local(), metadata = meta_df(c("A", "B")))
  utils::capture.output(suppressMessages(db_import$merge_databases(
    bare, peer,
    db_import$default_resolutions(db_import$classify_isolate_collisions(bare, peer)),
    backup = FALSE
  )))
  expect_identical(stored(bare), "C")

  remove_isolates(local, "A")
  expect_identical(stored(local), "B")
})

test_that("typing records how an assembled genome was made, and nothing for others", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  made <- write_assembly(dir, "A")
  other <- file.path(dir, "B.fasta")
  writeLines(c(">x", "ACGT"), other)

  testServer(typing$server, args = list(db_path = shiny::reactive(path)), {
    Typing$queued_strains <- c("A", "B")
    Typing$queued_files <- c(made, other)
    section <- function(name) c(
      paste("Processing Strain:", name),
      "[INFO: 2026-08-05 09:00:00,000] DONE", "cgMLST exit: 0",
      "Strain elapsed: 10", "Strain finished: 09:00:10"
    )
    lines <- c(section("A"), section("B"))
    persist_results(parse_typing_log(lines, Typing$queued_strains), lines)
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con))
    expect_identical(DBI::dbReadTable(con, "assembly_provenance")$isolate, "A")
  })
})

test_that("one queue shows reads, genomes and typed isolates", {
  impl <- environment(typing$server)
  what <- function(q) with(impl$queue_summary(q), paste(n, what))
  # FASTA files alone; one name is taken.
  q <- impl$genome_queue(c("/x/A.fasta", "/x/B.fa"), c("A", "B"), NULL, NULL, "B", character(0))
  expect_identical(q$label, c("A.fasta", "B.fa"))
  expect_identical(q$typing, c("Will be typed", "Name in database"))
  expect_identical(what(q), c("1 to type", "1 skipped"))
  # Reads being assembled: nothing has a file yet.
  asm <- data.frame(
    isolate = c("A", "B", "C", "D"), status = c("Reused", "Running", "Failed", "Pending"),
    at = c(1, 0.4, 0.1, 0), input = "Illumina"
  )
  q <- impl$genome_queue(character(0), character(0), asm, NULL, character(0), "D")
  expect_identical(q$assembly, c("Assembled", "Running", "Failed", "Waiting"))
  expect_identical(q$typing, c("Will be typed", "Will be typed", "", "Excluded"))
  expect_identical(what(q), c("2 to assemble", "2 to type", "1 not assembled", "1 excluded"))
  # Typed: in the database by this run, not skipped because of it.
  results <- data.frame(strain = "A", status = "Added")
  q <- impl$genome_queue("/x/A.fasta", "A", asm[1, ], results, "A", character(0))
  expect_identical(q$typing, "Added")
  expect_identical(what(q), "1 typed")
  # Start would type a failed one again, but not one left out since.
  results <- data.frame(strain = c("A", "B"), status = c("Error", "Stopped"))
  q <- impl$genome_queue(c("/x/A.fa", "/x/B.fa"), c("A", "B"), NULL, results, character(0), "B")
  expect_identical(q$typing, c("Error", "Excluded"))
  expect_identical(what(q), c("1 not typed", "1 excluded"))
  expect_identical(nrow(impl$genome_queue(character(0), character(0), NULL, NULL, NULL, character(0))), 0L)
})

test_that("finished assemblies become the genomes to type", {
  dir <- local_tempdir()
  path <- file.path(dir, "db.db")
  build_db(path, default_local())
  files <- c(write_assembly(dir, "new1"), write_assembly(dir, "new2"))

  testServer(typing$server, args = list(db_path = shiny::reactive(path)), {
    session$flushReact()
    set_selection(files)
    expect_identical(basename(Typing$genome_input), c("new1.fasta", "new2.fasta"))
    expect_false(session$returned$assembly_active())
  })
})
