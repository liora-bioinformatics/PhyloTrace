box::use(
  testthat[
    expect_equal,
    expect_error,
    expect_false,
    expect_identical,
    expect_setequal,
    expect_true,
    test_that
  ],
  withr[local_tempdir],
)
box::use(
  app /
    logic /
    db_export[export_preview, export_database, exportable_custom_fields],
  app / logic / clusters[cluster_runs, cluster_table, save_clusters],
  app / logic / provenance[store_provenance],
  app / logic / db_compat[check_import_compatibility],
  app / logic / geocode_cache[read_geocodes, write_geocodes],
)

fixture <- function(dir, ...) {
  db <- file.path(dir, "source.db")
  build_db(
    db,
    default_local(),
    metadata = meta_df(
      c("A", "B"),
      extra = list(sample_collected_by = c("lab-x", "lab-y"))
    ),
    ...
  )
  db
}

test_that("export_preview counts the subset without writing anything", {
  dir <- local_tempdir()
  src <- fixture(dir)
  before <- list.files(dir)

  p <- export_preview(src, "A", "sample_collection_date", TRUE)

  expect_equal(p$n_isolates, 1L)
  expect_equal(p$n_loci, 3L)
  # 3 ref alleles + A's 3, none shared in this fixture
  expect_equal(p$n_calls, 6L)
  expect_identical(
    p$columns,
    c("isolate", "organism", "sample_collection_date")
  )
  expect_identical(list.files(dir), before)
})

test_that("export refuses to replace its own source or write into a folder", {
  dir <- local_tempdir()
  src <- fixture(dir)
  size <- file.size(src)

  expect_error(export_database(src, src, "A"), "cannot replace the database")
  expect_error(
    export_database(src, file.path(dir, ".", "source.db"), "A"),
    "cannot replace the database"
  )
  link <- file.path(dir, "link.db")
  file.symlink(src, link)
  expect_error(export_database(src, link, "A"), "cannot replace the database")
  folder <- file.path(dir, "folder.db")
  dir.create(folder)
  expect_error(export_database(src, folder, "A"), "is a folder")
  expect_identical(file.size(src), size)
})

test_that("export carries the scheme reference and prunes to used alleles", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  res <- export_database(src, dest, "A", "sample_collection_date")

  expect_true(file.exists(dest))
  expect_equal(res$n_isolates, 1L)

  # `ref` must survive regardless of the isolate selection: without it the file
  # has no scheme.
  expect_setequal(q1(dest, "SELECT DISTINCT souche FROM mlst"), c("ref", "A"))

  # sequences/hashes pruned to exactly what mlst references, and still aligned
  expect_equal(
    q1(dest, "SELECT COUNT(*) FROM sequences"),
    q1(dest, "SELECT COUNT(DISTINCT seqid) FROM mlst")
  )
  expect_equal(
    q1(dest, "SELECT COUNT(*) FROM hashes"),
    q1(dest, "SELECT COUNT(*) FROM sequences")
  )
  expect_equal(
    q1(
      dest,
      "SELECT COUNT(*) FROM mlst m LEFT JOIN sequences s ON s.id = m.seqid WHERE s.id IS NULL"
    ),
    0L
  )
})

test_that("exported hashes still equal sha256 of the sequence", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")
  export_database(src, dest, c("A", "B"))

  rows <- qdf(
    dest,
    "SELECT s.sequence AS seq, h.hash AS hash
       FROM sequences s JOIN hashes h ON h.id = s.id"
  )
  expect_identical(as.character(openssl::sha256(rows$seq)), rows$hash)
})

test_that("export preserves the DDL pyMLST depends on", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")
  export_database(src, dest, "A")

  mlst_sql <- q1(
    dest,
    "SELECT sql FROM sqlite_master WHERE type='table' AND name='mlst'"
  )
  expect_true(grepl("PRIMARY KEY", mlst_sql, fixed = TRUE))
  expect_true(grepl("FOREIGN KEY", mlst_sql, fixed = TRUE))

  idx <- qdf(
    dest,
    "SELECT name FROM sqlite_master WHERE type='index' AND tbl_name='mlst'"
  )$name
  expect_setequal(
    idx,
    c("ix_gene", "ix_seqid", "ix_souche", "ix_souche_gene_seqid")
  )

  # alembic_version is pyMLST's migration stamp; it must travel verbatim.
  expect_identical(q1(dest, "SELECT version_num FROM alembic_version"), "a793f8f3fd83")
  expect_equal(q1(dest, "SELECT COUNT(*) FROM mlst_type"), 1L)
})

test_that("withheld metadata columns never reach the destination", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  export_database(src, dest, c("A", "B"), metadata_cols = "sample_collection_date")

  cols <- names(qdf(dest, "SELECT * FROM metadata LIMIT 0"))
  expect_identical(cols, c("isolate", "organism", "sample_collection_date"))
  expect_false("sample_collected_by" %in% cols)
  expect_false("geo_loc_name_country" %in% cols)
  expect_equal(q1(dest, "SELECT COUNT(*) FROM metadata"), 2L)
})

test_that("a full export is a structural clone of the source", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  all_cols <- names(qdf(src, "SELECT * FROM metadata LIMIT 0"))
  export_database(src, dest, c("A", "B"), metadata_cols = all_cols)

  # Same column *order*, not merely the same column set: a peer diffing the two
  # files should see the same table shape.
  expect_identical(
    names(qdf(dest, "SELECT * FROM metadata LIMIT 0")),
    all_cols
  )

  for (tbl in c("mlst", "sequences", "hashes", "metadata", "targets", "mlst_type")) {
    expect_identical(
      qdf(dest, sprintf("SELECT * FROM %s", tbl)),
      qdf(src, sprintf("SELECT * FROM %s", tbl)),
      info = tbl
    )
  }
})

test_that("saved cluster definitions travel with a whole collection only", {
  # The label, the anchor and the run row are the nomenclature, and until now
  # an export carried none of them: a colleague received a database whose
  # cgMLST clusters had simply vanished.
  dir <- local_tempdir()
  src <- fixture(dir)
  save_clusters(src, 3, min_completeness = 0)
  expect_equal(nrow(cluster_table(src, 3)), 1L)

  whole <- file.path(dir, "whole.db")
  export_database(src, whole, c("A", "B"))
  expect_identical(
    qdf(whole, "SELECT * FROM phylotrace_clusters"),
    qdf(src, "SELECT * FROM phylotrace_clusters")
  )
  expect_equal(cluster_runs(whole)$threshold, 3L)
  expect_identical(cluster_table(whole, 3)$label, cluster_table(src, 3)$label)

  # A subset is a different collection, so the definition is not an answer
  # about it: its run row would claim isolates the file does not hold and its
  # anchor would name a profile that is no longer the smallest.
  part <- file.path(dir, "part.db")
  export_database(src, part, "A")
  expect_equal(nrow(cluster_runs(part)), 0L)
  expect_false("phylotrace_clusters" %in% qdf(
    part,
    "SELECT name FROM sqlite_master WHERE type = 'table'"
  )$name)
})

test_that("a partial export keeps the source's column order", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  # `organism` is carried automatically, and stays where the source put it
  # rather than being hoisted to the front.
  export_database(src, dest, "A", metadata_cols = "geo_loc_name_country")

  src_cols <- names(qdf(src, "SELECT * FROM metadata LIMIT 0"))
  out_cols <- names(qdf(dest, "SELECT * FROM metadata LIMIT 0"))

  expect_true("organism" %in% out_cols)
  expect_identical(out_cols, src_cols[src_cols %in% out_cols])
})

test_that("metadata can be withheld entirely", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  export_database(src, dest, "A", include_metadata = FALSE)

  tables <- qdf(dest, "SELECT name FROM sqlite_master WHERE type='table'")$name
  expect_false("metadata" %in% tables)
  expect_true(all(c("mlst", "mlst_type", "sequences") %in% tables))
})

test_that("only the selected isolates' metadata rows are written", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  export_database(src, dest, "A")

  expect_identical(q1(dest, "SELECT isolate FROM metadata"), "A")
})

test_that("an exported subset is importable back into its source", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")
  export_database(src, dest, "A")

  checks <- check_import_compatibility(src, dest)
  expect_false(attr(checks, "blocked"))
  expect_true(all(checks$status == "pass"))
})

test_that("export rejects an unknown or empty isolate selection", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  expect_error(export_database(src, dest, "does_not_exist"), "Unknown isolate")
  expect_error(export_database(src, dest, character(0)), "at least one isolate")
  expect_false(file.exists(dest))
})

test_that("a failed export leaves no partial file behind", {
  dir <- local_tempdir()
  src <- fixture(dir)
  dest <- file.path(dir, "out.db")

  expect_error(export_database(src, dest, "nope"))
  expect_identical(list.files(dir, pattern = "\\.part$"), character(0))
  expect_false(file.exists(dest))
})

# --- Analysis-result tables (classical_mlst / amr_*) -----------------------

test_that("result tables travel only when requested, filtered to the selection", {
  dir <- local_tempdir()
  src <- fixture(dir)
  seed_results(src, c("A", "B")) # both isolates get classical + AMR rows
  dest <- file.path(dir, "out.db")

  export_database(
    src,
    dest,
    "A",
    include_classical = TRUE,
    include_amr = TRUE
  )

  # Only the selected isolate's rows travel; B's are left behind.
  for (tbl in c("classical_mlst", "amr_results", "amr_summary")) {
    expect_setequal(
      q1(dest, sprintf("SELECT DISTINCT isolate FROM %s", tbl)),
      "A"
    )
  }
})

test_that("result tables are omitted by default", {
  dir <- local_tempdir()
  src <- fixture(dir)
  seed_results(src, "A")
  dest <- file.path(dir, "out.db")

  export_database(src, dest, "A")

  tbls <- qdf(dest, "SELECT name FROM sqlite_master WHERE type='table'")$name
  expect_false("classical_mlst" %in% tbls)
  expect_false("amr_results" %in% tbls)
  expect_false("amr_summary" %in% tbls)
})

test_that("requesting a result table the source lacks is a no-op, not an error", {
  dir <- local_tempdir()
  src <- fixture(dir)
  seed_results(src, "A", classical = TRUE, amr = FALSE) # no AMR tables
  dest <- file.path(dir, "out.db")

  expect_error(
    export_database(src, dest, "A", include_classical = TRUE, include_amr = TRUE),
    NA
  )

  tbls <- qdf(dest, "SELECT name FROM sqlite_master WHERE type='table'")$name
  expect_true("classical_mlst" %in% tbls)
  expect_false("amr_results" %in% tbls)
})

test_that("exported result-table DDL matches the source verbatim", {
  dir <- local_tempdir()
  src <- fixture(dir)
  seed_results(src, "A")
  dest <- file.path(dir, "out.db")

  export_database(src, dest, "A", include_classical = TRUE, include_amr = TRUE)

  for (nm in c("classical_mlst", "amr_results", "amr_summary")) {
    expect_identical(
      q1(dest, "SELECT sql FROM sqlite_master WHERE name = ?", list(nm)),
      q1(src, "SELECT sql FROM sqlite_master WHERE name = ?", list(nm)),
      info = nm
    )
  }
})

test_that("an export carries the provenance of the isolates it contains", {
  dir <- local_tempdir()
  src <- file.path(dir, "src.db")
  build_db(src, default_local(), metadata = meta_df(c("A", "B")))
  store_provenance(src, "A", list(genome_digest = "digestA", pymlst_version = "2.2.2"))
  store_provenance(src, "B", list(genome_digest = "digestB", pymlst_version = "2.2.2"))

  out <- file.path(dir, "out.db")
  export_database(src, out, "A")

  con <- DBI::dbConnect(RSQLite::SQLite(), out)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  rows <- DBI::dbGetQuery(con, "SELECT isolate, genome_digest FROM typing_provenance")

  # Only the exported isolate's row travels, exactly like its results.
  expect_identical(rows$isolate, "A")
  expect_identical(rows$genome_digest, "digestA")
})

test_that("only the geocoded places of what is exported travel with it", {
  dir <- local_tempdir()
  src <- file.path(dir, "source.db")
  build_db(
    src,
    default_local(),
    metadata = meta_df(
      c("A", "B"),
      extra = list(geo_loc_name_city = c("Berlin", "Munich"))
    )
  )
  write_geocodes(src, data.frame(
    place = c("Berlin", "Munich"),
    latitude = c(52.52, 48.14),
    longitude = c(13.4, 11.58)
  ))
  places <- function(...) {
    dest <- file.path(dir, "out.db")
    export_database(src, dest, "A", ...)
    read_geocodes(dest)$place
  }

  expect_identical(places("geo_loc_name_city"), "Berlin")
  expect_identical(places("sample_collection_date"), character(0))
  expect_identical(places(include_metadata = FALSE), character(0))
})

test_that("provenance claims about left-out results are cleared in the export", {
  dir <- local_tempdir()
  src <- fixture(dir)
  seed_results(src, "A")
  store_provenance(src, "A", list(
    genome_digest = "d",
    cla_status = "known",
    amr_status = "done"
  ))
  dest <- file.path(dir, "out.db")

  export_database(src, dest, "A", include_classical = FALSE, include_amr = TRUE)

  row <- qdf(dest, "SELECT genome_digest, cla_status, amr_status FROM typing_provenance")
  expect_identical(row$genome_digest, "d")
  expect_true(is.na(row$cla_status))
  expect_identical(row$amr_status, "done")
  # The source keeps its own record.
  expect_identical(q1(src, "SELECT cla_status FROM typing_provenance"), "known")
})
