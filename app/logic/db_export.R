# app/logic/db_export.R
#
# Exports a user-selected subset of the loaded database to a new SQLite `.db`
# file compatible with peer instances.
#
# To protect sensitive or confidential data, the target file is generated fresh
# from schema DDL rather than via copy-and-prune operations. Unselected isolates
# and unchosen metadata columns are never written to disk.
#
# Database schema definitions (DDL) are replayed directly from the source
# `sqlite_master` table instead of using `CREATE TABLE ... AS SELECT`. This
# preserves essential constraints, primary keys, foreign key definitions, and
# indexing structures required for downstream typing.

box::use(
  DBI,
  fs[file_info],
  rlang[`%||%`],
)

box::use(
  app / logic / amr[AMR_ORGANISM_KEY],
  app / logic / db_compat[REF_SOUCHE, attach_ro, connect_ro],
  app / logic / db_connect[connect, quote_ident],
  app / logic / geocode_cache[build_place_strings, GEOCODE_TABLE],
  app / logic / logging[log_event, or_log],
  app / logic / mlst_scheme[MLST_SCHEME_TABLES],
  app / logic / species[TAXID_KEY],
)

# Core scheme tables copied verbatim when present. Carrying `alembic_version`
# maintains pyMLST schema tracking, `targets` and `scheme_overview` support
# summary views in client applications, and the classical MLST scheme tables
# let the receiving database keep typing sequence types.
SCHEME_TABLES <- c(
  "mlst_type",
  "alembic_version",
  "targets",
  "scheme_overview",
  MLST_SCHEME_TABLES
)

# Optional analysis result tables linked by isolate ID.
# These tables do not contain allele foreign keys, allowing straightforward
# filtering during export operations.
CLASSICAL_TABLES <- c("classical_mlst")
AMR_TABLES <- c("amr_results", "amr_summary")

# Genome provenance: assembly checksums, so receiving systems can verify genome
# integrity, and the per-isolate record of the software and reference data that
# produced each call.
GENOME_TABLES <- c("genome_hashes", "typing_provenance")

# User-defined custom metadata variables.
# Variable selection is managed individually per field to permit targeted sharing.
#' @export
CUSTOM_TABLES <- c("phylotrace_custom_fields", "phylotrace_custom_values")

# The stored cgMLST cluster definitions (app/logic/clusters.R). Named here
# rather than imported for the same reason every other group above is: this
# file's business is which tables travel, not what they mean.
#
# They travel only with a whole collection. A saved definition is an answer
# about the isolates it was run over - its run row says how many there were,
# its labels were issued for the clusters they made, and its anchor is the
# smallest profile hash among members. Carry that into an export holding a
# tenth of those isolates and every one of those statements becomes false,
# with no way for the recipient to tell. Re-running the definition over the
# subset is the honest thing, and it is theirs to do.
CLUSTER_TABLES <- c(
  "phylotrace_cluster_runs",
  "phylotrace_clusters",
  "phylotrace_cluster_members",
  "phylotrace_cluster_history"
)

# The Analysis Dashboard's tables. Only an export of one Analysis carries them:
# plot previews can show any isolate and any variable, so they must not slip
# into an export that leaves some of those out.
ANALYSIS_TABLES <- c(
  "phylotrace_analyses",
  "phylotrace_plots",
  "phylotrace_notes",
  "phylotrace_analysis_log"
)

# Resolves requested analysis result tables that exist in the source database.
.result_tables <- function(src_tables, include_classical, include_amr) {
  wanted <- c(
    if (isTRUE(include_classical)) CLASSICAL_TABLES,
    if (isTRUE(include_amr)) AMR_TABLES,
    GENOME_TABLES
  )
  intersect(wanted, src_tables)
}

#' Query Available Analysis Result Tables
#'
#' Inspects the source database to determine which optional analysis tables are present.
#'
#' @param db_path Character path to the SQLite database file.
#' @return A list with logical flags `classical` and `amr` indicating table availability.
#' @export
available_result_tables <- function(db_path) {
  out <- list(classical = FALSE, amr = FALSE)
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(out)
  }
  con <- tryCatch(connect_ro(db_path), error = or_log("Opening a database"))
  if (is.null(con)) {
    return(out)
  }
  on.exit(DBI$dbDisconnect(con))
  tbls <- DBI$dbListTables(con)
  out$classical <- all(CLASSICAL_TABLES %in% tbls)
  out$amr <- all(AMR_TABLES %in% tbls)
  out
}

#' Retrieve Custom Metadata Fields
#'
#' Retrieves ordered names of custom metadata fields defined in the database.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Character vector of custom field names in display order.
#' @export
exportable_custom_fields <- function(db_path) {
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(character(0))
  }
  con <- tryCatch(connect_ro(db_path), error = or_log("Opening a database"))
  if (is.null(con)) {
    return(character(0))
  }
  on.exit(DBI$dbDisconnect(con))

  if (!all(CUSTOM_TABLES %in% DBI$dbListTables(con))) {
    return(character(0))
  }
  DBI$dbGetQuery(
    con,
    "SELECT name FROM phylotrace_custom_fields ORDER BY COALESCE(position, id)"
  )$name
}

# Filters requested custom fields against those present in the source database.
.custom_out_fields <- function(con, src_tables, custom_fields) {
  if (!length(custom_fields) || !all(CUSTOM_TABLES %in% src_tables)) {
    return(character(0))
  }
  have <- DBI$dbGetQuery(
    con,
    "SELECT name FROM phylotrace_custom_fields ORDER BY COALESCE(position, id)"
  )$name
  intersect(have, custom_fields)
}

# Immutable metadata columns exported by default regardless of user selection.
#' @export
METADATA_FIXED_COLS <- c("isolate", "organism")

# Default progress callback placeholder.
.noop_progress <- function(frac, msg) invisible(NULL)

# Reconstructs table or index DDL directly from sqlite_master to preserve schema constraints.
.source_ddl <- function(con, type, names) {
  if (!length(names)) {
    return(character(0))
  }
  res <- DBI$dbGetQuery(
    con,
    sprintf(
      "SELECT name, sql FROM sqlite_master
        WHERE type = ? AND sql IS NOT NULL
          AND name IN (%s)",
      paste(rep("?", length(names)), collapse = ", ")
    ),
    params = c(list(type), as.list(names))
  )
  stats::setNames(res$sql, res$name)
}

#' Summarize Planned Export Contents
#'
#' Calculates isolate, allele, locus counts, and column selections for an export
#' job without writing to disk.
#'
#' @param src_path Character path to the source database file.
#' @param isolates Character vector of isolate IDs selected for export.
#' @param metadata_cols Character vector of metadata columns selected for inclusion.
#' @param include_metadata Logical indicating whether metadata should be exported.
#' @param custom_fields Character vector of custom fields selected for inclusion.
#' @return A list containing summary metrics and selected field metadata.
#' @export
export_preview <- function(
  src_path,
  isolates,
  metadata_cols = character(0),
  include_metadata = TRUE,
  custom_fields = character(0)
) {
  con <- connect_ro(src_path)
  on.exit(DBI$dbDisconnect(con), add = TRUE)

  # Exclude reference strain key from isolate filter list
  isolates <- setdiff(unique(isolates), REF_SOUCHE)

  if (!length(isolates)) {
    return(list(
      n_isolates = 0L,
      n_loci = 0L,
      n_alleles = 0L,
      n_calls = 0L,
      ref_calls = 0L,
      ref_alleles = 0L,
      columns = character(0),
      custom_fields = character(0)
    ))
  }

  .write_selection(con, isolates)

  # Compute allele and locus metrics, including the required reference strain
  counts <- DBI$dbGetQuery(
    con,
    "SELECT COUNT(*) AS calls,
            COUNT(DISTINCT gene) AS loci,
            COUNT(DISTINCT seqid) AS alleles
       FROM mlst
      WHERE souche = ? OR souche IN (SELECT isolate FROM sel)",
    params = list(REF_SOUCHE)
  )

  # The reference strain's own contribution, reported separately so a `.db`
  # export doesn't inflate the isolate-facing tiles.
  ref_counts <- DBI$dbGetQuery(
    con,
    "SELECT COUNT(*) AS calls, COUNT(DISTINCT seqid) AS alleles
       FROM mlst WHERE souche = ?",
    params = list(REF_SOUCHE)
  )

  list(
    n_isolates = length(isolates),
    n_loci = as.integer(counts$loci),
    n_alleles = as.integer(counts$alleles),
    n_calls = as.integer(counts$calls),
    ref_calls = as.integer(ref_counts$calls),
    ref_alleles = as.integer(ref_counts$alleles),
    columns = if (include_metadata) {
      .metadata_out_cols(con, metadata_cols)
    } else {
      character(0)
    },
    custom_fields = .custom_out_fields(con, DBI$dbListTables(con), custom_fields)
  )
}

# Clears the provenance claims about results the export leaves out, so a
# receiving database never reads a classical MLST or AMR status it has no rows
# for.
.blank_provenance <- function(con, classical, amr) {
  cols <- DBI$dbListFields(con, "typing_provenance")
  drop <- c(
    if (!classical) grep("^cla_", cols, value = TRUE),
    if (!amr) grep("^amr_", cols, value = TRUE)
  )
  if (!length(drop)) {
    return(invisible(0L))
  }
  invisible(DBI$dbExecute(
    con,
    sprintf(
      "UPDATE main.typing_provenance SET %s",
      paste(paste(quote_ident(drop), "= NULL"), collapse = ", ")
    )
  ))
}

# Writes target isolate selections to a temporary SQLite table to optimize query evaluation.
.write_selection <- function(con, isolates) {
  DBI$dbWriteTable(
    con,
    "sel",
    data.frame(isolate = isolates, stringsAsFactors = FALSE),
    temporary = TRUE,
    overwrite = TRUE
  )
}

# Determines metadata output columns in source ordering, keeping fixed columns.
.metadata_out_cols <- function(con, metadata_cols) {
  if (!"metadata" %in% DBI$dbListTables(con)) {
    return(character(0))
  }
  have <- DBI$dbListFields(con, "metadata")
  keep <- union(intersect(METADATA_FIXED_COLS, have), metadata_cols)
  have[have %in% keep]
}

# TRUE when two paths name the same file, also through a link or a different
# spelling of the path.
.same_file <- function(a, b) {
  if (identical(
    normalizePath(a, winslash = "/", mustWork = FALSE),
    normalizePath(b, winslash = "/", mustWork = FALSE)
  )) {
    return(TRUE)
  }
  if (!file.exists(a) || !file.exists(b)) {
    return(FALSE)
  }
  info <- file_info(c(a, b))
  isTRUE(info$inode[1] == info$inode[2] && info$device_id[1] == info$device_id[2])
}

#' Export Database Subset
#'
#' Generates a new SQLite database file containing selected isolates, metadata,
#' custom fields, and analysis tables.
#'
#' @param src_path Character path to the source SQLite database file.
#' @param dest_path Character path for the output SQLite database file.
#' @param isolates Character vector of isolate IDs to export.
#' @param metadata_cols Character vector of metadata columns to include.
#' @param include_metadata Logical indicating whether to include metadata.
#' @param include_classical Logical indicating whether to include classical MLST data.
#' @param include_amr Logical indicating whether to include AMR screening results.
#' @param custom_fields Character vector of custom field names to include.
#' @param analysis_id Integer id of an Analysis to include with its plots, notes
#'   and history, or `NULL`. `isolates` must then cover every isolate its plots
#'   show, as their previews are copied as they are.
#' @param progress Optional callback function for reporting progress.
#' @return A list detailing exported records, field selections, and output file size.
#' @export
export_database <- function(
  src_path,
  dest_path,
  isolates,
  metadata_cols = character(0),
  include_metadata = TRUE,
  include_classical = FALSE,
  include_amr = FALSE,
  custom_fields = character(0),
  analysis_id = NULL,
  progress = NULL
) {
  progress <- progress %||% .noop_progress

  if (dir.exists(dest_path)) {
    stop("The export target is a folder. Choose a file name.")
  }
  if (.same_file(src_path, dest_path)) {
    stop("The export cannot replace the database it is exported from. Choose another file.")
  }

  isolates <- setdiff(unique(isolates), REF_SOUCHE)
  if (!length(isolates)) {
    stop("Select at least one isolate to export.")
  }

  src <- connect_ro(src_path)
  on.exit(DBI$dbDisconnect(src), add = TRUE)

  src_tables <- DBI$dbListTables(src)
  known <- DBI$dbGetQuery(src, "SELECT DISTINCT souche FROM mlst")$souche
  unknown <- setdiff(isolates, known)
  if (length(unknown)) {
    stop(
      "Unknown isolate(s): ",
      paste(utils::head(unknown, 5), collapse = ", ")
    )
  }

  meta_cols <- if (include_metadata) {
    .metadata_out_cols(src, metadata_cols)
  } else {
    character(0)
  }
  write_meta <- length(meta_cols) > 0L

  # Resolve optional result tables present in source
  result_tables <- .result_tables(src_tables, include_classical, include_amr)

  # Resolve custom metadata fields to export
  out_custom <- .custom_out_fields(src, src_tables, custom_fields)
  custom_tables <- if (length(out_custom)) CUSTOM_TABLES else character(0)

  # Geocoded places go wherever the metadata they were looked up from goes:
  # only those the exported isolates and columns still name (see below).
  geocode_tables <- if (write_meta) intersect(GEOCODE_TABLE, src_tables) else character(0)

  # Build target database in a temporary partial file to ensure atomic file generation
  part <- paste0(dest_path, ".part")
  if (file.exists(part)) {
    unlink(part)
  }

  # Not synchronised: an export cut short is started again.
  con <- connect(part, synchronous = "off", create = TRUE)
  ok <- FALSE
  on.exit(
    {
      if (DBI$dbIsValid(con)) {
        DBI$dbDisconnect(con)
      }
      if (!ok && file.exists(part)) unlink(part)
    },
    add = TRUE
  )

  progress(0.05, "Preparing destination …")

  attach_ro(con, src_path, "src")

  analysis_tables <- if (!is.null(analysis_id)) {
    intersect(ANALYSIS_TABLES, src_tables)
  }

  # Only when every isolate the source holds is going: see CLUSTER_TABLES.
  cluster_tables <- if (!length(setdiff(setdiff(known, REF_SOUCHE), isolates))) {
    intersect(CLUSTER_TABLES, src_tables)
  } else {
    character(0)
  }

  copy_tables <- c(
    intersect(SCHEME_TABLES, src_tables),
    "mlst",
    "sequences",
    intersect("hashes", src_tables),
    result_tables,
    custom_tables,
    geocode_tables,
    cluster_tables,
    analysis_tables
  )

  table_ddl <- .source_ddl(src, "table", copy_tables)
  missing_ddl <- setdiff(copy_tables, names(table_ddl))
  if (length(missing_ddl)) {
    stop(
      "Source database has no DDL for: ",
      paste(missing_ddl, collapse = ", ")
    )
  }

  index_ddl <- .source_ddl(
    src,
    "index",
    DBI$dbGetQuery(
      src,
      "SELECT name FROM sqlite_master
        WHERE type = 'index' AND sql IS NOT NULL AND tbl_name = 'mlst'"
    )$name
  )

  # Create tables prior to index build to optimize bulk insertion performance
  for (nm in copy_tables) {
    DBI$dbExecute(con, table_ddl[[nm]])
  }
  if (write_meta) {
    DBI$dbExecute(
      con,
      sprintf(
        "CREATE TABLE metadata (%s)",
        paste(paste(quote_ident(meta_cols), "TEXT"), collapse = ", ")
      )
    )
  }

  DBI$dbBegin(con)
  tryCatch(
    {
      .write_selection(con, isolates)

      progress(0.15, "Copying scheme tables …")
      for (nm in intersect(SCHEME_TABLES, src_tables)) {
        DBI$dbExecute(con, sprintf("INSERT INTO %1$s SELECT * FROM src.%1$s", nm))
      }
      # Scheme-level settings travel with the scheme. The database identity
      # (`uuid`) does not: an export is a database of its own.
      # (The test fixtures, unlike a database PhyloTrace builds, have no
      # settings table.)
      if ("phylotrace_meta" %in% src_tables) {
        DBI$dbExecute(
          con,
          "CREATE TABLE IF NOT EXISTS phylotrace_meta (key TEXT PRIMARY KEY, value TEXT)"
        )
        DBI$dbExecute(
          con,
          "INSERT OR REPLACE INTO phylotrace_meta
             SELECT key, value FROM src.phylotrace_meta WHERE key IN (?, ?)",
          params = list(AMR_ORGANISM_KEY, TAXID_KEY)
        )
      }

      progress(0.35, "Copying allele calls …")
      # Always carry scheme reference strain to preserve scheme metrics
      DBI$dbExecute(
        con,
        "INSERT INTO mlst SELECT * FROM src.mlst
          WHERE souche = ? OR souche IN (SELECT isolate FROM sel)",
        params = list(REF_SOUCHE)
      )

      progress(0.6, "Copying sequences …")
      # Maintain original sequence IDs to ensure consistent cross-referencing
      DBI$dbExecute(
        con,
        "INSERT INTO sequences SELECT * FROM src.sequences
          WHERE id IN (SELECT DISTINCT seqid FROM mlst)"
      )
      if ("hashes" %in% src_tables) {
        DBI$dbExecute(
          con,
          "INSERT INTO hashes SELECT * FROM src.hashes
            WHERE id IN (SELECT DISTINCT seqid FROM mlst)"
        )
      }

      if (write_meta) {
        progress(0.8, "Copying metadata …")
        cols <- paste(quote_ident(meta_cols), collapse = ", ")
        DBI$dbExecute(
          con,
          sprintf(
            "INSERT INTO metadata (%s) SELECT %s FROM src.metadata
              WHERE isolate IN (SELECT isolate FROM sel)",
            cols,
            cols
          )
        )
      }

      if (length(geocode_tables)) {
        meta <- DBI$dbReadTable(con, "metadata", check.names = FALSE)
        places <- unique(c(
          build_place_strings(meta),
          build_place_strings(meta, postcode = FALSE)
        ))
        DBI$dbExecute(
          con,
          sprintf("INSERT INTO %1$s SELECT * FROM src.%1$s WHERE place = ?", GEOCODE_TABLE),
          params = list(places)
        )
      }

      # Filter and write optional analysis results for selected isolates
      if (length(result_tables)) {
        progress(0.85, "Copying analysis results …")
        for (nm in result_tables) {
          DBI$dbExecute(
            con,
            sprintf(
              "INSERT INTO %1$s SELECT * FROM src.%1$s
                WHERE isolate IN (SELECT isolate FROM sel)",
              nm
            )
          )
        }
        if ("typing_provenance" %in% result_tables) {
          .blank_provenance(
            con,
            classical = "classical_mlst" %in% result_tables,
            amr = "amr_results" %in% result_tables
          )
        }
      }

      # Transfer custom field definitions and corresponding isolate values
      if (length(out_custom)) {
        progress(0.87, "Copying custom variables …")
        DBI$dbExecute(
          con,
          sprintf(
            "INSERT INTO phylotrace_custom_fields
               SELECT * FROM src.phylotrace_custom_fields WHERE name IN (%s)",
            paste(rep("?", length(out_custom)), collapse = ", ")
          ),
          params = as.list(out_custom)
        )
        DBI$dbExecute(
          con,
          "INSERT INTO phylotrace_custom_values
             SELECT * FROM src.phylotrace_custom_values
            WHERE isolate IN (SELECT isolate FROM sel)
              AND field_id IN (SELECT id FROM phylotrace_custom_fields)"
        )
      }

      # Whole tables, with no `sel` filter: they are only here when the whole
      # collection is, so every member row still names an isolate that went.
      for (nm in cluster_tables) {
        DBI$dbExecute(con, sprintf("INSERT INTO %1$s SELECT * FROM src.%1$s", nm))
      }

      for (nm in analysis_tables) {
        DBI$dbExecute(
          con,
          sprintf(
            "INSERT INTO %1$s SELECT * FROM src.%1$s WHERE %2$s = ?",
            nm,
            if (nm == "phylotrace_analyses") "id" else "analysis_id"
          ),
          params = list(as.integer(analysis_id))
        )
      }
      if (length(analysis_tables)) {
        # The isolates this Analysis was set up among: the other ones' names
        # are none of the recipient's business.
        DBI$dbExecute(
          con,
          "UPDATE phylotrace_analyses SET isolate_universe =
             (SELECT json_group_array(isolate) FROM sel)
            WHERE isolate_universe IS NOT NULL"
        )
      }

      DBI$dbExecute(con, "DROP TABLE sel")
      DBI$dbCommit(con)
    },
    error = function(e) {
      DBI$dbRollback(con)
      stop(e)
    }
  )

  # Construct table indexes after record insertion
  progress(0.9, "Building indexes …")
  for (sql in index_ddl) {
    DBI$dbExecute(con, sql)
  }

  result <- DBI$dbGetQuery(
    con,
    "SELECT (SELECT COUNT(DISTINCT souche) FROM mlst WHERE souche != ?) AS isolates,
            (SELECT COUNT(*) FROM sequences) AS alleles,
            (SELECT COUNT(*) FROM mlst) AS calls",
    params = list(REF_SOUCHE)
  )

  DBI$dbExecute(con, "DETACH DATABASE src")
  # Close target connection prior to final file rename operation
  DBI$dbDisconnect(con)
  ok <- TRUE

  if (!file.rename(part, dest_path)) {
    # Fallback copy if moving across distinct file system mounts
    if (!file.copy(part, dest_path, overwrite = TRUE)) {
      unlink(part)
      stop("Could not write to ", dest_path)
    }
    unlink(part)
  }

  progress(1, "Done")

  log_event(
    "DB",
    "export",
    sprintf(
      "%s | %d isolate(s), %d allele(s), %d call(s)",
      dest_path,
      as.integer(result$isolates),
      as.integer(result$alleles),
      as.integer(result$calls)
    )
  )

  list(
    path = dest_path,
    n_isolates = as.integer(result$isolates),
    n_alleles = as.integer(result$alleles),
    n_calls = as.integer(result$calls),
    metadata_cols = meta_cols,
    custom_fields = out_custom,
    bytes = file.size(dest_path)
  )
}

#' Export One Analysis
#'
#' Writes a database holding everything about the isolates of one Analysis and
#' the Analysis itself, so it can be archived or opened elsewhere and its plots
#' redrawn from the same data, whatever happens to the source since.
#'
#' @param src_path Character path to the source SQLite database file.
#' @param dest_path Character path for the output SQLite database file.
#' @param analysis_id Integer analysis identifier.
#' @param isolates Character vector of the isolates in the Analysis and its
#'   plots.
#' @param progress Optional callback function for reporting progress.
#' @return Result of [export_database()].
#' @export
export_analysis <- function(
  src_path,
  dest_path,
  analysis_id,
  isolates,
  progress = NULL
) {
  src <- connect_ro(src_path)
  tables <- DBI$dbListTables(src)
  cols <- if ("metadata" %in% tables) DBI$dbListFields(src, "metadata")
  DBI$dbDisconnect(src)
  export_database(
    src_path,
    dest_path,
    isolates,
    metadata_cols = cols %||% character(0),
    include_classical = TRUE,
    include_amr = TRUE,
    custom_fields = exportable_custom_fields(src_path),
    analysis_id = analysis_id,
    progress = progress
  )
}
