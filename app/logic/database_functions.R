# app/logic/database_functions.R
#
# Core database utilities for PhyloTrace, providing schema migration, metadata
# table initialization and updates, and data fetching for classical MLST, AMR
# screening, locus information, and isolate deletions.

box::use(
  DBI[
    dbBegin,
    dbClearResult,
    dbCommit,
    dbDisconnect,
    dbExecute,
    dbFetch,
    dbGetQuery,
    dbListFields,
    dbListTables,
    dbReadTable,
    dbRollback,
    dbSendQuery,
    dbWriteTable
  ],
  app / logic / analysis_store[forget_isolates],
  app / logic / db_compat[REF_SOUCHE],
  app / logic / db_connect[compact, connect, quote_ident],
  app / logic / db_sources[SOURCE_COL, SOURCE_LOCAL],
  app /
    logic /
    field_labels[
      AMR_COL_PREFIX,
      AMR_GENE_PREFIX,
      AMR_SECTIONS,
      MLST_COL_PREFIX,
    ],
  app / logic / geocode_cache[build_place_strings, GEOCODE_TABLE],
  app / logic / geo[format_coordinates, match_country, parse_coordinates],
  app / logic / logging[log_event],
  rlang[`%||%`],
)

#' Tables Keyed on Isolate Name
#'
#' Character vector of PhyloTrace-managed tables that use `isolate` as a key.
#' Note: pyMLST's own `mlst` table is deliberately excluded as it uses `souche`.
#' @export
ISOLATE_KEYED_TABLES <- c(
  "classical_mlst",
  "amr_results",
  "amr_summary",
  "phylotrace_custom_values",
  "phylotrace_cluster_members",
  "genome_hashes",
  "typing_provenance"
)

#' Canonical Metadata Column Order
#'
#' The order in which the built-in `metadata` columns are created and presented:
#' identifiers, then when, where, who, why and finally bookkeeping. Databases
#' created before some of these columns existed have them appended at the end of
#' the physical table, so readers reorder with `order_metadata_cols()` instead of
#' trusting the stored layout.
#' @export
METADATA_COLS <- c(
  "isolate",
  "primary_laboratory_sample_id",
  "specimen_source_id",
  "organism",
  "sample_collection_date",
  "geo_loc_name_country",
  "geo_loc_name_state_province",
  "geo_loc_name_city",
  "geo_loc_name_postal_code",
  "geo_loc_coordinates",
  "sample_collected_by",
  "sequence_submitted_by",
  "purpose_of_sampling",
  "purpose_of_sequencing",
  "called_at",
  SOURCE_COL
)

#' Order Metadata Column Names Canonically
#'
#' @param cols Character vector of `metadata` column names.
#' @return `cols` with the built-in columns in `METADATA_COLS` order first,
#'   followed by any other columns in their original order.
#' @export
order_metadata_cols <- function(cols) {
  c(intersect(METADATA_COLS, cols), setdiff(cols, METADATA_COLS))
}

# Blank metadata rows for newly typed isolates, in canonical column order.
.blank_metadata_rows <- function(isolates, organism, called_at) {
  rows <- data.frame(isolate = isolates, stringsAsFactors = FALSE)
  for (col in setdiff(METADATA_COLS, "isolate")) {
    rows[[col]] <- NA_character_
  }
  rows$organism <- organism
  rows$called_at <- called_at
  rows[[SOURCE_COL]] <- SOURCE_LOCAL
  rows
}

#' Load Scheme Overview Data
#'
#' Reads the high-level scheme summary table from the database if available.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Data frame containing scheme overview information, or `NULL` if missing.
#' @export
load_db_scheme_overview <- function(db_path) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  tables <- dbListTables(con)

  if (isFALSE("scheme_overview" %in% tables)) {
    message("Database does not contain 'scheme_overview' table")
    return(NULL)
  }

  return(dbReadTable(con, "scheme_overview"))
}

#' The Scheme's Own Cluster Distance
#'
#' The scheme's own published cluster distance, where it has one: cgMLST.org
#' ships a "Complex Type Distance" per scheme (1 for *F. tularensis*, 12 for
#' *P. aeruginosa*) — the allelic distance at which that scheme's curators
#' consider two isolates epidemiologically related. Ridom's own name for it is
#' the cluster-alert distance threshold; a complex type is one *use* of the
#' number (membership measured against a fixed CT founder, star-shaped), while
#' SeqSphere's MST clusters and ours use the same number for single linkage.
#' So the number travels and the word does not: PhyloTrace calls what it makes
#' a cluster, never a complex type, and the key here keeps the provider's
#' spelling only because that is what the scheme metadata was imported under.
#' Using it makes the app's default clustering the scheme's own figure rather
#' than a round number — and the round number, 10, was wrong for both of the
#' schemes to hand.
#'
#' @param scheme_overview Two-column key/value frame from the `scheme_overview`
#'   table, or NULL.
#' A distance pinned here wins over the published one. It is the one choice
#' somebody in this laboratory made deliberately - a saved cluster definition
#' is pinned as the default when it is created, and the Clusters panel offers
#' the pin and the way back to the published figure in the same place - so a
#' provider's number overriding it would make that choice unenactable on every
#' scheme that ships one.
#'
#' @param fallback Numeric default for when the scheme does not say.
#' @return Integer threshold.
#' @export
scheme_cluster_distance <- function(scheme_overview, fallback = 10L) {
  fallback <- as.integer(fallback)
  value <- .scheme_distance_row(scheme_overview, LOCAL_DISTANCE_KEY) %||%
    .scheme_distance_row(scheme_overview, SCHEME_DISTANCE_KEY)
  value %||% fallback
}

#' The `scheme_overview` key holding the provider's own cluster distance.
#' @export
SCHEME_DISTANCE_KEY <- "Complex Type Distance"

#' The `scheme_overview` key holding a distance this laboratory set itself.
#'
#' Kept apart from [SCHEME_DISTANCE_KEY] rather than written over it: a number
#' somebody here typed and a number the scheme's curators published are not the
#' same kind of fact, and the interface says which one it is using. A scheme
#' that has both uses this one, and clearing it puts the published figure back
#' untouched - which is the whole reason the two are not one key.
#' @export
LOCAL_DISTANCE_KEY <- "Cluster Distance (local)"

# One key of the key/value overview as a positive integer, or NULL.
.scheme_distance_row <- function(scheme_overview, key) {
  if (is.null(scheme_overview) || !nrow(scheme_overview)) {
    return(NULL)
  }
  # Written with names c("key", "value"), but the scraped frame arrives
  # positionally named, so go by position in both cases.
  hit <- which(trimws(as.character(scheme_overview[[1]])) == key)
  if (!length(hit)) {
    return(NULL)
  }
  raw <- as.character(scheme_overview[[2]])[[hit[[1]]]]
  # "1,147"-style thousand separators do appear in this table (Locus Count), so
  # strip everything that is not a digit before parsing.
  value <- suppressWarnings(as.integer(gsub("[^0-9]", "", raw %||% "")))
  if (is.na(value) || value < 1L) NULL else value
}

#' Where a database's cluster distance comes from.
#'
#' @param scheme_overview Two-column key/value frame, or NULL.
#' @return `"published"`, `"local"` or `"none"`.
#' @export
cluster_distance_source <- function(scheme_overview) {
  if (!is.null(.scheme_distance_row(scheme_overview, LOCAL_DISTANCE_KEY))) {
    return("local")
  }
  if (!is.null(.scheme_distance_row(scheme_overview, SCHEME_DISTANCE_KEY))) {
    return("published")
  }
  "none"
}

#' Set this database's own cluster distance.
#'
#' For a scheme whose provider publishes none. Stored in `scheme_overview`, so
#' every reader of [scheme_cluster_distance()] - the MST's threshold and the
#' Clusters panel alike - picks it up with no further plumbing.
#'
#' @param db_path Character path to the database.
#' @param value Positive integer allelic distance, or NULL to clear it.
#' @return `value`, invisibly.
#' @export
set_local_cluster_distance <- function(db_path, value) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  if (isFALSE("scheme_overview" %in% dbListTables(con))) {
    stop("Database does not contain 'scheme_overview' table")
  }
  dbExecute(
    con,
    "DELETE FROM scheme_overview WHERE key = ?",
    params = list(LOCAL_DISTANCE_KEY)
  )
  if (!is.null(value)) {
    distance <- as.integer(value)
    stopifnot(length(distance) == 1L, !is.na(distance), distance >= 1L)
    dbExecute(
      con,
      "INSERT INTO scheme_overview (key, value) VALUES (?, ?)",
      params = list(LOCAL_DISTANCE_KEY, as.character(distance))
    )
  }
  invisible(value)
}

#' Load Database Organism / Species
#'
#' Extracts the species name stored in the `mlst_type` table.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Character scalar with the species name, or `NULL` if missing or unpopulated.
#' @export
load_db_species <- function(db_path) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  tables <- dbListTables(con)

  if (isFALSE("mlst_type" %in% tables)) {
    message("Database does not contain 'mlst_type' table")
    return(NULL)
  }

  species <- dbReadTable(con, "mlst_type")$species
  species <- species[!is.na(species) & nzchar(species)]

  if (!length(species)) {
    return(NULL)
  }

  species[[1]]
}

#' Read the Metadata Table
#'
#' Pure read of the `metadata` table exactly as it currently stands: no schema
#' migration, no isolate backfill. This is what every display, export or
#' selection reactive should call - never `sync_metadata_table()`.
#'
#' The two have to stay split. Backfilling a missing isolate row is a write,
#' and if that write instead happened lazily inside a read - triggered by
#' whichever reactive across whichever module happened to evaluate first -
#' then two consumers invalidated by the same database change could each
#' trigger it, and whichever one lost the race would see the *other's* write
#' rather than its own. Worse, a consumer that only opens later (a plot tab
#' that stayed hidden, an export panel nobody has visited yet) could still be
#' the one that performs the backfill, at a time no other module is watching
#' for it, so its result would never propagate anywhere else at all. Making
#' the read pure removes both hazards: nothing here can create, migrate or
#' backfill the table, so calling it can never race another caller's call.
#' The corresponding write happens exactly once, at each point in the app
#' that legitimately changes the isolate pool - see `sync_metadata_table()`.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Data frame representing the full `metadata` table, or `NULL` if the
#'   database or the table does not exist yet.
#' @export
read_metadata_table <- function(db_path) {
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (isFALSE("metadata" %in% dbListTables(con))) {
    return(NULL)
  }

  metadata <- dbReadTable(con, "metadata")
  metadata[order_metadata_cols(names(metadata))]
}

# Rewrites recognised country spellings ("USA", "Deutschland", "DE") to their
# canonical name, the one the grid offers and the choropleth joins on, and
# readable coordinates to "lat, lon" decimal degrees. Unrecognised values are
# kept exactly as typed, never blanked: the grid still shows them and the Map
# reports them. Idempotent, so it runs on every sync and is a no-op once a
# database holds only canonical values.
.normalize_geo_values <- function(con) {
  fields <- dbListFields(con, "metadata")
  distinct <- function(col) {
    dbGetQuery(
      con,
      sprintf('SELECT DISTINCT "%s" AS v FROM metadata WHERE "%s" IS NOT NULL', col, col)
    )$v
  }
  rewrites <- list()
  if ("geo_loc_name_country" %in% fields) {
    v <- distinct("geo_loc_name_country")
    canon <- match_country(trimws(v))
    change <- !is.na(canon) & canon != v
    rewrites$geo_loc_name_country <- data.frame(old = v[change], new = canon[change])
  }
  if ("geo_loc_coordinates" %in% fields) {
    v <- distinct("geo_loc_coordinates")
    p <- parse_coordinates(v)
    readable <- !is.na(p$latitude) & !is.na(p$longitude)
    canon <- rep(NA_character_, length(v))
    canon[readable] <- format_coordinates(p$latitude[readable], p$longitude[readable])
    change <- readable & canon != v
    rewrites$geo_loc_coordinates <- data.frame(old = v[change], new = canon[change])
  }
  n <- sum(vapply(rewrites, nrow, integer(1)))
  if (!n) {
    return(invisible(0L))
  }

  dbBegin(con)
  tryCatch(
    {
      for (col in names(rewrites)) {
        r <- rewrites[[col]]
        if (nrow(r)) {
          dbExecute(
            con,
            sprintf('UPDATE metadata SET "%s" = ? WHERE "%s" = ?', col, col),
            params = list(r$new, r$old)
          )
        }
      }
      dbCommit(con)
    },
    error = function(e) {
      dbRollback(con)
      stop(e)
    }
  )
  log_event("DB", "metadata", sprintf("%d geographic spelling(s) normalised", n))
  invisible(n)
}

# One `metadata` row per isolate, enforced by the database rather than only by
# the code paths that append rows. Created here because every database load
# runs sync_metadata_table(), so tables written without it (dbWriteTable(),
# an export, a merge into an empty database) gain it on their next load. A table
# that already holds a duplicate keeps loading: the failure is logged, and the
# index is retried on every sync.
.ensure_isolate_index <- function(con) {
  tryCatch(
    dbExecute(
      con,
      "CREATE UNIQUE INDEX IF NOT EXISTS ux_metadata_isolate ON metadata (isolate)"
    ),
    error = function(e) {
      log_event(
        "DB",
        "metadata",
        paste("unique isolate index not created:", conditionMessage(e))
      )
    }
  )
  invisible(NULL)
}

#' Construct or Synchronize Metadata Table
#'
#' Ensures the `metadata` table exists in the database, with every built-in
#' column, and includes all present isolates by appending unlisted ones.
#'
#' Call this only at a point that legitimately changes the isolate pool or the
#' metadata schema, and follow it with a `db_events::bump()` of the `metadata`
#' domain (and `isolates`, if isolates were added) so every reader picks up
#' the result. Everywhere else, read with `read_metadata_table()` - see its
#' documentation for why the two must not be interchangeable.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Data frame representing the full `metadata` table, or `NULL` if prerequisites missing.
#' @export
sync_metadata_table <- function(db_path) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  tables <- dbListTables(con)

  if (isFALSE(all(c("mlst", "mlst_type", "sequences") %in% tables))) {
    message("Database does not contain expected tables")
    return()
  }

  # Query distinct isolates excluding reference strains
  res <- dbSendQuery(con, "SELECT DISTINCT souche FROM mlst")
  all_isolates <- unname(unlist(dbFetch(res)))
  dbClearResult(res)
  isolates <- all_isolates[all_isolates != "ref"]
  if (!length(isolates)) {
    return()
  }

  organism <- dbReadTable(con, "mlst_type")$species
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  # Lookup typing timestamp from genome_hashes if available
  hashed_at <- character(0)
  if ("genome_hashes" %in% tables) {
    gh <- tryCatch(
      dbGetQuery(con, "SELECT isolate, hashed_at FROM genome_hashes"),
      error = function(e) NULL
    )
    if (!is.null(gh) && nrow(gh)) {
      hashed_at <- stats::setNames(
        substr(as.character(gh$hashed_at), 1, 19),
        gh$isolate
      )
    }
  }
  called_at_for <- function(iso) {
    stamp <- unname(hashed_at[iso])
    stamp[is.na(stamp) | !nzchar(stamp)] <- now
    stamp
  }

  # Append new isolates if the table exists
  if ("metadata" %in% tables) {
    # A database exported with only some metadata columns lacks the others;
    # new isolates are written with every built-in column, so add them empty.
    for (col in setdiff(METADATA_COLS, dbListFields(con, "metadata"))) {
      dbExecute(con, sprintf('ALTER TABLE metadata ADD COLUMN "%s" TEXT', col))
    }
    .normalize_geo_values(con)
    .ensure_isolate_index(con)

    existing <- dbReadTable(con, "metadata")
    new_isolates <- setdiff(isolates, existing$isolate)

    if (length(new_isolates)) {
      new_rows <- .blank_metadata_rows(
        new_isolates,
        organism,
        called_at_for(new_isolates)
      )
      dbWriteTable(con, "metadata", new_rows, append = TRUE)
      log_event(
        "DB",
        "metadata",
        sprintf("%d new isolate row(s) appended", length(new_isolates))
      )
    }

    metadata <- dbReadTable(con, "metadata")
    return(metadata[order_metadata_cols(names(metadata))])
  }

  metadata <- .blank_metadata_rows(isolates, organism, called_at_for(isolates))

  dbWriteTable(con, "metadata", metadata)
  .ensure_isolate_index(con)
  log_event(
    "DB",
    "metadata",
    sprintf("initialised, %d row(s) written", nrow(metadata))
  )

  return(metadata)
}

#' Get Metadata Fields
#'
#' Retrieves list of column names present in the database `metadata` table.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Character vector of field names in `order_metadata_cols()` order, or
#'   `character(0)` if table missing/invalid.
#' @export
metadata_columns <- function(db_path) {
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(character(0))
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"metadata" %in% dbListTables(con)) {
    return(character(0))
  }

  order_metadata_cols(dbListFields(con, "metadata"))
}

# Helper: extracts the first non-null/non-empty string from a character vector.
.first_nonempty <- function(v) {
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v)) v[[1]] else NA_character_
}

#' Load Classical MLST Results
#'
#' Pivots non-7-gene classical MLST database records into a wide per-isolate display layout.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Wide data frame with isolate columns and locus alleles, or `NULL` if missing.
#' @export
load_classical_mlst <- function(db_path) {
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"classical_mlst" %in% dbListTables(con)) {
    return(NULL)
  }

  cm <- dbGetQuery(
    con,
    "SELECT isolate, gene, allele, st, status FROM classical_mlst ORDER BY id"
  )
  if (!nrow(cm)) {
    return(NULL)
  }

  isolates <- unique(cm$isolate)
  out <- data.frame(isolate = isolates, stringsAsFactors = FALSE)

  # ST display: the registered number when known, otherwise the status word
  # ("novel"/"partial"/"ambiguous") - only a "known" call has an ST stored.
  st <- vapply(
    isolates,
    function(s) .first_nonempty(cm$st[cm$isolate == s]),
    character(1)
  )
  status <- vapply(
    isolates,
    function(s) .first_nonempty(cm$status[cm$isolate == s]),
    character(1)
  )
  missing <- is.na(st) | !nzchar(st)
  st[missing] <- status[missing]
  out[[paste0(MLST_COL_PREFIX, "st")]] <- unname(st)

  # One column per locus (first-typed order), holding the isolate's allele.
  for (locus in unique(cm$gene)) {
    sub <- cm[cm$gene == locus, c("isolate", "allele"), drop = FALSE]
    allele <- tapply(sub$allele, sub$isolate, function(v) v[[1]])
    out[[paste0(MLST_COL_PREFIX, locus)]] <- as.character(allele[isolates])
  }

  out
}

#' Append Classical MLST Data to Metadata
#'
#' Joins wide classical MLST profile columns onto an existing isolate-keyed metadata data frame.
#'
#' @param meta Metadata data frame with an `isolate` column.
#' @param db_path Character path to the SQLite database file.
#' @return Input data frame extended with MLST columns, with added names recorded in `"mlst_cols"` attribute.
#' @export
append_classical_mlst <- function(meta, db_path) {
  if (
    !is.data.frame(meta) || !nrow(meta) || isFALSE("isolate" %in% names(meta))
  ) {
    return(meta)
  }

  appended <- character(0)
  mlst <- load_classical_mlst(db_path)
  if (!is.null(mlst)) {
    add <- setdiff(names(mlst), c("isolate", names(meta)))
    if (length(add)) {
      idx <- match(meta$isolate, mlst$isolate)
      for (col in add) {
        meta[[col]] <- mlst[[col]][idx]
      }
      appended <- add
    }
  }

  attr(meta, "mlst_cols") <- appended
  meta
}

#' Load Summary AMR Results
#'
#' Pivots antimicrobial resistance summary records into a wide per-isolate
#' layout: one column per drug class, holding that isolate's genes in the class.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Wide data frame with one column per drug class, or `NULL` if unavailable.
#' @export
load_amr <- function(db_path) {
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"amr_summary" %in% dbListTables(con)) {
    return(NULL)
  }

  as <- dbGetQuery(
    con,
    "SELECT isolate, section, drug_class, genes FROM amr_summary ORDER BY id"
  )
  if (!nrow(as)) {
    return(NULL)
  }

  isolates <- unique(as$isolate)
  out <- data.frame(isolate = isolates, stringsAsFactors = FALSE)

  # Which section a drug class belongs to. abritamr reports resistance
  # (matches/partials) and virulence/stress in separate files, and a class only
  # ever comes from one of them — so this labels the column rather than
  # splitting it. Consumers that show AMR columns to the user (the tree's
  # heatmap picker) group by it.
  class_section <- character(0)

  # One column per drug class / group (first-seen order), holding the isolate's
  # genes across all sections, comma-joined.
  for (dc in unique(as$drug_class)) {
    sub <- as[as$drug_class == dc, c("isolate", "genes"), drop = FALSE]
    genes <- tapply(
      sub$genes,
      sub$isolate,
      function(v) paste(unique(v[!is.na(v) & nzchar(v)]), collapse = ", ")
    )
    out[[paste0(AMR_COL_PREFIX, dc)]] <- as.character(genes[isolates])
    class_section[paste0(AMR_COL_PREFIX, dc)] <- if (
      all(as$section[as$drug_class == dc] == "virulence")
    ) {
      AMR_SECTIONS[["virulence"]]
    } else {
      AMR_SECTIONS[["resistance"]]
    }
  }

  attr(out, "amr_class_sections") <- class_section
  # The isolates the screen actually ran on. Everything else in a metadata
  # frame has no AMR row at all, and "no gene found" and "never screened" are
  # not the same answer — see `append_amr(absent = )`.
  attr(out, "screened") <- isolates
  out
}

#' The value an AMR column takes where the screen ran and found nothing.
#'
#' Kept out of the loaders, which leave NA: the database browser needs the NA
#' to draw an empty cell and to keep a factor column's level dropdown honest.
#' A *plot* needs the opposite — an unmapped level reaching a legend as "Not
#' recorded" says the screen never ran, when in fact it ran and the gene was
#' not there — so the visualization layer asks for the fill and the browser
#' does not.
#' @export
AMR_ABSENT <- "Absent"

# Fill the appended AMR columns for the isolates the screen actually covered.
#
# The distinction is the whole point: an isolate with no row in `amr_summary`
# was never screened and keeps its NA, while one that appears there was
# screened, so an NA in any of its AMR columns means the gene or class was
# looked for and not found.
.fill_amr_absent <- function(meta, cols, screened, absent) {
  if (is.null(absent) || !length(cols) || !length(screened)) {
    return(meta)
  }
  covered <- meta$isolate %in% screened
  for (col in cols) {
    v <- meta[[col]]
    gap <- covered & (is.na(v) | !nzchar(trimws(as.character(v))))
    if (!any(gap)) {
      next
    }
    if (is.factor(v)) {
      levels(v) <- c(levels(v), absent)
    } else {
      v <- as.character(v)
    }
    v[gap] <- absent
    meta[[col]] <- v
  }
  meta
}

# Both AMR appenders record what they added under one attribute, and a metadata
# frame may be run through both. Union rather than assignment, so whichever
# runs second does not silently drop the other's columns.
.note_amr_cols <- function(meta, added) {
  attr(meta, "amr_cols") <- union(
    attr(meta, "amr_cols", exact = TRUE) %||% character(0),
    added
  )
  meta
}

#' Append AMR Summary Data to Metadata
#'
#' Joins wide AMR summary columns onto an existing isolate-keyed metadata data frame.
#'
#' @param meta Metadata data frame with an `isolate` column.
#' @param db_path Character path to the SQLite database file.
#' @param absent Value to write where the screen ran and found nothing; NULL
#'   (the default) leaves those cells NA. See `AMR_ABSENT`.
#' @return Input data frame extended with AMR summary columns, tracking added fields in `"amr_cols"`.
#' @export
append_amr <- function(meta, db_path, absent = NULL) {
  if (
    !is.data.frame(meta) || !nrow(meta) || isFALSE("isolate" %in% names(meta))
  ) {
    return(meta)
  }

  appended <- character(0)
  amr <- load_amr(db_path)
  if (!is.null(amr)) {
    add <- setdiff(names(amr), c("isolate", names(meta)))
    if (length(add)) {
      idx <- match(meta$isolate, amr$isolate)
      for (col in add) {
        meta[[col]] <- amr[[col]][idx]
      }
      appended <- add
      meta <- .fill_amr_absent(
        meta, add, attr(amr, "screened", exact = TRUE), absent
      )
    }
  }

  meta <- .note_amr_cols(meta, appended)
  # Which of them are resistance and which virulence/stress, for consumers that
  # group AMR columns when offering them (the variable pickers, the tree's
  # heatmap picker).
  attr(meta, "amr_class_sections") <- if (is.null(amr)) {
    character(0)
  } else {
    (attr(amr, "amr_class_sections") %||% character(0))[appended]
  }
  meta
}

#' Priority Ordered AMR Match Call States
#' @export
AMR_CALL_STATES <- c("Match", "Inexact", "Partial")

#' Load Detailed Matrix of AMR Gene Calls
#'
#' Converts gene-level AMR findings into a factor matrix categorized by quality state.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Wide data frame with factor columns for gene presence, or `NULL` if missing.
#' @export
load_amr_matrix <- function(db_path) {
  if (
    is.null(db_path) ||
      length(db_path) != 1 ||
      is.na(db_path) ||
      !file.exists(db_path)
  ) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"amr_summary" %in% dbListTables(con)) {
    return(NULL)
  }

  as <- dbGetQuery(
    con,
    "SELECT isolate, section, drug_class, genes FROM amr_summary ORDER BY id"
  )
  if (!nrow(as)) {
    return(NULL)
  }

  # Canonical gene key: abritamr's own quality flag, stripped off the name and
  # kept as the call state below.
  as$gene <- sub("[*^]+$", "", as$genes)
  as$state <- ifelse(
    as$section == "partials",
    "Partial",
    ifelse(grepl("[*^]$", as$genes), "Inexact", "Match")
  )

  isolates <- unique(as$isolate)
  out <- data.frame(isolate = isolates, stringsAsFactors = FALSE)
  rank <- stats::setNames(seq_along(AMR_CALL_STATES), AMR_CALL_STATES)

  col_group <- character(0)
  col_gene <- character(0)
  col_section <- character(0)
  n <- 0L
  for (grp in unique(as$drug_class)) {
    for (gene in unique(as$gene[as$drug_class == grp])) {
      n <- n + 1L
      col <- paste0(AMR_COL_PREFIX, AMR_GENE_PREFIX, n)
      sub <- as[as$drug_class == grp & as$gene == gene, , drop = FALSE]
      best <- tapply(unname(rank[sub$state]), sub$isolate, min)
      out[[col]] <- factor(
        AMR_CALL_STATES[best[isolates]],
        levels = AMR_CALL_STATES
      )
      col_group[col] <- grp
      col_gene[col] <- gene
      col_section[col] <- if (all(sub$section == "virulence")) {
        AMR_SECTIONS[["virulence"]]
      } else {
        AMR_SECTIONS[["resistance"]]
      }
    }
  }

  attr(out, "amr_gene_groups") <- col_group
  attr(out, "amr_gene_labels") <- col_gene
  attr(out, "amr_gene_sections") <- col_section
  attr(out, "screened") <- isolates
  out
}

#' Append Detailed AMR Gene Matrix to Metadata
#'
#' Joins individual AMR gene call state factors onto a metadata data frame. The
#' column names are positional (`amr_g1`, ...); the gene and drug class each one
#' stands for travel beside the data, in the `"amr_gene_labels"` and
#' `"amr_gene_groups"` attributes that `field_labels$amr_field_map()` reads.
#'
#' @param meta Metadata data frame containing an `isolate` column.
#' @param db_path Character path to the SQLite database file.
#' @param absent Value to write where the screen ran and the gene was not
#'   found; NULL (the default) leaves those cells NA. See `AMR_ABSENT`.
#' @return Data frame augmented with individual AMR gene presence columns.
#' @export
append_amr_matrix <- function(meta, db_path, absent = NULL) {
  if (
    !is.data.frame(meta) || !nrow(meta) || isFALSE("isolate" %in% names(meta))
  ) {
    return(meta)
  }

  appended <- character(0)
  groups <- character(0)
  labels <- character(0)
  sections <- character(0)
  mat <- load_amr_matrix(db_path)
  if (!is.null(mat)) {
    add <- setdiff(names(mat), c("isolate", names(meta)))
    if (length(add)) {
      idx <- match(meta$isolate, mat$isolate)
      for (col in add) {
        meta[[col]] <- mat[[col]][idx]
      }
      appended <- add
      carry <- function(name) {
        all <- attr(mat, name, exact = TRUE) %||% character(0)
        all[intersect(add, names(all))]
      }
      groups <- carry("amr_gene_groups")
      labels <- carry("amr_gene_labels")
      sections <- carry("amr_gene_sections")
      meta <- .fill_amr_absent(
        meta, add, attr(mat, "screened", exact = TRUE), absent
      )
    }
  }

  meta <- .note_amr_cols(meta, appended)
  attr(meta, "amr_gene_groups") <- groups
  attr(meta, "amr_gene_labels") <- labels
  attr(meta, "amr_gene_sections") <- sections
  meta
}

#' Purge Isolates from Database
#'
#' Removes specified isolates and all associated profiles across all database tables.
#' Runs within a transaction to guarantee atomic updates.
#'
#' @param db_path Character path to the SQLite database file.
#' @param isolates Character vector of isolate IDs/names to remove.
#' @param keep_alleles Logical; if `TRUE`, orphan allele sequences are kept for matching.
#' @param forget Logical; if `TRUE`, the isolates are taken out of the saved
#'   Analyses too (see `analysis_store$forget_isolates()`).
#' @return Invisible `TRUE` once the isolates are gone, `FALSE` if there was
#'   nothing to remove. Any failure rolls the transaction back and re-raises the
#'   error, so callers never mistake a failed delete for a successful one.
#' @export
remove_isolates <- function(db_path, isolates, keep_alleles = TRUE, forget = FALSE) {
  isolates <- setdiff(unique(isolates[!is.na(isolates)]), REF_SOUCHE)
  if (!length(isolates)) {
    return(invisible(FALSE))
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  tables <- dbListTables(con)
  placeholders <- paste(rep("?", length(isolates)), collapse = ", ")

  dbBegin(con)
  tryCatch(
    {
      if ("mlst" %in% tables) {
        dbExecute(
          con,
          sprintf("DELETE FROM mlst WHERE souche IN (%s)", placeholders),
          params = as.list(isolates)
        )
        if (isFALSE(keep_alleles)) {
          # Remove sequences no longer referenced by any strain
          dbExecute(
            con,
            "DELETE FROM sequences WHERE id NOT IN (SELECT DISTINCT seqid FROM mlst)"
          )
          if ("hashes" %in% tables) {
            dbExecute(
              con,
              "DELETE FROM hashes WHERE id NOT IN (SELECT id FROM sequences)"
            )
          }
        }
      }

      if ("metadata" %in% tables) {
        dbExecute(
          con,
          sprintf("DELETE FROM metadata WHERE isolate IN (%s)", placeholders),
          params = as.list(isolates)
        )
      }

      for (nm in intersect(ISOLATE_KEYED_TABLES, tables)) {
        dbExecute(
          con,
          sprintf("DELETE FROM %s WHERE isolate IN (%s)", nm, placeholders),
          params = as.list(isolates)
        )
      }

      # Places looked up for the map, unless another isolate is from there.
      if (all(c("metadata", GEOCODE_TABLE) %in% tables)) {
        meta <- dbReadTable(con, "metadata", check.names = FALSE)
        places <- c(build_place_strings(meta), build_place_strings(meta, postcode = FALSE))
        cached <- dbGetQuery(con, sprintf("SELECT place FROM %s", GEOCODE_TABLE))$place
        for (place in setdiff(cached, places)) {
          dbExecute(
            con,
            sprintf("DELETE FROM %s WHERE place = ?", GEOCODE_TABLE),
            params = list(place)
          )
        }
      }
      if (forget) {
        forget_isolates(con, isolates)
      }

      # A damaged index can let a DELETE "succeed" without removing the rows,
      # so check before committing rather than trusting the statements.
      left <- 0L
      for (tc in list(c("mlst", "souche"), c("metadata", "isolate"))) {
        if (tc[1] %in% tables) {
          left <- left + dbGetQuery(
            con,
            sprintf(
              "SELECT COUNT(*) AS n FROM %s WHERE %s IN (%s)",
              tc[1], tc[2], placeholders
            ),
            params = as.list(isolates)
          )$n
        }
      }
      if (left > 0) {
        stop(sprintf(
          "%d row(s) of the selected isolates are still in the database after the delete",
          left
        ))
      }
      dbCommit(con)
    },
    error = function(e) {
      try(dbRollback(con), silent = TRUE)
      log_event(
        "DB",
        "remove-isolates",
        sprintf(
          "%d isolate(s) failed (rolled back): %s",
          length(isolates),
          conditionMessage(e)
        )
      )
      stop(e)
    }
  )

  log_event(
    "DB",
    "remove-isolates",
    sprintf(
      "%d isolate(s) removed (keep_alleles=%s)",
      length(isolates),
      keep_alleles
    )
  )
  # SQLite leaves copies of rows it moved between pages, and with them the names
  # of removed isolates, so the file is rewritten whatever there is to reclaim.
  rewritten <- compact(con, min_free = 0)

  invisible(structure(TRUE, rewritten = rewritten))
}

#' Update the Metadata Table
#'
#' Writes exactly the cells named in `edits`, one `UPDATE ... WHERE isolate =
#' ?` per row - never a table-wide read or overwrite.
#'
#' This replaces an earlier implementation that overwrote the whole table
#' (`dbWriteTable(overwrite = TRUE)`). That was fine for a single user, but
#' the moment a second session has the same database open, its next save
#' discarded the first session's entire table - not just the cells the second
#' session actually touched, every column of every isolate, including rows
#' the second session never displayed. Writing only the cells named in
#' `edits` - the ones the caller knows the user actually changed, not merely
#' the ones that happen to differ from whatever this connection reads back -
#' is what makes two sessions editing different isolates, or different
#' columns of the same one, compose safely. Two sessions editing the *same*
#' cell still resolve as ordinary last-write-wins, which is the best a
#' database with no per-cell locking can offer; nothing named in `edits` is
#' ever silently skipped just because someone else changed it in between.
#'
#' Deliberately mirrors `save_custom_values()`'s shape: a tidy one-row-per-cell
#' diff in, an `UPDATE` per row out. The caller (the Database Browser's
#' cell-edit grid) is what turns individual DT edits into this diff, since it
#' is the only place that actually knows which cells the user touched.
#'
#' @param db_path Character path to the SQLite database file.
#' @param edits Data frame with one row per edited cell: `isolate`, `column`
#'   (a `metadata` column name) and `value` (the new value). Rows naming an
#'   isolate or a column the database does not have, or the `isolate` key
#'   itself, are silently skipped -
#'   this function never creates a metadata row or column, only updates
#'   existing cells (see `sync_metadata_table()` for creation).
#' @return Invisible integer count of cells actually written.
#' @export
save_metadata_table <- function(db_path, edits) {
  if (
    !is.data.frame(edits) ||
      !nrow(edits) ||
      isFALSE(all(c("isolate", "column", "value") %in% names(edits)))
  ) {
    return(invisible(0L))
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (isFALSE("metadata" %in% dbListTables(con))) {
    return(invisible(0L))
  }

  known_cols <- dbListFields(con, "metadata")
  known_isolates <- dbGetQuery(con, "SELECT isolate FROM metadata")$isolate
  edits <- edits[
    # The key is never edited here: renaming it in `metadata` alone would
    # detach the row from the isolate's allele calls in `mlst`.
    edits$column %in% setdiff(known_cols, "isolate") &
      edits$isolate %in% known_isolates,
    ,
    drop = FALSE
  ]
  if (!nrow(edits)) {
    return(invisible(0L))
  }

  n <- 0L
  dbBegin(con)
  ok <- tryCatch(
    {
      for (i in seq_len(nrow(edits))) {
        dbExecute(
          con,
          sprintf(
            "UPDATE metadata SET %s = ? WHERE isolate = ?",
            quote_ident(edits$column[i])
          ),
          params = list(edits$value[i], edits$isolate[i])
        )
      }
      n <- nrow(edits)
      TRUE
    },
    error = function(e) FALSE
  )
  if (isTRUE(ok)) {
    dbCommit(con)
  } else {
    dbRollback(con)
    n <- 0L
  }

  log_event(
    "DB",
    "metadata",
    sprintf(
      "%d cell(s) updated%s",
      n,
      if (isTRUE(ok)) "" else " (failed, rolled back)"
    )
  )

  invisible(n)
}

#' Load Locus Allele Usage
#'
#' Retrieves distinct allele IDs for a locus and counts isolate occurrences.
#'
#' @param db_path Character path to the SQLite database file.
#' @param gene Character scalar indicating the locus gene name.
#' @return Data frame listing `seqid`, occurrence `count`, and `present` logical indicator.
#' @export
load_locus_alleles <- function(db_path, gene) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  all_ids <- dbGetQuery(
    con,
    # SQLite stores text in an INTEGER column too. Allele ids are integers.
    "SELECT DISTINCT seqid FROM mlst WHERE gene = ? AND typeof(seqid) = 'integer'",
    params = list(gene)
  )$seqid

  usage <- dbGetQuery(
    con,
    "SELECT seqid, COUNT(*) AS count FROM mlst
       WHERE gene = ? AND souche != 'ref' AND typeof(seqid) = 'integer'
       GROUP BY seqid",
    params = list(gene)
  )

  df <- data.frame(seqid = all_ids, stringsAsFactors = FALSE)
  df$count <- usage$count[match(df$seqid, usage$seqid)]
  df$count[is.na(df$count)] <- 0L
  df$present <- df$count > 0L

  df[order(!df$present, -df$count), , drop = FALSE]
}

#' Fetch an Allele's Sequence and Hash
#'
#' Looks up an allele's nucleotide sequence and its SHA-256 hash. The integer
#' id is local to one database; the hash identifies the same sequence in any
#' other, which is what imports match alleles on.
#'
#' @param db_path Character path to the SQLite database file.
#' @param seqid Integer sequence identifier.
#' @return A list with `sequence` and `hash` (`NA` when the database has no
#'   hash for it yet), or `NULL` if the allele is not found.
#' @export
load_allele <- function(db_path, seqid) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  res <- if ("hashes" %in% dbListTables(con)) {
    dbGetQuery(
      con,
      "SELECT s.sequence, h.hash FROM sequences s
         LEFT JOIN hashes h ON h.id = s.id
        WHERE s.id = ?",
      params = list(seqid)
    )
  } else {
    dbGetQuery(
      con,
      "SELECT sequence, NULL AS hash FROM sequences WHERE id = ?",
      params = list(seqid)
    )
  }

  if (!nrow(res)) {
    return(NULL)
  }
  list(sequence = res$sequence[[1]], hash = as.character(res$hash[[1]]))
}

#' Format Locus Alleles as FASTA
#'
#' Exports all sequence entries assigned to a specified locus as FASTA formatted strings.
#'
#' @param db_path Character path to the SQLite database file.
#' @param gene Character scalar specifying the locus gene.
#' @return Character vector of formatted FASTA entries (one entry per record).
#' @export
locus_fasta <- function(db_path, gene) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  res <- dbGetQuery(
    con,
    "SELECT DISTINCT s.id AS seqid, s.sequence AS sequence
       FROM mlst m JOIN sequences s ON s.id = m.seqid
      WHERE m.gene = ? ORDER BY s.id",
    params = list(gene)
  )

  if (!nrow(res)) {
    return(character(0))
  }

  paste0(">", res$seqid, "\n", res$sequence)
}
