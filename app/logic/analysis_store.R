# app/logic/analysis_store.R
#
# Persistence layer for Analysis Dashboard containers and visualization plots.
# Stores saved analyses, plot input configurations, and thumbnails within the
# SQLite database (`phylotrace_` prefixed tables).

box::use(
  DBI[
    dbDisconnect,
    dbExecute,
    dbGetQuery,
    dbListTables,
    dbListFields,
    dbWithTransaction,
  ],
  jsonlite[parse_json, toJSON],
  openssl[rand_bytes, sha256],
  rlang[`%||%`],
)
box::use(
  app / logic / db_connect[connect],
  app / logic / logging[log_event, or_log],
)

SCHEMA_VERSION <- "1"

# Helper: returns formatted local timestamp for record creation/modification columns.
.now <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

#' Longest Note, in Characters, and Most Notes per Analysis
#'
#' Enforced on saving, and on reading for databases from elsewhere: a file made
#' to hold a huge note would otherwise freeze the app as soon as it is opened.
#' @export
NOTE_MAX_CHARS <- 100000L

#' @rdname NOTE_MAX_CHARS
#' @export
NOTES_MAX <- 200L

#' Longest Name of an Analysis, Plot or Note, in Characters
#'
#' The input fields stop here (their `maxlength`); the store cuts what still
#' gets past them.
#' @export
NAME_MAX_CHARS <- 60L

#' Cut a Name to [NAME_MAX_CHARS]
#'
#' @param x Character vector of names.
#' @return `x`, shortened where needed.
#' @export
limit_name <- function(x) substr(x, 1L, NAME_MAX_CHARS)

# Text columns as valid UTF-8 strings and ids as integers. SQLite checks neither
# type nor encoding, and one broken value from another tool must not end the
# session. A row whose id is no integer is dropped: ids end up in page scripts.
.clean <- function(df) {
  for (col in intersect(c("id", "analysis_id"), names(df))) {
    df[[col]] <- suppressWarnings(as.integer(as.character(df[[col]])))
    df <- df[!is.na(df[[col]]), , drop = FALSE]
  }
  for (col in setdiff(names(df), c("id", "analysis_id"))) {
    df[[col]] <- iconv(as.character(df[[col]]), "UTF-8", "UTF-8", sub = "?")
  }
  df
}

#' Read a Stored List of Isolates
#'
#' `parse_json()`, not `fromJSON()`: given text that is no JSON, `fromJSON()`
#' takes it for a URL or file name and opens that.
#'
#' @param raw JSON array from `isolate_selection` or `isolate_universe`.
#' @return Character vector, or `NULL` when nothing is stored, i.e. all
#'   isolates. Unreadable text gives no isolates rather than all of them.
#' @export
parse_selection <- function(raw) {
  if (is.null(raw) || length(raw) != 1 || is.na(raw)) {
    return(NULL)
  }
  tryCatch(
    as.character(unlist(parse_json(raw, simplifyVector = TRUE), use.names = FALSE)),
    error = or_log("Reading an isolate selection", character(0))
  )
}

# Helper: validates that a database path argument is non-empty and exists.
.usable <- function(db_path) {
  !is.null(db_path) &&
    length(db_path) == 1 &&
    !is.na(db_path) &&
    nzchar(db_path) &&
    file.exists(db_path)
}

# Helper: returns empty data frame structure for analyses queries.
.empty_analyses <- function() {
  data.frame(
    id = integer(0),
    name = character(0),
    created = character(0),
    modified = character(0),
    stringsAsFactors = FALSE
  )
}

# Helper: returns empty data frame structure for plots queries.
.empty_plots <- function() {
  data.frame(
    id = integer(0),
    analysis_id = integer(0),
    name = character(0),
    plot_type = character(0),
    inputs_json = character(0),
    thumb_b64 = character(0),
    created = character(0),
    modified = character(0),
    data_json = character(0),
    stringsAsFactors = FALSE
  )
}

# Helper: generates a random 32-character hex UUID string.
.new_uuid <- function() {
  paste(as.character(rand_bytes(16)), collapse = "")
}

# Ensures core tables and migration columns exist in the target database connection.
.ensure_tables <- function(con) {
  dbExecute(
    con,
    "CREATE TABLE IF NOT EXISTS phylotrace_meta (
       key TEXT PRIMARY KEY,
       value TEXT
     )"
  )
  dbExecute(
    con,
    "CREATE TABLE IF NOT EXISTS phylotrace_analyses (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       name TEXT NOT NULL,
       description TEXT,
       created TEXT NOT NULL,
       modified TEXT NOT NULL,
       isolate_selection TEXT,
       isolate_universe TEXT
     )"
  )

  have_cols <- dbListFields(con, "phylotrace_analyses")
  for (col in setdiff(
    c(
      "description",
      "isolate_selection",
      "isolate_universe",
      "finalized",
      "finalized_by",
      "seal"
    ),
    have_cols
  )) {
    dbExecute(
      con,
      sprintf("ALTER TABLE phylotrace_analyses ADD COLUMN %s TEXT", col)
    )
  }

  dbExecute(
    con,
    "CREATE TABLE IF NOT EXISTS phylotrace_plots (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       analysis_id INTEGER NOT NULL,
       name TEXT NOT NULL,
       plot_type TEXT NOT NULL,
       inputs_json TEXT,
       thumb_b64 TEXT,
       created TEXT NOT NULL,
       modified TEXT NOT NULL,
       data_json TEXT,
       figure_thumb TEXT,
       figure_b64 TEXT
     )"
  )
  # The figure goes last: SQLite then skips its many pages when reading the
  # other columns, as every plot card does.
  for (col in setdiff(
    c("data_json", "figure_thumb", "figure_b64"),
    dbListFields(con, "phylotrace_plots")
  )) {
    dbExecute(
      con,
      sprintf("ALTER TABLE phylotrace_plots ADD COLUMN %s TEXT", col)
    )
  }

  dbExecute(
    con,
    "CREATE TABLE IF NOT EXISTS phylotrace_notes (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       analysis_id INTEGER NOT NULL,
       title TEXT NOT NULL,
       body TEXT NOT NULL,
       created TEXT NOT NULL,
       modified TEXT NOT NULL
     )"
  )

  # What was done to each Analysis and when. Rows are only ever added; they go
  # when the Analysis itself is deleted.
  dbExecute(
    con,
    "CREATE TABLE IF NOT EXISTS phylotrace_analysis_log (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       analysis_id INTEGER NOT NULL,
       at TEXT NOT NULL,
       event TEXT NOT NULL
     )"
  )
  invisible(NULL)
}

# The Analysis a plot or note belongs to; NA when the row is gone.
.owner <- function(con, table, id) {
  dbGetQuery(
    con,
    sprintf("SELECT analysis_id FROM %s WHERE id = ?", table),
    params = list(as.integer(id))
  )$analysis_id[1]
}

# The display name of a plot or note, for the history.
.label <- function(con, table, id) {
  col <- if (table == "phylotrace_notes") "title" else "name"
  dbGetQuery(
    con,
    sprintf("SELECT %s AS x FROM %s WHERE id = ?", col, table),
    params = list(as.integer(id))
  )$x[1]
}

# Stops a write to a finalized Analysis. Checked here, on the one path every
# write takes, and not only by hiding buttons: another plot tab or a second
# window can still hold a control from before it was finalized.
.check_open <- function(con, analysis_id) {
  row <- dbGetQuery(
    con,
    "SELECT finalized FROM phylotrace_analyses WHERE id = ?",
    params = list(as.integer(analysis_id))
  )
  if (nrow(row) && !is.na(row$finalized)) {
    stop("this Analysis is finalized. Reopen it to make changes.", call. = FALSE)
  }
}

# Records what was done to an Analysis and moves its modification date. Called
# in the transaction of the write itself, so the two can never disagree.
.record <- function(con, analysis_id, event) {
  id <- as.integer(analysis_id)
  dbExecute(
    con,
    "INSERT INTO phylotrace_analysis_log (analysis_id, at, event)
       VALUES (?, ?, ?)",
    params = list(id, format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"), event)
  )
  dbExecute(
    con,
    "UPDATE phylotrace_analyses SET modified = ? WHERE id = ?",
    params = list(.now(), id)
  )
}

# Helper: fetches the integer primary key of the last inserted row.
.last_id <- function(con) {
  as.integer(dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]])
}

#' Ensure Database Schema and Versioning Metadata
#'
#' Initializes required `phylotrace_` database tables and populates schema
#' versioning and database UUID entries if missing.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Character UUID string for the database, or `NULL` if invalid path.
#' @export
ensure_schema <- function(db_path) {
  if (!.usable(db_path)) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)

  have <- dbGetQuery(con, "SELECT key, value FROM phylotrace_meta")

  if (!"schema_version" %in% have$key) {
    dbExecute(
      con,
      "INSERT INTO phylotrace_meta (key, value) VALUES ('schema_version', ?)",
      params = list(SCHEMA_VERSION)
    )
  }

  uuid <- have$value[have$key == "uuid"]
  if (!length(uuid)) {
    uuid <- .new_uuid()
    dbExecute(
      con,
      "INSERT INTO phylotrace_meta (key, value) VALUES ('uuid', ?)",
      params = list(uuid)
    )
  }

  uuid
}

#' List All Saved Analyses
#'
#' Retrieves summary metadata for all saved analyses ordered by creation index.
#'
#' @param db_path Character path to the SQLite database file.
#' @return Data frame of available analyses, or an empty schema structure if
#'   unusable.
#' @export
list_analyses <- function(db_path) {
  if (!.usable(db_path)) {
    return(.empty_analyses())
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"phylotrace_analyses" %in% dbListTables(con)) {
    return(.empty_analyses())
  }

  .clean(dbGetQuery(
    con,
    "SELECT * FROM phylotrace_analyses ORDER BY id ASC"
  ))
}

#' Check for Isolate Selection Differences
#'
#' Compares two isolate selection vectors, ignoring element order.
#'
#' @param a Character vector of isolate names or `NULL`.
#' @param b Character vector of isolate names or `NULL`.
#' @return Logical `TRUE` if selections differ, `FALSE` otherwise.
#' @export
selection_differs <- function(a, b) {
  if (is.null(a) && is.null(b)) {
    return(FALSE)
  }
  if (is.null(a) || is.null(b)) {
    return(TRUE)
  }
  !setequal(a, b)
}

#' Retrieve Analysis Record by ID
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @return Named list containing analysis properties, or `NULL` if not found.
#' @export
get_analysis <- function(db_path, id) {
  if (!.usable(db_path)) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"phylotrace_analyses" %in% dbListTables(con)) {
    return(NULL)
  }

  res <- dbGetQuery(
    con,
    "SELECT * FROM phylotrace_analyses WHERE id = ?",
    params = list(as.integer(id))
  )

  res <- .clean(res)
  if (!nrow(res)) {
    return(NULL)
  }
  as.list(res[1, ])
}

#' Insert a New Analysis Container
#'
#' Creates a new analysis entry with optional static selection constraints and
#' universe tracking.
#'
#' @param db_path Character path to the SQLite database file.
#' @param name Display name for the analysis.
#' @param description Optional detailed text description.
#' @param isolate_selection Optional JSON array of isolate names.
#' @param isolate_universe Optional JSON array recording active isolates at creation time.
#' @return Integer ID of the newly created analysis.
#' @export
add_analysis <- function(
  db_path,
  name,
  description = NULL,
  isolate_selection = NULL,
  isolate_universe = NULL
) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  name <- limit_name(name)
  now <- .now()
  new_id <- dbWithTransaction(con, {
    dbExecute(
      con,
      "INSERT INTO phylotrace_analyses
         (name, description, created, modified, isolate_selection,
          isolate_universe)
         VALUES (?, ?, ?, ?, ?, ?)",
      params = list(
        name,
        description %||% NA_character_,
        now,
        now,
        isolate_selection %||% NA_character_,
        isolate_universe %||% NA_character_
      )
    )
    new_id <- .last_id(con)
    .record(con, new_id, "Created")
    new_id
  })
  log_event("DB", "analysis", sprintf("id=%s created", new_id))
  new_id
}

#' Update Analysis Container Settings
#'
#' Replaces name, description, static selection, and recorded isolate universe.
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @param name Display name.
#' @param description Optional detailed text description.
#' @param isolate_selection Optional JSON array of isolate names.
#' @param isolate_universe Optional JSON array recording active isolates.
#' @return Invisible `NULL`.
#' @export
update_analysis_settings <- function(
  db_path,
  id,
  name,
  description = NULL,
  isolate_selection = NULL,
  isolate_universe = NULL
) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  id <- as.integer(id)
  .check_open(con, id)
  name <- limit_name(name)
  dbWithTransaction(con, {
    old <- dbGetQuery(
      con,
      "SELECT isolate_selection FROM phylotrace_analyses WHERE id = ?",
      params = list(id)
    )$isolate_selection[1]
    dbExecute(
      con,
      "UPDATE phylotrace_analyses
          SET name = ?, description = ?, isolate_selection = ?,
              isolate_universe = ?
        WHERE id = ?",
      params = list(
        name,
        description %||% NA_character_,
        isolate_selection %||% NA_character_,
        isolate_universe %||% NA_character_,
        id
      )
    )
    .record(
      con,
      id,
      if (identical(old, isolate_selection %||% NA_character_)) {
        "Settings changed"
      } else {
        "Isolate selection changed"
      }
    )
  })
  log_event("DB", "analysis", sprintf("id=%s settings updated", id))
  invisible(NULL)
}

#' Delete an Analysis and Associated Plots and Notes
#'
#' Cascades deletion to remove all child plot and note records associated with
#' the target analysis ID.
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @return Invisible `NULL`.
#' @export
delete_analysis <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  id <- as.integer(id)
  .check_open(con, id)
  dbWithTransaction(con, {
    for (t in c("plots", "notes", "analysis_log")) {
      dbExecute(
        con,
        sprintf("DELETE FROM phylotrace_%s WHERE analysis_id = ?", t),
        params = list(id)
      )
    }
    dbExecute(
      con,
      "DELETE FROM phylotrace_analyses WHERE id = ?",
      params = list(id)
    )
  })
  log_event("DB", "analysis", sprintf("id=%s deleted (+ its plots and notes)", id))
  invisible(NULL)
}

#' List Saved Plots for an Analysis
#'
#' Everything but the figures: the rows hold what [get_plot()] returns for each.
#'
#' @param db_path Character path to the SQLite database file.
#' @param analysis_id Integer analysis identifier.
#' @return Data frame of plot records.
#' @export
list_plots <- function(db_path, analysis_id) {
  if (!.usable(db_path)) {
    return(.empty_plots())
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"phylotrace_plots" %in% dbListTables(con)) {
    return(.empty_plots())
  }

  .clean(dbGetQuery(
    con,
    "SELECT id, analysis_id, name, plot_type, inputs_json, thumb_b64,
            created, modified, data_json
       FROM phylotrace_plots
      WHERE analysis_id = ?
      ORDER BY id ASC",
    params = list(as.integer(analysis_id))
  ))
}

#' Retrieve Complete Plot Entry by ID
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer plot identifier.
#' @return Named list containing complete plot properties, including `inputs_json`.
#' @export
get_plot <- function(db_path, id) {
  if (!.usable(db_path)) {
    return(NULL)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"phylotrace_plots" %in% dbListTables(con)) {
    return(NULL)
  }

  res <- dbGetQuery(
    con,
    "SELECT id, analysis_id, name, plot_type, inputs_json, thumb_b64,
            created, modified, data_json
       FROM phylotrace_plots
      WHERE id = ?",
    params = list(as.integer(id))
  )

  res <- .clean(res)
  if (!nrow(res)) {
    return(NULL)
  }
  as.list(res[1, ])
}

#' Is This the Base64 of a PNG or JPEG?
#'
#' Judged by its signature: a failed browser capture once stored "data:," as
#' the image (PHYL-133).
#'
#' @param b64 Character vector.
#' @return Logical vector.
#' @export
is_image <- function(b64) {
  !is.na(b64) & grepl("^(iVBORw0KGgo|/9j/)", b64)
}

# Ties a figure to the thumbnail saved with it. A PhyloTrace from before figures
# were stored overwrites a plot without touching its figure, which is then of
# the plot as it was.
.thumb_hash <- function(b64) {
  b64 <- as.character(b64)
  b64[is.na(b64)] <- ""
  as.character(sha256(b64))
}

# The images of the plots that `where` selects. `expr` is the SQL for the
# figure's column; figures that are not of the plot as saved come as NA.
.images <- function(con, expr, where, id) {
  stored <- all(
    c("figure_b64", "figure_thumb") %in% dbListFields(con, "phylotrace_plots")
  )
  out <- dbGetQuery(
    con,
    sprintf(
      "SELECT id, %s AS figure, %s AS figure_thumb, thumb_b64 AS preview
         FROM phylotrace_plots WHERE %s ORDER BY id",
      if (stored) expr else "NULL",
      if (stored) "figure_thumb" else "NULL",
      where
    ),
    params = list(as.integer(id))
  )
  out$figure <- as.character(out$figure)
  out$preview <- as.character(out$preview)
  out$figure[!out$figure_thumb %in% .thumb_hash(out$preview)] <- NA
  out
}

#' Which Images the Plots of an Analysis Have
#'
#' @param db_path Character path to the SQLite database file.
#' @param analysis_id Integer analysis identifier.
#' @return Data frame with `id`, `figure` (stored in print quality) and
#'   `preview` (the dashboard card's thumbnail), the last two logical.
#' @export
plot_images <- function(db_path, analysis_id) {
  empty <- data.frame(id = integer(0), figure = logical(0), preview = logical(0))
  if (!.usable(db_path)) {
    return(empty)
  }
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  if (!"phylotrace_plots" %in% dbListTables(con)) {
    return(empty)
  }
  # The signature is enough to tell, without reading megabytes of image.
  out <- .images(
    con,
    "substr(CAST(figure_b64 AS TEXT), 1, 16)",
    "analysis_id = ?",
    analysis_id
  )
  out$figure <- is_image(out$figure)
  out$preview <- is_image(out$preview)
  out[names(empty)]
}

#' The Best Stored Image of a Plot
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer plot identifier.
#' @return List with `b64` and `preview` (`TRUE` when only the thumbnail was
#'   stored), or `NULL` when there is no image.
#' @export
get_figure <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  row <- .images(con, "figure_b64", "id = ?", id)
  for (kind in c("figure", "preview")) {
    b64 <- row[[kind]]
    if (length(b64) == 1L && is_image(b64)) {
      return(list(b64 = b64, preview = kind == "preview"))
    }
  }
  NULL
}

#' Create or Overwrite a Saved Plot
#'
#' Inserts a new plot or updates an existing plot entry. Preserves original creation
#' timestamp during updates.
#'
#' @param db_path Character path to the SQLite database file.
#' @param analysis_id Integer analysis identifier.
#' @param plot_id Integer plot identifier (or `NULL` to create new).
#' @param name Display name for the plot.
#' @param plot_type Character code defining visualizer type.
#' @param inputs_json JSON string of full visualization input parameters.
#' @param thumb_b64 Base64 encoded PNG preview string.
#' @param data_json Record of the data the plot was drawn from (see
#'   `analysis_data$record_data()`), or `NULL`.
#' @param figure_b64 Base64 encoded PNG or JPEG of the whole plot in print
#'   quality, for reports, or `NULL`.
#' @return Integer plot identifier.
#' @export
upsert_plot <- function(
  db_path,
  analysis_id,
  plot_id,
  name,
  plot_type,
  inputs_json,
  thumb_b64,
  data_json = NULL,
  figure_b64 = NULL
) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  .check_open(con, analysis_id)
  name <- limit_name(name)
  now <- .now()
  data_json <- data_json %||% NA_character_
  figure_b64 <- figure_b64 %||% NA_character_
  figure_thumb <- .thumb_hash(thumb_b64)
  is_new <- is.null(plot_id)

  plot_id <- dbWithTransaction(con, {
    if (is_new) {
      dbExecute(
        con,
        "INSERT INTO phylotrace_plots
           (analysis_id, name, plot_type, inputs_json, thumb_b64,
            created, modified, data_json, figure_thumb, figure_b64)
           VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
        params = list(
          as.integer(analysis_id),
          name,
          plot_type,
          inputs_json,
          thumb_b64,
          now,
          now,
          data_json,
          figure_thumb,
          figure_b64
        )
      )
      plot_id <- .last_id(con)
    } else {
      dbExecute(
        con,
        "UPDATE phylotrace_plots
            SET name = ?, plot_type = ?, inputs_json = ?, thumb_b64 = ?,
                modified = ?, data_json = ?, figure_thumb = ?, figure_b64 = ?
          WHERE id = ?",
        params = list(
          name,
          plot_type,
          inputs_json,
          thumb_b64,
          now,
          data_json,
          figure_thumb,
          figure_b64,
          as.integer(plot_id)
        )
      )
    }
    .record(
      con,
      analysis_id,
      sprintf("Plot '%s' %s", name, if (is_new) "saved" else "overwritten")
    )
    as.integer(plot_id)
  })
  log_event(
    "DB",
    "plot",
    sprintf(
      "id=%s %s (analysis=%s)",
      plot_id,
      if (is_new) "created" else "updated",
      analysis_id
    )
  )
  plot_id
}

# Helper: generates incremental unique copy display names to prevent naming collisions.
.copy_name <- function(base, existing) {
  root <- sub(" \\(copy(?: [0-9]+)?\\)$", "", base)
  # Leaves room for the suffix, which is what tells the copies apart.
  root <- substr(root, 1L, NAME_MAX_CHARS - nchar(" (copy 9999)"))
  candidate <- paste0(root, " (copy)")
  n <- 1L
  while (candidate %in% existing) {
    n <- n + 1L
    candidate <- sprintf("%s (copy %d)", root, n)
  }
  candidate
}

#' Duplicate an Existing Plot Entry
#'
#' Copies configuration parameters and thumbnail into a new plot entry with an
#' automatically appended suffix name.
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer source plot identifier.
#' @return Integer ID of the newly created duplicate plot, or `NULL` if source missing.
#' @export
duplicate_plot <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  src <- dbGetQuery(
    con,
    "SELECT analysis_id, name, plot_type, inputs_json, thumb_b64, data_json,
            figure_thumb, figure_b64
       FROM phylotrace_plots
      WHERE id = ?",
    params = list(as.integer(id))
  )
  if (!nrow(src)) {
    return(NULL)
  }

  analysis_id <- src$analysis_id[[1]]
  existing <- dbGetQuery(
    con,
    "SELECT name FROM phylotrace_plots WHERE analysis_id = ?",
    params = list(analysis_id)
  )$name

  .check_open(con, analysis_id)

  now <- .now()
  name <- .copy_name(src$name[[1]], existing)
  new_id <- dbWithTransaction(con, {
    dbExecute(
      con,
      "INSERT INTO phylotrace_plots
         (analysis_id, name, plot_type, inputs_json, thumb_b64,
          created, modified, data_json, figure_thumb, figure_b64)
         VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        analysis_id,
        name,
        src$plot_type[[1]],
        src$inputs_json[[1]],
        src$thumb_b64[[1]],
        now,
        now,
        src$data_json[[1]],
        src$figure_thumb[[1]],
        src$figure_b64[[1]]
      )
    )
    new_id <- .last_id(con)
    .record(con, analysis_id, sprintf("Plot '%s' duplicated", src$name[[1]]))
    new_id
  })
  log_event("DB", "plot", sprintf("duplicated id=%s -> id=%s", id, new_id))
  new_id
}

#' Rename a Plot Record
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer plot identifier.
#' @param name New display name for the plot.
#' @return Invisible `NULL`.
#' @export
rename_plot <- function(db_path, id, name) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  analysis_id <- .owner(con, "phylotrace_plots", id)
  .check_open(con, analysis_id)
  name <- limit_name(name)
  dbWithTransaction(con, {
    old <- .label(con, "phylotrace_plots", id)
    dbExecute(
      con,
      "UPDATE phylotrace_plots SET name = ?, modified = ? WHERE id = ?",
      params = list(name, .now(), as.integer(id))
    )
    .record(con, analysis_id, sprintf("Plot '%s' renamed to '%s'", old, name))
  })
  log_event("DB", "plot", sprintf("id=%s renamed", id))
  invisible(NULL)
}

#' Delete a Plot Record
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer plot identifier.
#' @return Invisible `NULL`.
#' @export
delete_plot <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  analysis_id <- .owner(con, "phylotrace_plots", id)
  # Gone already, e.g. deleted in a second window.
  if (is.na(analysis_id)) {
    return(invisible(NULL))
  }
  .check_open(con, analysis_id)
  dbWithTransaction(con, {
    label <- .label(con, "phylotrace_plots", id)
    dbExecute(
      con,
      "DELETE FROM phylotrace_plots WHERE id = ?",
      params = list(as.integer(id))
    )
    .record(con, analysis_id, sprintf("Plot '%s' deleted", label))
  })
  log_event("DB", "plot", sprintf("id=%s deleted", id))
  invisible(NULL)
}

#' List the Notes of an Analysis
#'
#' @param db_path Character path to the SQLite database file.
#' @param analysis_id Integer analysis identifier.
#' @return Data frame of notes (`id`, `title`, `body`, `created`, `modified`,
#'   and `cut`, `TRUE` where the text is longer than [NOTE_MAX_CHARS] and only
#'   its start is given); no rows when the database is unusable or predates
#'   notes.
#' @export
list_notes <- function(db_path, analysis_id) {
  empty <- data.frame(
    id = integer(0),
    title = character(0),
    body = character(0),
    created = character(0),
    modified = character(0),
    cut = logical(0)
  )
  if (!.usable(db_path)) {
    return(empty)
  }

  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  if (!"phylotrace_notes" %in% dbListTables(con)) {
    return(empty)
  }

  # `rowid` rather than `id`: a crafted table may repeat an id.
  notes <- dbGetQuery(
    con,
    "SELECT rowid AS id, substr(title, 1, 500) AS title,
            substr(body, 1, ?) AS body, created, modified,
            length(body) > ? AS cut
       FROM phylotrace_notes
      WHERE analysis_id = ? AND rowid BETWEEN 1 AND 2147483647
      ORDER BY rowid ASC LIMIT ?",
    params = list(
      NOTE_MAX_CHARS,
      NOTE_MAX_CHARS,
      as.integer(analysis_id),
      NOTES_MAX
    )
  )
  cut <- notes$cut %in% 1L
  notes <- .clean(notes)
  notes$cut <- cut
  notes$id <- as.integer(notes$id)
  notes$body[is.na(notes$body)] <- ""
  notes
}

# Stops a note from being added to an Analysis that holds the most it can.
.check_note_room <- function(con, analysis_id) {
  n <- dbGetQuery(
    con,
    "SELECT COUNT(*) AS n FROM phylotrace_notes WHERE analysis_id = ?",
    params = list(as.integer(analysis_id))
  )$n
  if (n >= NOTES_MAX) {
    stop("an Analysis holds at most ", NOTES_MAX, " notes.", call. = FALSE)
  }
}

#' Create or Overwrite a Note
#'
#' @param db_path Character path to the SQLite database file.
#' @param analysis_id Integer analysis identifier.
#' @param note_id Integer note identifier, or `NULL` to create one.
#' @param title Display title.
#' @param body Markdown text.
#' @return Integer note identifier.
#' @export
upsert_note <- function(db_path, analysis_id, note_id, title, body) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  .check_open(con, analysis_id)
  title <- limit_name(title)
  now <- .now()
  is_new <- is.null(note_id)
  if (nchar(body) > NOTE_MAX_CHARS) {
    stop("the note is too long. Split it into several.", call. = FALSE)
  }
  if (is_new) {
    .check_note_room(con, analysis_id)
  }

  note_id <- dbWithTransaction(con, {
    if (is_new) {
      dbExecute(
        con,
        "INSERT INTO phylotrace_notes
           (analysis_id, title, body, created, modified)
           VALUES (?, ?, ?, ?, ?)",
        params = list(as.integer(analysis_id), title, body, now, now)
      )
      note_id <- .last_id(con)
    } else {
      dbExecute(
        con,
        "UPDATE phylotrace_notes SET title = ?, body = ?, modified = ?
          WHERE id = ?",
        params = list(title, body, now, as.integer(note_id))
      )
    }
    .record(
      con,
      analysis_id,
      sprintf("Note '%s' %s", title, if (is_new) "added" else "edited")
    )
    note_id
  })
  log_event("DB", "note", sprintf("id=%s saved (analysis=%s)", note_id, analysis_id))
  as.integer(note_id)
}

#' Duplicate a Note
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer source note identifier.
#' @return Title of the copy, or `NULL` if the source is missing.
#' @export
duplicate_note <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  analysis_id <- .owner(con, "phylotrace_notes", id)
  if (is.na(analysis_id)) {
    return(NULL)
  }
  .check_open(con, analysis_id)
  .check_note_room(con, analysis_id)
  old <- .label(con, "phylotrace_notes", id)
  title <- .copy_name(
    old,
    dbGetQuery(
      con,
      "SELECT title FROM phylotrace_notes WHERE analysis_id = ?",
      params = list(analysis_id)
    )$title
  )
  now <- .now()
  dbWithTransaction(con, {
    dbExecute(
      con,
      "INSERT INTO phylotrace_notes (analysis_id, title, body, created, modified)
         SELECT analysis_id, ?, body, ?, ? FROM phylotrace_notes WHERE id = ?",
      params = list(title, now, now, as.integer(id))
    )
    .record(con, analysis_id, sprintf("Note '%s' duplicated", old))
  })
  log_event("DB", "note", sprintf("id=%s duplicated", id))
  title
}

#' Rename a Note
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer note identifier.
#' @param title New display title.
#' @return Invisible `NULL`.
#' @export
rename_note <- function(db_path, id, title) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  analysis_id <- .owner(con, "phylotrace_notes", id)
  # Gone already, e.g. deleted in a second window.
  if (is.na(analysis_id)) {
    return(invisible(NULL))
  }
  .check_open(con, analysis_id)
  title <- limit_name(title)
  dbWithTransaction(con, {
    old <- .label(con, "phylotrace_notes", id)
    dbExecute(
      con,
      "UPDATE phylotrace_notes SET title = ?, modified = ? WHERE id = ?",
      params = list(title, .now(), as.integer(id))
    )
    .record(con, analysis_id, sprintf("Note '%s' renamed to '%s'", old, title))
  })
  log_event("DB", "note", sprintf("id=%s renamed", id))
  invisible(NULL)
}

#' Delete a Note
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer note identifier.
#' @return Invisible `NULL`.
#' @export
delete_note <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  analysis_id <- .owner(con, "phylotrace_notes", id)
  # Gone already, e.g. deleted in a second window.
  if (is.na(analysis_id)) {
    return(invisible(NULL))
  }
  .check_open(con, analysis_id)
  dbWithTransaction(con, {
    label <- .label(con, "phylotrace_notes", id)
    dbExecute(
      con,
      "DELETE FROM phylotrace_notes WHERE id = ?",
      params = list(as.integer(id))
    )
    .record(con, analysis_id, sprintf("Note '%s' deleted", label))
  })
  log_event("DB", "note", sprintf("id=%s deleted", id))
  invisible(NULL)
}

# Checksum over everything a finalized Analysis consists of. It shows a change
# made outside PhyloTrace; it is no signature, as whoever edits the file could
# compute it anew.
.seal <- function(con, id) {
  # Only where there are figures: an Analysis finalized before they were stored
  # keeps the checksum it has.
  figures <- "figure_b64" %in% dbListFields(con, "phylotrace_plots") &&
    dbGetQuery(
      con,
      "SELECT COUNT(figure_b64) AS n FROM phylotrace_plots WHERE analysis_id = ?",
      params = list(as.integer(id))
    )$n > 0L
  parts <- lapply(
    c(
      "SELECT name, description, isolate_selection, created, finalized,
              finalized_by
         FROM phylotrace_analyses WHERE id = ?",
      "SELECT name, plot_type, inputs_json, thumb_b64, created, modified,
              data_json
         FROM phylotrace_plots WHERE analysis_id = ? ORDER BY id",
      "SELECT title, body, created, modified
         FROM phylotrace_notes WHERE analysis_id = ? ORDER BY id",
      if (figures) {
        "SELECT figure_b64 FROM phylotrace_plots WHERE analysis_id = ? ORDER BY id"
      }
    ),
    function(sql) {
      # Lengths keep "ab" + "c" apart from "a" + "bc", and NA apart from "".
      x <- as.character(unlist(
        dbGetQuery(con, sql, params = list(as.integer(id))),
        use.names = FALSE
      ))
      paste0(nchar(x, "bytes"), ":", x, collapse = "|")
    }
  )
  as.character(sha256(paste(parts, collapse = "#")))
}

#' Finalize an Analysis
#'
#' Locks its settings, plots and notes until [reopen_analysis()].
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @param by Name of the person who finalizes it.
#' @return Invisible `NULL`.
#' @export
finalize_analysis <- function(db_path, id, by) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  id <- as.integer(id)
  .check_open(con, id)
  by <- limit_name(by)
  dbWithTransaction(con, {
    .record(con, id, paste("Finalized by", by))
    dbExecute(
      con,
      "UPDATE phylotrace_analyses SET finalized = ?, finalized_by = ?
        WHERE id = ?",
      params = list(.now(), by, id)
    )
    dbExecute(
      con,
      "UPDATE phylotrace_analyses SET seal = ? WHERE id = ?",
      params = list(.seal(con, id), id)
    )
  })
  log_event("DB", "analysis", sprintf("id=%s finalized", id))
  invisible(NULL)
}

#' Reopen a Finalized Analysis for Changes
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @return Invisible `NULL`.
#' @export
reopen_analysis <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))

  .ensure_tables(con)
  id <- as.integer(id)
  dbWithTransaction(con, {
    dbExecute(
      con,
      "UPDATE phylotrace_analyses
          SET finalized = NULL, finalized_by = NULL, seal = NULL
        WHERE id = ?",
      params = list(id)
    )
    .record(con, id, "Reopened")
  })
  log_event("DB", "analysis", sprintf("id=%s reopened", id))
  invisible(NULL)
}

#' Check That a Finalized Analysis Is Unchanged
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @return `TRUE` when its contents still match the checksum taken when it was
#'   finalized, `FALSE` when they do not.
#' @export
seal_intact <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  stored <- dbGetQuery(
    con,
    "SELECT seal FROM phylotrace_analyses WHERE id = ?",
    params = list(as.integer(id))
  )$seal
  identical(stored, .seal(con, id))
}

#' Inputs a Leaflet Map Reports Hovers and Clicks As
#'
#' Older saved maps hold them, with the name of the isolate pointed at.
#' @export
MAP_EVENT_RE <- "_(marker|shape|geojson|topojson)_(click|mouseover|mouseout|dragend)$"

#' What Stands for a Removed Isolate in a Saved Plot
#'
#' For every isolate whose name was taken out ([forget_isolates()]).
#' @export
REMOVED <- "(removed)"

# A stored list of isolates without `isolates`. NULL (all isolates) stays NULL,
# and a list that runs empty stays an empty list: the two mean the opposite.
.forget_in_list <- function(raw, isolates) {
  names <- parse_selection(raw)
  if (any(names %in% isolates)) as.character(toJSON(setdiff(names, isolates))) else raw
}

# The changed columns of a saved plot (a one-row list) once `isolates` are
# taken out of it, an empty list when it does not hold them.
.forget_in_plot <- function(plot, isolates) {
  read <- function(json) {
    x <- tryCatch(parse_json(json), error = or_log("Reading a saved plot"))
    if (is.list(x)) x
  }
  write <- function(x) {
    as.character(toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
  }
  gone_in <- function(x) {
    vapply(x, function(v) is.character(v) && length(v) == 1L && v %in% isolates, logical(1))
  }
  data <- read(plot$data_json)
  snap <- read(plot$inputs_json)
  out <- list()

  gone <- unlist(gone_in(data$isolates))
  if (any(gone)) {
    # Each result and variable holds one checksum per isolate, end to end.
    n <- length(gone)
    blank <- function(x) {
      width <- if (is.character(x) && length(x) == 1L) nchar(x) / n else 0
      if (width < 1 || width != round(width)) {
        return("")
      }
      from <- (seq_len(n) - 1L) * width + 1L
      each <- substring(x, from, from + width - 1L)
      each[gone] <- strrep("0", width)
      paste(each, collapse = "")
    }
    data$isolates[gone] <- REMOVED
    data$results <- lapply(data$results, blank)
    data$fields <- lapply(data$fields, blank)
    out$data_json <- write(data)
  }

  held <- FALSE
  for (key in intersect(c("selection", "selection_resolved"), names(snap))) {
    hit <- unlist(gone_in(snap[[key]]))
    if (any(hit)) {
      snap[[key]] <- as.list(snap[[key]])
      snap[[key]][hit] <- REMOVED
      held <- TRUE
    }
  }
  if (is.list(snap$engine)) {
    if (any(unlist(snap$engine$nj_root_isolate) %in% isolates)) {
      snap$engine$nj_root_isolate <- "Automatic"
      held <- TRUE
    }
    events <- grepl(MAP_EVENT_RE, names(snap$engine))
    if (any(unlist(snap$engine[events]) %in% isolates)) {
      snap$engine <- snap$engine[!events]
      held <- TRUE
    }
  }
  if (held) {
    out$inputs_json <- write(snap)
  }

  # The pictures show names too. Where nothing says which isolates are in them,
  # they may show these.
  unknown <- is.null(data$isolates) && is.null(snap$selection_resolved)
  pictures <- !is.na(plot$thumb_b64 %||% NA) || !is.na(plot$figure_b64 %||% NA)
  if (pictures && (length(out) || unknown)) {
    out$thumb_b64 <- NA_character_
    out$figure_thumb <- NA_character_
    out$figure_b64 <- NA_character_
  }
  out
}

#' Take Isolates out of the Saved Analyses
#'
#' Removes their names from the isolate selections, and from saved plots their
#' names, the checksums of their data and the pictures. Names, notes and
#' labels someone typed stay as they are. A finalized Analysis is changed too
#' and stays finalized; its checksum is renewed only if it was intact before,
#' so that a change made outside PhyloTrace still shows.
#'
#' @param con Active DBI connection, in a transaction of the caller's.
#' @param isolates Character vector of isolate names.
#' @param apply `FALSE` only finds the Analyses that would change.
#' @return Data frame of the Analyses concerned (`id`, `finalized`, a logical).
#' @export
forget_isolates <- function(con, isolates, apply = TRUE) {
  none <- data.frame(id = integer(0), finalized = logical(0))
  if (!all(c("phylotrace_analyses", "phylotrace_plots") %in% dbListTables(con))) {
    return(none)
  }
  if (apply) {
    .ensure_tables(con)
  }
  analyses <- dbGetQuery(con, "SELECT * FROM phylotrace_analyses")
  concerned <- vapply(
    seq_len(nrow(analyses)),
    function(i) {
      row <- as.list(analyses[i, ])
      id <- row$id
      lists <- lapply(
        c(isolate_selection = "isolate_selection", isolate_universe = "isolate_universe"),
        function(col) .forget_in_list(row[[col]] %||% NA_character_, isolates)
      )
      lists <- lists[!vapply(names(lists), function(col) {
        identical(lists[[col]], row[[col]] %||% NA_character_)
      }, logical(1))]

      ids <- dbGetQuery(
        con,
        "SELECT id FROM phylotrace_plots WHERE analysis_id = ?",
        params = list(id)
      )$id
      intact <- apply && !is.na(row$finalized %||% NA) && identical(row$seal, .seal(con, id))
      changed <- length(lists) > 0L
      # One plot at a time: pictures make them large.
      for (plot_id in ids) {
        plot <- as.list(dbGetQuery(
          con,
          "SELECT * FROM phylotrace_plots WHERE id = ?",
          params = list(plot_id)
        ))
        new <- .forget_in_plot(plot, isolates)
        if (length(new)) {
          changed <- TRUE
          if (!apply) break
          .set_columns(con, "phylotrace_plots", plot_id, new)
        }
      }
      if (apply && changed) {
        if (length(lists)) .set_columns(con, "phylotrace_analyses", id, lists)
        .record(con, id, "Removed isolates taken out of the saved Analysis")
        if (intact) .set_columns(con, "phylotrace_analyses", id, list(seal = .seal(con, id)))
      }
      changed
    },
    logical(1)
  )
  data.frame(
    id = analyses$id,
    finalized = !is.na(analyses$finalized %||% rep(NA, nrow(analyses)))
  )[concerned, ]
}

# Writes the named list `values` to the columns of one row.
.set_columns <- function(con, table, id, values) {
  dbExecute(
    con,
    sprintf(
      "UPDATE %s SET %s WHERE id = ?",
      table, paste(names(values), "= ?", collapse = ", ")
    ),
    params = c(unname(values), list(id))
  )
}

#' Find the Saved Analyses That Name Isolates
#'
#' @param db_path Character path to the SQLite database file.
#' @param isolates Character vector of isolate names.
#' @return As [forget_isolates()].
#' @export
analyses_naming <- function(db_path, isolates) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  forget_isolates(con, isolates, apply = FALSE)
}

#' Read the History of an Analysis
#'
#' @param db_path Character path to the SQLite database file.
#' @param id Integer analysis identifier.
#' @return Data frame with `at` and `event`, newest first.
#' @export
analysis_history <- function(db_path, id) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  if (!"phylotrace_analysis_log" %in% dbListTables(con)) {
    return(data.frame(at = character(0), event = character(0)))
  }
  .clean(dbGetQuery(
    con,
    "SELECT at, event FROM phylotrace_analysis_log
      WHERE analysis_id = ? ORDER BY id DESC",
    params = list(as.integer(id))
  ))
}
