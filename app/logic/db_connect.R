# app/logic/db_connect.R
#
# Single entry point for opening the loaded SQLite database, so every
# connection arrives with its lock wait armed.

box::use(
  DBI[dbConnect, dbDisconnect, dbExecute, dbGetQuery],
  RSQLite[SQLite],
)
box::use(
  app / logic / logging[log_event],
)

#' How long a statement waits for another writer's lock, in milliseconds.
#'
#' Typing runs pyMLST in a separate process that writes this same file, so a
#' query issued from the Shiny session while that process holds the write lock
#' has to wait rather than fail. R's own writes need no such coordination and no
#' queue: Shiny's reactive loop is single-threaded, so two observers can never
#' write at once.
#'
#' @export
BUSY_TIMEOUT_MS <- 5000L

#' How long a statement waits while a typing run is in flight, in milliseconds.
#'
#' The wait above is the right one for interactive work, where a query has
#' nowhere else to go and a moment's stall is better than an error. It is the
#' wrong one for the writes a typing run banks per isolate: there the lock is
#' held by pyMLST for as long as a genome's alleles take to commit, R is
#' single-threaded (so the whole UI stalls for the duration of the wait), and a
#' write that gives up costs nothing - the closing sweep redoes it once pyMLST
#' has exited. Waiting a moment still absorbs a brief page flush; waiting
#' seconds only buys a frozen window before the same failure.
#'
#' @export
LIVE_BUSY_TIMEOUT_MS <- 250L

#' Quote a Name for Use in SQL
#'
#' Table, column and index names come out of the database file, so a quote inside
#' one must not end the identifier.
#'
#' @param x Character vector of names.
#' @return `x` as quoted SQL identifiers.
#' @export
quote_ident <- function(x) sprintf('"%s"', gsub('"', '""', x, fixed = TRUE))

#' Why a Database With Unexpected Schema Objects Is Not Opened
#' @export
FOREIGN_SCHEMA_REASON <- paste(
  "This database contains triggers, views or virtual tables. PhyloTrace never",
  "creates these and they can run on their own, so the file was not opened.",
  "Ask the sender for a database exported from PhyloTrace."
)

# Everything PhyloTrace and pyMLST create is an ordinary table or index. Listed
# by what is allowed, not by what is refused: SQLite keeps an object alive whose
# `type` reads 'TRIGGER' or is a blob, which a search for 'trigger' would miss.
# `IS NOT 1` also refuses rows the comparison yields NULL for.
.FOREIGN_SCHEMA_SQL <- "SELECT 1 FROM %s.sqlite_master WHERE (
    (type = 'table' AND sql GLOB 'CREATE TABLE *')
    OR (type = 'index' AND (
      sql IS NULL OR sql GLOB 'CREATE INDEX *' OR sql GLOB 'CREATE UNIQUE INDEX *'
    ))
  ) IS NOT 1 LIMIT 1"

#' Refuse a Database That Brings Its Own Triggers, Views or Virtual Tables
#'
#' Database files are passed between labs. A trigger in one runs on the app's
#' first write, a view on every read.
#'
#' A file that cannot be read right now (damaged, not a database) passes:
#' callers rely on opening it and get the error from their first query.
#'
#' @param con Open DBI connection. Closed when its own database is refused.
#' @param schema Schema to check: `"main"` or the alias of an attached database,
#'   whose refusal leaves `con` to the caller.
#' @return `con`, invisibly. Raises [FOREIGN_SCHEMA_REASON] as a condition of
#'   class `foreign_schema` otherwise.
#' @export
refuse_foreign_schema <- function(con, schema = "main") {
  found <- tryCatch(
    nrow(dbGetQuery(con, sprintf(.FOREIGN_SCHEMA_SQL, schema))) > 0L,
    error = function(e) {
      unreadable <- "not a database|malformed|disk I/O|unable to open|readonly"
      if (grepl(unreadable, conditionMessage(e), ignore.case = TRUE)) FALSE else e
    }
  )
  if (identical(found, FALSE)) {
    return(invisible(con))
  }
  if (schema == "main") dbDisconnect(con)
  if (inherits(found, "error")) stop(found)
  stop(errorCondition(FOREIGN_SCHEMA_REASON, class = "foreign_schema"))
}

#' Open a Database Connection
#'
#' Wraps [DBI::dbConnect()] and arms the busy timeout. Use this rather than
#' calling `dbConnect()` directly: RSQLite silently accepts and discards a
#' `busy_timeout =` argument to `dbConnect()`, so passing it there leaves the
#' timeout at 0 and every contended statement fails immediately with
#' `database is locked`. It has to be set as a PRAGMA on the open connection.
#'
#' The wait is [BUSY_TIMEOUT_MS] unless the `phylotrace.busy_timeout` option
#' says otherwise. That option is how a caller lowers the wait for a bounded
#' stretch of work - see `persist_results()` in the typing module, the one place
#' that sets it - rather than every reader having to thread a timeout through.
#'
#' The file must already exist unless `create = TRUE`: opening a database and
#' making one are different intentions, and only the caller knows which it has.
#' See the guard in the body for why the default is the strict one.
#'
#' Callers remain responsible for [DBI::dbDisconnect()].
#'
#' @param db_path Character path to the SQLite database file.
#' @param ... Further arguments passed to [DBI::dbConnect()], e.g. `flags`.
#' @param synchronous SQLite synchronous mode, as for [RSQLite::SQLite()]'s
#'   `dbConnect()` method; `NULL` leaves SQLite's own default, `"full"`. The
#'   default is `"normal"`: with `"off"` a power cut or a crash of the operating
#'   system can corrupt the file. `"off"` is for a file that is only rebuilt.
#'   Applied after the busy timeout, best effort.
#' @param create Logical. `TRUE` to allow SQLite to create `db_path` when it
#'   does not exist - for a caller whose job is to build a new database file,
#'   such as the export module's atomic `.part` file. Defaults to `FALSE`.
#' @return DBI connection object.
#' @export
connect <- function(db_path, ..., synchronous = "normal", create = FALSE) {
  # Do not conjure the database. RSQLite's default flags include SQLITE_CREATE,
  # so a path that no longer resolves - a database deleted, renamed or unmounted
  # while the session is open - comes back as a brand new *empty* file. That is
  # far worse than an error: it destroys the evidence (file.exists() now says
  # the database is fine, so the missing-file watcher never fires and the
  # landing page keeps offering the corpse as loadable), and every read that
  # follows dies on "no such table: mlst" instead. Refusing up front keeps a
  # deleted database deleted, which is the state the recovery paths can act on.
  if (
    !isTRUE(create) &&
      (length(db_path) != 1 ||
        is.na(db_path) || # nolint: indentation_linter
        !nzchar(db_path) ||
        !file.exists(db_path))
  ) {
    stop(
      sprintf(
        "Database file not found: %s",
        if (length(db_path) == 1 && !is.na(db_path)) db_path else "<none>"
      ),
      call. = FALSE
    )
  }

  # RSQLite would set the synchronous mode inside dbConnect(), before the busy
  # timeout below is armed, so while a typing run holds the write lock it
  # failed at once and every connection warned "Couldn't set synchronous mode:
  # database is locked" (PB-68). Set it here instead, once the wait is armed.
  con <- dbConnect(
    SQLite(),
    db_path,
    ...,
    synchronous = NULL,
    loadable.extensions = FALSE
  )
  # Succeeds even when the file is not a database - the PRAGMA touches no page,
  # so probing callers still get their error from the first real query.
  dbExecute(
    con,
    sprintf(
      "PRAGMA busy_timeout = %d",
      getOption("phylotrace.busy_timeout", BUSY_TIMEOUT_MS)
    )
  )
  refuse_foreign_schema(con)
  # Overwrite what is deleted. SQLite otherwise leaves the text of a deleted
  # note or isolate readable in the file, and the file is what labs send around.
  dbExecute(con, "PRAGMA secure_delete = ON")
  # Best effort, as in RSQLite: a database still locked after the wait keeps
  # its default mode, and probing callers get their error from the first query.
  if (!is.null(synchronous)) {
    tryCatch(
      dbExecute(
        con,
        sprintf(
          "PRAGMA synchronous = %s",
          match.arg(synchronous, c("off", "normal", "full"))
        )
      ),
      # expected: while the file is locked SQLite keeps its default, FULL, which is safer still
      error = function(e) NULL
    )
  }
  con
}

#' Give Freed Space Back to the File System
#'
#' SQLite keeps the pages a `DELETE` frees inside the file for reuse, so
#' removing every isolate leaves the database as large as before. `VACUUM`
#' rewrites the file without them. Runs only when at least `min_free` of the
#' pages are free, so a small delete does not pay for rewriting the whole file.
#'
#' Best effort: the delete has already committed, and `VACUUM` fails while
#' another connection (e.g. a typing run) holds the file. A failure is logged
#' and left for the next delete to retry.
#'
#' @param con Open DBI connection, outside any transaction.
#' @param min_free Fraction of free pages that triggers the rewrite.
#' @return Invisible `TRUE` if the file was vacuumed.
#' @export
compact <- function(con, min_free = 0.25) {
  # ponytail: fixed threshold; switch to PRAGMA auto_vacuum = INCREMENTAL if
  # rewriting the whole file after a large delete is ever too slow.
  pages <- dbGetQuery(con, "PRAGMA page_count")[[1]]
  free <- dbGetQuery(con, "PRAGMA freelist_count")[[1]]
  if (!pages || free / pages < min_free) {
    return(invisible(FALSE))
  }
  tryCatch(
    {
      dbExecute(con, "VACUUM")
      log_event("DB", "vacuum", sprintf("%d of %d page(s) freed", free, pages))
      invisible(TRUE)
    },
    error = function(e) {
      log_event("DB", "vacuum", sprintf("skipped: %s", conditionMessage(e)))
      invisible(FALSE)
    }
  )
}
