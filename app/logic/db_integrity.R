# app/logic/db_integrity.R
#
# What the app does once a database *is* damaged (PHYL-124/PHYL-125): notice it
# (`routine_check()`, `is_corruption()`), say what is broken and which isolates
# it costs (`diagnose()`), and - only when the user confirms - put a repaired
# file in its place (`apply_repair()`), keeping the damaged one beside it.
#
# Every step works on the original read-only or on a candidate file next to it;
# the original is never written. The candidate is built by `diagnose()`, so the
# report the user confirms is the report of the exact file that gets swapped in.

box::use(
  DBI[
    dbAppendTable, dbClearResult, dbConnect, dbDisconnect, dbExecute, dbFetch, dbGetQuery,
    dbListTables, dbSendQuery
  ],
  RSQLite[SQLite],
  utils[capture.output, head],
)
box::use(
  app / logic / db_compat[connect_ro],
  app / logic / db_connect[quote_ident],
  app / logic / logging[log_event, logdir, session_log_file, or_log],
)

# The isolate-keyed tables, each with its isolate column. `mlst` is the one that
# decides whether an isolate exists: the rest describe isolates it holds.
ISOLATE_TABLES <- c(
  metadata = "isolate",
  genome_hashes = "isolate",
  typing_provenance = "isolate",
  amr_results = "isolate",
  amr_summary = "isolate",
  classical_mlst = "isolate",
  phylotrace_custom_values = "isolate",
  phylotrace_cluster_members = "isolate"
)

#' Largest file the routine check runs `PRAGMA quick_check` on, in bytes.
#'
#' quick_check reads every page: 0.6 s for a 115 MB database, 100 s for 2 GB
#' cold. Above this only the instant header check runs on open and after a
#' run; corruption there still surfaces through `is_corruption()` on the first
#' query that hits it, and the full check is one click away in Diagnostics.
#' ponytail: size cap, a background check if large databases need it on open.
#'
#' @export
QUICK_CHECK_MAX_BYTES <- 256 * 1024^2

#' Tell Whether a Database Error Means the File Is Damaged
#'
#' @param msg Character error message.
#' @return Logical scalar.
#' @export
is_corruption <- function(msg) {
  grepl(
    "malformed|disk I/O error|file is not a database|SQLITE_CORRUPT|database corruption",
    paste(msg, collapse = " "),
    ignore.case = TRUE
  )
}

open_ro <- function(path) {
  connect_ro(path, getOption("phylotrace.integrity_busy_ms", 5000L))
}

# An error that says the file could not be checked rather than that it is
# damaged: another writer's lock (a typing run's pyMLST, another session), or
# a journal from an interrupted write that only a writer may roll back.
#' @export
is_busy <- function(msg) {
  !is_corruption(msg) &&
    grepl("locked|busy|readonly|read-only|unable to open", msg, ignore.case = TRUE)
}

# Lines of a check PRAGMA: "ok" or one message per problem. SQLite hands
# several back in one row separated by newlines, so they are split here. A
# failing PRAGMA gives its error message, with the condition attached as
# "error" so callers can tell a busy file from a damaged one.
pragma_lines <- function(con, pragma) {
  out <- tryCatch(dbGetQuery(con, pragma)[[1]], error = function(e) e)
  if (inherits(out, "error")) {
    return(structure(conditionMessage(out), error = out))
  }
  out <- unlist(strsplit(as.character(out), "\n", fixed = TRUE))
  out[nzchar(trimws(out)) & out != "*** in database main ***"]
}

#' Compare the Header's Page Count With the File Size
#'
#' A commit torn off midway leaves a file shorter than its header says. The
#' header count is only trusted when its "valid-for" counter matches the change
#' counter (bytes 92 and 24); otherwise SQLite itself ignores it.
#'
#' @param path Database file.
#' @return A list with `page_size`, `header_pages`, `file_pages`, `valid`
#'   (header count trustworthy) and `truncated` (file shorter than the header).
#' @export
header_check <- function(path) {
  size <- file.size(path)
  h <- readBin(path, "raw", 100L)
  out <- list(
    page_size = NA_integer_, header_pages = NA_real_, file_pages = NA_real_,
    valid = FALSE, truncated = FALSE, bytes = size
  )
  if (length(h) < 100L || rawToChar(h[1:15]) != "SQLite format 3") {
    return(out)
  }
  be <- function(b) sum(as.numeric(b) * 256^(rev(seq_along(b)) - 1))
  ps <- be(h[17:18])
  if (ps == 1) ps <- 65536
  out$page_size <- ps
  out$header_pages <- be(h[29:32])
  out$file_pages <- size / ps
  out$valid <- out$header_pages > 0 && be(h[25:28]) == be(h[93:96])
  out$truncated <- out$valid && out$file_pages < out$header_pages
  out
}

#' Cheap Check Run on Open and After Every Typing Run or Import
#'
#' The header check always; `PRAGMA quick_check` when the file is at most
#' [QUICK_CHECK_MAX_BYTES].
#'
#' @param path Database file.
#' @return Character vector of problems, empty when none were found.
#' @export
routine_check <- function(path) {
  hc <- header_check(path)
  problems <- if (isTRUE(hc$truncated)) {
    sprintf(
      "The file holds %s pages but its header records %s: a write was cut off.",
      format(hc$file_pages, big.mark = ","), format(hc$header_pages, big.mark = ",")
    )
  }
  if (isTRUE(hc$bytes <= QUICK_CHECK_MAX_BYTES)) {
    con <- tryCatch(open_ro(path), error = function(e) conditionMessage(e))
    qc <- if (is.character(con)) {
      con
    } else {
      on.exit(dbDisconnect(con))
      pragma_lines(con, "PRAGMA quick_check")
    }
    if (length(qc) == 1 && is_busy(qc)) {
      # Not a verdict: the next open or run checks again.
      log_event("DB", "Integrity check skipped, database in use", qc)
      qc <- "ok"
    }
    problems <- c(problems, setdiff(qc, "ok"))
  }
  if (length(problems)) {
    log_event("DB", "Integrity check failed", paste(head(problems, 5), collapse = " / "))
  }
  problems
}

# Which schema objects the integrity messages name: "Tree N" is the root page
# of a b-tree, and index cross-checks name the index outright.
damaged_objects <- function(lines, master) {
  trees <- grep("Tree [0-9]+", lines, value = TRUE)
  roots <- as.integer(sub("^.*?Tree ([0-9]+).*$", "\\1", trees, perl = TRUE))
  named <- sub("^.* index ([^ ]+).*$", "\\1", grep(" index [^ ]+", lines, value = TRUE))
  hit <- master$rootpage %in% roots | master$name %in% named
  master[hit, c("type", "name", "tbl_name"), drop = FALSE]
}

# Isolates per isolate-keyed table, or the error that kept a table unread.
isolate_sets <- function(con) {
  tables <- dbListTables(con)
  read <- function(sql) tryCatch(unique(dbGetQuery(con, sql)[[1]]), error = function(e) e)
  sets <- list(mlst = read("SELECT DISTINCT souche FROM mlst WHERE souche <> 'ref'"))
  for (t in intersect(names(ISOLATE_TABLES), tables)) {
    sets[[t]] <- read(sprintf('SELECT DISTINCT "%s" FROM "%s"', ISOLATE_TABLES[[t]], t))
  }
  sets
}

count_table <- function(sets) {
  data.frame(
    table = names(sets),
    isolates = vapply(sets, function(s) if (inherits(s, "error")) NA_integer_ else length(s), 1L),
    note = vapply(sets, function(s) if (inherits(s, "error")) conditionMessage(s) else "", ""),
    row.names = NULL
  )
}

# Isolates a table describes that `mlst` holds no allele call for.
orphans_of <- function(sets) {
  if (inherits(sets$mlst, "error")) return(character(0))
  others <- Filter(Negate(function(s) inherits(s, "error")), sets[names(sets) != "mlst"])
  sort(setdiff(unique(unlist(others)), sets$mlst))
}

# Copies a table in one scan, reporting whether the scan ran out of readable
# rows before the end. The only way to copy a WITHOUT ROWID table, which has no
# rowid to page by.
scan_copy <- function(src, dst, table) {
  res <- tryCatch(
    dbSendQuery(src, sprintf("SELECT * FROM %s", quote_ident(table))),
    # expected: a damaged table the scan cannot even start on
    error = function(e) NULL
  )
  if (is.null(res)) {
    return(list(lost = NA, partial = TRUE))
  }
  # expected: clearing a result the damage already ended
  on.exit(tryCatch(dbClearResult(res), error = function(e) NULL))
  stopped <- FALSE
  repeat {
    chunk <- tryCatch(
      dbFetch(res, n = 10000),
      # expected: the scan ends where the damage begins
      error = function(e) {
        stopped <<- TRUE
        NULL
      }
    )
    if (is.null(chunk) || !nrow(chunk)) break
    dbAppendTable(dst, table, chunk)
  }
  if (stopped) list(lost = NA, partial = TRUE) else list(lost = 0, partial = FALSE)
}

# Copies every row of `table` that reads cleanly, by rowid range. A range that
# fails is halved until the unreadable rows are isolated, so one bad page costs
# its own rows rather than everything after it.
#
# `without_rowid` tables (the two classical MLST scheme tables) have no rowid to
# page by, so paging reported every one of them as partly lost even when every
# row had been copied (PB-113). They are scanned in one go instead.
copy_rows <- function(src, dst, table, indexes = character(0), without_rowid = FALSE) {
  if (isTRUE(without_rowid)) {
    return(scan_copy(src, dst, table))
  }
  from <- quote_ident(table)
  q <- sprintf("SELECT * FROM %s WHERE rowid BETWEEN ? AND ?", from)
  q_one <- sprintf("SELECT * FROM %s WHERE rowid = ?", from)
  # The table's own edges first; when a damaged edge page hides them, any of
  # its indexes knows the rowids too.
  bounds <- NULL
  for (by in c("", sprintf(" INDEXED BY %s", quote_ident(indexes)))) {
    bounds <- tryCatch(
      dbGetQuery(src, sprintf("SELECT min(rowid) AS lo, max(rowid) AS hi FROM %s%s", from, by)),
      # expected: a damaged edge page; an index is tried next
      error = function(e) NULL
    )
    if (!is.null(bounds)) break
  }
  lost <- 0
  if (is.null(bounds)) {
    # The b-tree's edges are unreadable: keep what a plain scan returns before
    # it hits the damage.
    res <- dbSendQuery(src, sprintf("SELECT * FROM %s", from))
    # expected: clearing a result the damage already ended
    on.exit(tryCatch(dbClearResult(res), error = function(e) NULL))
    repeat {
      # expected: the scan ends where the damage begins
      chunk <- tryCatch(dbFetch(res, n = 10000), error = function(e) NULL)
      if (is.null(chunk) || !nrow(chunk)) break
      dbAppendTable(dst, table, chunk)
    }
    return(list(lost = NA, partial = TRUE))
  }
  if (is.na(bounds$lo)) return(list(lost = 0, partial = FALSE))
  # Windows keep a huge table (a large `sequences`) out of memory as a whole.
  starts <- seq(bounds$lo, bounds$hi, by = 50000)
  pending <- lapply(starts, function(a) c(a, min(a + 49999, bounds$hi)))
  while (length(pending)) {
    r <- pending[[1]]
    pending <- pending[-1]
    # One row by equality: a range ending on the last row before a damaged
    # page fails because the cursor steps onto that page; a lookup does not.
    rows <- tryCatch(
      if (r[1] == r[2]) {
        dbGetQuery(src, q_one, params = list(r[1]))
      } else {
        dbGetQuery(src, q, params = list(r[1], r[2]))
      },
      # expected: an unreadable range is halved below
      error = function(e) NULL
    )
    if (!is.null(rows)) {
      if (nrow(rows)) dbAppendTable(dst, table, rows)
    } else if (r[1] == r[2]) {
      lost <- lost + 1
    } else {
      mid <- floor((r[1] + r[2]) / 2)
      pending <- c(list(c(r[1], mid), c(mid + 1, r[2])), pending)
    }
  }
  list(lost = lost, partial = lost > 0)
}

# Allele rows per isolate as an index on `mlst` remembers them, or NULL when no
# index can be read. Compared with the rows recovered from the table, it names
# the isolates that lost allele calls with a damaged table page.
indexed_counts <- function(con, master) {
  idx <- master$name[
    master$type == "index" & master$tbl_name == "mlst" & grepl("souche", master$sql)
  ]
  for (i in idx) {
    n <- tryCatch(
      dbGetQuery(con, sprintf(
        "SELECT souche, count(*) AS n FROM mlst INDEXED BY %s GROUP BY souche",
        quote_ident(i)
      )),
      # expected: a damaged index; the next one is tried
      error = function(e) NULL
    )
    if (!is.null(n)) return(n)
  }
  NULL
}

# A new database from every row of `src` that reads cleanly, schema included.
rebuild <- function(src, dst_path, master) {
  # Synchronised, because the repaired file replaces the database.
  dst <- dbConnect(SQLite(), dst_path, synchronous = "normal", loadable.extensions = FALSE)
  on.exit(dbDisconnect(dst))
  dbExecute(dst, sprintf("PRAGMA user_version = %d", dbGetQuery(src, "PRAGMA user_version")[[1]]))
  user <- master[!grepl("^sqlite_", master$name) & !is.na(master$sql), ]
  tables <- user$name[user$type == "table"]
  for (sql in user$sql[user$type == "table"]) dbExecute(dst, sql)
  dbExecute(dst, "BEGIN")
  lost <- list()
  for (t in tables) {
    r <- copy_rows(
      src, dst, t,
      user$name[user$type == "index" & user$tbl_name == t],
      without_rowid = grepl("without\\s+rowid", user$sql[user$name == t][1], ignore.case = TRUE)
    )
    if (isTRUE(r$partial)) lost[[t]] <- r$lost
  }
  if ("sqlite_sequence" %in% master$name) {
    seq <- tryCatch(
      dbGetQuery(src, "SELECT name, seq FROM sqlite_sequence"),
      error = or_log("Repair: reading the row counters")
    )
    if (!is.null(seq) && nrow(seq)) {
      # SQLite writes this table itself as the AUTOINCREMENT tables are filled,
      # so appending the originals on top of that doubled every row (PB-113).
      dbExecute(dst, "DELETE FROM sqlite_sequence")
      dbAppendTable(dst, "sqlite_sequence", seq)
    }
  }
  dbExecute(dst, "COMMIT")
  # Indexes only. The app's own triggers (app/logic/pymlst.R keeps the allele
  # hashes in step with one) are restored by the hash maintenance that runs
  # whenever a database is opened, so they do not need recreating here.
  for (sql in user$sql[user$type == "index"]) {
    tryCatch(dbExecute(dst, sql), error = function(e) {
      log_event("DB", "Repair: could not recreate an index", conditionMessage(e))
    })
  }
  lost
}

# Drops what the repaired file holds about isolates that must be retyped:
# their remaining allele rows and every row of the isolate-keyed tables.
drop_isolates <- function(con, isolates) {
  if (!length(isolates)) return(invisible())
  tables <- dbListTables(con)
  for (t in c("mlst", intersect(names(ISOLATE_TABLES), tables))) {
    col <- if (t == "mlst") "souche" else ISOLATE_TABLES[[t]]
    dbExecute(con, sprintf('DELETE FROM "%s" WHERE "%s" = ?', t, col), params = list(isolates))
  }
}

# Builds the repaired file at work_path(): a copy (REINDEXed when only indexes
# are damaged) or a rebuild from the readable rows. Returns what diagnose()
# reports about it.
build_candidate <- function(con, master, d) {
  cand <- work_path(d$path)
  unlink(cand)
  retype <- d$orphans
  lost <- list()
  if (d$kind == "table") {
    lost <- rebuild(con, cand, master)
  } else if (!file.copy(d$path, cand, overwrite = TRUE)) {
    stop("could not copy the database to ", cand)
  }
  cc <- dbConnect(SQLite(), cand, loadable.extensions = FALSE)
  on.exit(dbDisconnect(cc))
  if (d$kind == "index") dbExecute(cc, "REINDEX")
  if (d$kind == "table") {
    # Isolates whose allele rows the index still remembers but the table lost.
    idx <- indexed_counts(con, master)
    if (!is.null(idx)) {
      got <- dbGetQuery(cc, "SELECT souche, count(*) AS n FROM mlst GROUP BY souche")
      both <- merge(idx, got, by = "souche", all.x = TRUE, suffixes = c("_index", "_table"))
      retype <- c(retype, both$souche[is.na(both$n_table) | both$n_table != both$n_index])
    }
  }
  if ("sequences" %in% dbListTables(cc)) {
    retype <- c(retype, dbGetQuery(
      cc,
      "SELECT DISTINCT souche FROM mlst WHERE seqid NOT IN (SELECT id FROM sequences)"
    )[[1]])
  }
  retype <- c(retype, orphans_of(isolate_sets(cc)))
  # The reference alleles are the scheme itself, never an isolate to retype.
  retype <- sort(unique(setdiff(retype, "ref")))
  drop_isolates(cc, retype)
  after <- isolate_sets(cc)
  list(
    lost = lost,
    retype = retype,
    after = count_table(after),
    after_check = pragma_lines(cc, "PRAGMA integrity_check"),
    left = orphans_of(after)
  )
}

work_path <- function(db_path) {
  file.path(dirname(db_path), paste0(".", basename(db_path), ".repair"))
}

#' Diagnose a Database and Build Its Repaired Candidate
#'
#' Reads the database read-only: full `integrity_check`, `foreign_key_check`,
#' the header against the file size and the isolate set of every isolate-keyed
#' table. When anything is wrong it also builds the repaired file next to the
#' original (`.<name>.repair`), so the result can report the exact outcome
#' before the user agrees to it: `REINDEX` on a copy when only indexes are
#' damaged, otherwise a rebuild from every row that reads cleanly. Isolates
#' that lost allele rows, reference alleles missing from `sequences`, or have
#' records but no allele calls are dropped from the candidate and listed for
#' retyping.
#'
#' Slow on a large database (the full check reads and cross-checks every page).
#'
#' @param db_path Database file.
#' @param progress Function called with a short stage description.
#' @return A list describing the findings; see [format_report()].
#' @export
diagnose <- function(db_path, progress = function(stage) NULL) {
  log_event("DB", "Integrity diagnosis started", db_path)
  d <- list(
    path = db_path, at = Sys.time(), header = header_check(db_path),
    journal = file.exists(paste0(db_path, c("-journal", "-wal"))),
    integrity = character(0), foreign_keys = 0L, objects = NULL,
    kind = "ok", counts = NULL, orphans = character(0), runs = NULL,
    candidate = NULL, after = NULL, retype = character(0), lost = list(),
    error = NULL
  )
  busy <- function(msg) {
    log_event("DB", "Integrity diagnosis could not run, database in use", msg)
    d$kind <- "busy"
    d$error <- msg
    d
  }
  con <- tryCatch(open_ro(db_path), error = function(e) e)
  if (inherits(con, "error")) {
    if (is_busy(conditionMessage(con))) return(busy(conditionMessage(con)))
    d$error <- conditionMessage(con)
    d$kind <- "unreadable"
    return(d)
  }
  on.exit(dbDisconnect(con), add = TRUE)
  master <- tryCatch(
    dbGetQuery(con, "SELECT type, name, tbl_name, rootpage, sql FROM sqlite_master"),
    error = function(e) e
  )
  if (inherits(master, "error")) {
    if (is_busy(conditionMessage(master))) return(busy(conditionMessage(master)))
    d$error <- paste("The schema itself cannot be read:", conditionMessage(master))
    d$kind <- "unreadable"
    return(d)
  }

  progress("Running the full integrity check ...")
  d$integrity <- pragma_lines(con, "PRAGMA integrity_check")
  if (length(d$integrity) == 1 && is_busy(d$integrity)) return(busy(d$integrity))
  fk <- tryCatch(
    dbGetQuery(con, "PRAGMA foreign_key_check"),
    error = or_log("Checking foreign keys")
  )
  d$foreign_keys <- if (is.null(fk)) NA_integer_ else nrow(fk)
  damaged <- !identical(d$integrity, "ok") || isTRUE(d$header$truncated)
  d$objects <- damaged_objects(d$integrity, master)
  if (damaged) {
    # A page two b-trees both claim, or one no tree or freelist accounts for,
    # is not confined to the index that happens to report it.
    shared <- any(grepl(
      "2nd reference to page|never used|freelist",
      d$integrity,
      ignore.case = TRUE
    ))
    index_only <- nrow(d$objects) && all(d$objects$type == "index") && !shared
    d$kind <- if (index_only) "index" else "table"
  }

  progress("Counting isolates per table ...")
  sets <- isolate_sets(con)
  d$counts <- count_table(sets)
  d$orphans <- orphans_of(sets)
  if ("typing_provenance" %in% dbListTables(con)) {
    d$runs <- tryCatch(
      dbGetQuery(con, "SELECT isolate, run_id, typed_at FROM typing_provenance"),
      error = or_log("Reading the typing runs")
    )
  }
  if (!damaged && !length(d$orphans)) {
    log_event("DB", "Integrity diagnosis: no problems found", db_path)
    return(d)
  }
  if (!damaged) d$kind <- "orphans"

  progress("Building the repaired database ...")
  attempt <- function(d) {
    built <- tryCatch(build_candidate(con, master, d), error = function(e) {
      list(error = paste("Building the repaired database failed:", conditionMessage(e)))
    })
    d[names(built)] <- built
    d$ok <- is.null(built$error) && identical(built$after_check, "ok") && !length(built$left)
    d
  }
  d <- attempt(d)
  # Index damage that is not what it looks like: a page the index shares with
  # a table makes REINDEX itself fail. A rebuild reads around it.
  if (!d$ok && d$kind == "index") {
    log_event("DB", "REINDEX did not repair the database, rebuilding instead", d$error)
    d$kind <- "table"
    d$error <- NULL
    progress("Rebuilding the database from its readable rows ...")
    d <- attempt(d)
  }
  ok <- d$ok
  if (ok) {
    d$candidate <- work_path(db_path)
    d$fingerprint <- file.info(db_path)[c("size", "mtime")]
  } else {
    if (is.null(d$error)) {
      d$error <- "The database could not be repaired."
    }
    unlink(work_path(db_path))
  }
  log_event("DB", "Integrity diagnosis finished", sprintf(
    "%s: %s damage, %d isolate(s) to retype, repair %s",
    db_path, d$kind, length(d$retype), if (isTRUE(ok)) "ready" else "not possible"
  ))
  d
}

#' Run [diagnose()] in a Background R Process
#'
#' The full check takes minutes on a large database, and a running SQLite
#' statement cannot be interrupted from R. In its own process it can be: kill
#' it, then [cancel_diagnosis()] removes the half-built candidate. The process
#' reports its current stage to `job$stage` and logs to the session log.
#'
#' @param db_path Database file.
#' @return A job list: `proc` (a processx process), `path`, `stage`, `result`
#'   and `stderr` files and `started`.
#' @export
start_diagnosis <- function(db_path) {
  job <- list(
    path = db_path,
    stage = tempfile("integrity_stage_"),
    result = tempfile("integrity_result_", fileext = ".rds"),
    stderr = tempfile("integrity_err_", fileext = ".log"),
    started = Sys.time()
  )
  code <- sprintf(
    paste(
      "setwd(%s); options(box.path = %s);",
      "box::use(app/logic/logging, app/logic/db_integrity);",
      "logging$use_session_log(%s);",
      "d <- db_integrity$diagnose(%s, progress = function(s) writeLines(s, %s));",
      "saveRDS(d, %s)"
    ),
    deparse(getwd()), deparse(getOption("box.path", getwd())),
    deparse(session_log_file()), deparse(db_path), deparse(job$stage), deparse(job$result)
  )
  rscript <- file.path(
    R.home("bin"),
    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  )
  job$proc <- processx::process$new(
    rscript, c("-e", code),
    stdout = NULL, stderr = job$stderr, cleanup_tree = TRUE
  )
  job
}

#' The Stage a Background Diagnosis Reports, or NULL Before the First
#'
#' @param job From [start_diagnosis()].
#' @export
diagnosis_stage <- function(job) {
  if (!file.exists(job$stage)) return(NULL)
  # expected: the check may be writing it; the next poll reads it
  s <- tryCatch(readLines(job$stage, warn = FALSE), error = function(e) character(0))
  if (length(s)) s[[1]] else NULL
}

#' Collect a Finished Background Diagnosis
#'
#' @param job From [start_diagnosis()], no longer alive.
#' @return The result of [diagnose()]; when the process failed, a result of
#'   kind `"unreadable"` carrying its error output.
#' @export
diagnosis_result <- function(job) {
  on.exit(unlink(c(job$stage, job$result, job$stderr)))
  d <- tryCatch(readRDS(job$result), error = or_log("Reading the result of the integrity check"))
  if (is.null(d)) {
    err <- tryCatch(
      readLines(job$stderr, warn = FALSE),
      error = or_log("Reading the errors of the integrity check", character(0))
    )
    err <- err[!grepl(" \\| DB \\| ", err)]
    d <- list(
      path = job$path, at = Sys.time(), kind = "unreadable", header = header_check(job$path),
      error = paste(c("The check stopped unexpectedly.", utils::tail(err, 5)), collapse = " ")
    )
  }
  d
}

#' Stop a Background Diagnosis and Remove What It Left
#'
#' @param job From [start_diagnosis()].
#' @export
cancel_diagnosis <- function(job) {
  # expected: the process may have ended by itself
  tryCatch(job$proc$kill_tree(), error = function(e) NULL)
  unlink(c(job$stage, job$result, job$stderr, work_path(job$path)))
  log_event("DB", "Integrity diagnosis cancelled", job$path)
  invisible()
}

#' Swap the Repaired Database In
#'
#' Renames the damaged file (and any journal beside it, which SQLite would
#' otherwise replay onto the new file) to `<name>.corrupt-<date-time>`, then
#' moves the candidate built by [diagnose()] into its place. Refuses when the
#' original changed since the diagnosis.
#'
#' @param d The result of [diagnose()] with a `candidate`.
#' @return The path the damaged file was kept at.
#' @export
apply_repair <- function(d) {
  stopifnot(!is.null(d$candidate), file.exists(d$candidate))
  now <- file.info(d$path)[c("size", "mtime")]
  if (!isTRUE(all.equal(now, d$fingerprint, check.attributes = FALSE))) {
    stop("The database changed since it was diagnosed. Run the diagnosis again.", call. = FALSE)
  }
  kept <- paste0(d$path, ".corrupt-", format(Sys.time(), "%Y%m%d-%H%M%S"))
  if (!file.rename(d$path, kept)) {
    stop("The damaged file could not be renamed; is it open in another program?", call. = FALSE)
  }
  # The journal goes with the file it belongs to: left behind, SQLite would
  # replay it onto the repaired one.
  for (suffix in c("-journal", "-wal", "-shm")) {
    j <- paste0(d$path, suffix)
    if (file.exists(j) && !file.rename(j, paste0(kept, suffix))) {
      file.rename(kept, d$path)
      stop("The damaged file's journal could not be moved; nothing was changed.", call. = FALSE)
    }
  }
  if (!file.rename(d$candidate, d$path)) {
    file.rename(kept, d$path)
    stop("The repaired file could not be moved into place; nothing was changed.", call. = FALSE)
  }
  log_event("DB", "Database repaired", sprintf(
    "damaged file kept as %s; %d isolate(s) to retype",
    kept, length(d$retype)
  ))
  kept
}

#' Discard a Candidate Built by [diagnose()] Without Applying It
#'
#' @param d The result of [diagnose()].
#' @export
discard_candidate <- function(d) {
  if (!is.null(d$candidate)) unlink(d$candidate)
  invisible()
}

#' The Diagnosis as Plain Text, for a Bug Report
#'
#' @param d The result of [diagnose()].
#' @return Character vector of lines.
#' @export
format_report <- function(d) {
  tbl <- function(x) {
    if (is.null(x)) {
      return("  (not read)")
    }
    paste0("  ", capture.output(print(x, row.names = FALSE)))
  }
  hc <- d$header
  runs <- if (length(d$retype) && !is.null(d$runs)) d$runs[d$runs$isolate %in% d$retype, ] else NULL
  logs <- list.files(logdir, "^typing_.*\\.log$", full.names = TRUE)
  last_log <- if (length(logs)) logs[which.max(file.mtime(logs))] else "(none)"
  c(
    "PhyloTrace database integrity report",
    paste("Database :", d$path),
    paste("Checked  :", format(d$at, "%Y-%m-%d %H:%M:%S")),
    paste("Verdict  :", verdict(d)),
    if (!is.null(d$error)) paste("Error    :", d$error),
    "",
    "File",
    sprintf(
      "  size %s bytes, page size %s, header pages %s (%s), file pages %s",
      format(hc$bytes, big.mark = ","), hc$page_size, format(hc$header_pages, big.mark = ","),
      if (hc$valid) "valid" else "not current", format(hc$file_pages, big.mark = ",")
    ),
    if (isTRUE(hc$truncated)) "  The file is shorter than its header says: a write was cut off.",
    if (any(d$journal)) "  A journal file lies beside the database: a write did not finish.",
    "",
    "Damaged tables and indexes",
    if (!is.null(d$objects) && nrow(d$objects)) tbl(d$objects) else "  none named",
    sprintf("Foreign key violations: %s", d$foreign_keys),
    "",
    "integrity_check (first 20 lines)",
    paste0("  ", head(d$integrity, 20)),
    "",
    "Isolates per table",
    tbl(d$counts),
    if (!is.null(d$after)) c("", "Isolates per table after repair", tbl(d$after)),
    "",
    sprintf("Isolates to retype (%d)", length(d$retype)),
    if (length(d$retype)) paste0("  ", d$retype) else "  none",
    if (!is.null(runs) && nrow(runs)) c("", "Typing runs that last touched them", tbl(runs)),
    "",
    paste("Latest typing log:", last_log)
  )
}

#' One Sentence Saying What Is Wrong
#'
#' @param d The result of [diagnose()].
#' @export
verdict <- function(d) {
  switch(d$kind,
    ok = "No damage found.",
    index = "The database is damaged but can be repaired without data loss.",
    table = "The database is damaged. The repair keeps all readable data.",
    orphans = "The file is intact, but some isolates have no allele calls.",
    unreadable = "The database cannot be read.",
    busy = "The database is in use by another process. Please try again later."
  )
}
