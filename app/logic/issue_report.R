# app/logic/issue_report.R
#
# Error and inquiry reports: bundles the user's message, an optional screenshot
# and the recent logs into one zip, and uploads it to the Liora report endpoint
# in the background. Every report waits in an outbox until its upload succeeds,
# so one that cannot be sent now is retried at the next start, never lost.

box::use(
  base64enc[base64decode],
  curl[
    curl_fetch_multi, form_file, handle_setform, handle_setopt, multi_run,
    new_handle, new_pool
  ],
  jsonlite[write_json],
  later[later],
  utils[tail],
  zip[zip],
)
box::use(
  app / logic / app_meta[APP_VERSION],
  app / logic / logging[log_event, logdir, session_log_file, or_log],
  app / logic / urls[REPORT_ENDPOINT, proxy_for],
)

#' Report endpoint, overridable for testing via `PHYLOTRACE_REPORT_URL`.
#' @export
endpoint <- function() {
  # Receiver: ~/phylotrace-report-server (reports.liora-bioinformatics.com)
  Sys.getenv("PHYLOTRACE_REPORT_URL", REPORT_ENDPOINT)
}

#' Folder of reports waiting to be uploaded.
#' @export
outbox <- function(dir = logdir) file.path(dir, "reports")

# A folder path, up to and including its last separator: from a drive, a
# network share, the home folder or the root, but not inside a URL. Names may
# hold spaces, so text between two paths on one line can go with them.
.FOLDER_RE <- paste0(
  "(?<![A-Za-z0-9])[A-Za-z]:[\\\\/]+(?:[^\\\\/:*?\"<>|]+[\\\\/]+)*",
  "|(?<![:A-Za-z0-9\\\\/])(?:~?[\\\\/]{1,4}|~)(?=[^\\s\\\\/])(?:[^\\\\/:*?\"<>|]+[\\\\/]+)+"
)

# Text without the folders it names, home folders (which carry the user's
# name) or genome file names, and with every isolate in `isolates` numbered.
redact <- function(x, isolates = character(0)) {
  x <- iconv(x, "UTF-8", "UTF-8", sub = "?")
  home <- path.expand("~")
  for (h in c(home, chartr("/", "\\", home), chartr("\\", "/", home))) {
    if (nchar(h) > 1L) x <- gsub(h, "~", x, fixed = TRUE)
  }
  x <- gsub("file://", "", x, fixed = TRUE)
  x <- gsub(
    "(?i)[\\\\/]+(Users|home)[\\\\/]+[^\\\\/:*?\"<>|]+(?=[\\\\/]|$)",
    "/~", x, perl = TRUE
  )
  # The mark a folder leaves shows where a file name with spaces begins.
  x <- gsub(.FOLDER_RE, "\003", x, perl = TRUE)
  x <- gsub(
    "(?i)(?:\003[^\003|'\"]*?|[^\\s|'\"\003]+)[.](fasta|fna|fa)\\b", "genome.\\1", x,
    perl = TRUE
  )
  x <- gsub("\003", "", x, fixed = TRUE)
  # Longest first, so that no name is cut short by one it starts with. The
  # control characters keep a number put in from being taken for a name.
  isolates <- isolates[order(-nchar(isolates))]
  for (i in seq_along(isolates)) {
    hit <- grepl(isolates[i], x, fixed = TRUE)
    if (any(hit)) {
      x[hit] <- gsub(
        paste0(
          "(?<![A-Za-z0-9\001])",
          gsub("([[:punct:]])", "\\\\\\1", isolates[i]),
          "(?![A-Za-z0-9])"
        ),
        paste0("\001", i, "\002"), x[hit],
        perl = TRUE
      )
    }
  }
  gsub("\001([0-9]+)\002", "isolate \\1", x)
}

# Isolates named in typing logs; loop-pymlst.sh prints one such line each.
logged_isolates <- function(lines) {
  mark <- "^Processing Strain: "
  lines <- iconv(lines, "UTF-8", "UTF-8", sub = "?")
  names <- unique(trimws(sub(mark, "", lines[grepl(mark, lines)])))
  # A bare small number names nobody, and masking it would garble every time.
  names[nzchar(names) & !grepl("^[0-9]{1,3}$", names)]
}

# Active session log, console log and newest typing log - whichever exist.
report_logs <- function(dir) {
  typing <- list.files(dir, "^typing_.*\\.log$", full.names = TRUE)
  typing <- typing[which.max(file.mtime(typing))]
  logs <- unique(c(session_log_file(), file.path(dir, "last_session.log"), typing))
  logs[file.exists(logs)]
}

#' Build a Report Zip
#'
#' Never raises: a failure is logged and reported as `NULL`, so it cannot end
#' the Shiny session.
#'
#' @param kind `"error"` or `"inquiry"`.
#' @param message Error text the report was raised from (may be empty).
#' @param comment The user's description.
#' @param email Optional reply address.
#' @param screenshot `data:image/jpeg;base64,...` URL, or NULL.
#' @param include_logs Whether to attach the recent logs.
#' @param dir Log directory to collect from; the zip goes in its [outbox()].
#' @return Path of the zip in the outbox, or `NULL` if it could not be built.
#' @export
build_report <- function(kind, message = "", comment = "", email = "",
                         screenshot = NULL, include_logs = TRUE, dir = logdir) {
  stage <- tempfile("phylotrace_report_")
  on.exit(unlink(stage, recursive = TRUE))
  tryCatch(
    {
      dir.create(file.path(stage, "logs"), recursive = TRUE)

      logs <- lapply(report_logs(dir), function(f) {
        list(name = basename(f), lines = readLines(f, warn = FALSE))
      })
      isolates <- unique(unlist(lapply(logs, function(l) logged_isolates(l$lines))))

      write_json(
        list(
          kind = kind,
          message = redact(paste(message, collapse = "\n"), isolates),
          comment = comment,
          email = email,
          app_version = APP_VERSION,
          r_version = R.version.string,
          os = paste(Sys.info()[c("sysname", "release")], collapse = " "),
          time = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
        ),
        file.path(stage, "report.json"),
        auto_unbox = TRUE,
        pretty = TRUE
      )

      if (length(screenshot) == 1 && nzchar(screenshot)) {
        writeBin(
          base64decode(sub("^data:image/[a-z]+;base64,", "", screenshot)),
          file.path(stage, "screenshot.jpg")
        )
      }

      if (include_logs) {
        for (log in logs) {
          writeLines(
            redact(tail(log$lines, 2000L), isolates),
            file.path(stage, "logs", log$name)
          )
        }
      }

      dir.create(outbox(dir), showWarnings = FALSE, recursive = TRUE)
      out <- file.path(
        outbox(dir),
        # A random tail: two reports in the same second must not overwrite each other.
        paste0(
          format(Sys.time(), paste0("phylotrace_", kind, "_%Y%m%d_%H%M%S_")),
          basename(tempfile("")), ".zip"
        )
      )
      zip(out, list.files(stage), root = stage, recurse = TRUE)
      out
    },
    error = function(e) {
      log_event("APP", "Issue report could not be created", conditionMessage(e))
      NULL
    }
  )
}

#' How an Upload Ended, from the HTTP Status
#'
#' `"sent"` on 2xx; `"rejected"` on a 4xx the server would give again, so
#' retrying cannot help; `"retry"` otherwise (offline, 408, 429, 5xx, or a 3xx:
#' redirects are not followed, as a proxy or network login page redirecting to
#' a 200 page would otherwise count as delivered).
#'
#' @param status Integer HTTP status, or `NA` when no answer came.
#' @return `"sent"`, `"rejected"` or `"retry"`.
#' @export
upload_outcome <- function(status) {
  if (is.na(status)) return("retry")
  if (status >= 200 && status < 300) return("sent")
  if (status >= 400 && status < 500 && !status %in% c(408, 429)) return("rejected")
  "retry"
}

#' Upload a Report in the Background
#'
#' Returns at once; the upload runs on the `later` event loop. Never raises and
#' never notifies the user: on success the zip leaves the outbox; one the server
#' refuses for good is renamed to `*.zip.rejected` beside it, kept but no longer
#' retried, so it cannot hold up the reports queued after it; on any other
#' failure it stays there for [flush_outbox()] at the next start.
#'
#' @param path Zip from [build_report()].
#' @param done Called once with `TRUE` (left the outbox: sent or rejected) or
#'   `FALSE` (kept for retry).
#' @export
upload_report <- function(path, done = function(sent) NULL) {
  finished <- FALSE
  finish <- function(outcome) {
    if (finished) return()
    finished <<- TRUE
    if (outcome == "sent") unlink(path)
    if (outcome == "rejected") file.rename(path, paste0(path, ".rejected"))
    log_event(
      "APP",
      switch(outcome,
        sent = "Issue report sent",
        rejected = "Issue report rejected by the server, kept but not retried",
        "Issue report kept for retry"
      ),
      basename(path)
    )
    tryCatch(done(outcome != "retry"), error = or_log("Reporting the outcome of an issue report"))
  }
  tryCatch(
    {
      pool <- new_pool()
      h <- new_handle()
      handle_setopt(h, connecttimeout = 10L, timeout = 60L, followlocation = FALSE)
      proxy <- proxy_for(endpoint())
      if (!is.null(proxy)) handle_setopt(h, proxy = proxy)
      handle_setform(
        h,
        kind = sub("^phylotrace_([a-z]+)_.*", "\\1", basename(path)),
        file = form_file(path, "application/zip")
      )
      curl_fetch_multi(
        endpoint(),
        handle = h,
        pool = pool,
        done = function(res) finish(upload_outcome(res$status_code)),
        fail = function(msg) finish("retry")
      )
      # Errors inside a later() callback would reach Shiny's event loop.
      pump <- function() {
        tryCatch(
          if (multi_run(timeout = 0, pool = pool)$pending > 0) later(pump, 0.2),
          error = function(e) finish("retry")
        )
      }
      pump()
    },
    error = function(e) finish("retry")
  )
  invisible(NULL)
}

# Whether a flush is under way, and whether another was asked for meanwhile.
# Process-wide: every session flushes the same outbox, and two flushes at once
# would send a report twice.
.flush <- new.env(parent = emptyenv())
.flush$busy <- FALSE
.flush$again <- FALSE

#' Send the Reports in the Outbox
#'
#' Uploads queued reports one after another in the background, stopping at the
#' first failure so an unreachable server is not hammered. Asked while a flush
#' is under way, it runs once more after that one, so a report queued meanwhile
#' is not left behind.
#'
#' @param dir Log directory whose [outbox()] to flush.
#' @return Invisibly, the number of reports queued (0 when deferred).
#' @export
flush_outbox <- function(dir = logdir) {
  if (.flush$busy) {
    .flush$again <- TRUE
    return(invisible(0L))
  }
  .flush$busy <- TRUE
  files <- list.files(outbox(dir), "^phylotrace_.*\\.zip$", full.names = TRUE)
  end <- function() {
    .flush$busy <- FALSE
    if (.flush$again) {
      .flush$again <- FALSE
      flush_outbox(dir)
    }
  }
  step <- function(i) {
    if (i > length(files)) return(end())
    upload_report(files[i], function(sent) if (sent) step(i + 1) else end())
  }
  step(1)
  invisible(length(files))
}
