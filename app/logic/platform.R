# app/logic/platform.R
#
# How the app starts and stops pyMLST and the typing script.
#
# A build that runs them another way adds the file app/logic/desktop_tools.R;
# each function in it replaces the default of the same name below.
# The desktop app does this, so it can run the same modules without editing
# them. Keep build-specific code out of this file.
#
# app/logic/pymlst.R imports this module, so neither this file nor
# desktop_tools.R may import that one.

desktop <- if (file.exists(box::file("desktop_tools.R"))) {
  box::use(app / logic / desktop_tools, )
  desktop_tools
}

hook <- function(name, default) {
  if (is.null(desktop)) {
    return(default)
  }
  get0(name, desktop, ifnotfound = default, inherits = FALSE)
}

#' Command That Runs One pyMLST Command
#'
#' @param tool Character string. `"wgMLST"` or `"claMLST"`.
#' @param args Character vector. The command and its options.
#' @param env Character string. Conda environment holding pyMLST.
#' @return List of arguments for `processx::process$new()`.
#' @export
pymlst_command <- hook("pymlst_command", function(tool, args, env) {
  conda <- Sys.getenv("CONDA_EXE")
  list(
    command = if (nzchar(conda)) conda else "conda",
    args = c("run", "--no-capture-output", "-n", env, tool, args)
  )
})

#' Command That Starts a Typing Run
#'
#' @param args Character vector. Options of `loop-pymlst.sh`, ending in `--`
#'   and the genome files.
#' @param genome_files Character vector. Those genome files.
#' @param log_file Character string. Log the run appends to.
#' @param script_path Character string. Path to `loop-pymlst.sh`.
#' @param wd Character string. Working directory.
#' @param bash Character string. The bash to run.
#' @param staging What [new_staging()] returned, or `NULL`.
#' @return List of arguments for `processx::process$new()`.
#' @export
typing_command <- hook(
  "typing_command",
  function(args, genome_files, log_file, script_path, wd, bash, staging = NULL) {
    # processx has no append mode for `stdout` (a plain path is opened truncated,
    # and it silently fails to start the process at all if given a `>>` prefix -
    # that syntax is shell redirection, not something processx's C exec layer
    # understands). So the append the caller relies on - preserving a note
    # already written into a fresh log_file before launching - is done by bash
    # itself: `exec` replaces the wrapper shell with the real script in place
    # (so cleanup_tree still tracks a single process), while "$0" "$@" hand the
    # script path and every typing arg through untouched, exactly like passing
    # them as a plain argv vector would.
    list(
      command = bash,
      args = c(
        "-c",
        paste("exec \"$0\" \"$@\" >>", shQuote(log_file), "2>&1"),
        normalizePath(script_path, mustWork = TRUE),
        args
      ),
      wd = wd
    )
  }
)

#' Stop a Running Tool Process
#'
#' @param proc A `processx::process`, or `NULL`.
#' @return Invisible `NULL`.
#' @export
kill_tools <- hook("kill_tools", function(proc) {
  if (!is.null(proc)) {
    # expected: the process may have ended by itself
    tryCatch(proc$kill_tree(), error = function(e) NULL)
  }
  invisible(NULL)
})

#' Strains Handed Over by the Typing Run
#'
#' @description By default pyMLST writes the database itself and these do
#'   nothing. A build in which it cannot has every typed strain handed over in
#'   a folder instead: `new_staging()` holds that folder for a session,
#'   `open_staging()` creates it for a run, `merge_staged()` adds the strains
#'   waiting in it to the database and `close_staging()` deletes it.
#'
#' @param staging What `new_staging()` returned.
#' @param db_path Character string. The database.
#' @param strains Character vector. Strains pyMLST has finished saving.
#' @param retry Logical. `TRUE` for the closing sweep of a run.
#' @param log Function of a title and a detail, for failures.
#' @return `new_staging()`: what the others take. The others: invisible `NULL`.
#' @export
new_staging <- hook("new_staging", function() NULL)

#' @rdname new_staging
#' @export
open_staging <- hook("open_staging", function(staging) invisible(NULL))

#' @rdname new_staging
#' @export
merge_staged <- hook(
  "merge_staged",
  function(staging, db_path, strains, retry, log) invisible(NULL)
)

#' @rdname new_staging
#' @export
close_staging <- hook("close_staging", function(staging) invisible(NULL))
