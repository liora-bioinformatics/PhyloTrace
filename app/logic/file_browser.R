# app/logic/file_browser.R
#
# Filesystem queries behind the app's own file dialog: quick-access places,
# directory listings and file-name checks that hold on Linux, macOS, native
# Windows and Windows through WSL (where Windows drives appear under /mnt).

box::use(
  fs[dir_ls, file_info, path_home],
  processx[process],
  rlang[`%||%`],
)
box::use(
  app / logic / logging[or_log],
)

# Entries listed at most per folder; a larger folder is cut off with a notice.
MAX_ENTRIES <- 5000L

# Folders up to this many entries also show sizes and dates (one stat() each).
STAT_LIMIT <- 1000L

# Names Windows reserves for devices, refused as file names on every platform so
# a database created on Linux can still be copied to Windows.
RESERVED_NAMES <- c(
  "CON", "PRN", "AUX", "NUL",
  paste0("COM", 1:9),
  paste0("LPT", 1:9)
)

#' Is the App Running on Windows?
#'
#' @return Logical scalar.
#' @export
on_windows <- function() {
  identical(.Platform$OS.type, "windows")
}

#' Is the App Running Inside WSL?
#'
#' @return Logical scalar.
#' @export
on_wsl <- function() {
  if (nzchar(Sys.getenv("WSL_DISTRO_NAME"))) {
    return(TRUE)
  }
  version <- tryCatch(
    readLines("/proc/version", n = 1L, warn = FALSE),
    # expected: only Linux has /proc
    error = function(e) ""
  )
  length(version) == 1L && grepl("microsoft", version, ignore.case = TRUE)
}

#' Root Folder of the File Dialogs
#'
#' @description On a shared Shiny server the file dialogs should not browse
#'   the whole machine. Setting the environment variable
#'   `PHYLOTRACE_FILE_ROOT` (or the R option `phylotrace.file_root`) to an
#'   existing folder confines every dialog to it. Unset, nothing is confined.
#'
#' @return The root folder with forward slashes, or `NA` when not confined.
#' @export
file_root <- function() {
  root <- getOption("phylotrace.file_root", Sys.getenv("PHYLOTRACE_FILE_ROOT"))
  if (!is.character(root) || length(root) != 1L || !nzchar(root) || !dir.exists(root)) {
    return(NA_character_)
  }
  normalizePath(root, winslash = "/", mustWork = TRUE)
}

#' Is a Path Inside the Root Folder?
#'
#' @param path Character absolute paths.
#'
#' @return Logical vector; always `TRUE` when the dialogs are not confined.
#' @export
within_root <- function(path) {
  root <- file_root()
  if (is.na(root)) {
    return(rep(TRUE, length(path)))
  }
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  path == root | startsWith(path, paste0(sub("/$", "", root), "/"))
}

#' Home Directory
#'
#' @return Character path with forward slashes: the root folder when the
#'   dialogs are confined, else the user's home folder.
#' @export
home_dir <- function() {
  root <- file_root()
  if (!is.na(root)) root else as.character(path_home())
}

#' Windows Drive Letters, Probed in the Background
#'
#' @description `dir.exists("Z:/")` on a mapped network drive that is
#'   disconnected waits for the network to time out - seconds - and R, which
#'   serves the whole app, would freeze meanwhile. So the letters are probed by
#'   a separate R process: [refresh_drives()] starts a probe, [drives_pending()]
#'   collects it when it has finished, and [known_drives()] gives the letters
#'   the last finished probe found (the system drive until there is one).
#' @name windows_drives
NULL

drive_probe <- new.env()

#' @rdname windows_drives
#' @return `refresh_drives()`: invisible `NULL`; a no-op off Windows or while a
#'   probe runs.
#' @export
refresh_drives <- function() {
  if (!on_windows() || !is.null(drive_probe$proc)) {
    return(invisible())
  }
  drive_probe$proc <- tryCatch(
    process$new(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", "-e", "cat(LETTERS[dir.exists(paste0(LETTERS, ':/'))])"),
      stdout = "|",
      stderr = NULL,
      cleanup = TRUE,
      windows_hide_window = TRUE
    ),
    error = or_log("Looking for drives")
  )
  invisible()
}

#' @rdname windows_drives
#' @return `drives_pending()`: `TRUE` while a probe is still running.
#' @export
drives_pending <- function() {
  p <- drive_probe$proc
  if (is.null(p)) {
    return(FALSE)
  }
  if (p$is_alive()) {
    return(TRUE)
  }
  out <- tryCatch(p$read_all_output(), error = or_log("Looking for drives", ""))
  if (identical(p$get_exit_status(), 0L)) {
    drive_probe$found <- paste0(regmatches(out, gregexpr("[A-Z]", out))[[1]], ":/")
  }
  drive_probe$proc <- NULL
  FALSE
}

#' @rdname windows_drives
#' @return `known_drives()`: character drive roots such as `"C:/"`.
#' @export
known_drives <- function() {
  drives_pending()
  drive_probe$found %||% paste0(Sys.getenv("SystemDrive", "C:"), "/")
}

#' Quick-Access Places
#'
#' @description The places a file dialog offers next to the folder listing: the
#'   home folder and its usual subfolders, then the roots of the file system -
#'   drive letters on Windows, the Windows drives WSL mounts under `/mnt`, and
#'   `/` plus removable-media mount points elsewhere.
#'
#' @return Data frame with `label`, `path` and `icon`, existing folders only.
#' @export
places <- function() {
  home <- home_dir()
  if (!is.na(file_root())) {
    return(data.frame(label = "Files", path = home, icon = "folder-open"))
  }
  rows <- data.frame(
    label = c("Home", "Desktop", "Documents", "Downloads"),
    path = c(home, file.path(home, c("Desktop", "Documents", "Downloads"))),
    icon = c("house", "desktop", "file-lines", "download"),
    stringsAsFactors = FALSE
  )
  # Only these are checked here: the groups below hold existing folders already,
  # and checking a drive again would freeze the app if it has since disconnected.
  rows <- rows[dir.exists(rows$path), , drop = FALSE]

  # A data frame of no drives cannot take the recycled icon column, so each
  # group is only added when it has entries.
  if (on_windows()) {
    drives <- known_drives()
    if (length(drives)) {
      rows <- rbind(rows, data.frame(
        label = paste0("Drive ", substr(drives, 1L, 2L)),
        path = drives,
        icon = "hard-drive"
      ))
    }
  } else {
    if (on_wsl()) {
      mounts <- list.files("/mnt", pattern = "^[a-z]$", full.names = TRUE)
      mounts <- mounts[dir.exists(mounts)]
      if (length(mounts)) {
        rows <- rbind(rows, data.frame(
          label = paste0("Windows ", toupper(basename(mounts)), ":"),
          path = mounts,
          icon = "hard-drive"
        ))
      }
    }
    user <- Sys.getenv("USER")
    media <- c(
      if (nzchar(user)) file.path(c("/media", "/run/media"), user),
      "/Volumes"
    )
    media <- media[dir.exists(media)]
    rows <- rbind(
      rows,
      data.frame(label = "Computer", path = "/", icon = "computer"),
      if (length(media)) {
        data.frame(label = "Removable media", path = media, icon = "hard-drive")
      }
    )
  }
  rows[!duplicated(rows$path), , drop = FALSE]
}

#' Normalise a Folder Path
#'
#' @param path Character path as typed or picked; `~` is expanded.
#'
#' @return The absolute folder path with forward slashes, or `NA` when it is
#'   not an existing folder.
#' @export
normalize_dir <- function(path) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    return(NA_character_)
  }
  path <- path.expand(trimws(path))
  if (!dir.exists(path)) {
    return(NA_character_)
  }
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (!within_root(path)) NA_character_ else path
}

#' Parent Folder
#'
#' @param path Character absolute folder path.
#'
#' @return The parent folder, or `path` itself at a file system root.
#' @export
parent_dir <- function(path) {
  parent <- dirname(path)
  stuck <- identical(parent, ".") || identical(parent, path) || !within_root(parent)
  if (stuck) path else parent
}

#' Breadcrumbs of a Folder Path
#'
#' @param path Character absolute folder path with forward slashes.
#'
#' @return Data frame with `label` and `path`, root first.
#' @export
path_crumbs <- function(path) {
  out <- list()
  repeat {
    label <- basename(path)
    if (!nzchar(label) || identical(parent_dir(path), path)) {
      label <- if (!is.na(file_root())) {
        "Files"
      } else if (grepl("^[A-Za-z]:", path)) {
        substr(path, 1L, 2L)
      } else {
        "/"
      }
      out[[length(out) + 1L]] <- c(label, path)
      break
    }
    out[[length(out) + 1L]] <- c(label, path)
    path <- parent_dir(path)
  }
  out <- do.call(rbind, rev(out))
  data.frame(label = out[, 1], path = out[, 2], stringsAsFactors = FALSE)
}

#' List a Folder
#'
#' @description Folders first, then files, each sorted by name, case-blind.
#'   Unreadable entries are skipped rather than failing the listing.
#'
#' @details
#' Whether an entry is a folder is read from the directory itself (the entry
#' type `readdir()` reports), not by a `stat()` per entry. That keeps large
#' folders fast where every `stat()` is expensive: Windows drives seen from
#' WSL (`/mnt/c`, each call crossing into Windows), NTFS under antivirus
#' scanning, and network shares. Sizes and dates do need a `stat()` each, so
#' they are only read for folders of up to `STAT_LIMIT` entries.
#'
#' @param path Character absolute folder path.
#' @param files Logical. List files as well as folders.
#' @param pattern Character regular expression (case-blind) marking the files
#'   the caller expects, or `NULL`. It never hides a file: browsers save some
#'   downloads without a name or extension, and those must stay pickable.
#' @param hidden Logical. Include dot-files and dot-folders.
#'
#' @return Data frame with `name` (for display, always valid UTF-8), `path`,
#'   `is_dir`, `match`, `size` and `modified`; the attribute `"truncated"` is
#'   `TRUE` when entries were cut off, and `"problem"` names a folder that no
#'   longer exists or cannot be read.
#' @export
list_dir <- function(path, files = TRUE, pattern = NULL, hidden = FALSE) {
  problem <- if (!dir.exists(path)) {
    "This folder no longer exists."
  } else if (file.access(path, 4L) != 0L) {
    "You cannot read this folder."
  }
  listed <- function(type) {
    tryCatch(
      as.character(dir_ls(path, all = hidden, type = type, fail = FALSE)),
      error = or_log("Listing a folder", character(0))
    )
  }
  dirs <- listed("directory")
  plain <- if (files) listed("file") else character(0)
  # A symlink is resolved only to tell a linked folder from a linked file.
  links <- listed("symlink")
  link_dir <- dir.exists(links)
  dirs <- c(dirs, links[link_dir])
  if (files) {
    plain <- c(plain, links[!link_dir & file.exists(links)])
  }

  entries <- c(dirs, plain)
  is_dir <- rep(c(TRUE, FALSE), c(length(dirs), length(plain)))
  # Linux allows names in any byte encoding; they are shown with "?" for the
  # bytes that are not UTF-8, while the path itself stays as it is on disk.
  names <- iconv(basename(entries), "UTF-8", "UTF-8", sub = "?")
  order <- order(!is_dir, tolower(names))
  entries <- entries[order]
  is_dir <- is_dir[order]
  names <- names[order]
  truncated <- length(entries) > MAX_ENTRIES
  if (truncated) {
    keep <- seq_len(MAX_ENTRIES)
    entries <- entries[keep]
    is_dir <- is_dir[keep]
    names <- names[keep]
  }

  size <- rep(NA_real_, length(entries))
  modified <- rep(as.POSIXct(NA), length(entries))
  if (length(entries) && length(entries) <= STAT_LIMIT) {
    info <- tryCatch(
      file_info(entries, fail = FALSE),
      error = or_log("Reading file sizes and dates")
    )
    if (!is.null(info)) {
      size <- as.numeric(info$size)
      modified <- info$modification_time
    }
  }

  out <- data.frame(
    name = names,
    path = entries,
    is_dir = is_dir,
    match = !is_dir & (is.null(pattern) | grepl(pattern %||% "", names, ignore.case = TRUE)),
    size = size,
    modified = modified,
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  structure(out, truncated = truncated, problem = problem)
}

#' Check a File or Folder Name
#'
#' @description Accepts only names valid on both Windows and POSIX file
#'   systems, so a database created on one can be moved to the other.
#'
#' @param name Character scalar, without any folder part.
#'
#' @return `NA` for a valid name, otherwise the reason it is refused.
#' @export
name_problem <- function(name) {
  if (is.null(name) || length(name) != 1L || is.na(name) || !nzchar(trimws(name))) {
    return("Enter a name.")
  }
  if (nchar(name) > 150L) {
    return("The name is too long.")
  }
  # $ and ` are legal file name characters, but shells expand them, and the
  # path is handed to pyMLST through `conda run`.
  if (grepl("[<>:\"/\\\\|?*$`[:cntrl:]]", name)) {
    return("The name contains characters that are not allowed: < > : \" / \\ | ? * $ `")
  }
  if (grepl("[ .]$", name) || grepl("^[ ]", name) || name %in% c(".", "..")) {
    return("The name may not start with a space or end with a space or dot.")
  }
  if (toupper(sub("\\..*$", "", name)) %in% RESERVED_NAMES) {
    return("This name is reserved by Windows.")
  }
  NA_character_
}

#' Create a Folder
#'
#' @param parent Character existing folder path.
#' @param name Character new folder name.
#'
#' @return The new folder's path; stops with a readable message on failure.
#' @export
create_folder <- function(parent, name) {
  problem <- name_problem(name)
  if (!is.na(problem)) {
    stop(problem)
  }
  target <- file.path(parent, name)
  if (file.exists(target)) {
    stop("A file or folder with this name already exists.")
  }
  if (!dir.create(target, showWarnings = FALSE)) {
    stop("The folder could not be created here (no write permission?).")
  }
  normalizePath(target, winslash = "/")
}

#' Is a Folder Writable?
#'
#' @param path Character folder path.
#'
#' @return Logical scalar.
#' @export
dir_writable <- function(path) {
  if (is.na(path) || !dir.exists(path)) {
    return(FALSE)
  }
  if (!on_windows()) {
    return(file.access(path, 2L) == 0L)
  }
  # On Windows file.access() only reads the read-only attribute, which says
  # nothing about folder permissions (Program Files, other users' folders), so
  # a real file is created and removed.
  probe <- file.path(path, sprintf(".phylotrace-write-test-%d", Sys.getpid()))
  ok <- suppressWarnings(file.create(probe, showWarnings = FALSE))
  if (ok) unlink(probe)
  isTRUE(ok)
}

#' Human-Readable File Size
#'
#' @param bytes Numeric vector.
#'
#' @return Character vector, empty where the size is unknown.
#' @export
format_size <- function(bytes) {
  units <- c("B", "KB", "MB", "GB", "TB")
  out <- character(length(bytes))
  ok <- !is.na(bytes)
  power <- pmin(floor(log(pmax(bytes[ok], 1), 1024)), length(units) - 1)
  value <- bytes[ok] / 1024^power
  out[ok] <- ifelse(
    power == 0,
    sprintf("%.0f B", bytes[ok]),
    sprintf("%.1f %s", value, units[power + 1])
  )
  out
}
