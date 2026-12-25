# app/logic/assembly.R
#
# From raw sequencing reads to genome assemblies: finds the read files of each
# isolate in a folder, runs assemble.py on them, follows its log and records in
# the database how an assembly was made. What comes out are ordinary FASTA
# files, which the typing pipeline takes like any other.

box::use(
  DBI[dbDisconnect, dbExecute],
  jsonlite[fromJSON, parse_json, toJSON],
  openssl[sha256],
  processx[process],
  rlang[`%||%`],
  utils[read.csv],
)
box::use(
  app / logic / db_connect[connect],
  app / logic / logging[log_event],
  app / logic / pymlst[bash_exe, conda_env],
)

#' Assembly Provenance Table Definition
#'
#' @description One row per isolate whose genome PhyloTrace assembled: the
#'   figures worth querying as columns, and the assembler's whole manifest
#'   (reads with checksums, tool versions, commands, settings) as JSON.
#' @export
ASSEMBLY_DDL <- "CREATE TABLE IF NOT EXISTS assembly_provenance (
       isolate TEXT PRIMARY KEY,
       read_type TEXT,
       pipeline_version TEXT,
       assembler TEXT,
       depth REAL,
       contigs INTEGER,
       total_length INTEGER,
       n50 INTEGER,
       gc REAL,
       warnings TEXT,
       fasta_sha256 TEXT,
       assembled_at TEXT,
       manifest TEXT
     )"

#' Read Files the Assembly Accepts
#' @export
READ_PATTERN <- "\\.((fastq|fq)(\\.gz)?|bam)$"

# Reads the instrument itself set aside, or could not assign to an isolate:
# MinKNOW's and bcl2fastq's folders and files, and Dorado's files, which start
# with the kit or the run id.
SET_ASIDE <- paste0(
  "(^|/)([^/]*_fail|fail|unclassified|mixed|undetermined[^/]*)(/|$)",
  "|(^|/)(((SQK|EXP|VSK)-[^/]*|[0-9a-f-]{36})_)?unclassified\\.[^/]*$"
)

# Illumina reads end at 300 bases; Nanopore libraries average well above this.
LONG_READ_MIN <- 600

# <isolate>[_S1][_L001]_R1[_001].fastq.gz, <isolate>_1.fastq.gz, <isolate>.R1.fq
MATE_RE <- "^(.+?)(_S[0-9]+)?(_L[0-9]{3})?[._]R?([12])(_[0-9]{3})?\\.(fastq|fq)(\\.gz)?$"

# MinKNOW cuts a run into numbered files: FBA12345_pass_1a2b3c4d_5e6f7a8b_0.fastq.gz
PART_RE <- "(_pass_.*_[0-9a-f]{8})_[0-9]+$"

# Tells the long reads of a hybrid isolate from its Illumina files.
LONG_SUFFIX_RE <- "[._-](ont|nanopore|minion|long|longreads?)$"

#' What an Assembly of a Species Should Look Like
#'
#' @description Looks a species up in `data/assembly_qc.csv` (made by
#'   dev/build_assembly_qc.py from QualiBact and NCBI figures).
#' @param species Character string. As in the database's scheme.
#' @return Named list of `size_min`, `size_max`, `gc_min`, `gc_max`, `n50_min`
#'   and `contigs_max`, without those unknown; empty for an unknown species.
#' @export
species_limits <- function(species) {
  table <- read.csv(box::file("data", "assembly_qc.csv"), stringsAsFactors = FALSE)
  # A genus is "Neisseria" in one place and "Neisseria spp" in another.
  key <- function(x) sub("\\s+spp?\\.?$", "", tolower(trimws(x)))
  row <- table[key(table$species) %in% key(species), , drop = FALSE]
  if (!nrow(row)) {
    return(list())
  }
  limits <- as.list(row[1L, setdiff(names(row), c("species", "source"))])
  limits[!is.na(limits)]
}

# Mean length of a file's first reads, and whether they are PacBio's; NULL when
# the file holds no readable FASTQ. A BAM, which is compressed like a gzip file,
# comes from a long-read basecaller and names its platform in the header.
sniff_reads <- function(path, n = 200L) {
  is_bam <- grepl("\\.bam$", path, ignore.case = TRUE)
  con <- gzfile(path, if (is_bam) "rb" else "rt")
  on.exit(close(con))
  if (is_bam) {
    header <- tryCatch(suppressWarnings(readBin(con, "raw", 65536L)), error = function(e) raw(0))
    return(list(mean_length = Inf, pacbio = length(grepRaw("PL:PACBIO", header, fixed = TRUE)) > 0L))
  }
  lines <- tryCatch(
    suppressWarnings(readLines(con, n = 4L * n)),
    error = function(e) character(0)
  )
  if (length(lines) < 4L || !startsWith(lines[1], "@")) {
    return(NULL)
  }
  at <- seq(1L, length(lines) - 3L, by = 4L)
  list(
    mean_length = mean(nchar(lines[at + 1L], type = "bytes")),
    pacbio = any(grepl("^@m[0-9]+[Ue]?_[^/]+/[0-9]+/ccs", lines[at]))
  )
}

#' Find the Isolates in a Folder of Sequencing Reads
#'
#' @description Groups the read files below a folder into isolates: Illumina
#'   pairs by their R1/R2 names (lanes joined), Nanopore files by name or, as
#'   MinKNOW writes them, by `barcodeNN` folder. An isolate with both becomes a
#'   hybrid one. Reads an instrument set aside (failed, unclassified,
#'   undetermined) are left out.
#'
#' @param dir Character string. The folder.
#' @return Data frame with `isolate`, `kind` (`"illumina"`, `"ont"`,
#'   `"hybrid"`, `NA` when unusable), `files`, `bytes`, `problem` (`NA` when it
#'   can be assembled) and the list columns `r1`, `r2` and `long`.
#' @export
find_read_sets <- function(dir) {
  paths <- list.files(
    dir,
    pattern = READ_PATTERN,
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  relative <- substring(paths, nchar(sub("/+$", "", dir)) + 2L)
  paths <- paths[!grepl(SET_ASIDE, relative, ignore.case = TRUE)]
  sets <- list()
  add <- function(name, role, path, problem = NA_character_) {
    set <- sets[[name]]
    if (is.null(set)) {
      set <- list(r1 = character(0), r2 = character(0), long = character(0), problem = NA_character_)
    }
    set[[role]] <- c(set[[role]], path)
    if (is.na(set$problem)) {
      set$problem <- problem
    }
    sets[[name]] <<- set
  }

  base <- basename(paths)
  mate <- regmatches(base, regexec(MATE_RE, base, perl = TRUE, ignore.case = TRUE))
  for (i in seq_along(paths)) {
    path <- paths[i]
    m <- mate[[i]]
    # Names alone cannot tell "isolate_1.fastq.gz" of a pair from a single
    # Nanopore file, so what the file holds decides.
    seen <- sniff_reads(path)
    name <- sub(READ_PATTERN, "", base[i], ignore.case = TRUE)
    # "_S1" is Illumina's sample number only along with a lane or "_001";
    # otherwise it belongs to the name (farm_S1, farm_S2).
    stem <- if (!length(m)) name else if (any(nzchar(m[c(4, 6)]))) m[2] else paste0(m[2], m[3])
    if (is.null(seen)) {
      add(stem, "long", path, sprintf("%s holds no readable reads.", base[i]))
    } else if (seen$mean_length >= LONG_READ_MIN) {
      barcode <- basename(dirname(path))
      name <- if (grepl("^barcode[0-9]+$", barcode, ignore.case = TRUE)) {
        barcode
      } else {
        sub(LONG_SUFFIX_RE, "", sub(PART_RE, "\\1", name), ignore.case = TRUE)
      }
      add(name, "long", path, if (seen$pacbio) "PacBio reads are not supported." else NA_character_)
    } else if (length(m)) {
      add(stem, if (m[5] == "1") "r1" else "r2", path)
    } else {
      add(stem, "r1", path, "Single-end Illumina reads are not supported.")
    }
  }

  names <- as.character(names(sets))
  field <- function(role) unname(lapply(sets, `[[`, role))
  out <- data.frame(isolate = names, stringsAsFactors = FALSE)
  # Lanes are joined in order, so both mates have to be sorted the same way.
  out$r1 <- lapply(field("r1"), sort)
  out$r2 <- lapply(field("r2"), sort)
  out$long <- lapply(field("long"), sort)
  short <- lengths(out$r1) > 0L
  long <- lengths(out$long) > 0L
  problem <- vapply(sets, function(s) s$problem, character(1), USE.NAMES = FALSE)
  unpaired <- lengths(out$r1) != lengths(out$r2)
  problem[is.na(problem) & unpaired] <- "R1 and R2 files do not match up."
  # The same name in several folders: other isolates (barcode01 of two runs) or
  # the same reads twice (trimmed ones, or a BAM next to its FASTQ).
  twice <- vapply(sets, function(s) {
    all <- c(s$r1, s$r2, s$long)
    length(unique(dirname(s$long))) > 1L || anyDuplicated(sub(READ_PATTERN, "", basename(all), ignore.case = TRUE)) > 0L
  }, logical(1), USE.NAMES = FALSE)
  problem[is.na(problem) & as.logical(twice)] <- paste(
    "Found several times under this name. Pick the folder of one of them,",
    "or put the files of one isolate into one folder."
  )
  out$problem <- as.character(problem)
  out$kind <- ifelse(short & long, "hybrid", ifelse(long, "ont", "illumina"))
  out$kind[!is.na(out$problem)] <- NA_character_
  files <- Map(c, out$r1, out$r2, out$long)
  out$files <- lengths(files)
  out$bytes <- vapply(files, function(f) sum(file.size(f)), numeric(1))
  out[order(tolower(out$isolate)), c("isolate", "kind", "files", "bytes", "problem", "r1", "r2", "long")]
}

#' Check Isolate Names Before Assembling
#'
#' @description The name becomes the FASTA file's and then the isolate's, so it
#'   has to be usable as both, and unique without regard to case (Windows).
#' @param names Character vector.
#' @return Character vector of problems, `NA` where a name is fine.
#' @export
name_problems <- function(names) {
  problem <- rep(NA_character_, length(names))
  problem[!grepl("^[A-Za-z0-9][A-Za-z0-9._ +-]*$", names)] <-
    "Use letters, digits, spaces and . _ + - only, starting with a letter or digit."
  # A FASTA's extension is cut at the last dot to get the isolate name back.
  problem[is.na(problem) & grepl("[. ]$", names)] <- "The name cannot end in a dot or space."
  twice <- tolower(names) %in% tolower(names)[duplicated(tolower(names))]
  problem[is.na(problem) & twice] <- "This name is used twice."
  problem
}

#' Rename Isolates Whose Name Is Taken
#'
#' @description Adds `_2`, `_3`, ... to a name that is already in the database,
#'   as pyMLST types no second isolate under one name. Case is ignored, as in
#'   `name_problems()`.
#' @param names Character vector.
#' @param taken Character vector. The names in the database.
#' @param which Integer vector. The names to look at; the others stay.
#' @return `names`, none of those looked at being in `taken`.
#' @export
free_names <- function(names, taken, which = seq_along(names)) {
  for (i in which[tolower(names[which]) %in% tolower(taken)]) {
    k <- 2L
    while (tolower(paste0(names[i], "_", k)) %in% tolower(c(taken, names))) {
      k <- k + 1L
    }
    names[i] <- paste0(names[i], "_", k)
  }
  names
}

#' Launch the Assembly of Read Sets
#'
#' @param sets Data frame of `find_read_sets()`, only rows without a problem.
#' @param out_dir Character string. Folder the FASTA files and manifests go to.
#' @param log_file Character string. Log the run appends to.
#' @param genome_size Numeric. Expected genome size in bases, `NA` when unknown.
#' @param limits List of `species_limits()`.
#' @param script_path Character string. Path to `assemble.py`.
#' @param env Character string. Conda environment holding the tools.
#' @return A `processx::process`.
#' @export
start_assembly <- function(
  sets,
  out_dir,
  log_file,
  genome_size = NA_real_,
  limits = list(),
  script_path = "app/logic/assemble.py",
  env = conda_env
) {
  job_file <- paste0(log_file, ".job.json")
  write_assembly_job(sets, out_dir, job_file, genome_size, limits)
  conda <- Sys.getenv("CONDA_EXE", "conda")
  process$new(
    command = bash_exe(),
    args = c(
      "-c",
      paste("exec \"$0\" \"$@\" >>", shQuote(log_file), "2>&1"),
      conda,
      c("run", "--no-capture-output", "-n", env, "python", "-I"),
      normalizePath(script_path, mustWork = TRUE),
      job_file
    ),
    cleanup_tree = TRUE,
    # See start_typing(): stops the run when R itself dies.
    supervise = .Platform$OS.type != "windows"
  )
}

#' Stop an Assembly Run
#'
#' @description Finished genomes stay. What the killed run left in the
#'   temporary folder is cleared by the next one (`assemble.py`).
#' @param proc The process of `start_assembly()`, or `NULL`.
#' @return Invisible `NULL`.
#' @export
stop_assembly <- function(proc) {
  if (!is.null(proc) && proc$is_alive()) {
    tryCatch(proc$kill_tree(), error = function(e) NULL)
  }
  invisible(NULL)
}

#' Write the Job File of an Assembly Run
#'
#' @inheritParams start_assembly
#' @param job_file Character string. Where to write it.
#' @param map_path Function applied to every path, for tools that run where
#'   paths look different (WSL).
#' @return Invisible `job_file`.
#' @export
write_assembly_job <- function(
  sets,
  out_dir,
  job_file,
  genome_size = NA_real_,
  limits = list(),
  map_path = identity
) {
  # map_path may well make something out of no files at all.
  absolute <- function(x) {
    if (length(x)) map_path(normalizePath(x, winslash = "/", mustWork = FALSE)) else x
  }
  job <- c(
    list(
      out = absolute(out_dir),
      isolates = lapply(seq_len(nrow(sets)), function(i) {
        list(
          isolate = sets$isolate[i],
          r1 = as.list(absolute(sets$r1[[i]])),
          r2 = as.list(absolute(sets$r2[[i]])),
          long = as.list(absolute(sets$long[[i]]))
        )
      })
    ),
    if (!is.na(genome_size)) list(genome_size = round(genome_size)),
    if (length(limits)) list(limits = limits)
  )
  con <- file(job_file, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(toJSON(job, auto_unbox = TRUE, digits = NA)), con, useBytes = TRUE)
  invisible(job_file)
}

#' Parse an Assembly Log
#'
#' @param lines Character vector. The log so far.
#' @param isolates Character vector. The isolates of the run, in order.
#' @return Data frame with one row per isolate: `status` (`"Pending"`,
#'   `"Running"`, `"Assembled"`, `"Reused"`, `"Failed"`), `step`, `at` (share of
#'   its work done, 0 to 1), `fasta`, `depth`, `contigs`, `total_length`, `n50`, `gc`, `warnings` (one string
#'   per isolate, lines separated by a line feed) and `reason`.
#' @export
parse_assembly_log <- function(lines, isolates) {
  n <- length(isolates)
  out <- data.frame(
    isolate = isolates,
    status = rep("Pending", n),
    step = rep(NA_character_, n),
    at = rep(0, n),
    fasta = rep(NA_character_, n),
    depth = rep(NA_real_, n),
    contigs = rep(NA_real_, n),
    total_length = rep(NA_real_, n),
    n50 = rep(NA_real_, n),
    gc = rep(NA_real_, n),
    warnings = rep(NA_character_, n),
    reason = rep(NA_character_, n),
    stringsAsFactors = FALSE
  )
  marker <- "@assembly "
  events <- substring(lines[startsWith(lines, marker)], nchar(marker) + 1L)
  # Of an isolate's many progress events only the latest counts. This runs once
  # a second, and parsing JSON is what takes the time.
  kind <- sub('("event": ?"progress"),.*\\}$', "\\1", events)
  events <- events[!duplicated(kind, fromLast = TRUE)]
  for (event in events) {
    # The last line can be half written while the run is going.
    e <- tryCatch(parse_json(event, simplifyVector = TRUE), error = function(err) NULL)
    i <- match(e$isolate, isolates)
    if (is.null(e) || !length(i) || is.na(i)) {
      next
    }
    switch(
      e$event,
      start = out$status[i] <- "Running",
      step = ,
      progress = {
        out$step[i] <- e$step %||% out$step[i]
        out$at[i] <- e$at %||% out$at[i]
      },
      failed = {
        out$status[i] <- "Failed"
        out$reason[i] <- e$reason
      },
      done = ,
      reused = {
        out$status[i] <- if (e$event == "done") "Assembled" else "Reused"
        out$fasta[i] <- e$fasta
        for (field in c("contigs", "total_length", "n50", "gc")) {
          value <- e$qc[[field]]
          out[[field]][i] <- if (is.null(value)) NA_real_ else value
        }
        out$depth[i] <- qc_depth(e$qc)
        if (length(e$warnings)) {
          out$warnings[i] <- paste(e$warnings, collapse = "\n")
        }
      }
    )
  }
  out
}

# Depth of the reads the contigs were built from: the long ones where there are
# any, as Illumina reads then only polish.
qc_depth <- function(qc) {
  depth <- if (is.null(qc$nanopore_depth)) qc$illumina_depth else qc$nanopore_depth
  if (is.null(depth)) NA_real_ else as.numeric(depth)
}

#' Read the Manifest Belonging to an Assembly
#'
#' @description The `.assembly.json` next to a FASTA, if there is one and it
#'   describes this very file: a FASTA edited or replaced since has no known
#'   history, so its manifest is ignored.
#' @param fasta Character string. Path of the FASTA file.
#' @return The parsed manifest, or `NULL`.
#' @export
read_manifest <- function(fasta) {
  path <- paste0(sub("\\.[^.]*$", "", fasta), ".assembly.json")
  if (!file.exists(path) || !file.exists(fasta)) {
    return(NULL)
  }
  manifest <- tryCatch(fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
  con <- file(fasta, "rb")
  on.exit(close(con))
  if (!is.list(manifest) || !identical(manifest$fasta$sha256, paste(sha256(con)))) {
    return(NULL)
  }
  manifest
}

# The manifest as the database keeps it. Databases are shared and read files are
# often named after patients or samples, so names stay on this computer; the
# checksums still identify every file.
shareable_manifest <- function(manifest) {
  manifest["isolate"] <- NULL
  manifest$fasta$file <- NULL
  manifest$reads <- lapply(manifest$reads, function(read) read[names(read) != "file"])
  as.character(toJSON(manifest, auto_unbox = TRUE, digits = NA, null = "null"))
}

#' Record How an Isolate's Genome Was Assembled
#'
#' @description Stores the manifest found next to the typed FASTA, without the
#'   names of files. An isolate typed from a FASTA without one gets no row.
#' @param db_path Character string. The database.
#' @param isolate Character string. The isolate.
#' @param fasta Character string. The FASTA it was typed from.
#' @return Invisible logical: whether a row was written.
#' @export
store_assembly_provenance <- function(db_path, isolate, fasta) {
  m <- read_manifest(fasta)
  if (is.null(m)) {
    return(invisible(FALSE))
  }
  value <- function(x) if (is.null(x)) NA else x
  row <- list(
    isolate = isolate,
    read_type = value(m$read_type),
    pipeline_version = value(m$pipeline_version),
    assembler = if (is.null(m$tools$flye)) {
      paste("SPAdes", value(m$tools$spades))
    } else {
      paste("Flye", m$tools$flye)
    },
    depth = qc_depth(m$qc),
    contigs = value(m$qc$contigs),
    total_length = value(m$qc$total_length),
    n50 = value(m$qc$n50),
    gc = value(m$qc$gc),
    warnings = if (length(m$warnings)) paste(unlist(m$warnings), collapse = "\n") else NA_character_,
    fasta_sha256 = m$fasta$sha256,
    assembled_at = value(m$started_at),
    manifest = shareable_manifest(m)
  )
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  dbExecute(con, ASSEMBLY_DDL)
  dbExecute(
    con,
    sprintf(
      "INSERT OR REPLACE INTO assembly_provenance (%s) VALUES (%s)",
      paste(names(row), collapse = ", "),
      paste(rep("?", length(row)), collapse = ", ")
    ),
    params = unname(row)
  )
  log_event("DB", "assembly_provenance", "stored")
  invisible(TRUE)
}
