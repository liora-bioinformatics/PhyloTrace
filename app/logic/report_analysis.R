# app/logic/report_analysis.R
#
# What the report of an Analysis can contain, and the steps that put it there.
# The file itself and the run through the steps are report.R's.
#
# The figures are the images stored when each plot was saved, never redrawn:
# they are what the Analysis holds. Everything else is read from the database
# as it is now, and a figure whose data has changed since says so.

box::use(
  DBI[dbDisconnect, dbGetQuery, dbListTables],
  jsonlite[parse_json],
  rlang[`%||%`],
  stats[setNames],
)
box::use(
  app / logic / analysis_data[parse_record, plot_isolates],
  app / logic / analysis_store,
  app / logic / app_meta[app_version_label],
  app / logic / clusters[cluster_run_caption, cluster_runs, stale_definitions],
  app / logic / db_connect[connect],
  app / logic / field_labels[CLUSTER_COL_PREFIX, field_labels_for],
  app / logic / logging[or_log],
  app / logic / note_markdown[note_html],
  app / logic / overview_common[tally],
  app / logic / overview_ui[count_label],
  app / logic / provenance[scheme_provenance],
  app /
    logic /
    report[
      block_html,
      esc,
      facts_html,
      figure_html,
      remark_html,
      table_html,
      terms_html,
    ],
)

# What each plot type shows and how to read it, for readers without the app. Settings
# that change the reading replace them, see .caption().
CAPTIONS <- c(
  MST = paste(
    "Minimum-spanning tree of the allelic profiles. Each node is one isolate,",
    "or several with identical profiles; the number on a line is the number of",
    "loci in which the two profiles differ."
  ),
  Tree = paste(
    "Phylogenetic tree computed from the pairwise allelic distances. Isolates",
    "that share a recent branching point have similar allelic profiles; the",
    "length of the branches reflects the number of differing loci."
  ),
  Map = paste(
    "Places of origin of the isolates, as recorded in their metadata. Isolates",
    "without a known place, or outside the countries or period given below, are",
    "not shown."
  ),
  Epi = paste(
    "Epidemic curve: the number of isolates per time interval. Within the",
    "period given below, an interval without a bar had no isolate; isolates",
    "without a date are not shown."
  ),
  AMR = paste(
    "Resistance, virulence and stress genes found by screening the assemblies",
    "with AMRFinderPlus and abritAMR."
  )
)

# Terms explained at the end: those every report may use, and those of a plot
# type, added when the report holds such a plot.
GLOSSARY <- list(
  common = c(
    "cgMLST" = paste(
      "Core genome multilocus sequence typing: isolates are compared by the",
      "alleles they carry at the genes nearly all strains of the species share."
    ),
    "Locus, allele" = paste(
      "A locus is one of the genes compared; an allele is one distinct sequence",
      "of that gene."
    ),
    "Allelic distance" = paste(
      "The number of loci at which two isolates carry different alleles. The",
      "smaller it is, the more closely related they are."
    ),
    "Completeness" = "Share of the scheme's loci that were found in an assembly.",
    "Sequence type (ST)" = paste(
      "The combination of alleles at the few housekeeping genes of the classical",
      "MLST scheme."
    )
  ),
  MST = c(
    "Cluster" = paste(
      "Isolates connected by steps that are each at or below the cluster",
      "threshold. It suggests relatedness and does not prove transmission."
    )
  ),
  Tree = c(
    "Neighbour-Joining, UPGMA" = paste(
      "Methods to build a tree from distances. Neighbour-Joining lets lineages",
      "change at different rates; UPGMA assumes one constant rate."
    )
  ),
  AMR = c(
    "Perfect" = "Exact match to a reference allele over its full length.",
    "Strong" = paste(
      "Meets the identity and coverage thresholds curated for the gene, but is",
      "not an exact match."
    ),
    "Partial" = paste(
      "The gene is truncated or interrupted by a stop codon and may not be",
      "functional."
    ),
    "Putative" = "Matches a protein family only; the least certain finding."
  )
)

NA_HANDLING <- c(
  ignore_na = "Ignored for each pairwise comparison",
  omit = "Loci with missing values omitted",
  category = "Counted as an allele of their own"
)

# What typing_provenance holds about how the isolates were typed. A run can
# differ from the next, so each is reported with the isolates it applies to.
METHODS <- c(
  phylotrace_version = "PhyloTrace version",
  cg_scheme_database = "cgMLST scheme source",
  cg_scheme_version = "cgMLST scheme version",
  cg_seed_genome = "Seed genome",
  cg_locus_count = "Loci in the scheme",
  cg_complex_type_distance = "Complex type distance",
  cg_identity = "cgMLST minimum identity",
  cg_coverage = "cgMLST minimum coverage",
  pymlst_version = "pyMLST version",
  blat_version = "BLAT version",
  mafft_version = "MAFFT version",
  cla_scheme = "Classical MLST scheme",
  cla_scheme_version = "Classical MLST scheme version",
  cla_identity = "Classical MLST minimum identity",
  cla_coverage = "Classical MLST minimum coverage",
  amr_organism = "AMR point mutation organism",
  amr_abritamr_version = "abritAMR version",
  amr_amrfinder_version = "AMRFinderPlus version",
  amr_amrfinder_db_version = "AMRFinderPlus database version"
)

# And about each isolate.
TYPING <- c(
  isolate = "Isolate",
  typed_at = "Typed",
  n_contigs = "Contigs",
  total_length = "Assembly length (bp)",
  cg_loci_found = "Loci found",
  cg_completeness = "Completeness (%)",
  file_sha256 = "Assembly file SHA-256"
)

# --- Elements ----------------------------------------------------------------

#' Identifiers of a Plot's and a Note's Element
#'
#' @param id Integer identifiers.
#' @return Character vector.
#' @export
plot_element <- function(id) sprintf("plot_%d", as.integer(id))

#' @rdname plot_element
#' @export
note_element <- function(id) sprintf("note_%d", as.integer(id))

#' What a Report of an Analysis Can Contain
#'
#' @param plots Result of `analysis_store$list_plots()`.
#' @param notes Result of `analysis_store$list_notes()`.
#' @param images Result of `analysis_store$plot_images()`.
#' @return Data frame, one row per element: `id`, `group`, `label`, `hint`,
#'   `default` and `unavailable` (why it cannot be included, or `NA`).
#' @export
elements <- function(plots, notes, images) {
  row <- function(id, group, label, hint = "", default = TRUE, unavailable = NA_character_) {
    n <- length(id)
    data.frame(
      id = id,
      group = rep(group, n),
      label = label,
      hint = rep_len(hint, n),
      default = rep_len(default, n),
      unavailable = rep_len(unavailable, n),
      stringsAsFactors = FALSE
    )
  }
  at <- match(plots$id, images$id)
  figure <- images$figure[at] %in% TRUE
  preview <- images$preview[at] %in% TRUE
  rbind(
    row(
      plot_element(plots$id),
      "Plots",
      plots$name,
      ifelse(
        figure,
        plots$plot_type,
        paste(plots$plot_type, "\u00b7 low resolution, save the plot again")
      ),
      unavailable = ifelse(
        figure | preview,
        NA_character_,
        "No image stored, save the plot again"
      )
    ),
    row(note_element(notes$id), "Notes", notes$title),
    row(
      c("isolates", "methods", "typing", "history", "glossary"),
      "Details",
      c("Isolates", "Typing methods", "Typing record", "History", "Glossary"),
      c(
        "Table of the isolates with the variables below",
        "Schemes, thresholds and software versions",
        "Assembly, completeness and file checksum per isolate",
        "Every change made to the Analysis",
        "Terms used in the report"
      ),
      c(TRUE, TRUE, FALSE, FALSE, TRUE)
    )
  )
}

# --- Parts -------------------------------------------------------------------

# A saved plot's settings as a list; empty when unreadable.
.snapshot <- function(plot) {
  snap <- tryCatch(
    parse_json(plot$inputs_json, simplifyVector = TRUE),
    error = or_log("Reading a plot's settings")
  )
  if (is.list(snap)) snap else list()
}

# One value of a snapshot as text, NULL unless it is a single one.
.one <- function(x) {
  if (is.atomic(x) && length(x) == 1L && !is.na(x) && nzchar(as.character(x))) {
    as.character(x)
  }
}

.field <- function(x) {
  x <- .one(x)
  if (!is.null(x)) field_labels_for(x)
}

.engine <- function(snap) if (is.list(snap$engine)) snap$engine else list()

# How to read the figure, as its settings have it.
.caption <- function(plot) {
  type <- plot$plot_type %||% ""
  e <- .engine(.snapshot(plot))
  collapsed <- suppressWarnings(as.numeric(.one(e$mst_collapse_threshold) %||% 0))
  if (type == "MST" && isTRUE(collapsed >= 1)) {
    return(sprintf(
      paste(
        "Minimum-spanning tree of the allelic profiles. Each node is one isolate,",
        "or several linked by steps of up to %s loci, which need not be identical;",
        "the number on a line is the number of loci that separate the two nodes."
      ),
      format(collapsed)
    ))
  }
  if (type == "Epi" && identical(.one(e$epi_plot_mode), "cumulative")) {
    return(paste(
      "Epidemic curve: the running total of isolates over time. Isolates without",
      "a date are not shown."
    ))
  }
  lengths <- .one(e$nj_branch_lengths)
  if (type == "Tree" && isTRUE(lengths %in% c("cladogram", "shortened"))) {
    return(paste(
      "Phylogenetic tree computed from the pairwise allelic distances. Isolates",
      "that share a recent branching point have similar allelic profiles; the",
      "length of the branches",
      if (lengths == "cladogram") {
        "has no meaning."
      } else {
        paste(
          "reflects the number of differing loci, except for those marked //,",
          "which are cut and labelled with their true distance."
        )
      }
    ))
  }
  caption <- unname(CAPTIONS[type])
  caption[!is.na(caption)]
}

.period <- function(range) {
  dates <- substr(as.character(unlist(range)), 1L, 10L)
  if (length(dates) == 2L && all(grepl("^\\d{4}-\\d{2}-\\d{2}$", dates))) {
    paste(dates, collapse = " to ")
  }
}

# The variables mapped to colours and the like. A layer's title goes first: a
# gene's field is only its position in the database at that time.
.mapped <- function(layers) {
  if (is.data.frame(layers)) {
    layers <- lapply(seq_len(nrow(layers)), function(i) as.list(layers[i, , drop = FALSE]))
  }
  unique(unlist(lapply(layers, function(l) {
    field <- if (is.list(l)) .one(l$field)
    if (!is.null(field) && field != "__cluster__") {
      .one(l$title) %||% unname(field_labels_for(field))
    }
  })))
}

# The stored cluster columns a figure maps, by field name. A label like
# PT-0007 means nothing on its own page: the threshold, the scheme and the
# gate it was issued under have to travel with it, and a report is exactly
# where a reader has no app to look them up in.
.mapped_cluster_fields <- function(layers) {
  if (is.data.frame(layers)) {
    layers <- lapply(
      seq_len(nrow(layers)),
      function(i) as.list(layers[i, , drop = FALSE])
    )
  }
  fields <- unlist(lapply(layers, function(l) if (is.list(l)) .one(l$field)))
  unique(fields[startsWith(fields %||% character(0), CLUSTER_COL_PREFIX)])
}

# One caption per stored threshold the figure maps, keyed by the variable's
# own label so a figure mapping two thresholds explains both. `stale` is only
# evaluated when a figure maps one: working it out takes seconds.
.cluster_facts <- function(db_path, layers, stale) {
  fields <- .mapped_cluster_fields(layers)
  if (!length(fields)) {
    return(list())
  }
  runs <- cluster_runs(db_path)
  out <- list()
  for (field in fields) {
    thr <- suppressWarnings(as.integer(sub(
      "^t", "", substring(field, nchar(CLUSTER_COL_PREFIX) + 1L)
    )))
    row <- runs[!is.na(thr) & runs$threshold == thr, , drop = FALSE]
    if (nrow(row)) {
      out[[unname(field_labels_for(field))]] <- paste0(
        cluster_run_caption(row),
        if (thr %in% stale) {
          paste(
            " Out of date: the isolates in the database have changed since",
            "this run, so the labels may no longer be right."
          )
        }
      )
    }
  }
  out
}

# The settings that decide what a figure says, by the names the app gives them.
.plot_settings <- function(plot) {
  snap <- .snapshot(plot)
  e <- .engine(snap)
  n <- length(plot_isolates(plot))
  rec <- parse_record(plot$data_json)
  mapped <- .mapped(e$.layers)
  # Only when the map was filtered by it: the slider has a value either way.
  dated <- !is.null(.one(e$.time_field))
  countries <- unlist(e$.focus_names %||% e$map_focus)

  distance <- isTRUE(plot$plot_type %in% c("MST", "Tree"))
  own <- switch(
    plot$plot_type %||% "",
    MST = list(
      "Cluster threshold" = if (isTRUE(e$mst_show_clusters)) .one(e$mst_cluster_threshold),
      "Collapsed up to distance" = setdiff(.one(e$mst_collapse_threshold), "0")
    ),
    Tree = list("Algorithm" = .one(snap$algo)),
    Map = list(
      "Mode" = .one(e$map_mode),
      "Countries shown" = if (length(countries)) paste(countries, collapse = ", "),
      "Date variable" = if (dated) .field(e$.time_field),
      "Period" = if (dated) .period(e$map_daterange)
    ),
    Epi = list(
      "Date variable" = .field(e$epi_date_field),
      "Period" = .period(e$epi_daterange),
      "Interval" = .one(e$epi_interval),
      "Mode" = .one(e$epi_plot_mode)
    ),
    AMR = list("Mode" = .one(e$amr_mode))
  )
  facts <- c(
    list("Isolates" = if (n) format(n, big.mark = ",")),
    own,
    list(
      "Missing values" = if (distance) {
        unname(NA_HANDLING[.one(snap$na_handling) %||% "ignore_na"])
      },
      "Imported typing results" = if (length(rec$staged)) {
        count_label(length(rec$staged), "set")
      },
      "Mapped variables" = if (length(mapped)) {
        paste(mapped, collapse = ", ")
      },
      "Saved" = plot$modified,
      "Drawn with" = if (!is.null(rec)) {
        sprintf("PhyloTrace %s, R %s", .one(rec$phylotrace) %||% "?", .one(rec$r) %||% "?")
      }
    )
  )
  facts[lengths(facts) == 1L]
}

.plot_html <- function(ctx, id, stale) {
  plot <- analysis_store$get_plot(ctx$db_path, id)
  image <- if (!is.null(plot)) analysis_store$get_figure(ctx$db_path, id)
  if (is.null(image)) {
    stop("its image is no longer in the database.", call. = FALSE)
  }
  changes <- ctx$changes[[as.character(id)]]
  figure_html(
    image$b64,
    plot$name,
    .caption(plot),
    if (length(changes)) {
      remark_html(
        paste0(
          "The data has changed since this plot was saved: ",
          paste(changes, collapse = "; "),
          "."
        ),
        "warning"
      )
    },
    if (image$preview) {
      remark_html("Low resolution: only a preview was stored with this plot.")
    },
    facts_html(c(
      .plot_settings(plot),
      .cluster_facts(ctx$db_path, .engine(.snapshot(plot))$.layers, stale)
    ))
  )
}

.summary_html <- function(ctx, n_plots, n_notes) {
  a <- ctx$analysis
  scheme <- scheme_provenance(ctx$db_path)
  finalized <- !is.null(a$finalized) && !is.na(a$finalized)
  species <- c(scheme$cg_genus, scheme$cg_species)
  species <- paste(species[!is.na(species)], collapse = " ")
  described <- !is.null(a$description) && !is.na(a$description) && nzchar(a$description)
  paste0(
    if (described) {
      paste0('<p class="rp-text">', esc(a$description), "</p>")
    },
    if (finalized && !ctx$intact) {
      remark_html(
        "This Analysis was changed outside PhyloTrace after it was finalized.",
        "warning"
      )
    },
    if (length(ctx$missing)) {
      remark_html(
        sprintf(
          "%s shown in the plots, but no longer in the database: %s",
          count_label(length(ctx$missing)),
          paste(ctx$missing, collapse = ", ")
        ),
        "warning"
      )
    },
    facts_html(c(
      "Isolates" = format(length(ctx$isolates), big.mark = ","),
      "Species" = if (nzchar(species)) species,
      "cgMLST scheme" = if (!is.na(scheme$cg_scheme_database)) {
        paste(c(
          scheme$cg_scheme_database,
          if (!is.na(scheme$cg_scheme_version)) paste("version", scheme$cg_scheme_version)
        ), collapse = ", ")
      },
      "Plots" = n_plots,
      "Notes" = n_notes,
      "Database" = basename(ctx$db_path),
      "Created" = a$created,
      "Last modified" = a$modified,
      "Status" = if (finalized) {
        sprintf("Finalized %s by %s", a$finalized, a$finalized_by)
      } else {
        "Not finalized"
      }
    ))
  )
}

.note_part <- function(note) {
  block_html(
    note$title,
    '<div class="rp-note">',
    as.character(note_html(note$body)),
    "</div>",
    if (note$cut) remark_html("The text is longer than a note can be and was cut."),
    '<p class="rp-small">Edited ',
    esc(note$modified),
    "</p>"
  )
}

# More columns than this are unreadable on one page across.
COLUMNS_MAX <- 12L

.isolates_html <- function(ctx) {
  df <- ctx$metadata
  if (!nrow(df)) {
    return(remark_html("No isolates."))
  }
  # Tables of a readable width, each with the isolates' names first.
  own <- names(df)[-1]
  parts <- split(own, (seq_along(own) - 1L) %/% (COLUMNS_MAX - 1L))
  paste(collapse = "", vapply(
    if (length(parts)) parts else list(character(0)),
    function(cols) {
      cols <- c(names(df)[1], cols)
      table_html(df[cols], field_labels_for(cols))
    },
    character(1)
  ))
}

# The typing_provenance rows of the report's isolates; no rows when none.
.provenance <- function(ctx) {
  con <- connect(ctx$db_path)
  on.exit(dbDisconnect(con))
  if (!"typing_provenance" %in% dbListTables(con)) {
    return(data.frame())
  }
  rows <- dbGetQuery(con, "SELECT * FROM typing_provenance")
  rows[rows$isolate %in% ctx$isolates, , drop = FALSE]
}

NO_RECORD <- "How these isolates were typed is not recorded in the database."

.methods_html <- function(ctx) {
  rows <- .provenance(ctx)
  if (!nrow(rows)) {
    return(remark_html(NO_RECORD))
  }
  facts <- lapply(setNames(nm = intersect(names(METHODS), names(rows))), function(col) {
    x <- as.character(rows[[col]])
    x <- x[!is.na(x) & nzchar(x)]
    if (!length(x)) {
      NULL
    } else if (length(x) == nrow(rows) && length(unique(x)) == 1L) {
      x[1]
    } else {
      tally(x)
    }
  })
  facts <- facts[lengths(facts) == 1L]
  names(facts) <- METHODS[names(facts)]
  typed <- sort(substr(as.character(rows$typed_at), 1L, 10L))
  unrecorded <- length(ctx$isolates) - nrow(rows)
  paste0(
    facts_html(c(
      if (length(typed)) {
        c("Typed" = paste(unique(range(typed)), collapse = " to "))
      },
      facts
    )),
    '<p class="rp-small">A number in brackets is the number of isolates a value applies to.</p>',
    if (unrecorded > 0L) {
      remark_html(sprintf("Not recorded for %s.", count_label(unrecorded)))
    }
  )
}

.typing_html <- function(ctx) {
  rows <- .provenance(ctx)
  if (!nrow(rows)) {
    return(remark_html(NO_RECORD))
  }
  cols <- intersect(names(TYPING), names(rows))
  rows <- rows[order(rows$isolate), cols, drop = FALSE]
  if (is.numeric(rows$total_length)) {
    rows$total_length <- ifelse(
      is.na(rows$total_length),
      NA,
      format(rows$total_length, big.mark = ",", trim = TRUE, scientific = FALSE)
    )
  }
  table_html(rows, TYPING[cols])
}

.history_html <- function(ctx) {
  log <- analysis_store$analysis_history(ctx$db_path, ctx$analysis$id)
  if (!nrow(log)) {
    return(remark_html("Nothing recorded."))
  }
  table_html(log[c("at", "event")], c("Time", "Change"))
}

# --- The report --------------------------------------------------------------

#' The Report of an Analysis
#'
#' @param ctx List of what the report is made from, all of it read when the
#'   run starts: `db_path`; `analysis` (its row); `intact` (whether a finalized
#'   Analysis still matches its checksum); `plots` and `notes` (their rows);
#'   `isolates` and `missing` (names in and no longer in the database);
#'   `metadata` (the isolate table as it is to be shown); `changes` (named by
#'   plot id, what has changed in its data since it was saved).
#' @param selected Character vector of [elements()] ids.
#' @return List with `title`, `kind`, `meta` and `steps`, for
#'   [report$run_steps()] and [report$write_report()].
#' @export
analysis_report <- function(ctx, selected) {
  plots <- ctx$plots[plot_element(ctx$plots$id) %in% selected, , drop = FALSE]
  notes <- ctx$notes[note_element(ctx$notes$id) %in% selected, , drop = FALSE]
  step <- function(section, section_title, title, run) {
    list(section = section, section_title = section_title, title = title, run = run)
  }
  # Once for all figures, and not before the first that needs it.
  delayedAssign("stale", tryCatch(
    stale_definitions(ctx$db_path),
    error = or_log("Checking the cluster definitions", integer(0))
  ))
  steps <- c(
    list(step("summary", "Summary", "Summary", function() {
      .summary_html(ctx, nrow(plots), nrow(notes))
    })),
    lapply(seq_len(nrow(plots)), function(i) {
      step("figures", "Figures", plots$name[i], function() .plot_html(ctx, plots$id[i], stale))
    }),
    lapply(seq_len(nrow(notes)), function(i) {
      step("notes", "Notes", notes$title[i], function() .note_part(notes[i, ]))
    }),
    list(
      isolates = step("isolates", "Isolates", "Isolates", function() .isolates_html(ctx)),
      methods = step("methods", "Typing methods", "Typing methods", function() {
        .methods_html(ctx)
      }),
      typing = step("typing", "Typing record", "Typing record", function() {
        .typing_html(ctx)
      }),
      history = step("history", "History", "History", function() .history_html(ctx)),
      glossary = step("glossary", "Glossary", "Glossary", function() {
        own <- GLOSSARY[intersect(names(GLOSSARY), unique(plots$plot_type))]
        terms_html(unlist(unname(c(GLOSSARY["common"], own))))
      })
    )[intersect(c("isolates", "methods", "typing", "history", "glossary"), selected)]
  )
  list(
    title = ctx$analysis$name,
    kind = "Analysis report",
    meta = c(
      format(Sys.time(), "Created %Y-%m-%d %H:%M"),
      paste("PhyloTrace", app_version_label()),
      count_label(length(ctx$isolates))
    ),
    steps = unname(steps)
  )
}
