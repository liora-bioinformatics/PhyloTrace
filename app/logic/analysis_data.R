# app/logic/analysis_data.R
#
# What the data behind a saved plot looked like when it was drawn, and what has
# changed in the database since. A saved plot is a recipe that is redrawn from
# the live database, so without this a retyped isolate or an edited collection
# date would silently give a different figure under the same name.
#
# Only checksums are kept, never the values: the record must show *that* a
# value changed without keeping a copy of data the user has since removed.

box::use(
  DBI[dbDisconnect, dbGetQuery, dbListFields, dbListTables],
  jsonlite[parse_json, toJSON],
  openssl[md5],
  rlang[`%||%`],
)
box::use(
  app / logic / analysis_store[REMOVED],
  app / logic / app_meta[APP_VERSION],
  app / logic / custom_fields[load_custom_values],
  app / logic / db_compat[REF_SOUCHE],
  app / logic / db_connect[connect],
  app / logic / field_labels[field_labels_for],
  app / logic / logging[or_log],
  app / logic / provenance[scheme_provenance],
)

# Characters of each checksum. Enough to notice a change (one in four billion
# goes unseen), and small: a record holds one per isolate and variable.
WIDTH <- 8L

# The tables read per isolate, and the column that names the isolate in each.
RESULTS <- c(alleles = "mlst", mlst = "classical_mlst", amr = "amr_results")

# Short checksum of each string.
.digest <- function(x) {
  x <- enc2utf8(as.character(x))
  x[is.na(x)] <- ""
  u <- unique(x)
  substr(as.character(md5(u)), 1L, WIDTH)[match(x, u)]
}

# One checksum per isolate over the rows a result table holds for it.
#
# Read from the row ids alone, which the isolate index covers: hashing the
# alleles themselves took over 15 s for 1700 isolates, this 1 s. It holds
# because nothing edits these rows in place; results are only ever added,
# removed, or replaced by new rows. The flip side: typing the same genome again
# counts as a change even when every allele comes out the same.
.row_state <- function(con, table) {
  key <- if (table == "mlst") "souche" else "isolate"
  rows <- dbGetQuery(
    con,
    sprintf(
      "SELECT %1$s AS isolate, COUNT(*) AS n, MIN(id) AS a, MAX(id) AS b,
              SUM(id) AS s
         FROM %2$s WHERE %1$s IS NOT NULL GROUP BY %1$s",
      key,
      table
    )
  )
  rows <- rows[rows$isolate != REF_SOUCHE, ]
  stats::setNames(
    do.call(paste, rows[c("n", "a", "b", "s")]),
    rows$isolate
  )
}

#' Read the State of a Database's Isolates
#'
#' @param db_path Character path to the SQLite database file.
#' @return List with `isolates`, one named vector of checksums per result
#'   (`alleles`, `mlst`, `amr`), `fields` (data frame of checksums, one column
#'   per metadata or custom variable), `staged` (ids of the imported profile
#'   sets) and `scheme`.
#' @export
read_state <- function(db_path) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con))
  tables <- dbListTables(con)

  rows <- lapply(RESULTS, function(t) {
    if (t %in% tables) .row_state(con, t) else character(0)
  })
  isolates <- names(rows$alleles) %||% character(0)

  # Row ids of `mlst` are handed out again after a removal, so an isolate typed
  # anew could land on the same ones; its typing time tells the two apart.
  if ("typing_provenance" %in% tables) {
    typed <- dbGetQuery(con, "SELECT isolate, typed_at FROM typing_provenance")
    rows$alleles[] <- paste(
      rows$alleles,
      typed$typed_at[match(isolates, typed$isolate)]
    )
  }

  fields <- data.frame(row.names = seq_along(isolates))
  if ("metadata" %in% tables && "isolate" %in% dbListFields(con, "metadata")) {
    meta <- dbGetQuery(con, "SELECT * FROM metadata")
    at <- match(isolates, meta$isolate)
    for (col in setdiff(names(meta), "isolate")) {
      fields[[col]] <- .digest(meta[[col]][at])
    }
  }
  custom <- load_custom_values(db_path)
  at <- match(isolates, custom$isolate)
  for (col in setdiff(names(custom), "isolate")) {
    fields[[col]] <- .digest(custom[[col]][at])
  }

  scheme <- scheme_provenance(db_path)
  list(
    isolates = isolates,
    results = lapply(rows, function(x) {
      stats::setNames(.digest(x[isolates]), isolates)
    }),
    fields = fields,
    staged = if ("imported_sets" %in% tables) {
      dbGetQuery(con, "SELECT set_id FROM imported_sets")$set_id
    },
    scheme = paste(
      scheme$cg_scheme_database,
      scheme$cg_scheme_version,
      scheme$cg_locus_count
    )
  )
}

#' Record the Data a Plot Is Drawn From
#'
#' @param state Result of [read_state()].
#' @param isolates Character vector of the isolates in the plot.
#' @param staged Integer ids of the imported profile sets in the plot.
#' @return JSON string, stored with the plot.
#' @export
record_data <- function(state, isolates, staged = NULL) {
  isolates <- intersect(isolates, state$isolates)
  at <- match(isolates, state$isolates)
  join <- function(x) paste(x[at], collapse = "")
  as.character(toJSON(
    list(
      version = 1L,
      phylotrace = APP_VERSION,
      r = as.character(getRversion()),
      scheme = state$scheme,
      isolates = I(isolates),
      results = lapply(state$results, join),
      fields = lapply(as.list(state$fields), join),
      staged = I(as.integer(staged))
    ),
    auto_unbox = TRUE
  ))
}

#' Parse a Stored Data Record
#'
#' @param json JSON string from [record_data()], or `NA`.
#' @return The record as a list, or `NULL` when there is none (a plot saved
#'   before records existed) or it is unreadable.
#' @export
parse_record <- function(json) {
  if (!is.character(json) || length(json) != 1 || is.na(json)) {
    return(NULL)
  }
  rec <- tryCatch(
    parse_json(json, simplifyVector = TRUE),
    error = or_log("Reading a plot's data record")
  )
  if (!is.list(rec) || !identical(as.integer(rec$version), 1L)) {
    return(NULL)
  }
  rec$isolates <- as.character(unlist(rec$isolates))
  rec$staged <- as.integer(unlist(rec$staged))
  rec
}

# The checksums of one joined string, one per isolate.
.split <- function(x, n) {
  from <- (seq_len(n) - 1L) * WIDTH + 1L
  substring(x %||% "", from, from + WIDTH - 1L)
}

#' Compare a Data Record with the Database
#'
#' @param rec Result of [parse_record()].
#' @param state Result of [read_state()].
#' @return List with `removed` (isolates no longer in the database), `alleles`,
#'   `mlst`, `amr` (isolates whose results were replaced), `fields` (named list:
#'   variable -> isolates whose value changed; a variable that was deleted lists
#'   all of them), `staged` (number of imported sets that are gone) and
#'   `scheme` (`TRUE` when it changed). `NULL` when nothing changed.
#' @export
data_changes <- function(rec, state) {
  if (is.null(rec) || is.null(state)) {
    return(NULL)
  }
  n <- length(rec$isolates)
  at <- match(rec$isolates, state$isolates)
  here <- !is.na(at)
  differs <- function(joined, now) {
    rec$isolates[here & .split(joined, n) != now[at]]
  }

  results <- lapply(
    stats::setNames(nm = names(RESULTS)),
    function(k) differs(rec$results[[k]], state$results[[k]])
  )
  # A variable added since is no change to the plot; one that is gone is.
  fields <- lapply(stats::setNames(nm = names(rec$fields)), function(col) {
    now <- state$fields[[col]] %||% rep("", length(state$isolates))
    differs(rec$fields[[col]], now)
  })

  out <- c(
    list(removed = rec$isolates[!here]),
    results,
    list(
      fields = fields[lengths(fields) > 0L],
      staged = length(setdiff(rec$staged, state$staged)),
      scheme = !identical(rec$scheme, state$scheme)
    )
  )
  changed <- lengths(out[c("removed", names(RESULTS), "fields")]) > 0L
  if (any(changed) || out$staged > 0L || out$scheme) out else NULL
}

.count <- function(x) {
  sprintf("%d isolate%s", length(x), if (length(x) == 1L) "" else "s")
}

#' Describe Data Changes
#'
#' @param changes Result of [data_changes()].
#' @return Character vector, one phrase per kind of change.
#' @export
describe_changes <- function(changes) {
  if (is.null(changes)) {
    return(character(0))
  }
  fields <- changes$fields
  c(
    if (length(changes$removed)) paste(.count(changes$removed), "removed"),
    if (length(changes$alleles)) paste(.count(changes$alleles), "typed again"),
    if (length(changes$mlst)) {
      paste("MLST results replaced for", .count(changes$mlst))
    },
    if (length(changes$amr)) {
      paste("AMR results replaced for", .count(changes$amr))
    },
    if (length(fields)) {
      sprintf(
        "%s changed for %s",
        unname(field_labels_for(names(fields))),
        vapply(fields, .count, character(1), USE.NAMES = FALSE)
      )
    },
    if (changes$staged > 0L) "Imported typing results removed",
    if (changes$scheme) "cgMLST scheme changed"
  )
}

#' The Isolate Set a Saved Plot Was Narrowed To
#'
#' The restriction the plot itself carries, as "Choose isolates" set it, rather
#' than the isolates that restriction resolved to. `NULL` means the plot was
#' drawn from whatever its Analysis stands for, so new isolates belong in it.
#'
#' @param plot A plot from `analysis_store$get_plot()`.
#' @return Character vector, or `NULL`.
#' @export
plot_selection <- function(plot) {
  json <- plot$inputs_json
  if (!is.character(json) || length(json) != 1 || is.na(json)) {
    return(NULL)
  }
  snap <- tryCatch(
    parse_json(json, simplifyVector = TRUE),
    error = or_log("Reading a plot's settings")
  )
  if (!is.list(snap) || is.null(snap$selection)) {
    return(NULL)
  }
  as.character(unlist(snap$selection, use.names = FALSE))
}

#' The Isolates a Saved Plot Shows
#'
#' @param plot A plot from `analysis_store$get_plot()`.
#' @return Character vector, or `NULL` when it cannot be told (plots saved
#'   before either record existed).
#' @export
plot_isolates <- function(plot) {
  rec <- parse_record(plot$data_json)
  if (!is.null(rec)) {
    return(rec$isolates)
  }
  json <- plot$inputs_json
  if (!is.character(json) || length(json) != 1 || is.na(json)) {
    return(NULL)
  }
  snap <- tryCatch(
    parse_json(json, simplifyVector = TRUE),
    error = or_log("Reading a plot's settings")
  )
  if (!is.list(snap)) {
    return(NULL)
  }
  set <- snap$selection_resolved %||% snap$selection
  if (is.null(set)) NULL else as.character(unlist(set, use.names = FALSE))
}

#' How a Saved Plot Differs from What It Would Show Now
#'
#' @param plot A plot from `analysis_store$get_plot()`.
#' @param current Character vector of the isolates its Analysis stands for now.
#' @param state Function returning the result of [read_state()], or `NULL`. Only
#'   called for a plot that has a data record.
#' @param fixed_selection `TRUE` when the Analysis fixes which isolates its
#'   plots are about. Without one it stands for the whole database, and a plot
#'   the user narrowed by hand with "Choose isolates" is then compared with its
#'   own stored selection instead: it was never about the isolates it leaves
#'   out, so counting them as "added" marked it out of date the moment it was
#'   saved (PB-122). A plot of all isolates is unaffected, so newly typed
#'   isolates still count as added.
#' @return Character vector, one phrase per kind of change; empty when the plot
#'   is up to date, or nothing is known about its data.
#' @export
plot_changes <- function(
  plot,
  current,
  state = function() NULL,
  fixed_selection = FALSE
) {
  shown <- plot_isolates(plot)
  if (is.null(shown) || is.null(current)) {
    return(character(0))
  }
  # Narrowed to what the plot showed, not to the stored restriction itself:
  # the two can disagree (a restriction that resolved to more than it names),
  # and only the isolates the plot actually drew can go missing from it.
  if (!isTRUE(fixed_selection) && !is.null(plot_selection(plot))) {
    current <- intersect(current, shown)
  }
  rec <- parse_record(plot$data_json)
  changes <- if (!is.null(rec)) data_changes(rec, state())
  added <- setdiff(current, shown)
  dropped <- setdiff(shown, c(current, changes$removed, REMOVED))
  c(
    if (length(added)) paste(.count(added), "added"),
    if (length(dropped)) paste(.count(dropped), "no longer selected"),
    describe_changes(changes)
  )
}
