# app/logic/cluster_watch.R
#
# Cluster alerts: what a saved cluster definition says about isolates that have
# just arrived.
#
# This is the part of integrated genomic surveillance that a stored assignment
# alone does not give. `app/logic/clusters.R` can say what the clusters are; it
# says so only when somebody opens the panel and presses Save, and until then
# the stored `cluster_t10` describes the collection as it was. Every
# established platform closes that gap the same way - SeqSphere compares each
# newly imported sample against the whole database and raises a *cluster
# alert*; MIMOSA and SIEGA do the same with configurable triggers - and the
# word is theirs, not ours.
#
# Two decisions worth stating, because both could reasonably have gone the
# other way.
#
# **A saved definition is the opt-in.** There is no separate "watch this"
# switch. Saving a definition is already a declaration that this is the
# distance this laboratory works at, which is exactly what an alert needs to
# know, and a second switch would only let the two drift apart. A database with
# no saved definition is watched for nothing and pays nothing.
#
# **The run is saved, not only reported.** Re-running a definition over new
# isolates is the ordinary case the nomenclature was built for: labels inherit,
# a grown cluster keeps its name, and the history records what the data did. If
# the alert only reported, the stored variable would be stale from the moment
# of the import and the user would have to go and press Save to fix it - which
# is the step that gets skipped. Nothing here *redefines* anything - the
# definition's own parameters are re-used unchanged, and only a user changing
# the gate or the policy can do that, which still asks first. It can still
# retire a label, because a cluster whose isolates have all been removed has
# stopped existing and leaving its name current would be the lie. Every
# retirement is named in the dialog, and so is every cluster that merely came
# out smaller - neither survives a diff of two assignments, because the
# isolates that would show it are no longer in either.

box::use(
  shiny,
  stats[setNames],
  utils[head],
)

box::use(
  app / logic / clusters[
    CLUSTER_NA_LABELS,
    cluster_column,
    cluster_runs,
    load_clusters,
    save_clusters,
  ],
  app / logic / cgmlst_overview[load_cgmlst_overview],
  app / logic / db_import[isolate_profile_hashes],
  app / logic / logging[log_event, or_log],
  app / logic / overview_ui[hint_icon],
  app / logic / phylo[compute_distance],
)

# Labels, as `clusters.R` mints them. Repeated rather than imported because the
# two sentinels `load_clusters()` can also put in a cell ("Unclustered", "Not
# clustered (incomplete)") are not labels, and this is the cheapest way to say
# which of the three a cell holds.
.LABEL_RE <- "^PT-[0-9]{4,9}$"

#' Events a watch can report, worst first.
#'
#' Ordered by how much they should interrupt someone: a cluster that did not
#' exist is the thing surveillance is for; two that merged redraw a boundary
#' already in a report; one that merely grew is routine but still the single
#' most common way an outbreak announces itself. `split` and `shrunk` follow a
#' removal: a part of a cluster under a new label, and isolates left in no
#' cluster. `retired` closes the set so a label leaving the assignment is never
#' silent.
#'
#' @export
WATCH_EVENTS <- c("new", "merged", "grown", "split", "shrunk", "retired")

#' How each event reads as a badge, and after a count.
#'
#' Only `new` names a thing and so has a plural; the others are what the
#' cluster did, and "2 grew" needs none.
#' @export
WATCH_LABELS <- c(
  new = "new cluster",
  merged = "merged",
  grown = "grew",
  split = "split off",
  shrunk = "shrank",
  retired = "retired"
)

#' @rdname WATCH_LABELS
#' @export
WATCH_LABELS_PLURAL <- c(
  new = "new clusters",
  merged = "merged",
  grown = "grew",
  split = "split off",
  shrunk = "shrank",
  retired = "retired"
)

# isolate -> label for the clustered isolates of one definition. The two
# sentinels and any value a hand-edited file put there are dropped: this map
# answers "which cluster is this isolate in", and "none" is not a cluster.
.assignment <- function(db_path, threshold) {
  none <- setNames(character(0), character(0))
  got <- load_clusters(db_path)
  col <- cluster_column(threshold)
  if (is.null(got) || !col %in% names(got)) {
    return(none)
  }
  value <- as.character(got[[col]])
  keep <- !is.na(value) & grepl(.LABEL_RE, value)
  if (!any(keep)) {
    return(none)
  }
  setNames(value[keep], as.character(got$isolate)[keep])
}

#' What changed between two assignments of the same definition.
#'
#' Pure, so the classification can be tested without a database.
#'
#' `joined` counts isolates that carried no label before - newly typed ones and
#' ones that were in no cluster - never ones that merely changed label in a
#' merge. That is the surveillance question: an isolate moving from PT-0012 to
#' PT-0007 because the two joined is a renaming, while an isolate entering a
#' cluster from outside is a case the cluster did not have.
#'
#' @param before,after Named character vectors, isolate -> label.
#' @return Data frame of `event`, `label`, `isolates`, `joined` (count),
#'   `was` (how many the cluster held at the last run, `NA` unless something
#'   outside this comparison filled it in - see [watch_clusters()]),
#'   `absorbed` (comma-separated labels, `""` when none; for a `split` the one
#'   it came from) and `members` (comma-separated isolate names that joined, or
#'   for `shrunk` that left, `""` when none), ordered by
#'   [WATCH_EVENTS] and then by how many isolates joined.
#' @export
assignment_diff <- function(before, after) {
  was <- unique(unname(before))
  rows <- list()

  for (label in unique(unname(after))) {
    members <- names(after)[after == label]
    joined <- setdiff(members, names(before))
    absorbed <- setdiff(unique(unname(before[intersect(members, names(before))])), label)
    left <- setdiff(names(before)[before == label], names(after))
    if (length(left)) {
      rows[[length(rows) + 1L]] <- data.frame(
        event = "shrunk",
        label = label,
        isolates = length(members),
        joined = 0L,
        was = NA_integer_,
        absorbed = "",
        members = paste(sort(left), collapse = ", "),
        stringsAsFactors = FALSE
      )
    }
    event <- if (!label %in% was) {
      if (length(absorbed)) "split" else "new"
    } else if (length(absorbed)) {
      "merged"
    } else if (length(joined)) {
      "grown"
    } else {
      next
    }
    rows[[length(rows) + 1L]] <- data.frame(
      event = event,
      label = label,
      isolates = length(members),
      joined = length(joined),
      was = NA_integer_,
      absorbed = paste(sort(absorbed), collapse = ", "),
      members = paste(sort(joined), collapse = ", "),
      stringsAsFactors = FALSE
    )
  }

  for (label in setdiff(was, unique(unname(after)))) {
    rows[[length(rows) + 1L]] <- data.frame(
      event = "retired",
      label = label,
      isolates = 0L,
      joined = 0L,
      was = NA_integer_,
      absorbed = "",
      members = "",
      stringsAsFactors = FALSE
    )
  }

  if (!length(rows)) {
    return(.no_rows())
  }
  out <- do.call(rbind, rows)
  out[order(match(out$event, WATCH_EVENTS), -out$joined, out$label), , drop = FALSE]
}

.no_rows <- function() {
  data.frame(
    event = character(0),
    label = character(0),
    isolates = integer(0),
    joined = integer(0),
    was = integer(0),
    absorbed = character(0),
    members = character(0),
    stringsAsFactors = FALSE
  )
}

#' Re-run every saved cluster definition and report what changed.
#'
#' Call it after isolates have been added or removed and the database is consistent again
#' - the same moment `db_events$bump()` is called for `isolates`, never during
#' a typing run, when pyMLST is still writing from another process.
#'
#' A definition that fails to run does not stop the others and does not stop
#' the caller: it comes back as an entry carrying `error`, because a watch that
#' silently skipped a definition would be worse than one that says it could
#' not look.
#'
#' @param db_path Character path to the database.
#' @param dist_fn Function with `phylo$compute_distance()`'s signature.
#' @return List, one entry per saved definition that has something to report,
#'   each with `threshold`, `column`, `min_completeness`, `na_policy`,
#'   `policy_label`, `clusters` (count after the run), `events` (the frame
#'   [assignment_diff()] returns, with the labels the run itself reported
#'   retired or shrunk folded in - neither is visible to a diff of two
#'   assignments once the isolates are gone) and `error` (`NA` unless the run
#'   failed). Empty when nothing is saved or nothing changed.
#' @export
watch_clusters <- function(db_path, dist_fn = compute_distance) {
  runs <- cluster_runs(db_path)
  if (!is.data.frame(runs) || !nrow(runs)) {
    return(list())
  }

  # Lowest distance first, so the report reads from the tightest definition
  # outwards - the order an investigator narrows in.
  runs <- runs[order(runs$threshold), , drop = FALSE]

  # Read once for all of them. A failure here is left to each definition's own
  # run, which reads again and reports what went wrong.
  overview <- tryCatch(
    load_cgmlst_overview(db_path),
    error = or_log("Reading the cgMLST overview")
  )
  keys <- tryCatch(
    isolate_profile_hashes(db_path),
    error = or_log("Reading the profile hashes")
  )
  shared <- .remember(dist_fn)
  out <- lapply(seq_len(nrow(runs)), function(i) {
    .watch_one(db_path, runs[i, , drop = FALSE], shared, overview, keys)
  })
  Filter(function(x) !is.null(x), out)
}

# `dist_fn`, computing each matrix once: definitions usually differ in their
# distance only, and the matrix is most of what a run costs.
.remember <- function(dist_fn) {
  seen <- list()
  function(...) {
    args <- list(...)
    for (entry in seen) {
      if (identical(entry$args, args)) {
        return(entry$value)
      }
    }
    value <- dist_fn(...)
    seen[[length(seen) + 1L]] <<- list(args = args, value = value)
    value
  }
}

.watch_one <- function(db_path, run, dist_fn, overview = NULL, keys = NULL) {
  threshold <- run$threshold[[1]]
  head <- list(
    threshold = threshold,
    column = cluster_column(threshold),
    min_completeness = run$min_completeness[[1]],
    na_policy = run$na_policy[[1]],
    policy_label = unname(CLUSTER_NA_LABELS[[run$na_policy[[1]]]]),
    clusters = run$clusters[[1]],
    events = .no_rows(),
    error = NA_character_
  )

  before <- tryCatch(
    .assignment(db_path, threshold),
    error = or_log("Reading the stored clusters")
  )
  if (is.null(before)) {
    head$error <- "The stored assignment could not be read."
    return(head)
  }

  saved <- tryCatch(
    save_clusters(
      db_path,
      threshold,
      run$min_completeness[[1]],
      run$na_policy[[1]],
      dist_fn = dist_fn,
      overview = overview,
      keys = keys
    ),
    error = function(e) e
  )
  if (inherits(saved, "error")) {
    head$error <- conditionMessage(saved)
    return(head)
  }

  head$clusters <- saved$clusters[[1]]
  head$events <- assignment_diff(before, .assignment(db_path, threshold))

  # A label whose every isolate was removed is invisible to the diff: the
  # member rows that named it went with the isolates, so it is in neither
  # assignment and `assignment_diff()` has nothing to compare. The run itself
  # knows - it is what retired the label - so take the answer from there
  # rather than leave a cluster's disappearance off the one report that exists
  # to say a cluster changed.
  gone <- as.character(attr(saved, "retired"))
  vanished <- setdiff(
    gone[!is.na(gone)],
    head$events$label[head$events$event == "retired"]
  )
  if (length(vanished)) {
    head$events <- rbind(head$events, .retired_rows(vanished))
  }

  # The same blindness one step short of it: a cluster that lost some of its
  # isolates to a removal rather than all of them. Those isolates are in
  # neither assignment either, so a cluster of three that is now two looked
  # to the diff exactly like one that had always been two - and the alert
  # stayed silent on a removal while reporting one that emptied a cluster
  # completely. The run counted the reduction against the size it had stored;
  # it fills in a row the diff already made, or adds one where it made none.
  head$events <- .with_shrinkage(head$events, attr(saved, "shrank"))

  if (!nrow(head$events)) {
    return(NULL)
  }
  head$events <- head$events[
    order(match(head$events$event, WATCH_EVENTS), -head$events$joined, head$events$label), ,
    drop = FALSE
  ]
  head
}

# `shrank` is `save_clusters()`'s record of which kept labels came out smaller
# (`label`, `now`, `was`). A label the diff already reports as shrunk - some
# surviving isolate left it too - keeps that row and gains the figure, so one
# cluster is never two rows of the same dialog.
.with_shrinkage <- function(events, shrank) {
  if (!is.data.frame(shrank) || !nrow(shrank)) {
    return(events)
  }
  for (i in seq_len(nrow(shrank))) {
    at <- which(events$event == "shrunk" & events$label == shrank$label[[i]])
    if (length(at)) {
      events$was[at] <- shrank$was[[i]]
      next
    }
    events <- rbind(events, data.frame(
      event = "shrunk",
      label = shrank$label[[i]],
      isolates = shrank$now[[i]],
      joined = 0L,
      was = shrank$was[[i]],
      absorbed = "",
      members = "",
      stringsAsFactors = FALSE
    ))
  }
  events
}

# The `retired` rows of an events frame, for labels the diff could not see.
.retired_rows <- function(labels) {
  data.frame(
    event = "retired",
    label = labels,
    isolates = 0L,
    joined = 0L,
    was = NA_integer_,
    absorbed = "",
    members = "",
    stringsAsFactors = FALSE
  )
}

#' One line per definition, for a toast or a log.
#'
#' @param watch A [watch_clusters()] result.
#' @return Character vector, one entry per definition.
#' @export
watch_summary <- function(watch) {
  vapply(
    watch,
    function(w) {
      if (!is.na(w$error)) {
        return(sprintf("\u2264 %d alleles: not checked", w$threshold))
      }
      counts <- table(factor(w$events$event, levels = WATCH_EVENTS))
      counts <- counts[counts > 0L]
      sprintf(
        "\u2264 %d alleles: %s",
        w$threshold,
        paste(
          sprintf(
            "%d %s",
            as.integer(counts),
            ifelse(
              as.integer(counts) == 1L,
              WATCH_LABELS[names(counts)],
              WATCH_LABELS_PLURAL[names(counts)]
            )
          ),
          collapse = ", "
        )
      )
    },
    character(1)
  )
}

# At most this many rows per definition in the dialog, and at most this many
# isolate names in one row. Both are about reading, not about rendering: a
# hundred rows of "grew by one" says less than twelve and a count of the rest,
# and the full detail is in the Clusters panel and the label history, which the
# dialog points at. They also keep a large import from building a dialog taller
# than the scroll area it sits in can usefully hold.
MAX_ROWS <- 12L
MAX_NAMES <- 6L

# `n` of `what`, pluralised.
.count <- function(n, what) sprintf("%d %s%s", n, what, if (n == 1L) "" else "s")

# A joined-isolate list, cut to MAX_NAMES. Returns the names already split, so
# the caller puts them in tags and htmltools escapes them.
.names_of <- function(text) {
  if (!nzchar(text)) {
    return(character(0))
  }
  strsplit(text, ", ", fixed = TRUE)[[1]]
}

# One definition's rows, as a plain table. Deliberately htmltools tags and not
# a DT: every cell here is a label or an isolate name read back out of the
# database file, which may be a colleague's, and tags escape their text
# without anyone having to remember to.
.events_table <- function(events) {
  shown <- head(events, MAX_ROWS)
  rows <- lapply(seq_len(nrow(shown)), function(i) {
    e <- shown[i, ]
    names_ <- .names_of(e$members)
    extra <- max(0L, length(names_) - MAX_NAMES)
    # How big it was, when that is the only thing there is to say: the
    # isolates a removal took are gone from the database, so there are no
    # names to list for them. `isTRUE()` because a frame built before this
    # column existed has no `was` at all.
    was <- if (isTRUE(e$event == "shrunk") && isTRUE(!is.na(e$was))) {
      sprintf("down from %d", e$was)
    }
    detail <- if (nzchar(e$absorbed)) {
      shiny$span(
        if (e$event == "split") "from " else "absorbed ",
        shiny$strong(e$absorbed)
      )
    } else if (length(names_)) {
      shiny$span(
        if (e$event == "shrunk") "left: ",
        paste(head(names_, MAX_NAMES), collapse = ", "),
        if (extra > 0L) shiny$tags$em(sprintf(" +%d more", extra)),
        if (!is.null(was)) sprintf(" \u00b7 %s", was)
      )
    } else if (!is.null(was)) {
      shiny$span(was)
    } else {
      shiny$tags$em("no longer in use")
    }
    shiny$tags$tr(
      shiny$tags$td(shiny$span(
        class = paste0("badge cluster-alert_event is-", e$event),
        unname(WATCH_LABELS[[e$event]])
      )),
      shiny$tags$td(shiny$strong(e$label)),
      shiny$tags$td(if (e$isolates > 0L) e$isolates else "\u2014"),
      shiny$tags$td(class = "cluster-alert_detail", detail)
    )
  })
  shiny$tagList(
    shiny$tags$table(
      class = "table table-sm cluster-alert_table mb-0",
      shiny$tags$thead(shiny$tags$tr(
        shiny$tags$th("Change"),
        shiny$tags$th("Cluster"),
        shiny$tags$th("Isolates"),
        shiny$tags$th("Details")
      )),
      shiny$tags$tbody(rows)
    ),
    if (nrow(events) > MAX_ROWS) {
      shiny$p(
        class = "text-muted small mb-0 mt-1",
        sprintf(
          "and %d more; the Clusters panel lists them all.",
          nrow(events) - MAX_ROWS
        )
      )
    }
  )
}

#' The dialog a watch puts up after an import.
#'
#' A dialog rather than a toast, and put up without being asked for: a toast
#' holding several definitions' worth of changes is unreadable, and anything
#' behind a button is a thing to overlook - which for a cluster alert is the
#' whole failure mode. It is shown only when there is something to say, so it
#' never interrupts an import that changed no cluster.
#'
#' Wrapped in `.scroll-modal`, and both the rows per definition and the names
#' per row are capped, so an import that joins a hundred clusters scrolls
#' inside the dialog instead of growing it past the window.
#'
#' @param watch A [watch_clusters()] result; must not be empty.
#' @return A `div` wrapping a `shiny::modalDialog()`, ready for `showModal()`.
#' @export
watch_modal <- function(watch) {
  joined <- watch_joined(watch)
  failed <- vapply(watch, function(w) !is.na(w$error), logical(1))
  fresh <- sum(vapply(
    watch,
    function(w) sum(w$events$event == "new"),
    integer(1)
  ))

  lead <- if (joined > 0L && fresh > 0L) {
    sprintf(
      "%s joined a cluster, and %s did not exist before.",
      .count(joined, "isolate"),
      .count(fresh, "cluster")
    )
  } else if (joined > 0L) {
    sprintf("%s joined a cluster.", .count(joined, "isolate"))
  } else {
    "No isolate joined a cluster, but the assignment changed."
  }

  shiny$div(
    class = "scroll-modal",
    shiny$modalDialog(
      title = shiny$tagList(
        shiny$icon("triangle-exclamation", class = "text-warning me-2"),
        if (length(watch) == 1L) "Cluster alert" else "Cluster alerts",
        # Not claimed when a definition could not be re-run.
        if (!any(failed)) {
          hint_icon(
            "cluster alerts",
            paste(
              "Each definition listed was re-run and saved, so its variable is",
              "current and every label still means what it did. A threshold is",
              "a triage trigger, not evidence of transmission."
            )
          )
        }
      ),
      size = "l",
      easyClose = TRUE,
      shiny$div(
        class = "custom-modal cluster-alert",
        shiny$p(class = "cluster-alert_lead", lead),
        lapply(watch, function(w) {
          shiny$div(
            class = "cluster-alert_group",
            shiny$p(
              class = "cluster-alert_head",
              shiny$strong(sprintf("\u2264 %d alleles", w$threshold)),
              shiny$span(
                class = "text-muted",
                sprintf(
                  " \u00b7 gate %g%% \u00b7 %s \u00b7 %s",
                  w$min_completeness,
                  w$policy_label,
                  .count(w$clusters, "cluster")
                )
              )
            ),
            if (!is.na(w$error)) {
              shiny$div(
                class = "alert alert-warning p-2 mb-0 small",
                "This definition could not be re-run, so it may no longer ",
                "describe the collection: ",
                shiny$strong(w$error)
              )
            } else {
              .events_table(w$events)
            }
          )
        })
      ),
      # A plain dismiss: the dialog reports, it does not ask anything, and the
      # run it reports on is already written.
      footer = shiny$modalButton("Close")
    )
  )
}

#' How many isolates the watch found a cluster for that had none.
#'
#' The one number worth putting in a headline: everything else is detail about
#' which cluster.
#'
#' @param watch A [watch_clusters()] result.
#' @return Integer.
#' @export
watch_joined <- function(watch) {
  if (!length(watch)) {
    return(0L)
  }
  sum(vapply(watch, function(w) sum(w$events$joined), integer(1)))
}

#' Bring every saved definition up to date, and say what changed.
#'
#' What every change of the isolate pool ends in: typing, a merge, a removal
#' and the notice on opening a database. An addition to those, so no failure of
#' it may take the caller down.
#'
#' @param db_path Character path to the database.
#' @return The [watch_clusters()] result, invisibly.
#' @export
raise_cluster_alerts <- function(db_path) {
  watch <- tryCatch(
    watch_clusters(db_path),
    error = or_log("Updating the cluster definitions", list())
  )
  if (length(watch)) {
    log_event(
      "CLUSTER",
      "phylotrace_cluster_runs",
      paste(watch_summary(watch), collapse = "; ")
    )
    shiny$showModal(watch_modal(watch))
  }
  invisible(watch)
}
