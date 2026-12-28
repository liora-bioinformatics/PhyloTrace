# app/view/analysis_dashboard/group.R
# Tier 2: one Analysis container. Holds the saved Plot boxes and notes (see
# note.R) for a single `analysis_id` and offers "Add Plot" (which hands off to Visualization).
#
# Data-driven like the item tier: the plot list comes from the database and is
# refreshed when the `analyses` revision advances (app/logic/db_events.R).
# A plot's item server is created
# exactly once (tracked in `instantiated`); deleted plots simply stop rendering.
# Servers persist across database reloads and re-read `db_path()` reactively, so
# reusing a container id for a different database is safe.

box::use(
  shiny[
    NS,
    actionButton,
    div,
    icon,
    isolate,
    modalButton,
    modalDialog,
    moduleServer,
    observe,
    observeEvent,
    outputOptions,
    reactive,
    reactiveVal,
    removeModal,
    renderUI,
    req,
    setProgress,
    showModal,
    showNotification,
    span,
    tagAppendAttributes,
    tagList,
    tags,
    textInput,
    uiOutput,
    withProgress,
  ],
  bslib[
    card,
    card_body,
    card_header,
    layout_column_wrap,
  ],
  rlang[`%||%`],
  shinyWidgets[pickerInput, pickerOptions],
)
box::use(
  app / view / analysis_dashboard / item,
  app / view / analysis_dashboard / note,
  app / view / file_dialog,
  app / view / report,
  app / logic / analysis_data[parse_record, plot_changes, plot_isolates],
  app / logic / analysis_store,
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / db_export[export_analysis],
  app / logic / database_functions[AMR_ABSENT, append_amr, append_classical_mlst],
  app / logic / clusters[append_cluster],
  app / logic / custom_fields[append_custom],
  app / logic / db_store,
  app / logic / field_labels[grouped_field_choices],
  app / logic / overview_ui[copies_note],
  app / logic / report_analysis[
    analysis_report,
    elements,
    note_element,
    plot_element,
  ],
)

# The variables the isolate table of a report starts with, where recorded.
REPORT_FIELDS <- c(
  "sample_collection_date",
  "geo_loc_name_country",
  "geo_loc_name_city",
  "source",
  "mlst_st"
)

# One row of `list_plots()` as a list, or NULL.
plot_of <- function(plots, id) {
  i <- match(id, plots$id)
  if (!is.na(i)) as.list(plots[i, ])
}

# A reactive whose dependents are only invalidated when its value differs.
# Ahead of the other observers and the outputs, so none sees the old value.
steady <- function(read) {
  value <- reactiveVal()
  observe(value(read()), priority = 100)
  value
}

#' @export
ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("group_card_layout"))
}

#' @export
server <- function(
  id,
  analysis_id,
  db_path = shiny::reactive(NULL),
  db_rev = db_events$new_bus(),
  store = db_store$new_store(db_path = db_path, db_rev = db_rev),
  on_add_plot = function(analysis_id) NULL,
  on_open_plot = function(plot_id) NULL,
  on_edit_settings = function(analysis_id) NULL,
  session_reset = shiny::reactive(0L)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # This Analysis's row (for its name) and its plots, read again on any change
    # to any Analysis. steady(): what depends on them is only redone when they
    # differ, so a change to one plot redraws one box.
    analysis_row <- steady(function() {
      db_events$depend(db_rev, "analyses")
      guard_db_read(
        "Loading saved Analyses",
        analysis_store$get_analysis(db_path(), analysis_id)
      )
    })

    plots <- steady(function() {
      db_events$depend(db_rev, "analyses")
      guard_db_read(
        "Loading saved plots",
        analysis_store$list_plots(db_path(), analysis_id)
      )
    })

    # Finalized: everything below can be looked at and exported, not changed.
    # The store refuses such writes itself; this only takes the controls away.
    locked <- steady(function() {
      at <- analysis_row()$finalized
      !is.null(at) && !is.na(at)
    })

    notes <- note$server("notes", analysis_id, db_path, db_rev, locked)

    # The isolate set this Analysis resolves to *right now*: its restriction if
    # it has one, otherwise every isolate currently in the database. Computed
    # once here and handed to each plot card, so a card can tell whether it was
    # built from a different set (changed restriction, or isolates added to the
    # database since) without each one re-querying.
    # Isolates removed from the database are not part of it: a restriction keeps
    # naming them, so without this no plot would be flagged after a removal.
    # The restriction lives on the Analysis row;
    # store$isolates() supplies the fallback and carries its own dependency on
    # the `isolates` domain. Reading the pool through the store rather than
    # querying `mlst` here is what keeps this in step with the rest of the app:
    # the direct query this used to make declared `analyses` only, so a typing
    # run - which bumps `isolates`, never `analyses` - left it holding the
    # pre-run pool.
    current_isolates <- steady(function() {
      row <- analysis_row()
      restriction <- if (is.null(row)) {
        NULL
      } else {
        analysis_store$parse_selection(row$isolate_selection)
      }
      if (is.null(restriction)) {
        store$isolates()
      } else {
        intersect(restriction, store$isolates())
      }
    })

    # Whether this Analysis fixes which isolates its plots are about. Without
    # one it stands for the whole database, and a plot narrowed by hand is then
    # judged against its own selection (PB-122, see analysis_data$plot_changes).
    analysis_fixed <- steady(function() {
      !is.na(analysis_row()$isolate_selection %||% NA)
    })

    # Isolates added to (or removed from) the database since this Analysis was
    # set up. Only meaningful once a universe was recorded.
    #
    # Same dependency correction as above, and it matters more here: reporting
    # drift is this reactive's entire purpose, so missing the one signal that
    # says the isolate pool moved made it silently useless after a typing run.
    universe_drift <- reactive({
      row <- analysis_row()
      recorded <- if (is.null(row)) {
        NULL
      } else {
        analysis_store$parse_selection(row$isolate_universe)
      }
      if (is.null(recorded)) {
        return(NULL)
      }
      now <- store$isolates()
      added <- setdiff(now, recorded)
      removed <- setdiff(recorded, now)
      if (!length(added) && !length(removed)) {
        return(NULL)
      }
      list(added = added, removed = removed)
    })

    # Instantiate an item server once per plot id it hasn't been seen for.
    instantiated <- reactiveVal(integer(0))
    observe({
      ids <- plots()$id
      isolate({
        new_ids <- setdiff(ids, instantiated())
        for (pid in new_ids) {
          local({
            this_pid <- pid
            item$server(
              id = paste0("box_", this_pid),
              plot_id = this_pid,
              plot_row = steady(function() plot_of(plots(), this_pid)),
              db_path = db_path,
              db_rev = db_rev,
              on_open = on_open_plot,
              analysis_isolates = current_isolates,
              analysis_fixed = analysis_fixed,
              data_state = store$state,
              locked = locked,
              report_toggle = function() {
                report_dialog$toggle(plot_element(this_pid))
              },
              session_reset = session_reset
            )
          })
        }
        if (length(new_ids)) {
          instantiated(c(instantiated(), new_ids))
        }
      })
    })

    # "Add Plot" hands off to the Visualization module for this Analysis.
    observeEvent(input$add_box_btn, {
      on_add_plot(analysis_id)
    })

    # The pencil opens the Analysis settings (name / description /
    # isolate selection), which the dashboard tier owns.
    observeEvent(input$toggle_group_edit, {
      on_edit_settings(analysis_id)
    })

    observeEvent(input$trigger_delete_group, {
      row <- analysis_row()
      showModal(modalDialog(
        title = "⚠️ Delete Analysis",
        paste0(
          "Permanently delete '",
          if (is.null(row)) "this analysis" else row$name,
          "' and all its saved plots and notes? This cannot be undone."
        ),
        copies_note(db_path()),
        footer = list(
          actionButton(
            ns("confirm_delete_group"),
            "Delete Analysis",
            class = "btn-danger"
          ),
          modalButton("Cancel")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_delete_group, {
      removeModal()
      deleted <- guard_db(
        "Deleting the Analysis",
        analysis_store$delete_analysis(db_path(), analysis_id)
      )
      if (db_failed(deleted)) {
        return()
      }
      db_events$bump(db_rev, "analyses")
    })

    # The complete rows of this Analysis's plots, as a list.
    full_plots <- function() {
      lapply(plots()$id, function(i) plot_of(plots(), i))
    }

    # ---------------------------------------------------------- finalize ---
    observeEvent(input$finalize, {
      outdated <- guard_db("Loading saved plots", {
        sum(vapply(
          full_plots(),
          function(p) {
            length(plot_changes(
              p, current_isolates(), store$state, analysis_fixed()
            )) > 0L
          },
          logical(1)
        ))
      })
      if (db_failed(outdated)) {
        return()
      }
      showModal(modalDialog(
        title = "Finalize Analysis",
        "Locks the settings, plots and notes until the Analysis is reopened.",
        if (outdated > 0L) {
          div(
            class = "ad-drift-note mt-2",
            icon("triangle-exclamation"),
            sprintf(
              " The data behind %d plot%s has changed.",
              outdated,
              if (outdated == 1L) "" else "s"
            )
          )
        },
        # allow-free-text: display text (isExemptFromCharset, app/js/index.js).
        div(
          class = "allow-free-text mt-3",
          tagAppendAttributes(
            textInput(ns("finalize_by"), "Finalized by", width = "100%"),
            maxlength = analysis_store$NAME_MAX_CHARS,
            .cssSelector = "input"
          )
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_finalize"), "Finalize", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_finalize, {
      by <- trimws(input$finalize_by %||% "")
      if (!nzchar(by)) {
        showNotification("Enter a name.", type = "warning")
        return()
      }
      done <- guard_db(
        "Finalizing the Analysis",
        analysis_store$finalize_analysis(db_path(), analysis_id, by)
      )
      if (db_failed(done)) {
        return()
      }
      removeModal()
      db_events$bump(db_rev, "analyses")
    })

    observeEvent(input$reopen, {
      showModal(modalDialog(
        title = "Reopen Analysis",
        "Allows changes again. The history keeps a record of it.",
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_reopen"), "Reopen", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_reopen, {
      removeModal()
      done <- guard_db(
        "Reopening the Analysis",
        analysis_store$reopen_analysis(db_path(), analysis_id)
      )
      if (!db_failed(done)) {
        db_events$bump(db_rev, "analyses")
      }
    })

    # Whether a finalized Analysis is still what was finalized.
    intact <- reactive({
      analysis_row()
      # Any change is an occasion to look: the file may have been edited outside.
      db_events$depend(db_rev, "analyses")
      guard_db_read(
        "Checking the Analysis",
        analysis_store$seal_intact(db_path(), analysis_id)
      )
    })

    # ----------------------------------------------------------- history ---
    observeEvent(input$history, {
      log <- guard_db(
        "Loading the history",
        analysis_store$analysis_history(db_path(), analysis_id)
      )
      if (db_failed(log)) {
        return()
      }
      showModal(div(class = "scroll-modal", modalDialog(
        title = "History",
        if (!nrow(log)) {
          "Nothing recorded yet."
        } else {
          tags$table(
            class = "table table-sm ad-history",
            tags$tbody(lapply(seq_len(nrow(log)), function(i) {
              tags$tr(tags$td(log$at[i]), tags$td(log$event[i]))
            }))
          )
        },
        footer = modalButton("Close"),
        size = "l",
        easyClose = TRUE
      )))
    })

    # What the Analysis is about: the isolates of the given plots, plus its own
    # set where a plot does not say which it shows, or there is no plot to go by.
    # `here` are those still in the database, `missing` the others. Isolates whose
    # names were taken out of the plots are neither.
    covered_isolates <- function(saved) {
      shown <- lapply(saved, plot_isolates)
      fixed <- analysis_fixed()
      wanted <- unique(c(
        unlist(shown),
        if (fixed || !length(shown) || any(lengths(shown) == 0L)) {
          current_isolates()
        }
      ))
      here <- intersect(wanted, store$isolates())
      list(here = here, missing = setdiff(wanted, c(here, analysis_store$REMOVED)))
    }

    # ------------------------------------------------------------ report ---
    # Every variable the isolate table of a report can show.
    report_metadata <- function() {
      path <- db_path()
      append_cluster(
        append_custom(
          append_amr(
            append_classical_mlst(store$metadata(), path),
            path,
            absent = AMR_ABSENT
          ),
          path
        ),
        path
      )
    }

    # An empty picker arrives as NULL, just as one never shown.
    fields_shown <- FALSE

    report_dialog <- report$server(
      "report",
      title = "Analysis report",
      elements = function() {
        els <- guard_db(
          "Preparing the report",
          elements(plots(), notes(), analysis_store$plot_images(db_path(), analysis_id))
        )
        if (!db_failed(els)) els
      },
      extras = function(ns, input) {
        meta <- guard_db("Preparing the report", report_metadata())
        if (db_failed(meta) || is.null(meta)) {
          return(list())
        }
        recorded <- names(meta)[vapply(
          meta,
          function(x) any(!is.na(x) & nzchar(as.character(x))),
          logical(1)
        )]
        fields <- setdiff(recorded, "isolate")
        # As last chosen; the first time, what most readers ask for.
        chosen <- if (fields_shown) isolate(input$fields) else REPORT_FIELDS
        fields_shown <<- TRUE
        list(isolates = pickerInput(
          ns("fields"),
          label = NULL,
          choices = grouped_field_choices(
            fields,
            mlst_cols = intersect(attr(meta, "mlst_cols"), fields),
            amr_cols = intersect(attr(meta, "amr_cols"), fields),
            custom_cols = intersect(attr(meta, "custom_cols"), fields)
          ),
          selected = chosen,
          multiple = TRUE,
          width = "100%",
          options = pickerOptions(
            actionsBox = TRUE,
            liveSearch = TRUE,
            selectedTextFormat = "count > 3",
            countSelectedText = "{0} variables",
            noneSelectedText = "Isolate names only"
          )
        ))
      },
      build = function(selected, input) {
        plan <- guard_db("Preparing the report", {
          saved <- full_plots()
          names(saved) <- plots()$id
          # Of the plots in the report: another may show isolates left out on
          # purpose.
          isolates <- covered_isolates(
            saved[plot_element(plots()$id) %in% selected]
          )
          meta <- report_metadata()
          fields <- c("isolate", intersect(input$fields, names(meta)))
          analysis_report(
            list(
              db_path = db_path(),
              analysis = analysis_row(),
              intact = !locked() || intact(),
              plots = plots(),
              notes = notes(),
              isolates = isolates$here,
              missing = isolates$missing,
              metadata = meta[meta$isolate %in% isolates$here, fields, drop = FALSE],
              changes = lapply(saved, function(p) {
                plot_changes(p, current_isolates(), store$state, analysis_fixed())
              })
            ),
            selected
          )
        })
        if (!db_failed(plan)) plan
      },
      filename = function() {
        paste0(file_stem(), "_report_", Sys.Date(), ".html")
      },
      reset = reactive(list(db_path(), session_reset()))
    )

    # The Analysis's name as part of a file name.
    file_stem <- function() {
      gsub("[^A-Za-z0-9._-]+", "_", analysis_row()$name %||% "analysis")
    }

    # ------------------------------------------------------------ export ---
    export_path <- file_dialog$server(
      "export",
      mode = "save",
      title = "Export Analysis",
      default_name = file_stem,
      hint = paste(
        "A database with this Analysis and all data of its isolates.",
        "Its plots can be redrawn from it at any time."
      ),
      overwrite = TRUE,
      start = function() dirname(db_path()),
      remember = "analysis_export",
      reset = session_reset
    )

    observeEvent(export_path(), {
      req(export_path())
      out <- guard_db("Exporting the Analysis", {
        saved <- full_plots()
        isolates <- covered_isolates(saved)
        withProgress(message = "Exporting the Analysis", {
          res <- export_analysis(
            db_path(),
            export_path(),
            analysis_id,
            isolates$here,
            progress = function(frac, msg) setProgress(frac, detail = msg)
          )
        })
        list(
          n = res$n_isolates,
          missing = length(isolates$missing),
          staged = any(vapply(
            saved,
            function(p) length(parse_record(p$data_json)$staged) > 0L,
            logical(1)
          ))
        )
      })
      if (db_failed(out)) {
        return()
      }
      showNotification(
        sprintf(
          "Analysis exported with %d isolate%s to %s.",
          out$n,
          if (out$n == 1L) "" else "s",
          basename(export_path())
        ),
        type = "message",
        duration = 8
      )
      left_out <- c(
        if (out$missing > 0L) {
          sprintf(
            "%d isolate%s no longer in the database (the exported Analysis still names %s)",
            out$missing,
            if (out$missing == 1L) "" else "s",
            if (out$missing == 1L) "it" else "them"
          )
        },
        if (out$staged) "imported typing results"
      )
      if (length(left_out)) {
        showNotification(
          paste0("Not included: ", paste(left_out, collapse = ", "), "."),
          type = "warning",
          duration = NULL
        )
      }
    })

    output$group_card_layout <- renderUI({
      row <- analysis_row()
      # Analysis was deleted: render nothing (dashboard drops it on refresh).
      if (is.null(row)) {
        return(NULL)
      }

      ids <- plots()$id
      box_uis <- lapply(ids, function(i) {
        item$ui(ns(paste0("box_", i)))
      })

      # A list, empty when locked: a NULL would still take up a grid cell.
      add_card_placeholder <- if (!locked()) list(div(
        class = "ad-add-stack",
        actionButton(
          ns("add_box_btn"),
          "Add Plot",
          icon = icon("plus"),
          class = "add-box"
        ),
        note$add_button(ns("notes"))
      ))

      name_content <- tags$strong(row$name)
      edit_icon <- icon("pencil")

      card(
        card_header(
          div(
            class = "ad-group-header",
            span(class = "ad-group-name", title = row$name, name_content),
            div(
              class = "ad-group-meta",
              span(paste("Created:", row$created)),
              " | ",
              span(paste("Last Modified:", row$modified)),
              {
                raw <- row$isolate_selection
                if (!is.null(raw) && length(raw) == 1 && !is.na(raw)) {
                  n <- length(analysis_store$parse_selection(raw))
                  span(
                    class = "ad-static-badge",
                    icon("lock"),
                    sprintf(" %d fixed isolate%s", n, if (n == 1) "" else "s")
                  )
                }
              },
              if (locked()) {
                ok <- intact()
                span(
                  class = if (ok) "ad-final-badge" else "ad-final-badge is-broken",
                  title = if (!ok) {
                    "The database file was edited outside PhyloTrace."
                  },
                  icon(if (ok) "circle-check" else "triangle-exclamation"),
                  if (ok) {
                    sprintf(" Finalized %s by %s", row$finalized, row$finalized_by)
                  } else {
                    " Changed after it was finalized"
                  }
                )
              }
            ),
            div(
              class = "ad-group-header-actions",
              actionButton(
                ns("history"),
                label = NULL,
                icon = icon("clock-rotate-left"),
                class = "btn-sm btn-light",
                title = "History"
              ),
              report$button(ns("report"), class = "btn-sm btn-light"),
              file_dialog$ui(
                ns("export"),
                "Export",
                "share-from-square",
                class = "btn-sm btn-light"
              ),
              if (locked()) {
                actionButton(
                  ns("reopen"),
                  "Reopen",
                  icon = icon("lock-open"),
                  class = "btn-sm btn-light"
                )
              } else {
                tagList(
                  actionButton(
                    ns("finalize"),
                    "Finalize",
                    icon = icon("lock"),
                    class = "btn-sm btn-light"
                  ),
                  actionButton(
                    ns("toggle_group_edit"),
                    label = NULL,
                    icon = edit_icon,
                    class = "btn-sm btn-light",
                    title = "Analysis settings"
                  ),
                  actionButton(
                    ns("trigger_delete_group"),
                    "Delete Analysis",
                    icon = icon("folder-minus"),
                    class = "btn-sm btn-danger"
                  )
                )
              }
            )
          )
        ),
        card_body(
          if (
            !is.null(row$description) &&
              length(row$description) == 1 &&
              !is.na(row$description) &&
              nzchar(row$description)
          ) {
            div(class = "ad-group-description", row$description)
          },
          # The database gained/lost isolates since this Analysis was set up.
          # Relevant even for an unrestricted Analysis: its plots were built
          # from a smaller set than "all isolates" now resolves to.
          {
            drift <- universe_drift()
            if (!is.null(drift)) {
              parts <- c(
                if (length(drift$added)) {
                  sprintf(
                    "%d new isolate%s in the database",
                    length(drift$added),
                    if (length(drift$added) == 1) "" else "s"
                  )
                },
                if (length(drift$removed)) {
                  sprintf(
                    "%d isolate%s removed",
                    length(drift$removed),
                    if (length(drift$removed) == 1) "" else "s"
                  )
                }
              )
              div(
                class = "ad-drift-note",
                icon("triangle-exclamation"),
                sprintf(
                  " %s since this Analysis was set up.%s",
                  paste(parts, collapse = " and "),
                  if (locked()) {
                    ""
                  } else {
                    " Reopen its settings to take them into account."
                  }
                )
              )
            }
          },
          layout_column_wrap(
            width = "250px",
            !!!c(
              note$cards(ns("notes"), notes(), locked(), function(note_id) {
                report_dialog$toggle(note_element(note_id))
              }),
              box_uis,
              add_card_placeholder
            )
          )
        )
      )
    })

    # Eager like the dashboard's own outputs: rendered while the database
    # loads, behind its loading overlay (app/main.R), rather than only once
    # the dashboard tab is first shown. A hidden output is suspended by
    # default, so each nesting level (this card, then every plot box in it)
    # would otherwise cost its own round trip after the tab opens.
    outputOptions(output, "group_card_layout", suspendWhenHidden = FALSE)
  })
}
