# app/view/analysis_dashboard.R
# Tier 3: the Analysis Dashboard. Lists the Analyses stored in the loaded
# database and lets the user add/navigate them. Each Analysis is a persistent
# container of saved Plots (see group.R / item.R).

box::use(
  bslib[as_fill_carrier, nav_item, nav_menu, nav_panel, tooltip],
  DT[datatable, dataTableProxy, DTOutput, JS, renderDT, selectRows],
  jsonlite[fromJSON, toJSON],
  rlang[`%||%`],
  shiny[
    actionButton,
    dateRangeInput,
    div,
    icon,
    isolate,
    modalButton,
    modalDialog,
    moduleServer,
    NS,
    observe,
    observeEvent,
    outputOptions,
    p,
    reactive,
    reactiveVal,
    removeModal,
    renderUI,
    req,
    showModal,
    showNotification,
    span,
    tagAppendAttributes,
    tagList,
    tags,
    textAreaInput,
    textInput,
    uiOutput,
    updateDateRangeInput,
  ],
  shinyWidgets[pickerInput],
)

box::use(
  app / logic / analysis_store,
  app / logic / db_compat[check_db_loadable],
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / database_functions[append_classical_mlst],
  app / logic / date_bins[date_extent, in_date_range],
  app / logic / db_store,
  app / logic / field_labels[field_labels_for],
  app / logic / field_types[as_date_safe, date_fields],
  app / view / analysis_dashboard / group,
)

#' Analysis Dashboard Navbar Menu
#'
#' The "Analysis Dashboard" entry of the main navbar: a dropdown that lists the
#' Analyses of the loaded database, like the "Database Browser" one lists its
#' interfaces (app/view/database.R). They all share one tab, since an Analysis
#' can also be shown together with the others; its own link in the menu is
#' hidden (main.scss) and the entries of `output$menu` stand in for it.
#'
#' @export
ui <- function(id) {
  ns <- NS(id)

  nav_menu(
    title = "Analysis Dashboard",
    value = "analysis_dashboard_menu",
    nav_item(uiOutput(ns("menu"))),
    as_fill_carrier(nav_panel(
      title = "Analysis Dashboard",
      value = "analysis_dashboard_panel",
      shinyjs::useShinyjs(),
      # .db-section lets main.scss run the tab edge to edge.
      as_fill_carrier(div(
        class = "db-section",
        div(
          class = "ad-page",
          # The setup of an Analysis, in place of the stack while it is open
          # (main.scss hides the stack, so that it keeps its rendered cards).
          uiOutput(ns("setup"), class = "ad-setup-host"),
          # pt-delayed-busy (app/js/delayed-busy.js): a re-render of the stack
          # that runs past a short delay shows a spinner over it rather than
          # cards emptying and refilling one by one; a fast one shows nothing.
          div(
            class = "ad-stack-host pt-delayed-busy",
            div(
              class = "ad-group-stack",
              uiOutput(ns("groups_vertical_stack"))
            ),
            div(
              class = "ad-stack-busy",
              div(class = "spinner-border", role = "status"),
              span(class = "visually-hidden", "Loading analyses")
            )
          )
        )
      ))
    ))
  )
}

# An Analysis's stored isolate_selection JSON as a character vector, or NULL
# when it fixes nothing (i.e. all isolates).
.parse_selection <- function(raw) {
  if (is.null(raw) || length(raw) != 1 || is.na(raw)) {
    return(NULL)
  }
  as.character(fromJSON(raw))
}

# TRUE only for a path that is a genuine PhyloTrace database. A file that merely
# exists is not enough: a database deleted mid-session can be silently recreated
# empty at the same path, and writing the Analyses schema into that junk file
# (as sync_db() would) both masks the problem and corrupts recovery.
.usable_path <- function(path) {
  isTRUE(check_db_loadable(path)$ok)
}

# The navbar menu lists at most this many Analyses.
.MENU_MAX <- 10L

#' @export
server <- function(
  id,
  db_path = shiny::reactive(NULL),
  session_reset = shiny::reactive(0L),
  db_rev = db_events$new_bus(),
  # Wired to whatever db_path/db_rev this call actually received - see
  # database.R's server() for why the default can't just be
  # `db_store$new_store()`.
  store = db_store$new_store(db_path = db_path, db_rev = db_rev)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The Analysis picked in the menu, by id, or "all".
    current_view <- reactiveVal("all")

    # Advances when a pick in the menu should bring the dashboard to the front.
    request_show <- reactiveVal(0L)

    # Requests bubbled up to main.R. Each carries a monotonic `n` so repeated
    # clicks on the same target still fire the downstream observeEvent.
    request_add_plot <- reactiveVal(NULL)
    request_open_plot <- reactiveVal(NULL)
    add_seq <- 0L
    open_seq <- 0L

    # Handles user request to add a new plot to an analysis
    handle_add_plot <- function(analysis_id) {
      add_seq <<- add_seq + 1L
      request_add_plot(list(analysis_id = analysis_id, n = add_seq))
    }

    # Handles user request to open an existing saved plot
    handle_open_plot <- function(plot_id) {
      open_seq <<- open_seq + 1L
      request_open_plot(list(plot_id = plot_id, n = open_seq))
    }

    # Current Analyses, refreshed whenever the store changes or the DB reloads.
    analyses <- reactive({
      db_events$depend(db_rev, "analyses")
      guard_db_read(
        "Loading saved Analyses",
        analysis_store$list_analyses(db_path())
      )
    })

    # On DB load / reload: ensure the schema exists and guarantee at least one
    # Analysis to land in, then trigger a refresh.
    sync_db <- function() {
      path <- db_path()
      if (!.usable_path(path)) {
        return()
      }
      synced <- guard_db("Preparing the Analysis Dashboard", {
        analysis_store$ensure_schema(path)
        if (nrow(analysis_store$list_analyses(path)) == 0L) {
          analysis_store$add_analysis(path, "Analysis 1")
        }
      })
      if (db_failed(synced)) {
        return()
      }
      db_events$bump(db_rev, "analyses")
    }
    observeEvent(db_path(), sync_db(), ignoreNULL = FALSE)
    observeEvent(
      session_reset(),
      {
        setup(NULL)
        current_view("all")
        sync_db()
      },
      ignoreInit = TRUE
    )

    # Instantiate a group server once per Analysis id. Servers persist and read
    # db_path() reactively, so reusing an id for a different DB is safe.
    instantiated <- reactiveVal(integer(0))
    observe({
      ids <- analyses()$id
      isolate({
        new_ids <- setdiff(ids, instantiated())
        for (aid in new_ids) {
          local({
            this_aid <- aid
            group$server(
              id = paste0("group_instance_", this_aid),
              analysis_id = this_aid,
              db_path = db_path,
              db_rev = db_rev,
              store = store,
              on_add_plot = handle_add_plot,
              on_open_plot = handle_open_plot,
              on_edit_settings = handle_edit_settings,
              session_reset = session_reset
            )
          })
        }
        if (length(new_ids)) {
          instantiated(c(instantiated(), new_ids))
        }
      })
    })

    # The picked Analysis, or "all" once it has been deleted.
    shown_view <- reactive({
      view <- current_view()
      if (view %in% analyses()$id) view else "all"
    })

    # ------------------------------------------------------ Analysis setup ---
    # Creating or editing an Analysis takes over the body of the tab: its name,
    # an optional description, and the isolates every plot in it will use.
    #
    # NULL while no setup is open, otherwise a list with the Analysis's `id`
    # (NULL for a new one), the `name`, `desc` and `selection` to start from,
    # and `n_plots`, the number of plots already saved in it.
    setup <- reactiveVal(NULL)

    open_setup <- function(values) {
      # Read now: they may come from reactives, out of reach after the flush.
      force(values)
      # An open one is closed first, in a flush of its own: its table would
      # otherwise report its ticked rows into the new one.
      if (!is.null(isolate(setup()))) {
        setup(NULL)
        session$onFlushed(function() open_setup(values))
        return()
      }
      wiz_checked(values$selection %||% character(0))
      wiz_field("")
      setup(values)
    }

    # A new Analysis, from the menu or the empty dashboard. One that is being
    # set up already is kept as it is.
    add_analysis <- function() {
      if (is.null(setup()) || !is.null(setup()$id)) {
        open_setup(list(
          name = paste("Analysis", nrow(analyses()) + 1L),
          desc = "",
          n_plots = 0L
        ))
      }
    }

    # Isolate names ticked in the setup's table right now — kept separately
    # from input$wiz_table_rows_selected (row *indices*, which point at
    # different isolates once the time window changes and the table
    # re-renders) so a tick survives narrowing or widening the window. Seeded
    # each time a setup is opened; see open_setup().
    wiz_checked <- reactiveVal(character(0))

    # The time filter: the column it works along ("" for none) and its window.
    # Held here rather than read from the inputs, which still report the last
    # setup's filter when the next one opens. Every setup starts without one: a
    # leftover filter would restrict the new selection unasked.
    wiz_field <- reactiveVal("")
    wiz_range <- reactiveVal(NULL)

    # Isolate metadata backing the selection step — the same table the
    # Visualization module's isolate picker shows, drawn from the same shared
    # store so the two never disagree about which isolates exist. NULL flows
    # through unchanged (not req()'d away) because every reader below checks
    # for it explicitly, the same as before this read moved to the store.
    settings_meta <- reactive({
      req(db_path())
      meta <- store$metadata()
      guard_db_read(
        "Loading classical MLST results",
        append_classical_mlst(meta, db_path())
      )
    })

    # The date-typed columns the time filter can work along: the fixed
    # schema's collection date, the app-stamped add time, and any user-defined
    # `date` custom variable. Mirrors the Visualization module's isolate
    # picker (see app/view/visualization_plot.R, sel_date_choices).
    wiz_date_choices <- reactive({
      meta <- settings_meta()
      if (is.null(meta)) {
        return(character(0))
      }
      cols <- guard_db_read(
        "Loading custom variables",
        date_fields(db_path(), names(meta))
      )
      stats::setNames(cols, field_labels_for(cols))
    })

    # The chosen column parsed to Date, NA where the cell is empty or (for the
    # free-text collection date) unreadable. NULL when no column is chosen.
    wiz_dates <- reactive({
      meta <- settings_meta()
      col <- wiz_field()
      if (is.null(meta) || !nzchar(col)) {
        return(NULL)
      }
      if (!col %in% names(meta)) {
        return(NULL)
      }
      as_date_safe(meta[[col]])
    })

    # The rows the table shows. Without a chosen column, or before the range
    # input has reported a complete window, that is every isolate.
    wiz_filtered <- reactive({
      meta <- settings_meta()
      req(meta)
      d <- wiz_dates()
      if (is.null(d)) {
        return(meta)
      }
      rng <- wiz_range()
      if (length(rng) != 2 || anyNA(rng)) {
        return(meta)
      }
      keep <- in_date_range(meta[[wiz_field()]], rng)
      meta[keep, , drop = FALSE]
    })

    # Isolate names the setup's table currently represents as "selected": the
    # ticked set if anything is ticked, otherwise every isolate the active
    # time window leaves (all of them, with no window) — the same "empty
    # means everything visible" convention the Visualization module's isolate
    # picker uses. NULL only when there is no metadata to select from at all.
    selected_from_table <- function() {
      meta <- settings_meta()
      tbl <- wiz_filtered()
      if (is.null(meta) || is.null(tbl)) {
        return(NULL)
      }
      ticked <- intersect(wiz_checked(), tbl$isolate)
      if (length(ticked)) ticked else tbl$isolate
    }

    # Rebuilt only when a setup is opened or closed: a change to the database
    # meanwhile must not discard what was typed.
    output$setup <- renderUI({
      s <- setup()
      if (!is.null(s)) isolate(setup_ui(s))
    })

    setup_ui <- function(s) {
      dates <- wiz_date_choices()

      div(
        class = "ad-setup",
        # allow-free-text: name/description are display text, so they take
        # spaces and punctuation (see isExemptFromCharset in app/js/index.js).
        div(
          class = "allow-free-text ad-setup-fields",
          tagAppendAttributes(
            textInput(
              ns("wiz_name"),
              "Analysis name",
              value = s$name,
              width = "100%"
            ),
            maxlength = analysis_store$NAME_MAX_CHARS,
            .cssSelector = "input"
          ),
          textAreaInput(
            ns("wiz_desc"),
            "Description (optional)",
            value = s$desc,
            width = "100%",
            rows = 2
          )
        ),
        div(
          class = "selection-modal-toolbar",
          actionButton(
            ns("wiz_sel_all"),
            title = "Select all",
            label = "All",
            icon = icon("check-double")
          ),
          actionButton(
            ns("wiz_sel_none"),
            title = "Select none",
            label = "None",
            icon = icon("xmark")
          ),
          span(
            class = "ad-setup-hint",
            "Isolates for every plot of this Analysis. None selected means all shown."
          ),
          # The isolate set is what the saved plots were built from.
          if (s$n_plots > 0L) {
            tooltip(
              div(
                class = "ad-retro-warning",
                icon("triangle-exclamation"),
                sprintf(
                  " %d saved plot%s built from this set",
                  s$n_plots,
                  if (s$n_plots == 1L) "" else "s"
                )
              ),
              paste(
                "Changing the selection marks saved plots as out of date.",
                "Reopening a plot rebuilds it with the new selection."
              )
            )
          },
          uiOutput(ns("wiz_sel_count"), class = "selection-modal-count")
        ),
        div(
          class = "isolate-selection-table",
          DTOutput(ns("wiz_table"), fill = FALSE)
        ),
        div(
          class = "ad-setup-footer",
          # Shares the row with the buttons (pushed to its left by
          # .selection-modal-filter); omitted when the database has no
          # date-typed column to filter along.
          if (length(dates)) {
            div(
              class = "selection-modal-filter",
              pickerInput(
                ns("wiz_date_field"),
                label = NULL,
                choices = c("No time filter" = "", dates),
                width = "fit"
              ),
              # Without a column it has nothing to filter; the observer on
              # input$wiz_date_field owns its state from then on.
              shinyjs::disabled(dateRangeInput(
                ns("wiz_date_range"),
                label = NULL,
                separator = "–",
                width = "17rem"
              ))
            )
          },
          actionButton(ns("wiz_cancel"), "Cancel"),
          actionButton(
            ns("wiz_confirm"),
            if (is.null(s$id)) "Create Analysis" else "Save settings",
            class = "btn-primary"
          )
        )
      )
    }

    observeEvent(input$add_analysis, add_analysis())
    observeEvent(input$wiz_cancel, setup(NULL))

    # The pencil on an Analysis card opens the same setup, prefilled.
    handle_edit_settings <- function(analysis_id) {
      row <- guard_db(
        "Opening the Analysis settings",
        analysis_store$get_analysis(db_path(), analysis_id)
      )
      if (db_failed(row) || is.null(row)) {
        return()
      }
      plots <- guard_db(
        "Opening the Analysis settings",
        analysis_store$list_plots(db_path(), analysis_id)
      )
      if (db_failed(plots)) {
        return()
      }
      open_setup(list(
        id = analysis_id,
        name = analysis_store$limit_name(row$name),
        desc = if (is.na(row$description)) "" else row$description,
        selection = .parse_selection(row$isolate_selection),
        n_plots = nrow(plots)
      ))
    }

    # Switching the time axis re-bases the window on the new column's own
    # span, since a window tuned for the collection date is meaningless on,
    # say, the date an isolate entered the database.
    observeEvent(input$wiz_date_field, {
      wiz_range(NULL)
      wiz_field(input$wiz_date_field)
      d <- wiz_dates()
      shinyjs::toggleState("wiz_date_range", condition = !is.null(d))
      if (is.null(d) || all(is.na(d))) {
        return()
      }
      # A bare year runs to 31 December, so the window ends there too.
      span <- date_extent(settings_meta()[[input$wiz_date_field]])
      wiz_range(c(span[[1]], span[[2]]))
      updateDateRangeInput(
        session,
        "wiz_date_range",
        start = span[[1]],
        end = span[[2]],
        min = span[[1]],
        max = span[[2]]
      )
    })

    observeEvent(input$wiz_date_range, wiz_range(input$wiz_date_range))

    # Isolates ticked in the table, held by name rather than by row index so
    # that changing the window — which re-renders the table and renumbers its
    # rows — does not silently discard them. The table only speaks for the rows
    # it shows: those outside the window keep their tick.
    observeEvent(
      input$wiz_table_rows_selected,
      {
        shown <- wiz_filtered()$isolate
        ticked <- shown[input$wiz_table_rows_selected]
        wiz_checked(c(setdiff(wiz_checked(), shown), ticked))
      },
      ignoreNULL = FALSE
    )

    # Renders the interactive DataTables view for isolate selection
    output$wiz_table <- renderDT(
      {
        # Without a setup there is no table: a page that kept the last one
        # would show it, with its ticks, in the next setup first.
        req(setup())
        tbl <- wiz_filtered()
        req(tbl)

        keep <- match(isolate(wiz_checked()), tbl$isolate)

        # Pinned (FixedColumns) columns: `isolate` always, plus whatever date
        # column the time filter is currently set to, moved to sit right
        # after it — mirrors the Visualization module's isolate picker (see
        # app/view/visualization_plot.R).
        date_col <- wiz_field()
        pin_cols <- if (
          nzchar(date_col) &&
            !identical(date_col, "isolate") &&
            date_col %in% names(tbl)
        ) {
          c("isolate", date_col)
        } else {
          "isolate"
        }
        tbl <- tbl[, c(pin_cols, setdiff(names(tbl), pin_cols)), drop = FALSE]

        datatable(
          tbl,
          rownames = FALSE,
          filter = "top",
          class = "row-border hover order-column",
          selection = list(
            mode = "multiple",
            selected = keep[!is.na(keep)]
          ),
          extensions = "FixedColumns",
          options = list(
            dom = "tip",
            pageLength = 20,
            scrollX = TRUE,
            scrollY = "1px",
            scrollCollapse = TRUE,
            fixedColumns = list(leftColumns = length(pin_cols)),
            # FixedColumns pins each pinned column's header cell but not the
            # filter = "top" row underneath (a plain <td> row DT bolts onto
            # <thead> outside the header API) — copy the `left` offset
            # FixedColumns already worked out for the matching header cell
            # onto the filter cell, so it stays put too. See the identical
            # comment in visualization_plot.R, where this first landed.
            initComplete = JS(sprintf(
              "function(settings) {
                 var rows = $(this.api().table().header()).find('tr');
                 var headerCells = rows.eq(0).find('th');
                 var filterCells = rows.eq(1).find('td');
                 for (var i = 0; i < %d; i++) {
                   filterCells.eq(i).addClass('dtfc-fixed-left').css({
                     position: 'sticky',
                     left: headerCells.eq(i).css('left') || '0px',
                     zIndex: 3
                   });
                 }
               }",
              length(pin_cols)
            ))
          )
        )
      },
      server = FALSE
    )

    # Renders selection summary text showing selected vs total count and filter info
    output$wiz_sel_count <- renderUI({
      meta <- settings_meta()
      req(meta)
      shown <- nrow(wiz_filtered())
      n <- length(input$wiz_table_rows_selected)
      if (shown == nrow(meta)) {
        return(span(sprintf("%d of %d selected", n, shown)))
      }
      # A row leaves the table for one of two different reasons — its date
      # falls outside the chosen window, or it has no usable date at all — see
      # the identical breakdown in visualization_plot.R's sel_count.
      d <- wiz_dates()
      missing <- if (is.null(d)) 0L else sum(is.na(d))
      outside <- nrow(meta) - shown - missing
      detail <- if (missing > 0 && outside > 0) {
        sprintf(" · %d outside window, %d missing date", outside, missing)
      } else if (missing > 0) {
        sprintf(" · %d missing date", missing)
      } else {
        sprintf(" · %d outside window", outside)
      }
      span(
        sprintf("%d of %d selected", n, shown),
        span(class = "selection-modal-count-total", detail)
      )
    })

    # Select all / none act on the currently filtered rows, like the
    # Visualization module's isolate picker.
    wiz_proxy <- dataTableProxy("wiz_table")
    observeEvent(
      input$wiz_sel_all,
      selectRows(wiz_proxy, input$wiz_table_rows_all)
    )
    observeEvent(input$wiz_sel_none, selectRows(wiz_proxy, NULL))

    outputOptions(output, "wiz_table", suspendWhenHidden = FALSE)

    # Writes the setup's settings. `isolate_universe` records the
    # concrete isolate list the database held at this moment even when nothing
    # is restricted, so isolates added later are detectable (see the drift hint
    # on the Analysis card).
    commit_settings <- function() {
      meta <- settings_meta()
      req(meta)
      sel <- selected_from_table()
      # Empty (or everything ticked) means "no restriction", stored as NULL.
      sel_json <- if (is.null(sel) || setequal(sel, meta$isolate)) {
        NULL
      } else {
        as.character(toJSON(sel, auto_unbox = FALSE))
      }
      universe_json <- as.character(
        toJSON(as.character(meta$isolate), auto_unbox = FALSE)
      )
      nm <- trimws(input$wiz_name %||% "")
      if (!nzchar(nm)) {
        nm <- "Analysis"
      }
      desc <- input$wiz_desc %||% ""
      desc <- if (nzchar(desc)) desc else NULL
      aid <- setup()$id

      # The write is guarded because the database can be gone by the time the
      # user confirms - deleted or unmounted while the setup was open - and an
      # error escaping this observer would end the session rather than the
      # click. The setup stays open so the entered settings are not lost.
      written <- tryCatch(
        {
          if (is.null(aid)) {
            new_id <- analysis_store$add_analysis(
              db_path(),
              nm,
              desc,
              sel_json,
              universe_json
            )
            current_view(as.character(new_id))
          } else {
            analysis_store$update_analysis_settings(
              db_path(),
              aid,
              nm,
              desc,
              sel_json,
              universe_json
            )
          }
          TRUE
        },
        error = function(e) {
          showNotification(
            paste("Could not save the Analysis:", conditionMessage(e)),
            type = "error",
            duration = 8
          )
          FALSE
        }
      )
      if (!isTRUE(written)) {
        return(invisible(FALSE))
      }

      db_events$bump(db_rev, "analyses")
      removeModal()
      setup(NULL)
    }

    observeEvent(input$wiz_confirm, {
      # A second press, after the first has closed the setup.
      req(setup())
      if (!length(selected_from_table())) {
        showNotification(
          "No isolates left to select — widen the time filter.",
          type = "warning"
        )
        return()
      }

      aid <- setup()$id

      # Editing an existing Analysis that already holds plots: changing the
      # isolate set retroactively re-bases every saved plot onto different
      # data, so confirm before committing. Creating a new Analysis, or
      # editing one with no plots yet, has nothing to invalidate.
      if (!is.null(aid)) {
        current <- guard_db(
          "Saving the Analysis settings",
          list(
            plots = analysis_store$list_plots(db_path(), aid),
            row = analysis_store$get_analysis(db_path(), aid)
          )
        )
        if (db_failed(current)) {
          return()
        }
        n_plots <- nrow(current$plots)
        row <- current$row
        prev_sel <- if (is.null(row)) {
          NULL
        } else {
          .parse_selection(row$isolate_selection)
        }
        meta <- settings_meta()
        new_sel <- selected_from_table()
        if (
          !is.null(meta) && !is.null(new_sel) && setequal(new_sel, meta$isolate)
        ) {
          new_sel <- NULL
        }

        if (
          n_plots > 0 && analysis_store$selection_differs(prev_sel, new_sel)
        ) {
          showModal(modalDialog(
            title = "⚠️ Change isolate selection?",
            paste0(
              n_plots,
              " saved plot",
              if (n_plots == 1) " uses" else "s use",
              " the current selection and will be marked as out of date."
            ),
            footer = tagList(
              modalButton("Cancel"),
              actionButton(
                ns("confirm_selection_change"),
                "Change selection",
                class = "btn-danger"
              )
            ),
            easyClose = TRUE
          ))
          return()
        }
      }

      commit_settings()
    })

    observeEvent(input$confirm_selection_change, {
      req(setup())
      commit_settings()
    })

    # The menu entry that stands for what the tab shows.
    current_entry <- reactive({
      s <- setup()
      if (is.null(s)) shown_view() else as.character(s$id %||% "add")
    })

    # Marked in the page: drawing the menu again on a pick would take it from
    # under the pointer, which opens it once more (app/js/navbar-menu.js).
    observeEvent(current_entry(), {
      shinyjs::runjs(sprintf(
        "$('#%s .dropdown-item').each(function() {
           var on = $(this).attr('data-entry') === '%s';
           $(this).toggleClass('ad-current', on).attr('aria-current', on ? 'page' : null);
         });",
        ns("menu"),
        current_entry()
      ))
    })

    # The entries of the navbar menu. The current one must not be marked with
    # Bootstrap's `active`: Shiny takes that for a second open tab and then
    # reports none at all, so a reopened database forgets its tab.
    output$menu <- renderUI({
      df <- analyses()
      n_all <- nrow(df)
      # The latest changed ones, in their usual order, so that entries do not
      # swap places with every edit. The rest is under "All Analyses".
      latest <- order(df$modified, df$id, decreasing = TRUE)
      df <- df[sort(utils::head(latest, .MENU_MAX)), ]
      current <- isolate(current_entry())

      entry <- function(value, label, icon = NULL) {
        tags$a(
          href = "#",
          class = paste("dropdown-item", if (value == current) "ad-current"),
          `aria-current` = if (value == current) "page",
          `data-entry` = value,
          title = label,
          onclick = sprintf(
            "Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
            ns("pick"),
            value
          ),
          icon,
          label
        )
      }

      div(
        # pt-no-lock: like the links of the real tabs, a pick must not raise the
        # busy shield (app/js/busy-shield.js). It would cover the pointer, which
        # counts as leaving the menu and opens it again once the shield is gone.
        class = "ad-menu pt-no-lock",
        entry(
          "all",
          if (n_all > .MENU_MAX) {
            sprintf("All Analyses (%d)", n_all)
          } else {
            "All Analyses"
          }
        ),
        if (nrow(df)) {
          div(class = "ad-menu-list", Map(entry, as.character(df$id), df$name))
        },
        tags$hr(class = "dropdown-divider"),
        entry("add", "Add Analysis", icon("folder-plus"))
      )
    })

    observeEvent(input$pick, {
      if (identical(input$pick, "add")) {
        add_analysis()
      } else {
        setup(NULL)
        current_view(input$pick)
      }
      request_show(request_show() + 1L)
    })

    # Renders the list of active analysis group UI modules
    output$groups_vertical_stack <- renderUI({
      df <- analyses()

      if (nrow(df) == 0) {
        return(div(
          class = "ad-empty-block",
          p(class = "ad-empty", "No analyses yet."),
          actionButton(
            ns("add_analysis"),
            "Add Analysis",
            icon = icon("folder-plus"),
            class = "btn-success"
          )
        ))
      }

      view <- shown_view()
      visible_ids <- if (view == "all") df$id else as.integer(view)

      lapply(visible_ids, function(a_id) {
        group$ui(ns(paste0("group_instance_", a_id)))
      })
    })

    # Keep outputs live while the panel is detached from the DOM (nav_remove on
    # session reset) so reset-triggered changes propagate before re-insertion.
    outputOptions(output, "menu", suspendWhenHidden = FALSE)
    outputOptions(output, "groups_vertical_stack", suspendWhenHidden = FALSE)

    list(
      request_show = request_show,
      request_add_plot = request_add_plot,
      request_open_plot = request_open_plot
    )
  })
}
