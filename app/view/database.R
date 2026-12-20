# app/view/database.R

box::use(
  shiny[NS, actionButton, icon, moduleServer, observe, observeEvent, reactive],
  bslib[page_sidebar, sidebar, navset_hidden, nav_panel, as_fill_carrier],
  shinyjs[useShinyjs, addClass, removeClass, toggleState],
)
box::use(
  app / logic / db_events,
  app / logic / db_store,
  app / logic / functions[sidebar_menu],
  app / view / database_amr,
  app / view / database_browser,
  app / view / database_cgmlst,
  app / view / database_custom,
  app / view / database_export,
  app / view / database_import,
  app / view / database_isolates,
  app / view / database_mlst,
)

# Sidebar menu definition
db_menu <- list(
  list(
    value = "browse_entries",
    label = "Browse Entries",
    module = database_browser
  ),
  list(
    value = "custom_fields",
    label = "Custom Variables",
    module = database_custom
  ),
  list(
    value = "isolate_overview",
    label = "Isolate Overview",
    module = database_isolates
  ),
  list(
    value = "cgmlst_overview",
    label = "cgMLST Overview",
    module = database_cgmlst
  ),
  list(
    value = "mlst_overview",
    label = "MLST Overview",
    module = database_mlst
  ),
  list(
    value = "amr_overview",
    label = "AMR Overview",
    module = database_amr
  ),
  list(
    value = "import",
    label = "Import",
    module = database_import
  ),
  list(
    value = "export",
    label = "Export",
    module = database_export
  )
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  page_sidebar(
    useShinyjs(),
    fillable = TRUE,
    sidebar = sidebar(
      title = "Database Browser",
      sidebar_menu(ns, db_menu),
      # Pinned to the bottom of the sidebar (.sidebar-bottom in main.scss).
      actionButton(
        ns("check_integrity"),
        "Check Database Integrity",
        icon = icon("stethoscope"),
        class = "btn-sm sidebar-bottom",
        title = paste(
          "Runs SQLite's full integrity check and compares the isolates of",
          "every table. Takes minutes on a large database; can be cancelled."
        )
      )
    ),
    # Hidden tabset: one panel per interface, swapped via nav_select(). Each
    # panel hosts its module's UI under the module's own namespace.
    do.call(
      navset_hidden,
      c(
        list(id = ns("pages")),
        lapply(db_menu, function(item) {
          as_fill_carrier(nav_panel(
            title = item$label,
            value = item$value,
            item$module$ui(ns(item$value))
          ))
        })
      )
    )
  )
}

#' @export
server <- function(
  id,
  db_path = shiny::reactive(NULL),
  session_reset = shiny::reactive(0L),
  show_browse = shiny::reactive(0L),
  # Advances to bring MLST Overview > Scheme Setup to the front.
  show_scheme_setup = shiny::reactive(0L),
  ui_mounted = shiny::reactive(0L),
  db_rev = db_events$new_bus(),
  # TRUE while a typing run writes to the database; Import blocks merge and
  # restore meanwhile.
  typing_active = reactive(FALSE),
  # Defaults to a store wired to whatever db_path/db_rev this call actually
  # received (R evaluates default expressions in the function's own frame, so
  # this sees the bound values, not new_store()'s own defaults) - a plain
  # `db_store$new_store()` default would silently construct a store pinned to
  # its own reactive(NULL), never reflecting the real database regardless of
  # what db_path was passed.
  store = db_store$new_store(db_path = db_path, db_rev = db_rev)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Switch the visible sub-panel back to Browse Entries and move the sidebar
    # highlight along with it.
    select_page <- function(value) {
      bslib::nav_select("pages", selected = value)
      for (item in db_menu) {
        removeClass(paste0("menu_", item$value), "active")
      }
      addClass(paste0("menu_", value), "active")
    }
    select_browse <- function() select_page("browse_entries")

    # The check itself lives in app/view/db_integrity.R, mounted by main.R.
    observeEvent(input$check_integrity, session$userData$check_db_integrity())
    # Not during a typing run: the check's read lock would make pyMLST's
    # commits fail.
    observe(toggleState("check_integrity", condition = !isTRUE(typing_active())))

    # Reset module state when the user returns to the landing screen.
    observeEvent(session_reset(), select_browse(), ignoreInit = TRUE)

    # main.R asks for Browse Entries *before* it starts a database reload, so
    # the reload overlay has a visible element to cover. The reset observer
    # above would get there eventually (main.R's reload bumps session_reset
    # too), but only at the very end of the reload - by which time the overlay
    # has already been hidden again, and the user has been staring at the panel
    # they started from (Import, say) for the whole reload.
    observeEvent(show_browse(), select_browse(), ignoreInit = TRUE)

    # The Typing sidebar's "Set one up" link: MLST Overview here, and its
    # Scheme Setup tab inside (forwarded to that module as `show_setup`).
    observeEvent(
      show_scheme_setup(),
      select_page("mlst_overview"),
      ignoreInit = TRUE
    )

    # Start each interface module's server under its own namespace and forward
    # session_reset so each sub-module can reset its own state.
    # Browse Entries' and Custom Variables' return values (pending) are
    # captured and re-exposed so main.R can check for unsaved edits. The import
    # module signals a completed merge/restore through `imported`, which main.R
    # turns into a reload prompt.
    #
    # db_rev goes to every sub-module: each writes some corner of the database
    # that at least one of the others reads. It replaces the local
    # `custom_updated` signal that used to carry Custom Variables -> Browse
    # Entries / Import / Export, which covered that one edge and no others.
    #
    # `store` (the shared metadata cache, app/logic/db_store.R) goes only to
    # the two sub-modules that display the metadata table.
    browse_entries_vals <- NULL
    custom_vals <- NULL
    import_vals <- NULL
    for (item in db_menu) {
      extra <- switch(
        item$value,
        browse_entries = list(store = store),
        # Import and Export drive part of their sidebar from the server
        # (shinyjs::toggle on the control groups that only one source/export
        # type needs), so both need to know when their markup was rebuilt.
        import = list(ui_mounted = ui_mounted, typing_active = typing_active),
        export = list(ui_mounted = ui_mounted, store = store),
        mlst_overview = list(show_setup = show_scheme_setup),
        list()
      )
      result <- do.call(
        item$module$server,
        c(
          list(
            item$value,
            db_path = db_path,
            session_reset = session_reset,
            db_rev = db_rev
          ),
          extra
        )
      )
      if (identical(item$value, "browse_entries")) {
        browse_entries_vals <- result
      }
      if (identical(item$value, "custom_fields")) {
        custom_vals <- result
      }
      if (identical(item$value, "import")) {
        import_vals <- result
      }
    }

    # Each menu button switches the main field to its panel and keeps the
    # `active` highlight (hover color) on the current selection.
    lapply(db_menu, function(item) {
      observeEvent(input[[paste0("menu_", item$value)]], {
        bslib::nav_select("pages", selected = item$value)

        for (other in db_menu) {
          removeClass(paste0("menu_", other$value), "active")
        }
        addClass(paste0("menu_", item$value), "active")
      })
    })

    list(
      pending = browse_entries_vals$pending,
      custom_pending = custom_vals$pending,
      imported = import_vals$imported
    )
  })
}
