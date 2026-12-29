# app/view/database.R

box::use(
  bslib[as_fill_carrier, nav_menu, nav_panel],
  shiny[NS, div, moduleServer, reactive, req],
)
box::use(
  app / logic / cgmlst_overview[load_cgmlst_overview],
  app / logic / database_functions[load_db_scheme_overview],
  app / logic / db_events,
  app / logic / db_guard[guard_db_read],
  app / logic / db_store,
  app / logic / dist_cache[new_dist_cache],
  app / view / database_amr,
  app / view / database_browser,
  app / view / database_cgmlst,
  app / view / database_clusters,
  app / view / database_custom,
  app / view / database_export,
  app / view / database_import,
  app / view / database_isolates,
  app / view / database_mlst,
)

# Navbar menu definition: one tab per interface, in menu order.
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
    label = "Isolate Provenance",
    module = database_isolates
  ),
  list(
    value = "cgmlst_overview",
    label = "cgMLST Typing",
    module = database_cgmlst
  ),
  list(
    value = "cgmlst_clusters",
    label = "cgMLST Clusters",
    module = database_clusters
  ),
  list(
    value = "mlst_overview",
    label = "Classical MLST",
    module = database_mlst
  ),
  list(
    value = "amr_overview",
    label = "AMR Screening",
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

#' Database Browser Navbar Menu
#'
#' The "Database Browser" entry of the main navbar: a dropdown with one tab
#' per interface, opened by click, keyboard or (on the expanded navbar) hover
#' (see `.navbar .dropdown` in main.scss). Each tab hosts its module's UI under
#' the module's own namespace; the menu's value stays `database_panel`, which
#' main.R inserts the other tabs after.
#'
#' @export
ui <- function(id) {
  ns <- NS(id)

  do.call(
    nav_menu,
    c(
      list(title = "Database Browser", value = "database_panel"),
      lapply(db_menu, function(item) {
        as_fill_carrier(nav_panel(
          title = item$label,
          value = item$value,
          # .db-section lets main.scss run the tab edge to edge.
          as_fill_carrier(div(class = "db-section", item$module$ui(ns(item$value))))
        ))
      })
    )
  )
}

#' @export
server <- function(
  id,
  db_path = shiny::reactive(NULL),
  session_reset = shiny::reactive(0L),
  # Advances to bring Classical MLST's Scheme Setup tab to the front (main.R
  # selects Classical MLST itself).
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
  store = db_store$new_store(db_path = db_path, db_rev = db_rev),
  dist_cache = new_dist_cache(db_rev),
  # FALSE while a database is still opening. The cgMLST reads below take
  # seconds on a large one, and the hidden panels that want them would run
  # them ahead of the table the user is waiting for.
  opened = reactive(TRUE)
) {
  moduleServer(id, function(input, output, session) {
    # Every cgMLST figure of the database, summarised once per change and
    # shared by cgMLST Typing and cgMLST Clusters: it is the heaviest read
    # either does. `isolates` because typing, removal and merges move every
    # count; `schema` because a merge or restore can replace the scheme itself.
    cg_overview <- reactive({
      req(db_path(), opened())
      db_events$depend(db_rev, "isolates", "schema")
      guard_db_read(
        "Loading the cgMLST overview",
        load_cgmlst_overview(db_path())
      )
    })
    all_keys <- database_clusters$profile_keys(db_path, db_rev)
    cg_keys <- reactive({
      req(opened())
      all_keys()
    })
    # A default distance set in the Clusters panel is a line of the scheme
    # table and no reason to count every allele again.
    cg_typing <- reactive({
      out <- cg_overview()
      db_events$depend(db_rev, "clusters")
      out$scheme <- guard_db_read(
        "Loading the cgMLST scheme",
        load_db_scheme_overview(db_path())
      )
      out
    })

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
        cgmlst_overview = list(overview = cg_typing),
        # Seeds its distance control from the scheme when a database opens,
        # which is before these panels are in the page.
        cgmlst_clusters = list(
          overview = cg_overview,
          ui_mounted = ui_mounted,
          keys = cg_keys,
          dist_cache = dist_cache
        ),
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

    list(
      pending = browse_entries_vals$pending,
      custom_pending = custom_vals$pending,
      imported = import_vals$imported,
      cg_overview = cg_overview,
      cg_keys = cg_keys
    )
  })
}
