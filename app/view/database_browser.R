# app/view/database_browser.R

box::use(
  shiny[
    NS,
    moduleServer,
    observe,
    observeEvent,
    reactive,
    reactiveVal,
    isolate,
    div,
    h5,
    h2,
    reactiveValues,
    showNotification,
    actionButton,
    icon,
    req,
    uiOutput,
    renderUI,
    modalDialog,
    modalButton,
    showModal,
    removeModal,
    tagList,
    radioButtons
  ],
  bslib[as_fill_carrier, layout_sidebar, sidebar],
  shinyjs[disabled, disable, enable, addClass, removeClass],
  shinyWidgets[radioGroupButtons, virtualSelectInput],
  stats[setNames],
  waiter[Waiter, spin_flower, useWaiter, autoWaiter],
  htmltools[tags],
  DT[
    DTOutput,
    renderDT,
    datatable,
    editData,
    dataTableProxy,
    selectColumns,
    selectRows
  ],
)

box::use(
  app /
    logic /
    custom_fields[
      NUMBER_INPUT_TYPES,
      NUMERIC_TYPES,
      append_custom,
      custom_col,
      list_custom_fields,
      save_custom_values
    ],
  app /
    logic /
    database_functions[
      save_metadata_table,
      remove_isolates,
      append_classical_mlst,
      append_amr_matrix
    ],
  app / logic / analysis_store[analyses_naming],
  app / logic / clusters[append_cluster],
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / db_store,
  app / logic / field_labels[
    AMR_COL_PREFIX,
    CUSTOM_COL_PREFIX,
    field_labels_for,
    grouped_field_choices,
    MLST_COL_PREFIX
  ],
  app / logic / field_types[date_fields, FIXED_FIELD_TYPES],
  app / logic / overview_ui,
  app / logic / functions[table_loading],
  app / logic / geo[country_names, GEO_TYPE_LABELS],
  app / logic / db_sources[SOURCE_COL, SOURCE_LOCAL],
  app / logic / sheet_grid,
)

# Synthetic picker-choice values for the AMR drug-class / virulence-stress
# groups (see amr_gene_groups() below): one entry per group, not per gene, so
# the picker shows/hides a whole hierarchical header group at once. Never a
# real column name - resolved back to the group's actual gene columns in the
# col_picker observer.
AMR_GROUP_TOKEN_PREFIX <- ".amr_group:"

# Columns the user may never edit: `isolate` is the isolate identity (shared
# with mlst.souche), `organism` is fixed by mlst_type.species for the whole
# database, `called_at` is the app-stamped time the isolate was taken on, and
# `source` is provenance the app writes when the isolate arrives (typed here, or
# the label of the database a merge brought it in from).
# Located by name, not position — an imported peer database can carry extra
# metadata columns in any order.
READONLY_COLS <- c("isolate", "organism", "called_at", SOURCE_COL)

# Standard columns checked against app/logic/geo.R on every edit: the country
# against the controlled vocabulary, coordinates as readable lat/lon.
GEO_COL_TYPES <- FIXED_FIELD_TYPES[FIXED_FIELD_TYPES %in% names(GEO_TYPE_LABELS)]

# 0-based DT column indices for `cols` within `all_cols`; NAs dropped.
.dt_idx <- function(all_cols, cols) {
  idx <- match(cols, all_cols)
  as.integer(idx[!is.na(idx)] - 1L)
}

# The same columns, in the base DT's `editable` list wants for its
# numeric/date/area fields — which is *not* the base columnDefs targets use.
# DT::makeEditableField() ends with `z - is.null(rn)`: with rownames = FALSE
# there is no rownames column, so it shifts whatever it is given one column to
# the left before handing it to the JS. Passing 0-based indices therefore opens
# the date picker on the column *before* the date one. Hand it 1-based indices
# so the shift lands on the intended column.
#
# `disable$columns` goes through no such adjustment and stays 0-based, which is
# why READONLY_COLS is indexed with .dt_idx() directly.
.dt_editable_idx <- function(all_cols, cols) .dt_idx(all_cols, cols) + 1L

# Hover text of a column header: the identifier behind the displayed label, as
# a table import must head its column to fill this one - the column name of a
# standard field, the bare name of a custom variable. Derived MLST / AMR columns
# cannot be imported and get none.
.header_title <- function(col) {
  if (startsWith(col, CUSTOM_COL_PREFIX)) {
    return(substring(col, nchar(CUSTOM_COL_PREFIX) + 1L))
  }
  if (startsWith(col, MLST_COL_PREFIX) || startsWith(col, AMR_COL_PREFIX)) {
    return(NULL)
  }
  col
}

# A two-row DT header (see DT's `container` argument): row one names each
# category over a colspan of the columns in it, row two names the columns
# themselves. `groups` and `labels` are both named by column name; a column
# absent from `groups` is ungrouped and spans both rows instead.
#
# The rowspan matters for the frozen first column. DataTables maps each column
# to a single header cell, and for an ungrouped column it picks the row-one
# cell - so splitting `isolate` into an empty row-one cell plus a labelled
# row-two one hands the pin (`dtfc-fixed-left`) the *empty* cell, leaving the visible
# "Isolate" label to scroll away with the body. One rowspan cell is the column's
# only header cell, so the label is what gets pinned.
#
# Columns of one category are assumed contiguous, which holds because
# metadata_base() appends them a category at a time.
.grouped_header_sketch <- function(cols, labels, groups) {
  top <- list()
  leaf <- list()
  i <- 1L
  n <- length(cols)
  # Every leaf-level header cell and its matching footer cell carry the same
  # `data-col-idx`, a 0-based position in `cols` - the app's own resolution of
  # a header click to "which column", used instead of asking DataTables
  # (`api.column(node).index()`) to do it. That call also has to walk its own
  # column/header model to answer, and on this table (250+ rows, FixedColumns,
  # scrollX) it was observed to block the page for tens of seconds - the same
  # class of cost already seen from columns.adjust() below. A data attribute
  # set once at render time is free to read back.
  col_idx <- stats::setNames(seq_len(n) - 1L, cols)
  group_of <- function(col) {
    if (col %in% names(groups)) unname(groups[col]) else NA_character_
  }

  # DataTables tags the one cell it maps to each column with `.sorting`, which
  # is what the app's header typography keys off. For a group spanning several
  # columns that is the leaf cell, but a *single*-column group's row-one cell
  # also identifies its column uniquely, and DataTables picks that one - so the
  # leaf under it is left bare and would render unstyled next to its siblings.
  # Carrying the styling on a class of our own makes every gene name look the
  # same however DataTables resolved it.
  add_leaf <- function(col) {
    leaf[[length(leaf) + 1L]] <<- tags$th(
      class = "dt-hdr-leaf",
      title = .header_title(col),
      `data-col-idx` = unname(col_idx[col]),
      unname(labels[col])
    )
  }

  while (i <= n) {
    grp <- group_of(cols[i])
    if (is.na(grp)) {
      top[[length(top) + 1L]] <- tags$th(
        rowspan = 2,
        class = "dt-hdr-ungrouped",
        title = .header_title(cols[i]),
        `data-col-idx` = unname(col_idx[cols[i]]),
        unname(labels[cols[i]])
      )
      i <- i + 1L
      next
    }
    j <- i
    while (j <= n && identical(group_of(cols[j]), grp)) {
      j <- j + 1L
    }
    run <- cols[i:(j - 1L)]
    top[[length(top) + 1L]] <- tags$th(
      colspan = length(run),
      class = "dt-hdr-group",
      grp
    )
    for (col_j in run) {
      add_leaf(col_j)
    }
    i <- j
  }

  # A flat, one-cell-per-column footer. DataTables' row+column selection mode
  # (see the `selection` argument on the datatable() call below) only makes a
  # column clickable through a <tfoot> cell, and resolves a click to a column
  # by that cell's position among `table.columns().footer()` - which, for a
  # cell spanning several columns, resolves to the *first* of them. Grouping
  # the footer the same way as the header would make every gene under a group
  # header pick the same one column, so the footer skips grouping entirely.
  #
  # Never shown (main.scss hides .dataTables_scrollFoot): it exists only as the
  # click target the header forwards to, so it is built unconditionally rather
  # than per mode - adding or dropping it would mean re-rendering the table.
  tags$table(
    tags$thead(
      do.call(tags$tr, top),
      do.call(tags$tr, leaf)
    ),
    tags$tfoot(
      do.call(
        tags$tr,
        lapply(cols, function(col) {
          tags$th(
            class = "dt-ftr-cell",
            `data-col-idx` = unname(col_idx[col]),
            unname(labels[col])
          )
        })
      )
    )
  )
}

#' @export
ui <- function(id) {
  ns <- NS(id)

  as_fill_carrier(
    div(
      id = ns("module-container"),
      layout_sidebar(
        padding = 0,
        border = FALSE,
        sidebar = sidebar(
          width = 300,
          open = TRUE,
          fillable = TRUE,
          # Scoped hook so main.scss can stretch bslib's own .sidebar-content
          # to the aside's full height (fillable = TRUE alone does not do
          # this - it only makes .sidebar-content a fill container for its
          # children, not itself filled by its parent). Named for the
          # instance, not the shared .sidebar/.sidebar-content classes other
          # modules' sidebars use too.
          class = "browse-entries-sidebar",
          as_fill_carrier(
            div(
              # browse-sidebar: scoped to this instance, not the shared
              # .sidebar-control (database_custom.R uses that one too) -
              # stretches this column to the sidebar's full height so
              # .selection-stats-slot's margin-top:auto can actually push it
              # to the bottom edge instead of sitting right under Remove.
              class = "sidebar-control browse-sidebar",
              div(
                class = "sidebar-control-group",
                div(class = "control-group-label", "View Columns "),
                uiOutput(ns("col_picker_ui"))
              ),
              div(
                class = "sidebar-control-group",
                div(class = "control-group-label", "Selection"),
                radioGroupButtons(
                  ns("selection_mode"),
                  label = NULL,
                  choiceValues = c("off", "on"),
                  choiceNames = list(
                    shiny::tagList(icon("pen-to-square"), "Edit"),
                    shiny::tagList(icon("arrow-pointer"), "Select")
                  ),
                  selected = "off",
                  justified = TRUE,
                  width = "100%"
                ),
                uiOutput(ns("mode_hint_ui"))
              ),
              div(
                class = "sidebar-control-group",
                div(class = "control-group-label", "Edit"),
                disabled(
                  actionButton(
                    ns("discard"),
                    "Discard",
                    icon = icon("rotate-left")
                  )
                ),
                disabled(
                  actionButton(
                    ns("save"),
                    "Save Changes",
                    class = "btn-success",
                    icon = icon("floppy-disk")
                  )
                )
              ),
              # In the sidebar, not a card header: this grid has no card to
              # put a header on. The same two buttons as every overview
              # table's, so the gesture is the one the rest of the app
              # teaches.
              div(
                class = "sidebar-control-group",
                div(class = "control-group-label", "Export"),
                div(class = "browse-export", overview_ui$export_buttons(ns("export_entries")))
              ),
              div(
                class = "sidebar-control-group",
                div(class = "control-group-label", "Remove isolates"),
                # No picker of its own: the rows selected in the metadata grid
                # above (see "Selection") are the isolates this removes - turn
                # Selection on and pick rows to enable it.
                disabled(
                  actionButton(
                    ns("remove_btn"),
                    "Remove",
                    class = "btn-danger",
                    icon = icon("trash")
                  )
                )
              ),
              # Deliberately the last child: the read-out changes height as
              # the selection changes, and from the end of the column that can
              # never shift the controls above it (see .selection-stats-slot
              # in main.scss).
              div(
                class = "sidebar-control-group selection-stats-slot",
                uiOutput(ns("selection_stats_ui"))
              )
            )
          )
        ),
        as_fill_carrier(
          div(
            # allow-free-text: every editable cell here is either a metadata
            # value or a custom-variable value, and both are display text
            # (@sec-data-naming), not an identifier - unlike the Custom
            # Variables Values grid, this one was missing the opt-out from the
            # global charset filter (app/js/index.js), so a place name typed
            # here silently lost its spaces and punctuation on entry.
            class = "db-page_body edit-table allow-free-text",
            autoWaiter(ns("metadata_table")),
            uiOutput(ns("table_ui"), fill = TRUE)
          )
        )
      )
    )
  )
}

# Re-bases the grid's edited snapshot onto the metadata table as it stands now.
#
# `current` decides which isolates exist and in what column order, so isolates
# added since the grid was filled keep their fresh row and isolates removed
# since simply are not there. `edited` decides the values, but only for the
# isolates present in both and only for columns both sides have.
.reconcile_metadata <- function(edited, current) {
  if (is.null(current) || !nrow(current)) {
    return(edited)
  }
  if (is.null(edited) || !nrow(edited)) {
    return(current)
  }

  keep <- intersect(edited$isolate, current$isolate)
  if (!length(keep)) {
    return(current)
  }

  into <- match(keep, current$isolate)
  from <- match(keep, edited$isolate)
  for (col in setdiff(intersect(names(edited), names(current)), "isolate")) {
    current[[col]][into] <- edited[[col]][from]
  }
  current
}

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

    # Two dirty buffers, one per write destination: metadata_dirty for
    # save_metadata_table() (isolate/column/value, one row per edited cell),
    # custom_dirty for save_custom_values() (see the cell-edit observer).
    State <- reactiveValues(
      data = NULL,
      pending = FALSE,
      metadata_dirty = NULL,
      custom_dirty = NULL
    )

    # Removing many isolates re-hashes what's left and can block the R
    # session for a while; cover the whole tab so the UI reads as busy
    # rather than frozen, same pattern as the Import panel.
    remove_waiter <- Waiter$new(
      id = ns("module-container"),
      html = div(
        class = "spinner-custom",
        spin_flower(),
        h5("Removing isolates ...")
      )
    )

    # The only thing that invalidates metadata_base's cache after the initial
    # load. Everything that wants this grid re-read goes through here rather
    # than becoming a dependency of metadata_base itself, because every route
    # has to pass the same test first: are there unsaved edits on screen?
    #
    # Bumped by an explicit data reload, by save and discard, and - via the
    # revision observer below - by another module's write, but in that last case
    # only when nothing is pending. db_rev is deliberately not a dependency of
    # metadata_base() itself: a re-read behind the user's back wipes edits they
    # have not committed.
    reload_token <- reactiveVal(0L)

    # Counts metadata_base()'s reads, each stamped on the frame it returns.
    base_version <- 0L

    metadata_base <- reactive({
      reload_token()
      path <- db_path()
      if (is.null(path) || is.na(path)) {
        return(NULL)
      }
      # isolate(): metadata_base must recompute only on reload_token, exactly
      # as before the store existed - reading store$metadata() reactively would
      # pull in its dependency on db_rev and defeat the whole point of routing
      # every refresh through reload_token (see its definition above).
      df <- isolate(store$metadata())
      if (is.null(df) || !nrow(df)) {
        return(NULL)
      }

      # Append the classical-MLST columns for display only (see
      # append_classical_mlst): never persisted - the Save handler strips them
      # again before writing.
      df <- guard_db_read(
        "Loading classical MLST results",
        append_classical_mlst(df, path)
      )
      appended_mlst <- attr(df, "mlst_cols", exact = TRUE)

      df[is.na(df)] <- ""

      # The AMR gene-matrix columns (see append_amr_matrix) and the
      # user-defined custom variables, also display only. Both appended *after*
      # the NA replacement above: assigning "" into a numeric custom column
      # would coerce it to character and cost it its numeric sort order, and
      # assigning "" into a gene column would coerce its call-state factor into
      # character - losing both the NA that means "gene not found" and DT's
      # automatic level dropdown for factor columns (see load_amr_matrix()).
      df <- guard_db_read("Loading AMR results", append_amr_matrix(df, path))
      appended_amr <- attr(df, "amr_cols", exact = TRUE)
      appended_amr_groups <- attr(df, "amr_gene_groups", exact = TRUE)
      appended_amr_labels <- attr(df, "amr_gene_labels", exact = TRUE)

      # After the NA replacement for the same reason as the two above: an
      # isolate the stored run never saw is NA, and "" would make that look
      # like an answer - one the grid's level dropdown would then offer.
      #
      # Before the custom variables, because `header_groups()` reads the
      # header's category order off the frame's column order: clusters are a
      # typing result and belong beside MLST and AMR, with the user's own
      # variables last.
      df <- guard_db_read("Loading clusters", append_cluster(df, path))
      appended_cluster <- attr(df, "cluster_cols", exact = TRUE)

      df <- guard_db_read("Loading custom variables", append_custom(df, path))
      appended_custom <- attr(df, "custom_cols", exact = TRUE)

      # Re-set last so they survive the NA replacement above.
      attr(df, "mlst_cols") <- appended_mlst
      attr(df, "amr_cols") <- appended_amr
      attr(df, "amr_gene_groups") <- appended_amr_groups
      attr(df, "amr_gene_labels") <- appended_amr_labels
      attr(df, "custom_cols") <- appended_custom
      attr(df, "cluster_cols") <- appended_cluster
      # Tells the grid's render a fresh read from one it has already drawn
      # (see output$metadata_table): a re-read can return a frame equal to the
      # last one, so its contents cannot tell the two apart.
      base_version <<- base_version + 1L
      attr(df, "base_version") <- base_version
      df
    })

    # Isolates already present the first time this database is shown this
    # session. Anything in the table beyond this set was added since (typed,
    # then brought in by a reload) and gets a subtle row highlight in renderDT.
    # Keyed on db_path so the baseline is taken once per database and survives
    # the reload that introduces the new isolates (a reload keeps db_path); a
    # different database re-captures. The baseline is read straight off the
    # already-loaded df, so probing "what's new" costs no extra query.
    #
    # Plain session variables rather than reactives: nothing may depend on them.
    # They are written in exactly two places - the capture in session_added()
    # below, and the removal handler, which prunes what it deleted so that
    # re-adding the same isolate this session still counts as an addition. Both
    # writes happen before the read they affect, so there is no ordering hazard.
    baseline_key <- NULL
    baseline_isolates <- character(0)

    # All picker choice values (raw column names plus AMR group tokens) the
    # column picker has ever offered, tracked outside the reactive graph for
    # the same reason as baseline_isolates above: col_picker_ui reruns on
    # every metadata_base() refresh and needs to tell a genuinely new field -
    # which should get the normal start-visible/start-hidden default - apart
    # from one the user deliberately hid. Written and read only there.
    col_picker_seen <- character(0)

    # Whether the column picker has reported a selection yet. Until it has,
    # input$col_picker is NULL for "not there yet", not "nothing picked", and
    # the grid starts from the default visibility instead.
    picker_reported <- FALSE

    # AMR groups whose gene columns the grid is built with. A group's genes
    # join the grid the first time it is picked and then stay (hiding them is
    # a visibility toggle like any other column's). DataTables builds a cell
    # for every column of every row on every draw, shown or hidden, and a large
    # database has hundreds of gene columns - so the grid carries only those
    # the user has asked to see. Group labels rather than columns: the
    # synthetic `amr_g<n>` names are reassigned on every read.
    loaded_amr_groups <- reactiveVal(character(0))

    # The version of metadata_base() and the columns the grid was last
    # rendered with, read back by the next render (see output$metadata_table).
    rendered_version <- NULL
    rendered_cols <- character(0)

    session_added <- reactive({
      df <- metadata_base()
      path <- db_path()
      if (is.null(df) || !nrow(df) || is.null(path) || is.na(path)) {
        return(character(0))
      }
      if (!identical(baseline_key, path)) {
        # First view of this database this session: everything present now is
        # the baseline, so nothing is new yet.
        baseline_key <<- path
        baseline_isolates <<- df$isolate
        return(character(0))
      }
      setdiff(df$isolate, baseline_isolates)
    })

    # The same set, split by how each isolate arrived: typing stamps
    # `metadata.source` with SOURCE_LOCAL, a merge stamps the peer's label (see
    # app/logic/db_sources.R). Isolates whose row predates provenance tracking
    # carry NA and count as typed — whatever they are, they are not something
    # this session imported. `sources` names the peer databases involved, for
    # the legend's tooltip.
    session_added_split <- reactive({
      new <- session_added()
      df <- metadata_base()
      empty <- list(
        typed = character(0),
        imported = character(0),
        sources = character(0)
      )
      if (!length(new) || is.null(df)) {
        return(empty)
      }

      src <- if (SOURCE_COL %in% names(df)) {
        as.character(df[[SOURCE_COL]])[match(new, df$isolate)]
      } else {
        rep(NA_character_, length(new))
      }
      is_import <- !is.na(src) & nzchar(src) & src != SOURCE_LOCAL

      list(
        typed = new[!is_import],
        imported = new[is_import],
        sources = sort(unique(src[is_import]))
      )
    })

    # Names of the appended classical-MLST columns (empty when the database has
    # no classical typing). The single source of truth for which columns are
    # read-only, grouped under "Classical MLST", and stripped before save.
    mlst_cols <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      cols <- attr(df, "mlst_cols", exact = TRUE)
      if (is.null(cols)) character(0) else cols
    })

    # Names of the appended AMR-screening columns (empty when the database has no
    # AMR screening). Like mlst_cols: read-only, grouped under "AMR screening",
    # and stripped before save.
    amr_cols <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      cols <- attr(df, "amr_cols", exact = TRUE)
      if (is.null(cols)) character(0) else cols
    })

    # The drug-class / virulence-stress group each AMR gene column belongs to
    # (named by column, in column order). Drives the AMR part of the
    # hierarchical DT header and lets the column picker show/hide a whole drug
    # class at once instead of gene by gene.
    amr_gene_groups <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      groups <- attr(df, "amr_gene_groups", exact = TRUE)
      if (is.null(groups)) character(0) else groups
    })

    # The bare (canonical) gene symbol each AMR gene column holds, for the
    # hierarchical header's leaf row. Same shape as amr_gene_groups().
    amr_gene_labels <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      labels <- attr(df, "amr_gene_labels", exact = TRUE)
      if (is.null(labels)) character(0) else labels
    })

    # Names of the appended custom-variable columns (empty when the database has
    # none defined). Editable here as well as in the Custom Variables panel;
    # both route through coerce_custom_value() / save_custom_values(), so
    # phylotrace_custom_values still has exactly one validated write path.
    custom_cols <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      cols <- attr(df, "custom_cols", exact = TRUE)
      if (is.null(cols)) character(0) else cols
    })

    # Names of the appended cluster columns, one per stored threshold. Never
    # editable: they are computed from the allele profiles, and the Clusters
    # panel of the cgMLST Overview is the one place that writes them.
    cluster_cols <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      cols <- attr(df, "cluster_cols", exact = TRUE)
      if (is.null(cols)) character(0) else cols
    })

    # The category every column sits under in the two-row header, named by
    # column and in column order. The same categories the field picker
    # groups by, so header and picker read as one scheme - except that AMR is
    # split by drug class / virulence-stress group rather than lumped under one
    # "AMR screening" span, which would say nothing a gene name doesn't.
    #
    # `isolate` is deliberately left out: it is the frozen first column, and
    # leaving it ungrouped keeps its single pinned header cell (see
    # .grouped_header_sketch()).
    header_groups <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      cols <- names(df)
      genes <- amr_gene_groups()
      mlst <- mlst_cols()
      custom <- custom_cols()
      clusters <- cluster_cols()
      base <- setdiff(cols, c("isolate", names(genes), mlst, custom, clusters))

      groups <- c(
        stats::setNames(rep("Sample metadata", length(base)), base),
        stats::setNames(rep("Classical MLST", length(mlst)), mlst),
        genes,
        stats::setNames(rep("Clustering", length(clusters)), clusters),
        stats::setNames(rep("Custom variables", length(custom)), custom)
      )
      # Column order, so the sketch's contiguous-run detection sees the runs
      # the frame actually has.
      groups[intersect(cols, names(groups))]
    })

    # The label every column carries in the header's second row: the usual
    # field label, except for the AMR gene columns, whose synthetic `amr_g<n>`
    # names carry no meaning - they show the bare gene symbol instead.
    header_labels <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      cols <- names(df)
      labels <- stats::setNames(field_labels_for(cols), cols)
      genes <- amr_gene_labels()
      if (length(genes)) {
        labels[names(genes)] <- unname(genes)
      }
      labels
    })

    # The custom-variable definitions (id / name / type / levels) behind those
    # columns, keyed by the prefixed column name they appear under. This is what
    # makes the type in `phylotrace_custom_fields` the authority here too: which
    # editor a cell gets and how its value is validated both come from `type`,
    # never from guessing at the column's contents.
    custom_defs <- reactive({
      cols <- custom_cols()
      defs <- guard_db_read(
        "Loading custom variables",
        list_custom_fields(db_path())
      )
      if (!is.data.frame(defs) || !nrow(defs)) {
        # Still carry `column`, so every consumer can index on it without
        # first re-checking whether any variables are defined.
        return(data.frame(
          id = integer(0),
          name = character(0),
          type = character(0),
          levels = character(0),
          column = character(0),
          stringsAsFactors = FALSE
        ))
      }
      defs$column <- custom_col(defs$name)
      defs[defs$column %in% cols, , drop = FALSE]
    })

    # Custom columns of a given type, as column names. Used to hand DT the
    # right native editor per column.
    custom_cols_of_type <- function(wanted) {
      defs <- custom_defs()
      defs$column[defs$type %in% wanted]
    }

    # Every date-typed column on screen: the fixed schema's collection date plus
    # any user-defined date variable, both answered by the shared type map (see
    # app/logic/field_types.R). Drives the native date editor and the `col-date`
    # width floor, so a custom date column behaves exactly like the built-in
    # one. Plain `"date"` only — `called_at` is a timestamp, and a date picker
    # on it would drop its time of day.
    date_cols <- reactive({
      df <- metadata_base()
      guard_db_read(
        "Loading custom variables",
        date_fields(db_path(), names(df), types = "date")
      )
    })

    # ignoreNULL = FALSE: removing the last isolate turns metadata_base() NULL,
    # and the grid must follow it, or the removed rows linger in State$data
    # (and in the selection read-out that reads it).
    observeEvent(
      metadata_base(),
      {
        State$data <- metadata_base()
        State$metadata_dirty <- NULL
        State$custom_dirty <- NULL
        State$pending <- FALSE
      },
      ignoreNULL = FALSE
    )

    # Columns the user can toggle: everything except the always-visible
    # `isolate`. Choice *values* are the raw column names (stable across
    # imports); the labels are the prettified ones.
    optional_cols <- reactive({
      df <- metadata_base()
      if (is.null(df)) character(0) else setdiff(names(df), "isolate")
    })

    # The AMR groups a picker selection names (each picked as one token). The
    # selection is NULL until the picker reports, and when nothing is picked.
    picked_amr_groups <- function(selected) {
      if (!is.character(selected)) {
        return(character(0))
      }
      sub(
        paste0("^", AMR_GROUP_TOKEN_PREFIX),
        "",
        selected[startsWith(selected, AMR_GROUP_TOKEN_PREFIX)]
      )
    }

    # The columns the grid is built with, in frame order: every column except
    # the genes of AMR groups not loaded (see loaded_amr_groups). Every DT
    # column index - an edit's, a sheet batch's, a selected column's - is a
    # position in this vector, not in names(State$data). Groups the picker
    # already holds count as loaded, so a database opened with AMR groups still
    # picked from the last one shows them. isolate(): only a load or a fresh
    # read may change the grid's columns, and both re-render it.
    grid_cols <- reactive({
      df <- metadata_base()
      if (is.null(df)) {
        return(character(0))
      }
      groups <- amr_gene_groups()
      wanted <- union(loaded_amr_groups(), picked_amr_groups(isolate(input$col_picker)))
      setdiff(names(df), names(groups)[!groups %in% wanted])
    })

    # `df` cut to the grid's columns: what the table is rendered and replaced
    # with.
    grid_frame <- function(df) df[, intersect(grid_cols(), names(df)), drop = FALSE]

    # The grid's sort order, column filters and - in Selection mode - selected
    # rows and columns as last reported by the table drawn with `from`
    # columns, moved by column name onto a grid of `to` columns: a re-render
    # that adds columns shifts every index after them. `order` is empty when
    # nothing carries over, so the render keeps its default sort.
    carried_view <- function(from, to) {
      move <- function(idx) match(from[as.integer(idx) + 1L], to) - 1L

      order <- list()
      for (entry in isolate(input$metadata_table_state)$order) {
        entry <- unlist(entry, use.names = FALSE)
        at <- if (length(entry) == 2) move(entry[1]) else NA_integer_
        if (!is.na(at)) {
          order[[length(order) + 1L]] <- list(at, as.character(entry[2]))
        }
      }

      # One filter string per column, in the order of `from`.
      filters <- as.character(isolate(input$metadata_table_search_columns))
      filters <- setNames(filters, from[seq_along(filters)])
      search_cols <- lapply(to, function(col) {
        list(search = if (col %in% names(filters)) unname(filters[col]) else "")
      })

      selected <- NULL
      if (identical(isolate(input$selection_mode), "on")) {
        sel_cols <- move(isolate(input$metadata_table_columns_selected))
        selected <- list(
          rows = as.integer(isolate(input$metadata_table_rows_selected)),
          cols = sel_cols[!is.na(sel_cols)]
        )
      }

      list(order = order, search_cols = search_cols, selected = selected)
    }

    # The grid columns a picker selection shows and hides. An AMR group is
    # picked as one token standing for all its gene columns; the always-shown
    # `isolate` is in neither set.
    picker_visibility <- function(selected, cols) {
      if (!is.character(selected)) {
        selected <- character(0)
      }
      groups <- amr_gene_groups()
      gene_cols <- intersect(names(groups), cols)
      shown_genes <- intersect(
        names(groups)[groups %in% picked_amr_groups(selected)],
        gene_cols
      )
      optional <- setdiff(cols, c("isolate", names(groups)))
      picked_cols <- selected[!startsWith(selected, AMR_GROUP_TOKEN_PREFIX)]
      list(
        show = c(intersect(optional, picked_cols), shown_genes),
        hide = c(setdiff(optional, picked_cols), setdiff(gene_cols, shown_genes))
      )
    }

    # What the grid is showing, as a plain frame: the edits not saved yet
    # included, and the columns the picker has hidden left out. An export
    # that quietly differed from the screen - either by dropping the pending
    # edits or by carrying columns the reader had put away - would be the
    # harder of the two surprises to notice. Values go out raw: the AMR call
    # marks and the date formatting are how the grid draws a cell, not what
    # the cell holds, and a spreadsheet wants the latter.
    visible_entries <- reactive({
      current <- State$data
      source <- if (is.data.frame(current)) current else metadata_base()
      req(is.data.frame(source), nrow(source) > 0)
      df <- grid_frame(source)
      cols <- names(df)
      # Read outside the branch so the dependency is taken either way:
      # `picker_reported` is a plain flag, and a reactive that only looked at
      # the picker once it was TRUE would never be told that it had turned.
      picked <- input$col_picker
      # Before the picker has reported, the grid hides the derived columns and
      # nothing else - exactly as the render does, and not what
      # picker_visibility() makes of an empty selection, which is everything.
      hidden <- if (picker_reported) {
        picker_visibility(picked, cols)$hide
      } else {
        c(mlst_cols(), amr_cols(), cluster_cols())
      }
      df[, setdiff(cols, hidden), drop = FALSE]
    })

    overview_ui$table_exports(
      output,
      "export_entries",
      function() "database_entries",
      visible_entries
    )

    output$col_picker_ui <- renderUI({
      # This output reruns on every metadata_base() refresh - including a
      # Discard, which bumps reload_token() precisely to catch this grid up
      # with the database (see the discard observer) - and virtualSelectInput
      # has no incremental "choices changed" path through renderUI: each
      # rerun re-sends the widget's full markup, which the browser treats as
      # a fresh element and re-initializes to whatever `selected=` says here.
      # Anchoring on the field's *current* picker value rather than always
      # falling back to the fixed default is what keeps a Discard from also
      # wiping out the user's field visibility choices. isolate(): reading
      # input$col_picker must not itself become a dependency of this output -
      # col_picker has updateOn = "close" so it usually only changes when the
      # dropdown closes anyway, but making the read reactive would still wire
      # this renderUI to rerun (and rebuild the whole widget, closing it) on
      # every value it sends - the failure mode any picker with no updateOn
      # hits: it updates live on every click, so a reactive read would rebuild
      # (and close) it after each one.
      prev_selected <- isolate(input$col_picker)

      cols <- optional_cols()
      mlst <- mlst_cols()
      amr <- amr_cols()
      amr_groups <- amr_gene_groups()
      gene_cols <- names(amr_groups)
      custom <- custom_cols()

      # Group the derived MLST columns and the custom variables under their own
      # headings so the user can pick them out as categories. Individual gene
      # columns are never picker entries of their own: one entry per drug-class
      # / virulence-stress group is added below instead, so toggling it
      # shows/hides every gene column under that group at once (see the
      # col_picker observer, which resolves the group token back to columns).
      choices <- grouped_field_choices(
        setdiff(cols, gene_cols),
        mlst,
        character(0),
        custom
      )

      if (length(amr_groups)) {
        group_labels <- unique(unname(amr_groups))
        if (!is.list(choices)) {
          choices <- list("Sample metadata" = choices)
        }
        choices[["AMR screening"]] <- stats::setNames(
          paste0(AMR_GROUP_TOKEN_PREFIX, group_labels),
          group_labels
        )
        # grouped_field_choices() has no AMR entry to place any more (every AMR
        # column is a gene, and those are withheld above), so the group added
        # here lands last. Restore the categories' intended reading order.
        choices <- choices[intersect(
          c(
            "Sample metadata",
            "Classical MLST",
            "AMR screening",
            "Clustering",
            "Custom variables"
          ),
          names(choices)
        )]
      }

      # virtualSelectInput rather than pickerInput: in multiple mode it puts a
      # checkbox on every optgroup header (disableOptionGroupCheckbox defaults
      # to FALSE), which is the only way to (de)select a whole category at once
      # - bootstrap-select has no equivalent. Same nested-list `choices`, and
      # the input value is still a plain character vector of column names.
      virtualSelectInput(
        ns("col_picker"),
        label = NULL,
        choices = choices,
        # Derived MLST / AMR columns start hidden - the user opts into the
        # category to show them. Custom variables, being the user's own data,
        # start visible. Keep this consistent with the DT's initial column
        # visibility. That default only applies the first time this renders
        # (prev_selected is NULL then) and to any field appearing for the
        # first time on a later rerun (a new custom variable, say); every
        # other field keeps whatever the user had picked, dropping only
        # choices that stopped existing (see prev_selected above).
        selected = {
          all_values <- unlist(choices, use.names = FALSE)
          default_visible <- setdiff(cols, c(mlst, amr, cluster_cols()))
          sel <- if (is.null(prev_selected)) {
            default_visible
          } else {
            kept <- intersect(prev_selected, all_values)
            new_fields <- setdiff(all_values, col_picker_seen)
            union(kept, intersect(new_fields, default_visible))
          }
          col_picker_seen <<- all_values
          sel
        },
        multiple = TRUE,
        search = TRUE,
        # Without this, the header checkbox selects every option in the list,
        # not just the ones the search term currently matches - surprising
        # when the dropdown is showing a filtered subset.
        selectAllOnlyVisible = TRUE,
        searchPlaceholderText = "Search fields ...",
        placeholder = "Show fields …",
        optionsCount = 8,
        noOfDisplayValues = 2,
        # This tab pane is a bslib fill container (overflow: hidden), which
        # clips the dropdown once it grows taller than the remaining space.
        # Render it into <body> instead so it escapes that clip.
        dropboxWrapper = "body",
        # virtual-select's own "show as popup" mode (normally mobile-only,
        # gated behind popupDropboxBreakpoint) centers the dropbox over the
        # whole viewport with a backdrop instead of anchoring it under the
        # toggle - forced on unconditionally here by setting the breakpoint
        # above any real screen width, so a 300px-wide sidebar control never
        # has to open a box far wider than itself in place.
        showDropboxAsPopup = TRUE,
        popupDropboxBreakpoint = "10000px",
        # One column-visibility pass per dropdown session rather than one per
        # click: toggling a whole group otherwise redraws the table per option.
        updateOn = "close",
        width = "100%"
      )
    })

    observeEvent(
      session_reset(),
      {
        State$data <- NULL
        State$pending <- FALSE
        sheet_grid$clear_history(history)
        loaded_amr_groups(character(0))
        reload_token(reload_token() + 1L)
      },
      ignoreInit = TRUE
    )

    # Someone else wrote what this grid is showing: custom variable definitions
    # or values (the Custom Variables panel), the isolate pool (typing, a
    # removal), or the metadata itself (a merge or a restore).
    #
    # Skipped while edits are pending. This grid is the one place in the app
    # holding uncommitted user input, so an automatic re-read is not a refresh -
    # it is data loss. It goes stale instead, and catches up on the next save,
    # discard or explicit "Reload Database"; main.R's reload notification warns
    # about the pending edits before offering that button.
    observeEvent(
      db_events$revision(
        db_rev,
        "custom_fields",
        "isolates",
        "metadata",
        "clusters"
      ),
      {
        if (!isTRUE(State$pending)) {
          reload_token(reload_token() + 1L)
        }
      },
      ignoreInit = TRUE
    )

    # Whether the database has entries to show. The grid's container below
    # follows only this, not every read: a re-read (Discard, a reload)
    # re-renders the grid inside the container it already has. Rebuilt along
    # with the container, a grid hundreds of columns wide spent over a minute
    # in the browser - DT's widget restyles the whole new table once per
    # filter cell while it sets up the filter row.
    has_entries <- reactiveVal(FALSE)
    observe(has_entries(!is.null(metadata_base())))

    output$table_ui <- renderUI({
      if (!has_entries()) {
        return(div(
          class = "db-empty-hint",
          "No entries in this database yet.",
          tags$br(),
          "Add isolates by typing them in the ",
          tags$strong("Add Isolates"),
          " module."
        ))
      }

      # The overlay covers the grid from here until its first draw (removed in
      # metadata_table's initComplete); autoWaiter only covers the server
      # building the widget, not the browser fetching and drawing its rows.
      tagList(
        table_loading("Loading entries ..."),
        DTOutput(ns("metadata_table"), fill = TRUE)
      )
    })

    output$metadata_table <- renderDT({
      base <- metadata_base()
      req(base)

      # A fresh read is drawn as read. Any other render - an AMR group's genes
      # joining the grid - redraws the grid the user is looking at: from
      # State$data, which holds the edits not saved yet (only a fresh read
      # replaces it, see the observer on metadata_base()), and with the view
      # they left it in. isolate(): State$data changes with every edit, whose
      # cells are pushed to the grid without a re-render (see
      # apply_cell_edits()).
      current <- isolate(State$data)
      version <- attr(base, "base_version", exact = TRUE)
      fresh_read <- !identical(version, rendered_version) || !is.data.frame(current)
      df <- grid_frame(if (fresh_read) base else current)
      cols <- names(df)
      view <- if (!fresh_read) carried_view(rendered_cols, cols)
      rendered_version <<- version
      rendered_cols <<- cols

      # Isolates that entered this database during the current session, split by
      # provenance: typed ones get the .session-new-row class, merged-in ones
      # .session-import-row (both styled subtly in main.scss). Serialised to JS
      # array literals for the rowCallback below.
      added <- session_added_split()
      new_isolates <- added$typed
      imported_isolates <- added$imported
      has_new <- length(new_isolates) > 0
      has_imported <- length(imported_isolates) > 0

      # Default-sorted on below via options$order: newest isolate first, so a
      # session's new rows (highlighted via .session-new-row) surface at the
      # top without needing to scroll or track a "just added" state.
      called_at_idx <- .dt_idx(cols, "called_at")
      # MLST / AMR columns are derived from typing (classical_mlst / amr_summary)
      # and are never editable here. Custom variables are: their edits are
      # validated and routed to phylotrace_custom_values on save. The derived
      # ones additionally start hidden, until the user opts into their category;
      # once the picker has reported, the grid shows what it holds instead, so
      # a re-render never undoes the user's column choices.
      derived <- c(mlst_cols(), amr_cols(), cluster_cols())
      readonly_idx <- .dt_idx(cols, c(READONLY_COLS, derived))
      hidden_idx <- .dt_idx(
        cols,
        if (picker_reported) {
          picker_visibility(isolate(input$col_picker), cols)$hide
        } else {
          derived
        }
      )
      # Two bases on purpose — see .dt_editable_idx(). The className targets
      # below are columnDefs (0-based); the editable list is not.
      date_idx <- .dt_idx(cols, date_cols())
      edit_date_idx <- .dt_editable_idx(cols, date_cols())
      edit_numeric_idx <- .dt_editable_idx(
        cols,
        custom_cols_of_type(NUMBER_INPUT_TYPES)
      )

      # AMR gene columns hold a call-state factor, NA where the gene was not
      # found (see load_amr_matrix()). Render the state as a mark rather than
      # its word, so a wide grid of genes stays scannable, and title each one so
      # the distinction is discoverable without a legend. The raw level is
      # returned for every non-display request, which is what keeps sorting and
      # the column's level dropdown filtering on the state itself.
      gene_idx <- .dt_idx(cols, names(amr_gene_groups()))
      has_amr <- length(gene_idx) > 0

      # Legend(s) explaining marks this table draws without a visible key of
      # their own: the AMR call marks above and the .session-new-row highlight
      # (rowCallback below). Built once, up front, as a plain HTML string -
      # appended to DataTables' own info text by infoCallback (see dt_args)
      # rather than injected as a DOM node, because DataTables replaces the
      # info div's content wholesale on every draw (paging, filtering, and the
      # column-visibility.dt redraw the picker triggers), which would wipe out
      # anything appended only once via initComplete.
      legend_html <- ""
      if (has_amr || has_new || has_imported) {
        parts <- character(0)
        if (has_amr) {
          parts <- c(
            parts,
            paste0(
              '<span class="amr-legend">',
              '<span class="amr-call amr-call-match" title="Match — reported without abritamr&#39;s * flag: an exact allele, or a gene outside an AMRFinderPlus gene family (point mutations are never flagged)">&#10003;</span> match&ensp;',
              '<span class="amr-call amr-call-inexact" title="Inexact — flagged * by abritamr: a gene-family hit with no exact allele match, named after its closest reference allele">&#10003;*</span> inexact&ensp;',
              '<span class="amr-call amr-call-partial" title="Partial — one of abritamr&#39;s partial matches: cut at a contig end, interrupted (e.g. an internal stop codon) or a bare HMM motif; the gene may be truncated or non-functional">~</span> partial',
              '</span>'
            )
          )
        }
        # Two separate entries rather than one "added this session": the two
        # tints mean different things (typed here vs merged in from a peer), and
        # a single count would leave the second tint unexplained. The import
        # entry names its source databases on hover — the same labels the Source
        # column carries, so the legend and the column agree.
        if (has_new) {
          parts <- c(
            parts,
            paste0(
              '<span class="session-new-legend">',
              '<span class="session-new-swatch"></span>',
              if (length(new_isolates) == 1) {
                "1 isolate"
              } else {
                paste0(length(new_isolates), " isolates")
              },
              " typed this session",
              '</span>'
            )
          )
        }
        if (has_imported) {
          parts <- c(
            parts,
            paste0(
              '<span class="session-new-legend" title="',
              htmltools::htmlEscape(
                paste0("From: ", paste(added$sources, collapse = ", ")),
                attribute = TRUE
              ),
              '">',
              '<span class="session-import-swatch"></span>',
              if (length(imported_isolates) == 1) {
                "1 isolate"
              } else {
                paste0(length(imported_isolates), " isolates")
              },
              " imported this session",
              '</span>'
            )
          )
        }
        legend_html <- paste0(
          '<span class="dt-legend-group">',
          paste(parts, collapse = ""),
          '</span>'
        )
      }

      # `dtfc-fixed-left` pins `isolate` with a sticky cell (main.scss), under
      # the class name of the FixedColumns extension the rest of the styling
      # keys off. The extension itself re-styled every drawn cell on every draw
      # and column re-measure, a pass over rows x columns^2 cells.
      column_defs <- list(
        list(className = "dt-left", targets = "_all"),
        list(className = "dtfc-fixed-left", targets = 0L),
        list(className = "col-readonly", targets = readonly_idx)
      )
      if (length(gene_idx)) {
        column_defs <- c(
          column_defs,
          list(list(
            targets = gene_idx,
            className = "amr-gene-cell",
            render = DT::JS(
              "function(data, type) {
                if (type !== 'display') return data;
                if (data === 'Match') {
                  return '<span class=\"amr-call amr-call-match\" title=\"Match — reported without abritamr&#39;s * flag: an exact allele, or a gene outside an AMRFinderPlus gene family (point mutations are never flagged)\">&#10003;</span>';
                }
                if (data === 'Inexact') {
                  return '<span class=\"amr-call amr-call-inexact\" title=\"Inexact — flagged * by abritamr: a gene-family hit with no exact allele match, named after its closest reference allele\">&#10003;*</span>';
                }
                if (data === 'Partial') {
                  return '<span class=\"amr-call amr-call-partial\" title=\"Partial — one of abritamr&#39;s partial matches: cut at a contig end, interrupted (e.g. an internal stop codon) or a bare HMM motif; the gene may be truncated or non-functional\">~</span>';
                }
                return '';
              }"
            )
          ))
        )
      }
      # Give every date column a wider floor than the rest (see col-date in
      # main.scss): a native date input is wider than the 6rem general floor, so
      # without this DT grows the column the moment the editor opens and reflows
      # everything to its right. Guarded on length() because DT's columnDefs
      # treat an empty `targets` as "all columns".
      if (length(date_idx)) {
        column_defs <- c(
          column_defs,
          list(list(className = "col-date", targets = date_idx))
        )
      }
      # Start the MLST columns hidden; the picker toggles them. This keeps the
      # initial DT state consistent with the picker (which starts them
      # deselected).
      if (length(hidden_idx)) {
        column_defs <- c(
          column_defs,
          list(list(visible = FALSE, targets = hidden_idx))
        )
      }

      # The two-row category header. Skipped in the degenerate case where no
      # column has a category at all, which leaves DT's default single-row
      # header (driven by `colnames` below).
      groups <- header_groups()
      sketch <- if (length(groups)) {
        .grouped_header_sketch(cols, header_labels(), groups)
      }

      # Everything Selection mode changes about how the table behaves, done in
      # the browser off a single class rather than by re-rendering. DT's
      # `selection` / `editable` / `ordering` are all render-time arguments, so
      # driving the mode from R meant rebuilding the widget on every toggle -
      # which threw away unsaved cell edits, reset the column picker's
      # visibility choices and jumped the scroll position back to the top.
      #
      # isolate(): the mode is read here only to set the *initial* class, and
      # must not make this render depend on it - that dependency is exactly
      # what caused the rebuild. Live changes arrive as a message instead (see
      # the selection_mode observer below).
      #
      # Every listener is on the wrapper in the capture phase, because that is
      # the one place that sees a click before all three things that would
      # otherwise act on it: DataTables' sort handlers (bound on the header
      # cells), its row/cell selection (delegated on the table), and DT's
      # double-click cell editor. Stopping an event there reliably suppresses
      # the behaviour that does not belong to the current mode.
      selection_js <- sprintf(
        "var host = document.getElementById(%s);
              var selOn = function() {
                return !!host && host.classList.contains('dt-selection-mode');
              };
              // Edit mode's spreadsheet layer (app/js/dt-sheet.js). It stands
              // down in Selection mode, where clicks pick whole rows and
              // columns instead - and a drag picks a run of rows
              // (app/js/dt-row-drag.js).
              %s
              App.attachRowDrag(api, { inputId: %s, isActive: selOn });
              // Mirrored onto the tables as well as their container, so both
              // `.dt-selection-mode table` and `table.dt-selection-mode` work
              // as CSS hooks (scrollX clones the table three times over).
              var applyMode = function(on) {
                if (!host) return;
                // DT keeps a row's selection on its DOM node, and the grid
                // only creates the nodes of rows it has drawn.
                if (on) App.createAllRows(api);
                host.classList.toggle('dt-selection-mode', !!on);
                $(host).find('table').toggleClass('dt-selection-mode', !!on);
              };
              Shiny.addCustomMessageHandler(%s, function(msg) {
                applyMode(msg && msg.on);
                if (msg && msg.on) sheet.clear();
              });
              applyMode(%s);

              var selectAllId = %s;
              var wrapperEl = $(tableNode).closest('.dataTables_wrapper')[0];
              if (wrapperEl) {
                // Header: select the column rather than sorting by it. The
                // column is resolved through the `data-col-idx` the header and
                // footer cells share (see .grouped_header_sketch()) rather
                // than DataTables' own api.column(node), which has to walk its
                // column/header model to answer and on this table (250+ rows,
                // FixedColumns, scrollX) was observed to block the page for
                // tens of seconds - the same class of cost as columns.adjust()
                // above. The click is forwarded to the matching footer cell
                // because that is where DT binds column selection; the footer
                // is hidden (main.scss) and exists only for this.
                wrapperEl.addEventListener('click', function(e) {
                  if (!selOn()) return;
                  // Never swallow a click meant for the filter row's inputs.
                  if (e.target.closest('input, select, textarea, label')) return;
                  var th = e.target.closest('.dataTables_scrollHead thead th.dt-hdr-leaf, .dataTables_scrollHead thead th.dt-hdr-ungrouped');
                  if (!th) return;
                  e.stopPropagation();
                  e.preventDefault();
                  var idx = th.getAttribute('data-col-idx');
                  if (idx === null) return;
                  // Isolate (always column 0 - see rowCallback's data[0]) is
                  // the row identity, not a data field: selecting *it* is not
                  // a meaningful gesture, but selecting every row is.
                  if (idx === '0') {
                    Shiny.setInputValue(selectAllId, Math.random());
                    return;
                  }
                  var sel = 'th[data-col-idx=\"' + idx + '\"]';
                  var footerCell = $(wrapperEl).find('.dataTables_scrollFoot ' + sel)[0];
                  if (!footerCell) footerCell = tableNode.querySelector('tfoot ' + sel);
                  if (footerCell) $(footerCell).trigger('click');
                }, true);

                // Body: never open DT's double-click cell editor while
                // selecting.
                wrapperEl.addEventListener('dblclick', function(e) {
                  if (!selOn()) return;
                  if (!e.target.closest('.dataTables_scrollBody tbody td')) return;
                  e.stopPropagation();
                }, true);

                // Body: never toggle a row while editing. DT selects rows on
                // mousedown, a different event from the click the editor opens
                // on, so suppressing it leaves editing untouched. Propagation
                // only - the default action still runs, so text selection and
                // focus inside a cell behave normally.
                wrapperEl.addEventListener('mousedown', function(e) {
                  if (selOn()) return;
                  if (!e.target.closest('.dataTables_scrollBody tbody tr')) return;
                  e.stopPropagation();
                }, true);
              }",
        jsonlite::toJSON(ns("metadata_table"), auto_unbox = TRUE),
        sheet_grid$sheet_attach_js(
          ns("metadata_table_sheet"),
          readonly_idx,
          sheet_grid$sheet_lists(
            cols,
            custom_defs(),
            fixed = list(geo_loc_name_country = country_names())
          ),
          active = "function() { return !selOn(); }"
        ),
        jsonlite::toJSON(ns("metadata_table_row_drag"), auto_unbox = TRUE),
        jsonlite::toJSON(ns("dt_selection_mode"), auto_unbox = TRUE),
        if (isolate(identical(input$selection_mode, "on"))) "true" else "false",
        jsonlite::toJSON(ns("select_all_isolates"), auto_unbox = TRUE)
      )

      # DT's `container` builds its own default header when the argument is
      # missing entirely - passing an explicit NULL is not the same thing and
      # breaks rendering, so it is only added to the call when there is a
      # sketch to use (do.call, rather than passing container = sketch below).
      dt_args <- list(
        df,
        rownames = FALSE,
        # Cells are escaped when drawn (sheet_grid$text_cells()), headers here.
        escape = FALSE,
        colnames = htmltools::htmlEscape(field_labels_for(cols)),
        filter = "top",
        # Drop the default "display" class's zebra striping (keep borders /
        # hover / sortable) so the cells aren't tinted per row. The
        # `dt-selection-mode` hook is *not* set here - see the initComplete
        # block, which adds and removes it client-side.
        class = "row-border order-column",
        # Editing and selection are both wired up unconditionally, and which
        # one a click means is decided client-side (see initComplete). None of
        # these three can be changed after the fact - they are render-time
        # arguments - so making them depend on the mode meant re-rendering on
        # every toggle, which discarded unsaved cell edits, the column picker's
        # visibility choices and the scroll position.
        editable = list(
          target = "cell",
          disable = list(columns = readonly_idx),
          # Native inputs per column type, the same way database_custom.R
          # does it: DT builds a <input type="date"> / <input type="number">
          # itself and its own blur/Escape teardown keeps working. (This
          # replaces a MutationObserver that retyped DT's text input after
          # the fact — which had to re-parse and re-focus the input, and
          # only ever knew about the one hardcoded collection-date column.)
          numeric = edit_numeric_idx,
          date = edit_date_idx
        ),
        # Click a row to select it, click a header cell (forwarded to the
        # hidden footer - see initComplete) to select its column. Read back via
        # input$metadata_table_rows_selected / _columns_selected in
        # selection_stats_ui below.
        selection = list(target = "row+column"),
        # Client-side, with only the rows in view drawn (see
        # sheet_grid$window_options()): an edit, sort or filter redraws a
        # window of rows in the browser instead of fetching and rebuilding
        # every row from the server.
        options = c(sheet_grid$window_options(), list(
          dom = "ti",
          scrollX = TRUE,
          scrollY = "1px",
          scrollCollapse = TRUE,
          columnDefs = c(column_defs, list(sheet_grid$text_cells())),
          # Tag rows for isolates added this session (data[0] is the isolate,
          # since rownames = FALSE) so main.scss can tint them.
          rowCallback = DT::JS(sprintf(
            "function(row, data) {
               var iso = String(data[0]);
               var newSet = %s;
               var importedSet = %s;
               if (newSet.indexOf(iso) !== -1) {
                 row.classList.add('session-new-row');
               } else if (importedSet.indexOf(iso) !== -1) {
                 row.classList.add('session-import-row');
               }
             }",
            jsonlite::toJSON(new_isolates),
            jsonlite::toJSON(imported_isolates)
          )),
          initComplete = DT::JS(sprintf(
            "function(settings) {
              var api = this.api();
              var tableNode = api.table().node();

              // The rows are drawn: lift the loading overlay (table_ui).
              $(tableNode).closest('.db-page_body').find('.loci-table-loading').remove();

              // Only the rows in view are drawn (app/js/dt-grid-window.js).
              App.attachGridWindow(api);

              // The scroll position, kept per grid so that a re-render of the
              // same data (an AMR group's genes joining it) puts the user
              // back where they were. A fresh read starts from the top, as
              // it always has. The grid's one scrollport is .dataTables_scroll
              // (main.scss), with its full height already padded out above.
              var scroller = $(tableNode).closest('.dataTables_scroll')[0];
              var views = window.ptGridScroll = window.ptGridScroll || {};
              var viewKey = %s;
              if (!%s) delete views[viewKey];
              if (scroller) {
                if (views[viewKey]) {
                  scroller.scrollTop = views[viewKey].top;
                  scroller.scrollLeft = views[viewKey].left;
                }
                scroller.addEventListener('scroll', function() {
                  views[viewKey] = { top: scroller.scrollTop, left: scroller.scrollLeft };
                }, { passive: true });
              }

              %s

              // A native date input only accepts YYYY-MM-DD, so a stored value
              // in any other shape (legacy rows, an import) lands in the editor
              // blank — and blurring that blank would commit it, wiping the
              // date. Recover it from the cell's own data, which DT has not
              // touched yet, and offer it in the form the input can hold.
              $(tableNode).on('focusin', 'input[type=date]', function() {
                // Native date inputs have no format option; the displayed
                // component order/separator follows the browser locale of the
                // element's `lang`. ja renders yyyy/mm/dd, matching the rest
                // of the app's date display.
                this.setAttribute('lang', 'ja');
                if (this.value) return;
                var td = $(this).closest('td');
                if (!td.length) return;
                var raw = api.cell(td[0]).data();
                raw = (raw === null || raw === undefined) ? '' : String(raw).trim();
                if (!raw) return;
                // A date known only to the month or year has no native-input
                // form; edit it as text rather than invent a day for it.
                if (/^\\d{4}(-\\d{1,2})?$/.test(raw)) {
                  this.type = 'text';
                  this.value = raw;
                  return;
                }
                var d = new Date(raw);
                if (!isNaN(d.getTime())) this.value = d.toISOString().split('T')[0];
              });

              // Re-measure once the picker has finished changing columns.
              //
              // DataTables fires column-visibility.dt once *per column*, not
              // once per change, so toggling a whole category announces 33 of
              // them, and columns.adjust() re-measures every column each time.
              // Run per event, that blocked the main thread for ~45 seconds
              // (back when every row was drawn and FixedColumns re-styled all
              // of them on each measure) and had Chrome offering \"Page
              // Unresponsive\".
              //
              // The whole burst is synchronous, so a zero-delay timer coalesces
              // it into the single pass this always meant to be: the first
              // event schedules, the rest are absorbed, and the measure runs
              // once with every column already in its final state.
              var visibilityRedraw = null;
              api.on('column-visibility.dt', function() {
                if (visibilityRedraw) return;
                visibilityRedraw = setTimeout(function() {
                  visibilityRedraw = null;
                  api.columns.adjust().draw(false);
                }, 0);
              });

              // Flex-align DataTables' own \"Showing x to y of z entries\" info
              // div (dom: 'ti') against whatever legend infoCallback below adds
              // to it, so info text stays left and the legend(s) sit on the
              // right. Added once here rather than per-draw: DataTables
              // replaces the info div's *content* on every draw (see
              // infoCallback), but never touches its class list, so this
              // survives redraws (paging, filtering, column visibility) fine.
              $(tableNode)
                .closest('.dataTables_wrapper')
                .children('.dataTables_info')
                .addClass('session-legend-row');
            }",
            jsonlite::toJSON(ns("metadata_table"), auto_unbox = TRUE),
            if (fresh_read) "false" else "true",
            selection_js
          )),
          # DataTables rebuilds the info div's *content* from scratch on every
          # draw (paging, filtering, and - critically - the columns.adjust()
          # redraw the column-visibility.dt handler above triggers when the
          # picker toggles a column). Appending the legend as a DOM child in
          # initComplete only survives the first draw; infoCallback is called
          # on every draw and its return value becomes the div's new content,
          # so the legend has to be rebuilt here each time to survive column
          # toggling. The legend markup itself is static (built once, in R,
          # as legend_html above), not templated with each draw's own
          # start/end/total shown in `pre`.
          infoCallback = DT::JS(sprintf(
            "function(settings, start, end, max, total, pre) {
              return pre + %s;
            }",
            jsonlite::toJSON(legend_html, auto_unbox = TRUE)
          ))
        ))
      )
      if (!is.null(sketch)) {
        dt_args$container <- sketch
      }
      if (length(view$order)) {
        dt_args$options$order <- view$order
      } else if (length(called_at_idx)) {
        dt_args$options$order <- list(list(called_at_idx, "desc"))
      }
      # Column filters and the selection carried over from the grid this
      # render replaces (see carried_view()). DT fills its filter row from
      # `searchCols`.
      if (!is.null(view)) {
        dt_args$options$searchCols <- view$search_cols
      }
      if (!is.null(view$selected)) {
        dt_args$selection$selected <- view$selected
      }
      do.call(datatable, dt_args)
    }, server = FALSE)

    proxy <- dataTableProxy("metadata_table", session = session)

    # Selection mode, pushed to the browser rather than re-rendered into the
    # table (see selection_js in the render for what the client does with it,
    # and why a re-render is not an option here).
    #
    # Leaving the mode also clears the selection: the highlight is drawn from a
    # class DT leaves on the rows, so it would otherwise stay on screen in Edit
    # mode with nothing left to act on it. Neither call redraws the table -
    # both only add and remove that class - so the scroll position survives.
    observeEvent(
      input$selection_mode,
      {
        on <- identical(input$selection_mode, "on")
        session$sendCustomMessage(ns("dt_selection_mode"), list(on = on))
        if (!on) {
          selectRows(proxy, integer(0))
          selectColumns(proxy, integer(0))
        }
      },
      ignoreInit = TRUE
    )

    # What the *other* mode does, under the Edit/Select toggle.
    output$mode_hint_ui <- renderUI({
      div(
        class = "selection-stats-empty",
        if (identical(input$selection_mode, "on")) {
          paste(
            "Switch to Edit to change values like in a spreadsheet:",
            "type, paste, fill, undo."
          )
        } else {
          "Switch to Select to pick whole rows or columns, e.g. to remove isolates."
        }
      )
    })

    # A drag across rows in Selection mode (app/js/dt-row-drag.js): the swept
    # isolates all take the state DT gave the row the drag started on. Merged
    # into DT's own selection, so selected rows a filter hides are kept.
    observeEvent(input$metadata_table_row_drag, {
      req(identical(input$selection_mode, "on"), is.data.frame(State$data))
      msg <- input$metadata_table_row_drag
      rows <- match(as.character(unlist(msg$isolate)), State$data$isolate)
      rows <- rows[!is.na(rows)]
      current <- input$metadata_table_rows_selected
      selectRows(
        proxy,
        if (isTRUE(msg$select)) union(current, rows) else setdiff(current, rows)
      )
    })

    # Isolate header click (Selection mode only - see the forwarder built into
    # metadata_table's initComplete): toggles every row through the same path
    # DT's own row-click handler uses, rather than reimplementing row
    # selection by hand, so a single click afterwards still toggles correctly
    # off this "select all" state instead of desyncing from it. Already-all-
    # selected is the only state a second click clears - anything short of
    # that (nothing, or some hand-picked subset) reads as "not all yet" and
    # a click fills the rest in, the same convention a header checkbox uses.
    observeEvent(input$select_all_isolates, {
      df <- State$data
      req(is.data.frame(df), nrow(df) > 0)
      all_selected <- length(input$metadata_table_rows_selected) == nrow(df)
      selectRows(proxy, if (all_selected) integer(0) else seq_len(nrow(df)))
    })

    # Short read-out of the grid's row+column selection, in the sidebar below
    # "Remove isolates". Rows and columns are reported separately because
    # that is what the highlight actually means: selecting a row highlights it
    # across every column, and selecting a column highlights it down every
    # row - the two are independent, not the corners of one rectangle.
    # Reads State$data (not metadata_base()) so an unsaved edit is reflected
    # here immediately, same as the table itself.
    output$selection_stats_ui <- renderUI({
      df <- State$data
      if (!is.data.frame(df)) {
        return(NULL)
      }

      # Off: report nothing rather than trust input$metadata_table_..._selected.
      # The mode observer clears the selection on the way out, but that is a
      # round trip - this output would otherwise render the outgoing selection
      # once, in Edit mode, before the cleared value arrives.
      if (!identical(input$selection_mode, "on")) {
        return(tagList(
          div(class = "control-group-label", "Table gestures"),
          sheet_grid$sheet_hints()
        ))
      }

      rows <- input$metadata_table_rows_selected
      col_idx <- input$metadata_table_columns_selected
      cols <- if (length(col_idx)) grid_cols()[col_idx + 1L] else character(0)

      if (!length(rows) && !length(cols)) {
        return(tagList(
          div(class = "control-group-label", "Table gestures"),
          sheet_grid$key_hints(
            list(
              list(keys = tags$kbd("Row"), what = "Select an isolate"),
              list(keys = tags$kbd("Drag"), what = "Select or unselect several"),
              list(keys = tags$kbd("Header"), what = "Select a field"),
              list(keys = tags$kbd("Isolate"), what = "Click its header to select all")
            ),
            note = "Select rows or columns to see statistics here."
          )
        ))
      }

      lines <- list()

      if (length(rows)) {
        lines[[length(lines) + 1L]] <- div(
          class = "selection-stats-line",
          tags$strong(length(rows)),
          if (length(rows) == 1) " isolate selected" else " isolates selected"
        )
      }

      if (length(cols)) {
        selected_vals <- df[, cols, drop = FALSE]
        total <- nrow(df) * length(cols)
        filled <- sum(vapply(
          selected_vals,
          function(v) sum(!is.na(v) & nzchar(trimws(as.character(v)))),
          integer(1)
        ))
        lines[[length(lines) + 1L]] <- div(
          class = "selection-stats-line",
          tags$strong(length(cols)),
          if (length(cols) == 1) " field selected" else " fields selected",
          sprintf(" (%d/%d filled)", filled, total)
        )

        # A numeric aggregate only when every selected value the aggregate
        # would cover is itself numeric - i.e. the selected fields are all
        # numeric custom variables. Mixing in a text or date field would make
        # a sum/mean meaningless, so it is skipped rather than guessed at.
        numeric_cols <- intersect(cols, custom_cols_of_type(NUMERIC_TYPES))
        if (length(numeric_cols) == length(cols)) {
          nums <- unlist(df[, numeric_cols, drop = FALSE], use.names = FALSE)
          nums <- nums[!is.na(nums)]
          if (length(nums)) {
            lines[[length(lines) + 1L]] <- div(
              class = "selection-stats-line",
              sprintf(
                "Sum %s · Mean %s · Min %s · Max %s",
                format(sum(nums), big.mark = ",", trim = TRUE),
                format(round(mean(nums), 2), big.mark = ",", trim = TRUE),
                format(min(nums), big.mark = ",", trim = TRUE),
                format(max(nums), big.mark = ",", trim = TRUE)
              )
            )
          }
        }
      }

      div(class = "selection-stats", lines)
    })

    # Undo/redo steps for this grid's edits (see app/logic/sheet_grid.R). Kept
    # across saves, so a saved change can still be undone into a new pending
    # edit; dropped on discard and whenever a different database is shown.
    history <- sheet_grid$new_history()

    # Validates a batch of cell edits and applies the accepted ones to in-memory
    # state, pushing the result to the table without a full re-render. `edits`
    # holds one row per cell: `row` (in State$data), `column` and `value` (as
    # typed or pasted); `skipped` counts read-only cells the client already left
    # out, for the report. DT's single-cell editor, the spreadsheet layer's
    # paste/cut/delete/fill and undo/redo (`kind`) all land here, so every route
    # obeys the same rules and is recorded in the same history.
    #
    # Two destinations behind one table: a metadata column is edited in place in
    # State$data and buffered in State$metadata_dirty for save_metadata_table(),
    # while a custom-variable column is buffered in State$custom_dirty for
    # save_custom_values(). Both dirty buffers are tidy one-row-per-cell diffs,
    # so a save writes exactly the cells the user touched rather than a whole
    # snapshot - see save_metadata_table()'s docs for why that distinction is
    # what keeps two sessions editing the same database from clobbering each
    # other. Mirrors the same flow in database_custom.R.
    #
    # Typed cells are validated by type: a custom variable by its declared
    # type, any other date column (sample_collection_date) as a date, a numeric
    # metadata column as a number. Free-text metadata is stored as given. Undo
    # and redo restore values the grid held before, so they skip validation.
    #
    # Every cell the batch names is then pushed back to the grid with the value
    # it now holds (sheet_grid$patch_cells()): an accepted edit's stored form,
    # a rejected one's previous value, whatever a paste, fill or undo wrote.
    # The grid redraws only for cells that differ from what it shows, and
    # never under an open editor (app/js/dt-grid-patch.js) - the table-wide
    # reload this replaced tore out an editor the user had meanwhile opened in
    # the next cell. DT's own editor draws the grid itself after committing,
    # as it does for every client-side table, so its sort and filter caches
    # are never left built from the data before the edit.
    apply_cell_edits <- function(edits, skipped = 0L, kind = "edit") {
      df <- State$data
      # The client never offers read-only cells, but the payload is not what
      # decides that.
      locked <- is.na(edits$column) |
        edits$column %in%
          c(READONLY_COLS, mlst_cols(), amr_cols(), cluster_cols())
      defs <- custom_defs()
      dates <- date_cols()
      numeric_cols <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], defs$column)

      res <- sheet_grid$apply_edits(
        df,
        edits[!locked, , drop = FALSE],
        # First match wins, so a custom variable's own type comes first.
        types = c(
          setNames(defs$type, defs$column),
          setNames(rep("date", length(dates)), dates),
          GEO_COL_TYPES,
          setNames(rep("numeric", length(numeric_cols)), numeric_cols)
        ),
        levels = setNames(defs$levels, defs$column),
        na_cols = c(defs$column, numeric_cols),
        trusted = kind != "edit"
      )

      changed <- res$changed
      if (nrow(changed)) {
        isolates <- df$isolate[changed$row]
        custom <- changed$column %in% defs$column
        # A cell put back to its saved value (typically by an undo) is no
        # longer an unsaved change.
        pristine <- sheet_grid$matches_base(
          isolate(metadata_base()),
          isolates,
          changed$column,
          changed$value
        )
        State$data <- res$data
        State$metadata_dirty <- sheet_grid$merge_dirty(
          State$metadata_dirty,
          data.frame(
            isolate = isolates[!custom],
            column = changed$column[!custom],
            value = changed$value[!custom],
            stringsAsFactors = FALSE
          ),
          c("isolate", "column"),
          pristine[!custom]
        )
        State$custom_dirty <- sheet_grid$merge_dirty(
          State$custom_dirty,
          data.frame(
            field_id = defs$id[match(changed$column[custom], defs$column)],
            isolate = isolates[custom],
            value = changed$value[custom],
            stringsAsFactors = FALSE
          ),
          c("field_id", "isolate"),
          pristine[custom]
        )
        State$pending <- !is.null(State$metadata_dirty) || !is.null(State$custom_dirty)
        sheet_grid$record_step(
          history,
          data.frame(
            isolate = isolates,
            column = changed$column,
            value = changed$old,
            stringsAsFactors = FALSE
          ),
          kind
        )
      }
      # A rejected single-cell edit already shows its new value client-side,
      # so it is pushed back like an accepted one.
      sheet_grid$patch_cells(
        session,
        ns("metadata_table"),
        grid_frame(State$data),
        edits$row,
        edits$column
      )

      report <- sheet_grid$edit_report(res$rejected, skipped + sum(locked))
      if (!is.null(report)) {
        showNotification(
          report,
          type = if (nrow(res$rejected)) "warning" else "message",
          duration = 6
        )
      }
    }

    # DT's own single-cell editor.
    observeEvent(input$metadata_table_cell_edit, {
      req(is.data.frame(State$data))
      info <- input$metadata_table_cell_edit
      apply_cell_edits(data.frame(
        row = as.integer(info$row),
        column = grid_cols()[as.integer(info$col) + 1L],
        value = as.character(info$value),
        stringsAsFactors = FALSE
      ))
    })

    # The spreadsheet layer (app/js/dt-sheet.js): a pasted, cut, cleared or
    # filled block, or an undo/redo request.
    observeEvent(input$metadata_table_sheet, {
      req(is.data.frame(State$data))
      msg <- input$metadata_table_sheet
      if (identical(msg$op, "edit")) {
        apply_cell_edits(
          sheet_grid$decode_batch(msg, grid_frame(State$data)),
          skipped = sum(as.integer(msg$skipped))
        )
        return()
      }
      req(msg$op %in% c("undo", "redo"))
      step <- sheet_grid$take_step(history, msg$op)
      req(step)
      apply_cell_edits(
        data.frame(
          row = match(step$isolate, State$data$isolate),
          column = step$column,
          value = step$value,
          stringsAsFactors = FALSE
        ),
        kind = msg$op
      )
    })

    observeEvent(db_path(), sheet_grid$clear_history(history))

    # Enable/disable both action buttons together based on pending edits
    observeEvent(State$pending, {
      if (isTRUE(State$pending)) {
        enable("save")
        addClass("save", "btn-attention")
        enable("discard")
      } else {
        disable("save")
        removeClass("save", "btn-attention")
        disable("discard")
      }
    })

    observeEvent(input$save, {
      # observeEvent() handlers run isolated, so this read of the shared store
      # does not add a reactive dependency here. Used below only to decide
      # which pending edits still name a real isolate and to report how the
      # isolate list moved while this grid's edits were pending - the writes
      # themselves no longer need a fresh full table (see save_metadata_table()).
      current <- store$metadata()

      # An isolate removed elsewhere while its edit was still pending is
      # dropped rather than sent to save_metadata_table() (which would ignore
      # it anyway), so it can be reported below the same way a dropped custom
      # edit already is.
      dirty_meta <- State$metadata_dirty
      n_meta <- 0L
      if (is.data.frame(dirty_meta) && nrow(dirty_meta)) {
        live <- db_events$reconcile_names(dirty_meta$isolate, current$isolate)
        dirty_meta <- dirty_meta[
          !(dirty_meta$isolate %in% live$dropped),
          ,
          drop = FALSE
        ]
        n_meta <- nrow(dirty_meta)
        if (n_meta) {
          # Edits stay pending on failure, so Save can simply be pressed again.
          saved <- guard_db(
            "Saving metadata changes",
            save_metadata_table(db_path(), dirty_meta)
          )
          if (db_failed(saved)) {
            return()
          }
        }
      }
      State$metadata_dirty <- NULL

      wrote_custom <- is.data.frame(State$custom_dirty) &&
        nrow(State$custom_dirty)
      if (wrote_custom) {
        # A custom value keyed to an isolate that no longer exists would be an
        # orphan row no view can reach, so drop those the same way.
        dirty <- State$custom_dirty
        live <- db_events$reconcile_names(dirty$isolate, current$isolate)
        saved <- guard_db(
          "Saving custom variable values",
          save_custom_values(
            db_path(),
            dirty[!(dirty$isolate %in% live$dropped), ]
          )
        )
        if (db_failed(saved)) {
          # The metadata half may already be written: announce it, or the other
          # modules keep showing the values from before this save.
          if (n_meta) {
            db_events$bump(db_rev, "metadata")
          }
          return()
        }
        State$custom_dirty <- NULL
      }

      State$pending <- FALSE

      # Announce before reporting: only the domains actually written to.
      # Clearing State$pending first means this grid's own observer above now
      # accepts the re-read it has been skipping, so a save also catches the
      # grid up on whatever it ignored meanwhile.
      domains <- c(if (n_meta) "metadata", if (wrote_custom) "custom_fields")
      if (length(domains)) {
        do.call(db_events$bump, c(list(db_rev), as.list(domains)))
      }

      # The isolate list may have moved elsewhere while these edits were
      # pending; report it the same way a reconciled write used to require,
      # even though the write itself no longer needs the reconciled table -
      # .reconcile_metadata() is reused here purely to compute that delta.
      strip <- c(mlst_cols(), amr_cols(), custom_cols(), cluster_cols())
      edited <- State$data[, setdiff(names(State$data), strip), drop = FALSE]
      to_save <- .reconcile_metadata(edited, current)
      dropped <- setdiff(edited$isolate, to_save$isolate)
      appeared <- setdiff(to_save$isolate, edited$isolate)
      showNotification(
        if (length(dropped) || length(appeared)) {
          tagList(
            tags$strong("Database changes saved."),
            tags$br(),
            sprintf(
              paste(
                "The isolate list changed while you were editing",
                "(%d added, %d removed)."
              ),
              length(appeared),
              length(dropped)
            )
          )
        } else {
          "Database changes saved."
        },
        type = "message",
        duration = if (length(dropped) || length(appeared)) 10 else 3
      )
    })

    # Discard: re-fetch from DB, which also re-renders the grid from that read
    # (metadata_table follows metadata_base()). Bumps
    # reload_token first because metadata_base() may be holding a read from
    # before a change this grid skipped while edits were pending — discarding
    # has to land on the database as it is now, not as it was.
    observeEvent(input$discard, {
      State$metadata_dirty <- NULL
      State$custom_dirty <- NULL
      State$pending <- FALSE
      sheet_grid$clear_history(history)
      reload_token(isolate(reload_token()) + 1L)
      State$data <- metadata_base()
    })

    # Isolates the "Remove" button acts on: the metadata grid's row selection
    # (see "Selection" above), not a picker of its own - Off mode, or On with
    # no rows picked, leaves nothing to remove.
    remove_candidates <- reactive({
      df <- State$data
      rows <- input$metadata_table_rows_selected
      if (
        !identical(input$selection_mode, "on") ||
          !is.data.frame(df) ||
          !length(rows)
      ) {
        return(character(0))
      }
      df$isolate[rows]
    })

    observe({
      if (length(remove_candidates())) {
        enable("remove_btn")
      } else {
        disable("remove_btn")
      }
    })

    # Whether the removal dialog now open asks about saved Analyses.
    asked_forget <- FALSE

    observeEvent(input$remove_btn, {
      isolates <- remove_candidates()
      req(length(isolates) > 0)
      named <- guard_db_read(
        "Reading the saved Analyses",
        analyses_naming(db_path(), isolates)
      )
      asked_forget <<- NROW(named) > 0L
      showModal(modalDialog(
        title = "Remove isolates",
        div(
          class = "custom-modal",
          # Removing reloads the grid from the database (see confirm_remove),
          # which - unlike a save or an explicit discard - wipes any edit still
          # sitting unsaved in it. Warn here rather than after the fact, the
          # same way main.R warns before "Reload Database".
          if (isTRUE(State$pending)) {
            div(
              class = "alert alert-warning p-2 mb-2 small",
              icon("triangle-exclamation"),
              " ",
              tags$strong("Unsaved edits will be lost."),
              " Save your changes first to keep them."
            )
          },
          # Names the selection explicitly: the button takes whatever is
          # selected in the table right now (see remove_candidates()), not a
          # list picked in this dialog, so the confirmation has to say where
          # the isolates came from.
          if (length(isolates) == 1) {
            div(
              div("Permanently remove this isolate from the database?"),
              div(class = "dest-label is-empty", isolates),
              div("This cannot be undone.")
            )
          } else {
            div(
              style = "margin-bottom: 1rem;",
              paste0(
                "Permanently remove the ",
                length(isolates),
                " selected isolates from the database?",
                " This cannot be undone."
              )
            )
          },
          div(
            "Also delete their cgMLST allele sequences?",
            overview_ui$hint_icon(
              "allele sequences",
              paste(
                "Kept sequences are reused when isolates with the same alleles",
                "are added later. Sequences used by other isolates are never",
                "deleted."
              )
            )
          ),
          radioButtons(
            ns("keep_alleles"),
            label = NULL,
            choices = c(
              "Keep allele sequences" = TRUE,
              "Delete allele sequences" = FALSE
            ),
            selected = TRUE
          ),
          if (NROW(named)) {
            tagList(
              div(
                sprintf(
                  "%d saved %s name%s %s. Remove the names there too?",
                  nrow(named),
                  if (nrow(named) == 1L) "Analysis" else "Analyses",
                  if (nrow(named) == 1L) "s" else "",
                  if (length(isolates) == 1L) "this isolate" else "these isolates"
                ),
                overview_ui$hint_icon(
                  "names in saved Analyses",
                  paste(
                    "Kept names record what a plot was drawn from. Removing them",
                    "also deletes the stored pictures of the plots concerned.",
                    "Names, notes and labels you typed yourself are not changed."
                  )
                )
              ),
              if (any(named$finalized)) {
                div(
                  class = "dest-label is-empty",
                  sprintf("%d finalized.", sum(named$finalized))
                )
              },
              radioButtons(
                ns("forget"),
                label = NULL,
                choices = c(
                  "Keep the names in saved Analyses" = FALSE,
                  "Remove the names from saved Analyses" = TRUE
                ),
                selected = FALSE
              )
            )
          },
          overview_ui$copies_note(db_path())
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_remove"), "Remove", class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_remove, {
      isolates <- remove_candidates()
      # Radio buttons report text.
      keep_alleles <- isTRUE(as.logical(input$keep_alleles))
      # Only as asked in this dialog: the input keeps its last answer.
      forget <- asked_forget && isTRUE(as.logical(input$forget))
      removeModal()
      remove_waiter$show()
      on.exit(remove_waiter$hide())
      removed <- guard_db(
        "Removing isolates",
        remove_isolates(
          db_path(),
          isolates,
          keep_alleles = keep_alleles,
          forget = forget
        )
      )
      # FALSE: nothing removable was selected (e.g. only the scheme reference).
      if (db_failed(removed) || !isTRUE(removed)) {
        return()
      }
      # Drop them from the "was already here" baseline too, so bringing the same
      # isolate back later this session - re-typed or imported - still reads as
      # an addition. Without this the set-diff in session_added() returns to
      # exactly the baseline and the row is highlighted as nothing at all.
      baseline_isolates <<- setdiff(baseline_isolates, isolates)
      reload_token(reload_token() + 1L)
      # The widest-reaching write in the app: remove_isolates() deletes from
      # mlst, metadata and every isolate-keyed table (classical MLST, AMR,
      # custom values, genome hashes), and with keep_alleles = FALSE from
      # sequences and hashes as well. Staged sets and, unless the user chose to
      # remove the names there, saved Analyses are not affected: they only hold
      # *names* of isolates, which their own readers reconcile.
      if (forget) {
        db_events$bump(db_rev, "analyses")
      }
      db_events$bump(
        db_rev,
        "isolates",
        "metadata",
        "custom_fields",
        "amr",
        "schema"
      )
      showNotification(
        paste0(length(isolates), " isolate(s) removed from the database."),
        type = "message",
        duration = 3
      )
      if (!isTRUE(attr(removed, "rewritten"))) {
        showNotification(
          paste(
            "The database file could not be rewritten, so it may still hold the",
            "removed names. Check the free disk space before you share it."
          ),
          type = "warning",
          duration = NULL
        )
      }
    })

    # Column visibility. `input$col_picker` carries raw column names for every
    # ordinary field, but an AMR group is picked as a single synthetic token
    # (AMR_GROUP_TOKEN_PREFIX + drug class - see col_picker_ui): resolve those
    # back to the real gene columns they stand for before looking up DT
    # indices against the grid's actual column order.
    #
    # A group whose genes are not in the grid yet cannot be shown by a
    # visibility toggle: it is loaded instead, which re-renders the grid with
    # its genes, every other column's visibility taken from this same
    # selection (see output$metadata_table).
    observeEvent(
      input$col_picker,
      {
        req(is.data.frame(metadata_base()))
        picker_reported <<- TRUE

        selected <- input$col_picker
        groups <- amr_gene_groups()
        cols <- grid_cols()
        in_grid <- unique(groups[intersect(names(groups), cols)])
        new_groups <- setdiff(intersect(picked_amr_groups(selected), groups), in_grid)
        if (length(new_groups)) {
          loaded_amr_groups(union(loaded_amr_groups(), c(in_grid, new_groups)))
          return()
        }

        vis <- picker_visibility(selected, cols)
        show_idx <- .dt_idx(cols, vis$show)
        hide_idx <- .dt_idx(cols, vis$hide)

        # Deliberately not showCols()/hideCols(): each ends in its own
        # columns.adjust(), and that re-measure is the expensive part of a
        # visibility change on a table this wide with every row in the DOM
        # (paging = FALSE). Sending both sets together lets the client make the
        # DOM changes first and measure once — see app/js/dt-column-visibility.js.
        session$sendCustomMessage(
          "pt-dt-column-visibility",
          list(
            id = session$ns("metadata_table"),
            show = show_idx,
            hide = hide_idx
          )
        )
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    list(pending = reactive(State$pending))
  })
}
