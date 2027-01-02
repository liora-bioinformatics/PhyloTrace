# app/view/visualization_plot.R
#
# One plot tab. Everything that used to be the visualization module's single
# shared workspace — the setup sidebar (Generate, isolate Selection, the
# distance Options, Save Analysis) plus one plot engine — now lives here, once
# per tab, so several plots (including several of the same type) run side by
# side with independent controls and independent servers.
#
# The plot type is fixed for the tab's lifetime: it is chosen on the
# coordinator's "New plot" form and decides both which controls the sidebar
# emits and which of the four engine submodules is instantiated. That is why it
# is a plain character scalar rather than a reactive — nothing downstream may
# assume it can change, and the Map engine in particular used to infer "my panel
# just became visible" from a plot-type switch (see the `visible` argument).
#
# The coordinator owns everything shared: the cached metadata read, the staged
# import sets, the Save picker's choices, and the global capture/labelling
# scripts. This module receives them as reactives and never touches the database
# for them itself.

box::use(
  shiny[
    NS,
    moduleServer,
    isolate,
    observe,
    observeEvent,
    reactive,
    reactiveVal,
    req,
    div,
    icon,
    actionButton,
    textInput,
    updateTextInput,
    downloadHandler,
    showNotification,
    tags,
    tagAppendAttributes,
    tagList,
    span,
    showModal,
    modalDialog,
    modalButton,
    removeModal,
    dateRangeInput,
    updateDateRangeInput,
    uiOutput,
    renderUI,
    outputOptions,
    invalidateLater,
  ],
  bslib[
    sidebar,
    layout_sidebar,
    accordion,
    accordion_panel,
    accordion_panel_open,
    as_fill_carrier,
  ],
  shinyWidgets[
    prettyRadioButtons,
    updatePrettyRadioButtons,
    pickerInput,
    updatePickerInput,
    pickerOptions,
    virtualSelectInput,
    updateVirtualSelect,
  ],
  shinyjs[runjs],
  DT[DTOutput, renderDT, datatable, dataTableProxy, selectRows, JS],
  rlang[`%||%`],
)
box::use(
  jsonlite[toJSON],
  base64enc[base64encode],
)
box::use(
  app / logic / date_bins[date_extent, in_date_range],
  app / logic / db_events,
  app / logic / db_guard[db_failed, db_failure_reason, guard_db, guard_db_read],
  app / logic / db_staging[imported_metadata_wide],
  app / logic / dist_cache[new_dist_cache],
  app / logic / field_labels[CLUSTER_COL_PREFIX, field_labels_for],
  app / logic / field_types[as_date_safe, date_fields],
  app /
    logic /
    viz_export[
      CM_PER_IN,
      FIGURE_MAX_PX,
      export_filename,
      export_hint,
      export_modal,
      export_panel,
      export_qualities,
      export_release_js,
      export_save_button,
      export_size,
      export_widget_px,
      write_data_uri,
      write_image_dpi
    ],
  app / logic / analysis_data[record_data],
  app / logic / analysis_store,
  app / logic / logging[or_log],
  app / logic / ui_hold[hold_on_click, hold_until, release_ui],
  app / logic / viz_fit[PLOT_RES],
  app / logic / viz_layers[default_save_name],
  app / view / visualization_mst,
  app / view / visualization_tree,
  app / view / visualization_map,
  app / view / visualization_epi,
  app / view / visualization_amr,
)

# The engines, keyed by the plot-type values the creator form offers.
# `distance` marks the two engines built on a pairwise-distance computation:
# they are the ones that consume the missing-value handling and can fold staged
# peer isolates into their input, so they get the wider metadata bundle and the
# Options panel. The Map geocodes metadata, the Epi curve bins collection dates
# and the AMR views read the screening tables, so none of the three has any use
# for either.
# `export_kind` picks the export route, which is a property of where the plot is
# drawn rather than of what it shows: "ggplot" engines hold a plot object on the
# server and can be re-rendered at any size, while "widget" engines are drawn by
# the browser and have to be captured from it. See app/logic/viz_export.R.
# `min_isolates` is the smallest database the view can draw anything meaningful
# from: the distance-based views (MST, Tree) need at least three isolates to form
# a network worth reading, the rest need at least one. The creator form enforces
# it before a tab is opened.
# `setup_ui`, where present, is a function of the engine's namespaced id whose
# result is pinned to the bottom of the left sidebar (the engine's status: the
# Map's mapping summary, the Tree's tip count, the AMR screen's gene count...).
.ENGINES <- list(
  MST = list(
    mod = visualization_mst,
    distance = TRUE,
    export_kind = "widget",
    min_isolates = 3L,
    setup_ui = visualization_mst$setup_ui
  ),
  Tree = list(
    mod = visualization_tree,
    distance = TRUE,
    export_kind = "ggplot",
    min_isolates = 3L,
    setup_ui = visualization_tree$setup_ui
  ),
  Map = list(
    mod = visualization_map,
    distance = FALSE,
    export_kind = "widget",
    min_isolates = 1L,
    setup_ui = visualization_map$setup_ui
  ),
  Epi = list(
    mod = visualization_epi,
    distance = FALSE,
    export_kind = "ggplot",
    min_isolates = 1L,
    setup_ui = visualization_epi$setup_ui
  ),
  AMR = list(
    mod = visualization_amr,
    distance = FALSE,
    export_kind = "ggplot",
    min_isolates = 1L,
    setup_ui = visualization_amr$setup_ui
  )
)

#' @export
plot_types <- names(.ENGINES)

# What the creator's plot-type picker shows for each engine: the preview image
# that backs its tile, a one-line tagline, and — once a type is picked — a short
# description, a row of capability badges, and two switchable lists (what the
# view can display, and how to read the result). It lives here, beside
# .ENGINES, so the copy cannot drift away from the engines it describes;
# `distance` is read from .ENGINES below rather than restated. Preview images
# are resolved by the browser against the app root (Rhino serves app/static at
# /static), exactly like the logos in app/main.R.
#
# Every entry carries the same fields:
#   about   two sentences: what the view is and what it plots.
#   badges  list of c(icon, label): capabilities at a glance.
#   shows   character vector: what the view can display.
#   reading named character vector, term -> definition: the conventions a
#           reader must know (allelic distance, cluster thresholds, the AMR
#           gene-call tiers, and so on).
.TYPE_INFO <- list(
  MST = list(
    title = "Minimum-Spanning Tree",
    icon = "circle-nodes",
    tagline = "Allelic distances as an interactive network",
    image = "static/images/tiles/tile_mst.png",
    about = paste(
      "A minimum-spanning tree over the pairwise allelic-distance matrix: one",
      "node per isolate, each edge labelled with the number of differing loci.",
      "Isolates with identical profiles share a node."
    ),
    badges = list(
      c("diagram-project", "Allelic distances"),
      c("layer-group", "Staged peers"),
      c("chart-pie", "Pie-chart nodes"),
      c("circle-nodes", "Threshold clusters")
    ),
    shows = c(
      paste(
        "Node fill mapped to any metadata, custom, classical-MLST or AMR",
        "variable; a merged node is drawn as a pie over the values its isolates",
        "hold"
      ),
      "Node area scaled to the number of isolates represented",
      paste(
        "Edge length proportional to allelic distance, uniform, or capped to",
        "limit the effect of a single divergent branch"
      ),
      paste(
        "Single-linkage clusters at an allelic-distance threshold, shaded as",
        "hulls and available as a mappable variable"
      ),
      paste(
        "Collapsing of branches below a chosen distance, merging near-identical",
        "sub-trees into one node"
      ),
      "Export as a self-contained interactive HTML network or a high-resolution PNG"
    ),
    reading = c(
      "Edge label" = paste(
        "The number of loci at which the two profiles differ (allelic",
        "distance); zero denotes identical profiles, which share a node."
      ),
      "Shaded cluster" = paste(
        "Isolates connected by a path of edges each at or below the threshold,",
        "which defaults to the cluster distance cgMLST.org publishes for the",
        "scheme (for example, 12 alleles for P. aeruginosa and 1 for",
        "F. tularensis)."
      ),
      "Node size" = paste(
        "The number of identical isolates merged into the node; the pie shows",
        "the distribution of a mapped variable across them."
      ),
      "Missing loci" = paste(
        "Governed by the Options panel: excluded per pair, removed across the",
        "analysis, or treated as a distinct allele state."
      )
    )
  ),
  Tree = list(
    title = "Phylogenetic Tree",
    icon = "sitemap",
    tagline = "Neighbour-Joining or UPGMA dendrogram",
    image = "static/images/tiles/tile_tree.png",
    about = paste(
      "A dendrogram inferred from the same allelic-distance matrix using",
      "Neighbour-Joining or UPGMA. Branch lengths are in allelic-distance",
      "units, and tip symbols, labels and rings carry metadata alongside the",
      "topology."
    ),
    badges = list(
      c("diagram-project", "Allelic distances"),
      c("layer-group", "Staged peers"),
      c("palette", "Tip & ring mapping"),
      c("shield-virus", "Gene rings")
    ),
    shows = c(
      paste(
        "Neighbour-Joining (rates may vary between lineages; rootable on an",
        "outgroup) or UPGMA (constant rate; tips aligned)"
      ),
      paste(
        "Rectangular, slanted, ellipse, circular and inward layouts, with",
        "adjustable tip labels and circle opening"
      ),
      paste(
        "Any variable mapped to tip-label colour, tip-point colour, tip-point",
        "shape or a tile strip, the channel selected from the variable's",
        "profile"
      ),
      paste(
        "Resistance and virulence / stress gene heatmap columns beside the",
        "tips, shaded by call confidence"
      ),
      "Clade highlighting, a distance axis or scale bar, and branch labels",
      "Export exactly as displayed, as PNG, JPEG, TIFF, PDF or SVG"
    ),
    reading = c(
      "Branch length" = paste(
        "The allelic distance accumulated along the branch; the axis or scale",
        "bar calibrates it in loci."
      ),
      "NJ vs UPGMA" = paste(
        "Neighbour-Joining permits different rates across lineages and requires",
        "a root; UPGMA assumes a constant rate and aligns all tips."
      ),
      "Tip rings" = paste(
        "One concentric band per mapped variable; the channel that remains",
        "legible beyond roughly sixty tips, where points and shapes do not."
      ),
      "Outgroup" = paste(
        "The isolate on which the tree is rooted, if one is selected; otherwise",
        "the algorithm's default rooting applies."
      )
    )
  ),
  Map = list(
    title = "Geographic Map",
    icon = "earth-europe",
    tagline = "Isolates placed on an interactive world map",
    image = "static/images/tiles/tile_map.png",
    about = paste(
      "Isolates plotted at the locations named in their metadata. Postcode, city,",
      "state and country fields are looked up online with OpenStreetMap",
      "Nominatim once per distinct place on Generate, only after you confirm,",
      "and the results are cached in the database for reuse."
    ),
    badges = list(
      c("location-dot", "Geocoded locations"),
      c("clock", "Time animation"),
      c("chart-pie", "Location charts"),
      c("house", "Local isolates")
    ),
    shows = c(
      "Markers — one point per isolate, clustered adaptively by zoom level",
      paste(
        "Choropleth — Natural Earth countries shaded by isolate count on a",
        "linear or logarithmic scale"
      ),
      "Heatmap — a kernel-density surface of isolate locations",
      paste(
        "Charts — a pie, bar or polar-area chart per location over a",
        "categorical variable"
      ),
      paste(
        "Timeline — bin by hour to year, step either end of the window, or",
        "animate playback; the colour scale can be fixed across frames"
      ),
      "Configurable popup and hover fields; export as an interactive HTML map"
    ),
    reading = c(
      "Cluster count" = paste(
        "The number of isolates within a marker cluster at the current zoom;",
        "select it to expand."
      ),
      "Choropleth shade" = paste(
        "The isolate count for the country; values are not normalised to",
        "population and do not represent incidence."
      ),
      "Fixed colour scale" = paste(
        "When enabled, every animation frame uses the maximum across the full",
        "date range, keeping frames comparable; when disabled, each frame is",
        "scaled independently."
      ),
      "Missing location" = paste(
        "Isolates whose location cannot be geocoded are listed separately and",
        "omitted from the map, not placed at a default coordinate."
      )
    )
  ),
  Epi = list(
    title = "Epidemiological Curve",
    icon = "chart-column",
    tagline = "Isolate counts binned over collection date",
    image = "static/images/tiles/tile_epi.png",
    about = paste(
      "Collection dates binned into equal calendar intervals and drawn as one",
      "bar per interval. Each bar spans exactly one interval, so an interval",
      "with no isolates appears as a gap rather than a missing bar."
    ),
    badges = list(
      c("calendar-day", "Calendar bins"),
      c("clock", "Timeline playback"),
      c("layer-group", "Split by variable"),
      c("chart-line", "Trend overlays")
    ),
    shows = c(
      paste(
        "Stacked bars, optionally split by a metadata, custom, MLST or AMR",
        "variable"
      ),
      "Square-blocks mode — one cell per isolate (a unit chart), suited to small series",
      paste(
        "Cumulative mode — a running total, one line per group, labelled at",
        "its end point"
      ),
      paste(
        "A moving average over the bars: centred (no phase lag) or trailing",
        "(the “last N intervals” convention)"
      ),
      paste(
        "Playback advancing one interval at a time; period shading and dated",
        "annotations mark events"
      ),
      "Integer count axis; export as PNG, JPEG, PDF or SVG"
    ),
    reading = c(
      "Bar width" = paste(
        "One full binning interval; a gap between bars represents an interval",
        "with no isolates, not absent data."
      ),
      "Centred vs trailing average" = paste(
        "A centred window has no phase lag, so its peak aligns with the bars';",
        "a trailing window is the mean of the N intervals ending at each point."
      ),
      "Cumulative curve" = paste(
        "The total number of isolates to date; its slope indicates the current",
        "rate and a plateau indicates no further growth."
      ),
      "Stacked segment" = paste(
        "One level of the split variable; segment height is that group's count",
        "in the interval."
      )
    )
  ),
  AMR = list(
    title = "Resistance Profile",
    icon = "shield-virus",
    tagline = "Screening results across isolates and genes",
    image = "static/images/tiles/tile_amr.png",
    about = paste(
      "Antimicrobial-resistance screening results, produced by NCBI",
      "AMRFinderPlus and curated by abritamr. Shows the",
      "resistance, virulence and stress determinants ",
      "and the confidence of each call."
    ),
    badges = list(
      c("shield-virus", "AMRFinder + abritamr"),
      c("table-cells", "Gene heatmap"),
      c("palette", "Variable strips"),
      c("sitemap", "Profile clustering")
    ),
    shows = c(
      paste(
        "Gene heatmap — isolates against genes, cells shaded by call",
        "confidence, separated into Resistance / Virulence / Stress panels"
      ),
      "Prevalence bars — genes or drug classes ranked by isolate count",
      paste(
        "Isolates and genes clustered by Jaccard distance and Ward linkage;",
        "identity and coverage thresholds adjustable"
      ),
      paste(
        "Any metadata, custom, MLST or AMR variable added as a colour strip",
        "beside the rows"
      ),
      "Export as PNG, JPEG, PDF or SVG"
    ),
    reading = c(
      "Perfect" = paste(
        "An exact, full-length match to a reference allele (100% identity and",
        "coverage)."
      ),
      "Strong" = paste(
        "Meets AMRFinderPlus's curated per-gene identity and coverage",
        "thresholds; a high-confidence call but not an exact allele."
      ),
      "Partial" = paste(
        "Identity is met but the gene is truncated or contains an internal",
        "stop; the determinant may be non-functional."
      ),
      "Putative" = paste(
        "A protein-family HMM motif match with no supporting alignment; the",
        "lowest-confidence tier AMRFinderPlus reports."
      ),
      "Absent" = paste(
        "Not detected. An entirely blank row indicates the isolate was not",
        "screened."
      )
    )
  )
)

#' Plot-type presentation metadata for the creator form, keyed by plot type and
#' carrying the engine's own `distance` flag and `min_isolates` threshold so the
#' picker can state what each view needs without a second copy of that fact.
#' @export
plot_type_meta <- stats::setNames(
  lapply(plot_types, function(k) {
    c(.TYPE_INFO[[k]], list(
      key = k,
      distance = .ENGINES[[k]]$distance,
      min_isolates = .ENGINES[[k]]$min_isolates
    ))
  }),
  plot_types
)

# Restrict a metadata table to the confirmed isolate preselection; NULL
# selection means "no filter" and passes the table through untouched.
.subset_meta <- function(meta, sel) {
  if (is.null(meta) || is.null(sel)) {
    return(meta)
  }
  meta[meta$isolate %in% sel, , drop = FALSE]
}

# A drawn plot's metadata with the cluster labels as they are stored now. A
# label is the definition's current answer, so the snapshot must not keep an
# old one. An isolate no longer in the database keeps what it was drawn with,
# as does a column whose definition was deleted.
.refresh_clusters <- function(snap, live) {
  if (is.null(snap) || is.null(live)) {
    return(snap)
  }
  at <- match(snap$isolate, live$isolate)
  known <- !is.na(at)
  for (col in names(live)[startsWith(names(live), CLUSTER_COL_PREFIX)]) {
    values <- snap[[col]] %||% rep(NA_character_, nrow(snap))
    values[known] <- live[[col]][at[known]]
    snap[[col]] <- values
  }
  snap
}

# Thumbnail size (px). Small on purpose: it only backs the dashboard box
# miniature, and stays inside the database as base64 text.
.THUMB_W <- 480L
.THUMB_H <- 320L

# Saving a plot holds the UI under this key (namespaced per tab) until the save
# is written. The hold's failsafe outlasts the thumbnail timeout, so a capture
# that never answers is given up on before the UI frees itself.
SAVE_HOLD_KEY <- "plot-save"
SAVE_HOLD_MS <- 30000L
THUMB_TIMEOUT_MS <- 25000L

# The name a new saved plot is stored under: the typed one, whitespace
# collapsed and capped so dashboard cards keep their shape, or the default.
.save_name <- function(typed, default) {
  x <- gsub("\\s+", " ", trimws(paste(typed %||% "", collapse = " ")))
  analysis_store$limit_name(if (!nzchar(x)) default else x)
}

.save_message <- function(name, group, overwrite = FALSE) {
  where <- if (length(group) == 1L && !is.na(group)) {
    sprintf(" the analysis group \u201c%s\u201d", group)
  } else {
    " its analysis group"
  }
  if (overwrite) {
    sprintf("Updated \u201c%s\u201d in%s.", name, where)
  } else {
    sprintf("Saved \u201c%s\u201d to%s.", name, where)
  }
}

#' The tab's full inner layout: setup sidebar on the left, the engine's own
#' control panel and plot area (its whole `layout_sidebar`) on the right.
#' @export
ui <- function(id, plot_type) {
  ns <- NS(id)
  spec <- .ENGINES[[plot_type]]
  stopifnot(!is.null(spec))

  as_fill_carrier(
    div(
      id = "plot-setup",
      layout_sidebar(
        fillable = TRUE,
        border_radius = FALSE,
        padding = 0,
        sidebar = sidebar(
          id = ns("sidebar"),
          class = "plot-setup",
          title = NULL,
          width = 340,
          # `data-pt-stage` names the engine's plot stage: clicking Generate
          # puts up that stage's loading overlay and holds the UI until the
          # plot has painted (app/js/plot-reveal.js). The Map may have to ask
          # about its online lookup first, so it starts that state itself.
          tagAppendAttributes(
            actionButton(
              ns("generate"),
              "Generate",
              icon = icon("chalkboard"),
              class = "btn-primary",
              width = "100%"
            ),
            `data-pt-stage` = if (!identical(plot_type, "Map")) {
              NS(ns("engine"), "plot_stage")
            }
          ),
          accordion(
            id = ns("setup_accordion"),
            open = c("Selection", "Export Plot"),
            accordion_panel(
              "Selection",
              icon = icon("list-check"),
              actionButton(
                ns("selection_button"),
                "Choose isolates",
                icon = icon("list-check")
              ),
              uiOutput(ns("selection_info"))
            ),
            accordion_panel(
              "Export Plot",
              icon = icon("arrow-up-from-bracket"),
              export_panel(ns, "export")
            ),
            # Save the currently displayed plot into an Analysis on the dashboard.
            # The picker's grouped choices are the Analyses (each with a "New plot"
            # entry) and the plots already saved in them; picking a plot overwrites
            # it (keeping its name), picking "New plot" adds one under the name in
            # the field below. Save stays disabled until a target is picked.
            accordion_panel(
              "Save Analysis",
              icon = icon("floppy-disk"),
              virtualSelectInput(
                ns("save_target"),
                "Save in analysis group",
                choices = NULL,
                selected = character(0),
                search = TRUE,
                searchPlaceholderText = "Search analysis groups ...",
                placeholder = "Choose an analysis group",
                # Defaults to TRUE for a single select, which would pick the
                # first Analysis's "+ New plot" the moment the choices land.
                autoSelectFirstOption = FALSE,
                optionsCount = 8,
                dropboxWrapper = "body",
                showDropboxAsPopup = TRUE,
                popupDropboxBreakpoint = "10000px",
                width = "100%"
              ),
              shinyjs::hidden(div(
                id = ns("save_no_analysis"),
                class = "small text-muted mb-2",
                "Create an analysis group on the Analysis dashboard first."
              )),
              shinyjs::hidden(div(
                id = ns("save_name_wrap"),
                tagAppendAttributes(
                  textInput(ns("save_name"), "Plot name", width = "100%"),
                  maxlength = analysis_store$NAME_MAX_CHARS,
                  .cssSelector = "input"
                )
              )),
              hold_on_click(
                shinyjs::disabled(actionButton(
                  ns("save_plot"),
                  "Save",
                  icon = icon("floppy-disk"),
                  width = "100%"
                )),
                key = ns(SAVE_HOLD_KEY),
                max_ms = SAVE_HOLD_MS
              )
            )
          ),
          if (is.function(spec$setup_ui)) {
            div(class = "plot-setup-footer", spec$setup_ui(ns("engine")))
          }
        ),
        shinyjs::useShinyjs(),
        # The engine's whole inner layout. `as_fill_carrier` used to come from the
        # coordinator wrapping each navset panel; the tab has to supply it now.
        as_fill_carrier(
          spec$mod$ui(
            ns("engine"),
            # The distance-computation controls, rendered in the engine's own
            # right-hand sidebar rather than here. They stay namespaced to this
            # module, so every observer behind them is unchanged — what moves is
            # only where they appear, and with it what they mean: the left
            # sidebar is the "press Generate to apply" side, the right sidebar
            # takes effect live. Only the distance engines have any.
            options_ui = if (spec$distance) {
              tagList(
                pickerInput(
                  ns("na_handling"),
                  span(
                    "Missing values ",
                    span(
                      class = "tooltip-bttn",
                      actionButton(
                        ns("na_handling_info"),
                        label = NULL,
                        icon = icon("circle-info")
                      )
                    )
                  ),
                  choices = c(
                    "Ignore for pairwise comparison" = "ignore_na",
                    "Omit loci with missing values" = "omit",
                    "Treat missing as allele variant" = "category"
                  )
                ),
                # Typing results imported from a peer (Database > Import). They
                # carry allele identity but no sequences, so they can join a
                # distance computation but nothing else.
                uiOutput(ns("imported_picker_ui")),
                if (identical(plot_type, "Tree")) {
                  tagList(
                    prettyRadioButtons(
                      ns("algo"),
                      "Algorithm",
                      choices = c("Neighbour-Joining", "UPGMA")
                    )
                  )
                }
              )
            }
          )
        )
      )
    )
  )
}

#' @export
server <- function(
  id,
  # Fixed for the tab's lifetime — a scalar, not a reactive. See the file header.
  plot_type,
  # The plot's name, as typed on the creator form or carried over from the
  # saved plot this tab was opened from. It labels the tab and is the name the
  # plot is stored under, so it must not be re-derived from the type here.
  name = NULL,
  db_path = shiny::reactive(NULL),
  # Local per-isolate metadata, read and cached once by the coordinator.
  viz_metadata = shiny::reactive(NULL),
  # Checksums of the isolate data (db_store's `state`), recorded with a save.
  data_state = shiny::reactive(NULL),
  # One row per metadata column: its declared type, distinct-value count,
  # coverage and group. Built once by the coordinator and threaded to every
  # engine, which is what lets their field pickers agree on what a variable is
  # without each recomputing it. See app/logic/field_profile.R.
  viz_field_profiles = shiny::reactive(NULL),
  # Staged peer typing-result sets available for import into a distance plot.
  staged_sets = shiny::reactive(NULL),
  # Grouped Save-target choices, kept current by the coordinator.
  picker_choices = shiny::reactive(list()),
  db_rev = db_events$new_bus(),
  # The session's distance matrix cache, shared with every other tab so a Tree
  # and an MST over the same isolates compute their distances once.
  dist_cache = new_dist_cache(db_rev),
  # TRUE while this tab is the selected nav panel. Only the Map needs it (to
  # nudge Leaflet into recomputing its size), but it costs nothing to thread.
  is_active = shiny::reactive(TRUE),
  # Flipped to FALSE by the coordinator immediately before it tears this tab
  # down. Everything handed to the engine is gated on it, which both stops the
  # engine's own observers and drops their cached values. See `destroy()`.
  alive = shiny::reactive(TRUE),
  # Optional list(save_target=, plot_id=, name=, snapshot=, selection=) applied
  # once at startup, used when the dashboard opens or pre-binds a plot.
  preset = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    spec <- .ENGINES[[plot_type]]
    needs_distance <- isTRUE(spec$distance)

    # ------------------------------------------------------ lifecycle ------
    # Every observer this module creates is registered here so `destroy()` can
    # take them down again on close. Shiny has no module-level teardown, so
    # this is the only way to stop them; render* observers are not returned to
    # us and are suspended by id instead (see destroy()).
    handles <- list()
    reg <- function(h) {
      handles[[length(handles) + 1L]] <<- h
      invisible(h)
    }

    # Wrapper for every reactive handed to the engine. When the coordinator
    # flips `alive` to FALSE each wrapper invalidates, which (a) makes the
    # engine's own observers abort on req() instead of doing work, and (b)
    # drops the cached value of every engine reactive downstream of it —
    # distance matrices, merged metadata, built plot objects. That is what
    # actually returns the memory; the engine's module environment itself
    # stays resident until the session ends.
    gate <- function(r) {
      reactive({
        req(isTRUE(alive()))
        r()
      })
    }

    # --------------------------------------------------------- metadata ----
    output$imported_picker_ui <- renderUI({
      sets <- staged_sets()
      if (is.null(sets) || !nrow(sets)) {
        return(NULL)
      }
      pickerInput(
        ns("imported_sets"),
        span(
          "Imported typing results ",
          span(
            class = "tooltip-bttn",
            actionButton(
              ns("imported_info"),
              label = NULL,
              icon = icon("circle-info")
            )
          )
        ),
        choices = stats::setNames(sets$set_id, sets$name),
        selected = character(0),
        multiple = TRUE,
        options = pickerOptions(
          actionsBox = TRUE,
          title = "None",
          selectedTextFormat = "count > 1",
          countSelectedText = "{0} set(s)",
          container = "body"
        )
      )
    })

    reg(observeEvent(input$imported_info, {
      showModal(modalDialog(
        title = "Imported typing results",
        tags$p(
          "Profile tables imported from a peer (Database › Import). They",
          " carry allele identity but no DNA sequences."
        ),
        tags$p(
          "Selecting a set folds its isolates into the distance matrix behind",
          " the Tree and the MST, so they can be compared against your own.",
          " They do not appear on the Map, which needs geocoded metadata."
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
    }))

    imported_sets <- reactive({
      s <- input$imported_sets
      if (!length(s)) NULL else as.integer(s)
    })

    # Local + staged, with a `source` column naming the origin. Drives the
    # isolate selection modal and the distance engines. It lives here rather
    # than in the coordinator because it depends on this tab's own
    # `imported_sets` picker.
    viz_metadata_all <- reactive({
      local <- viz_metadata()
      req(local)
      local$source <- "local"

      sets <- imported_sets()
      ext <- guard_db_read(
        "Loading staged typing results",
        imported_metadata_wide(db_path(), sets)
      )
      if (is.null(ext) || !nrow(ext)) {
        return(local)
      }

      # Union of columns, so a peer field the local table lacks (and vice
      # versa) simply comes through as NA rather than dropping the rows.
      for (col in setdiff(names(local), names(ext))) {
        ext[[col]] <- NA_character_
      }
      for (col in setdiff(names(ext), names(local))) {
        local[[col]] <- NA_character_
      }

      rbind(local, ext[, names(local), drop = FALSE])
    })

    # --------------------------------------------------------- selection ---
    # NULL = no filter (all isolates); otherwise the isolate names confirmed in
    # the selection modal. Survives re-Generate; cleared only on a new
    # database, a session reset, or a new confirmed selection.
    selected_isolates <- reactiveVal(NULL)

    # The selection the plot on screen was actually drawn from, as opposed to the
    # one the user has picked but not yet applied. Everything the engine sees
    # goes through this, which is what makes the left sidebar a form you submit
    # rather than a set of live controls: confirming a different set of isolates
    # changed the metadata under the tree immediately, so the plot redrew with
    # new labels against a tree still computed from the old set.
    #
    # NULL before the first Generate; thereafter whatever Generate captured.
    applied_selection <- reactiveVal(NULL)

    # The isolate pool moved underneath this tab, so the sidebar's selection has
    # to be re-checked against it.
    #
    # This used to clear it outright, which was right while viz_metadata() only
    # ever changed when a different database was loaded. Now that it also
    # advances on an isolate removal, a typing run or a metadata edit, clearing
    # would throw away a selection the user built by hand every time somebody
    # touched an unrelated cell. So: keep what still exists, drop what does not,
    # and only fall back to NULL ("all isolates") when nothing survives.
    #
    # Only `selected_isolates`, the sidebar form. `applied_selection` is the
    # record of what the plot on screen was drawn from and is deliberately left
    # alone: reconciling it would erase the very difference that tells the user
    # their plot is out of date.
    reg(observeEvent(
      viz_metadata(),
      {
        live <- db_events$reconcile_names(
          isolate(selected_isolates()),
          viz_metadata()$isolate
        )
        if (live$changed) {
          selected_isolates(if (length(live$kept)) live$kept else NULL)
        }
      },
      ignoreInit = TRUE
    ))

    # Say it once, when it happens, rather than leaving the user to notice that
    # Generate has lit up. Fires only for a plot already on screen - before the
    # first Generate there is nothing to be out of date.
    #
    # Every open plot tab runs this observer and they all fire on the same
    # removal, so the toast carries a fixed, un-namespaced id: each tab replaces
    # the previous one and the user sees a single notice. Hence the generic
    # wording - the per-tab detail is in each tab's sidebar (selection_info).
    reg(observeEvent(plot_missing(), {
      if (!length(plot_missing())) {
        return()
      }
      showNotification(
        tagList(
          tags$strong("Open plots contain removed isolates."),
          tags$br(),
          "Generate them again to update."
        ),
        id = "viz-plot-missing",
        type = "warning",
        duration = 12
      )
    }))

    # Two flavours: the Map and the Epi curve plot straight from the metadata
    # and must see only local isolates; the distance engines also label and
    # colour the staged peer isolates they compute distances for.
    #
    # Both read the *applied* selection: they feed the engine, and the engine
    # draws whatever it is given the moment it is given it.
    # The metadata the plot on screen was actually drawn from, captured at
    # Generate alongside `applied_selection`.
    #
    # This has to be a snapshot, not a live read. The distance engines keep the
    # computed topology in a reactiveVal that only Generate replaces, but they
    # rebuild the *drawing* whenever their metadata changes - so a live table
    # let the two halves drift apart. Removing isolates from the database left
    # the tree with the branches and tips it was computed from and a metadata
    # table that no longer described them, and it redrew as a tree whose tips
    # had silently lost their labels.
    #
    # NULL until the first Generate, where the reactives below fall through to
    # the live table: the engines fill their variable pickers from it as soon as
    # a database is loaded, which must keep working before anything is drawn.
    applied_metadata <- reactiveVal(NULL)
    applied_metadata_all <- reactiveVal(NULL)
    # Cluster labels are the exception to the snapshot: saving or re-running a
    # definition renames them without touching the isolates or the topology.
    # Setting an identical value invalidates nothing, so other database changes
    # still leave the drawing alone.
    reg(observeEvent(viz_metadata(), {
      live <- viz_metadata()
      applied_metadata(.refresh_clusters(applied_metadata(), live))
      applied_metadata_all(.refresh_clusters(applied_metadata_all(), live))
    }))
    # Record of the data behind the drawing, stored with it on a save. Taken at
    # Generate, not at the save: the database may change in between.
    applied_record <- reactiveVal(NULL)

    # The press of Generate last applied, which is what the engines draw on.
    # Set by apply_generate(), after everything above.
    applied_generate <- reactiveVal(NULL)

    viz_metadata_selected <- reactive({
      applied_metadata() %||%
        .subset_meta(viz_metadata(), applied_selection())
    })

    viz_metadata_selected_all <- reactive({
      applied_metadata_all() %||%
        .subset_meta(viz_metadata_all(), applied_selection())
    })

    # The isolate set handed to the engines: always concrete, never NULL.
    #
    # Read only by the two distance engines, which pass it through the distance
    # cache to load_allele_profile(). It must not be NULL there. NULL
    # means "all isolates" everywhere in this sidebar, but load_allele_profile()
    # resolves NULL with a live `SELECT ... FROM mlst` of its own - a different
    # question, answered at a different moment, against a different table. Mid
    # typing run that query sees isolates pyMLST has only half-written, which
    # the sidebar count, the selection modal and the tip labels all know nothing
    # about, so the tree came back with more tips than there were labels for.
    #
    # Deriving the list from the very frame that supplies those labels is what
    # makes topology and labels agree by construction rather than by two
    # separate reads happening to land on the same answer.
    engine_isolates <- reactive({
      meta <- viz_metadata_selected_all()
      if (is.null(meta)) NULL else meta$isolate
    })

    # How the drawn plot differs from the database as it stands now.
    #
    # `plot_missing` is what makes the plot wrong rather than merely dated: those
    # isolates are still drawn, but nothing in the database backs them any more.
    # `plot_new` only counts for a plot drawn from the whole database - with an
    # explicit selection a newly typed isolate simply is not part of it, so it is
    # no reason to call the plot out of date.
    plot_missing <- reactive({
      snap <- applied_metadata()
      live <- viz_metadata()
      if (is.null(snap) || is.null(live)) {
        return(character(0))
      }
      setdiff(snap$isolate, live$isolate)
    })

    plot_new <- reactive({
      snap <- applied_metadata()
      live <- viz_metadata()
      if (is.null(snap) || is.null(live) || !is.null(applied_selection())) {
        return(character(0))
      }
      setdiff(live$isolate, snap$isolate)
    })

    # Reported, not acted on. This drives the note under the isolate count and
    # nothing else: a database change does not arm Generate, because the plot on
    # screen is still a valid answer for the isolates it was built from and a
    # redraw is the user's call. They make it by choosing isolates.
    plot_stale <- reactive({
      length(plot_missing()) > 0L || length(plot_new()) > 0L
    })

    # TRUE once this tab has drawn a plot at least once.
    generated_once <- reactiveVal(FALSE)

    # Whether the left sidebar holds anything not yet in the plot. Before the
    # first Generate everything is pending, so the button is live from the start.
    # Set when the user confirms the isolate modal, cleared at Generate.
    #
    # Needed because confirming collapses "all of them" back to NULL (see
    # do_sel_confirm). Without it a plot drawn from the whole database could
    # never be rebuilt after new isolates arrived: the user would tick them,
    # confirm, and the selection would collapse to the same NULL the plot was
    # generated from, comparing equal and leaving Generate disabled over a plot
    # that no longer covers the database.
    selection_touched <- reactiveVal(FALSE)

    # Deliberately does not include plot_stale(). A database change on its own
    # is reported (see selection_info) but does not arm Generate: the plot on
    # screen is still a valid answer for the isolates it was built from, and
    # nothing should invite a redraw the user did not ask for. Choosing isolates
    # is what arms it — including re-confirming "all", which after a typing run
    # means a different set than it did at the last Generate.
    #
    # An engine can arm it too (`needs_generate`): the Map does while places
    # are left to look up.
    pending_changes <- reactive({
      !isTRUE(generated_once()) ||
        (is.function(eng$needs_generate) && isTRUE(eng$needs_generate())) ||
        !identical(selected_isolates(), applied_selection()) ||
        isTRUE(selection_touched())
    })

    # Generate is the only way to apply them, so it is only offered when there is
    # something to apply — and says so, rather than looking pressable and doing
    # nothing.
    #
    # Not withheld during a typing run. That used to be the case, on the
    # assumption that the distance engines could see partly-written isolates -
    # they cannot: engine_isolates() (below) is derived from the applied
    # metadata snapshot, and a run in progress has not synced its new isolates
    # into metadata yet (that happens once, at finalize - see
    # sync_metadata_table()'s callers), so they are simply absent from the
    # selection, not present with incomplete data. Existing isolates are
    # untouched by a run in the first place: typing drops any name already in
    # the database from its queue before pyMLST ever runs. A Generate pressed
    # mid-run therefore computes the same correct tree it would have before
    # the run started; the new isolates join it once the run finishes and the
    # sidebar count updates (see plot_stale()).
    #
    # The exception is a plot that still draws removed isolates: that plot is
    # wrong, not merely dated, so Generate is offered in warning colour. The
    # sidebar selection has already dropped the removed names (see the
    # reconcile observer above), so a press redraws without them.
    reg(observe({
      removed <- length(plot_missing()) > 0L
      pending <- isTRUE(pending_changes()) || removed
      shinyjs::toggleState("generate", condition = pending)
      shinyjs::toggleClass("generate", "is-pending", condition = pending)
      shinyjs::toggleClass("generate", "btn-primary", condition = pending && !removed)
      shinyjs::toggleClass("generate", "btn-warning", condition = removed)
    }))

    # ------------------------------------------------------ time filter ---
    # The date-typed columns the modal's time filter can work along: the fixed
    # schema's collection date, the app-stamped add time, and every user-defined
    # `date` variable. None of them is named here — they come from the shared
    # type map (app/logic/field_types.R), which reads `phylotrace_custom_fields`
    # for the custom ones, so a date variable the user defines in Database >
    # Custom fields becomes a filterable time axis with no change here.
    sel_date_choices <- reactive({
      meta <- viz_metadata_all()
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
    sel_dates <- reactive({
      meta <- viz_metadata_all()
      col <- input$sel_date_field
      if (is.null(meta) || is.null(col) || !nzchar(col)) {
        return(NULL)
      }
      if (!col %in% names(meta)) {
        return(NULL)
      }
      as_date_safe(meta[[col]])
    })

    # The rows the table shows. Without a chosen column, or before the range
    # input has reported a complete window, that is every isolate. Rows whose
    # date is missing or unreadable drop out while a filter is active — a row
    # with no date cannot be shown to fall inside a window, and silently keeping
    # them would make the window mean nothing.
    sel_filtered <- reactive({
      meta <- viz_metadata_all()
      req(meta)
      d <- sel_dates()
      rng <- input$sel_date_range
      if (is.null(d) || is.null(rng) || length(rng) != 2 || anyNA(rng)) {
        return(meta)
      }
      keep <- in_date_range(meta[[input$sel_date_field]], rng)
      meta[keep, , drop = FALSE]
    })

    # Isolates ticked in the table, held by name rather than by row index so
    # that changing the window — which re-renders the table and renumbers its
    # rows — does not silently discard them. Only names still in the window
    # survive: the window defines the pool the selection is drawn from.
    sel_checked <- reactiveVal(character(0))

    reg(observeEvent(
      input$sel_table_rows_selected,
      {
        rows <- input$sel_table_rows_selected
        tbl <- sel_filtered()
        sel_checked(if (length(rows)) tbl$isolate[rows] else character(0))
      },
      ignoreNULL = FALSE
    ))

    # Switching the time axis re-bases the window on the new column's own span,
    # since a window that made sense for the collection date is meaningless on,
    # say, the date an isolate entered the database.
    reg(observeEvent(input$sel_date_field, {
      d <- sel_dates()
      shinyjs::toggleState("sel_date_range", condition = !is.null(d))
      if (is.null(d) || all(is.na(d))) {
        return()
      }
      # A bare year runs to 31 December, so the window ends there too.
      span <- date_extent(viz_metadata_all()[[input$sel_date_field]])
      updateDateRangeInput(
        session,
        "sel_date_range",
        start = span[[1]],
        end = span[[2]],
        min = span[[1]],
        max = span[[2]]
      )
    }))

    reg(observeEvent(input$selection_button, {
      meta <- viz_metadata_all()
      req(meta)
      # Fresh table, but a sticky time filter: the controls are recreated on
      # every open carrying the values they had when the modal was last closed,
      # so what the table shows always matches what the footer says. Re-creating
      # them with defaults instead would leave the inputs' retained values
      # briefly disagreeing with the visible controls.
      dates <- sel_date_choices()
      field <- isolate(input$sel_date_field) %||% ""
      rng <- isolate(input$sel_date_range)
      # Seeds the tick state from the last confirmed selection, so reopening
      # the modal shows what's actually applied instead of starting blank
      # every time (NULL means "everything", which ticks nothing).
      seed <- isolate(selected_isolates()) %||% character(0)
      sel_checked(seed)
      showModal(div(
        class = "selection-modal",
        modalDialog(
          title = NULL,
          div(
            class = "selection-modal-toolbar",
            actionButton(
              ns("sel_all"),
              "Select all",
              icon = icon("check-double")
            ),
            actionButton(
              ns("sel_none"),
              "Select none",
              icon = icon("xmark")
            ),
            uiOutput(ns("sel_count"), class = "selection-modal-count")
          ),
          div(
            class = "isolate-selection-table",
            DTOutput(ns("sel_table"), fill = FALSE)
          ),
          footer = tagList(
            # Shares the footer row with the buttons (pushed to the left of
            # them by .selection-modal-filter). Omitted entirely when the
            # database has no date-typed column to filter along.
            if (length(dates)) {
              div(
                class = "selection-modal-filter",
                pickerInput(
                  ns("sel_date_field"),
                  label = NULL,
                  choices = c("No time filter" = "", dates),
                  selected = if (field %in% dates) field else "",
                  width = "fit"
                ),
                div(
                  id = ns("sel_date_range_wrap"),
                  dateRangeInput(
                    ns("sel_date_range"),
                    label = NULL,
                    start = rng[1],
                    end = rng[2],
                    separator = "–",
                    width = "17rem"
                  )
                )
              )
            },
            modalButton("Cancel"),
            actionButton(
              ns("sel_confirm"),
              "Confirm",
              class = "btn-primary"
            ),
            actionButton(
              ns("sel_confirm_generate"),
              "Confirm & Generate",
              icon = icon("bolt"),
              class = "btn-primary"
            )
          ),
          easyClose = TRUE
        )
      ))
      # The range input is created enabled; disable it right away when the
      # modal opens with no column chosen (the observer above owns it from
      # then on).
      shinyjs::toggleState(
        "sel_date_range",
        condition = nzchar(field) && field %in% dates
      )
      # Baking `seed` into this render's own `selection=` argument isn't
      # reliable: reopening rebinds the DT widget, and its own initial
      # "nothing selected yet" report can reach the server after this render
      # already ran, wiping out `sel_checked` before the ticks ever show.
      # Applying it out-of-band, once the widget has had time to settle,
      # sidesteps that race.
      if (length(seed)) {
        shinyjs::delay(150, {
          tbl <- isolate(sel_filtered())
          rows <- match(seed, tbl$isolate)
          selectRows(sel_proxy, rows[!is.na(rows)])
        })
      }
    }))

    output$sel_table <- renderDT(
      {
        tbl <- sel_filtered()
        req(tbl)
        # Row indices of the isolates that were ticked before the window
        # changed, so the re-render restores rather than clears them. Read
        # non-reactively: the checked set is an *output* of this table, and
        # depending on it would re-render on every click.
        keep <- match(isolate(sel_checked()), tbl$isolate)

        # Pinned (FixedColumns) columns: `isolate` always, plus whatever date
        # column the time filter is currently set to — moved to sit right
        # after it, so both stay in view together while the rest of the wide
        # metadata table scrolls underneath. Isolate alone when there is no
        # time filter (or it names a column this frame doesn't have, e.g. the
        # instant the picker's own choices are still catching up to a new
        # database).
        date_col <- input$sel_date_field
        pin_cols <- if (
          !is.null(date_col) &&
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
          # Drop the default "display" class's zebra striping (keep borders /
          # hover / sortable) so the cells aren't tinted per row.
          class = "row-border hover order-column",
          # Opens with nothing selected ("0 of N"); confirming an empty
          # selection is treated as "all rows in the window" (see the
          # sel_confirm handler).
          selection = list(
            mode = "multiple",
            selected = keep[!is.na(keep)]
          ),
          extensions = "FixedColumns",
          options = list(
            dom = "tip",
            pageLength = 20,
            scrollX = TRUE,
            # `scrollY` only has to be a non-empty value: it is what tells
            # DataTables to build the header/body scroll structure at all —
            # main.scss then takes over sizing entirely (single scroller, the
            # header pinned inside it with position: sticky; see the
            # `.edit-table, .isolate-selection-table, .db-page_body` rules and
            # `.isolate-selection-table .dataTables_scroll`'s max-height), the
            # same convention `database_browser.R`'s metadata_table uses.
            scrollY = "1px",
            scrollCollapse = TRUE,
            fixedColumns = list(leftColumns = length(pin_cols)),
            # FixedColumns pins each pinned column's own header cell (adding
            # `dtfc-fixed-left` + a computed `left` offset it works out from
            # the actual rendered column widths) but has no notion of the
            # filter = "top" row underneath — that is a plain <td> row DT
            # bolts onto <thead> outside the header API, so FixedColumns never
            # touches it and it scrolls out from under its own column instead
            # of staying put. `database_browser.R`'s metadata_table hits the
            # same gap, but only ever pins one column, so a CSS rule hardcoded
            # to `left: 0` (see the `.edit-table` rules in main.scss) is
            # enough there; the second pinned column here is a date field
            # whose width isn't knowable in advance, so its offset has to be
            # read from the header cell FixedColumns already positioned,
            # rather than guessed at in CSS.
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

    output$sel_count <- renderUI({
      meta <- viz_metadata_all()
      req(meta)
      shown <- nrow(sel_filtered())
      n <- length(input$sel_table_rows_selected)
      if (shown == nrow(meta)) {
        return(span(sprintf("%d of %d selected", n, shown)))
      }
      # A row leaves the table for one of two different reasons — its date
      # falls outside the chosen window, or it has no usable date at all (blank
      # cell, or free text that didn't parse) — and lumping both into one
      # "outside window" figure would read as "the window excludes N" when some
      # of those N were never judgeable against the window in the first place.
      # Reporting them apart is what keeps a database with sparse date entry
      # from looking like a window drawn too narrow.
      d <- sel_dates()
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

    # Unlike plain Confirm, an empty tick set has no "everything in the
    # window" fallback here — it would generate immediately from a selection
    # the user never actually made.
    reg(observe({
      shinyjs::toggleState(
        "sel_confirm_generate",
        condition = length(input$sel_table_rows_selected) > 0
      )
    }))

    # Select all / none act on the currently *filtered* rows, so "Select all"
    # after filtering only checks the visible subset.
    sel_proxy <- dataTableProxy("sel_table")
    reg(observeEvent(
      input$sel_all,
      selectRows(sel_proxy, input$sel_table_rows_all)
    ))
    reg(observeEvent(input$sel_none, selectRows(sel_proxy, NULL)))

    # Shared by the plain confirm and the "confirm & generate" button: applies
    # the ticked (or, if none ticked, filtered) rows as the selection. Returns
    # FALSE, leaving the modal open, when there is nothing to select.
    do_sel_confirm <- function() {
      meta <- viz_metadata_all()
      tbl <- sel_filtered()
      req(meta, tbl)
      rows <- input$sel_table_rows_selected
      # An empty confirmation means "everything the window leaves" — with no
      # window that is every isolate, which is how confirming without ticking
      # anything has always behaved.
      picked <- if (length(rows)) tbl$isolate[rows] else tbl$isolate
      if (!length(picked)) {
        showNotification(
          "No isolates left to select — widen the time filter.",
          type = "warning"
        )
        return(FALSE)
      }
      # Collapse "all of them" back to NULL (no filter), so a window that
      # happens to cover the whole database costs the engines nothing.
      selected_isolates(if (setequal(picked, meta$isolate)) NULL else picked)
      # The user has chosen a set. That, not a database change, is what arms
      # Generate — and it has to be recorded separately because the collapse
      # above can leave the value identical to the applied one.
      selection_touched(TRUE)
      removeModal()
      TRUE
    }

    reg(observeEvent(input$sel_confirm, do_sel_confirm()))

    # Draws the plot when the app itself decides one is due rather than the user
    # pressing the button. It goes through the DOM instead of writing the input
    # directly because the click is also what the engines' loading overlays
    # listen for.
    #
    # Clearing `disabled` first is what makes it land at all. Generate is
    # disabled exactly when nothing is pending, and both callers have just made
    # this tab not-pending: the confirm path a flush too recently for the
    # toggleState observer to have caught up, the restore path deliberately and
    # for good — a tab filled from its snapshot has nothing left to apply. The
    # browser swallows a click on a disabled button, so without this the plot is
    # simply never drawn.
    click_generate <- function() {
      shinyjs::runjs(sprintf(
        "var b=document.getElementById('%s'); if(b){b.disabled=false; b.click();}",
        ns("generate")
      ))
    }

    # Applies the selection exactly like Confirm, then redraws without a second
    # click.
    reg(observeEvent(input$sel_confirm_generate, {
      if (isTRUE(do_sel_confirm())) {
        click_generate()
      }
    }))

    output$selection_info <- renderUI({
      meta <- viz_metadata_all()
      if (is.null(meta)) {
        return(div(class = "text-muted small mt-2", "No database loaded"))
      }
      total <- nrow(meta)
      sel <- selected_isolates()
      base <- if (is.null(sel)) {
        div(
          class = "small mt-2 text-muted",
          sprintf("All %d isolates selected", total)
        )
      } else {
        div(
          class = "small mt-2",
          sprintf("%d of %d isolates selected", length(sel), total)
        )
      }
      # A toast fades; this does not. It is the standing answer to "why is
      # Generate lit up on a plot I have not touched?", and it names the two
      # cases separately because they mean different things: the plot is *wrong*
      # when it still draws isolates the database no longer has, and merely
      # *behind* when new isolates would join it.
      missing_n <- length(plot_missing())
      new_n <- length(plot_new())
      staleness <- if (missing_n || new_n) {
        div(
          class = "small mt-1 text-warning",
          icon("triangle-exclamation"),
          " ",
          if (missing_n) {
            sprintf(
              "%d isolate(s) in this plot were removed. Generate to update.",
              missing_n
            )
          },
          if (missing_n && new_n) " ",
          if (new_n) {
            sprintf("%d new isolate(s) are not included.", new_n)
          }
        )
      }

      restriction <- if (!is.null(active_analysis_restriction())) {
        div(
          class = "small text-info",
          icon("lock"),
          " Set by this Analysis"
        )
      }

      parts <- list(base, restriction, staleness)
      parts <- parts[!vapply(parts, is.null, logical(1))]
      if (length(parts) == 1L) parts[[1]] else do.call(tagList, parts)
    })

    # "Missing values" help: a modal rather than a tooltip since the
    # explanation is long-form (one paragraph per option).
    reg(observeEvent(input$na_handling_info, {
      showModal(div(
        class = "info-modal",
        modalDialog(
          title = "Missing values",
          tags$dl(
            tags$dt("Ignore for pairwise comparison"),
            tags$dd(
              "Excludes a locus only from the specific pairs where it's",
              "missing, using all other loci for those comparisons."
            ),
            tags$dt("Omit loci with missing values"),
            tags$dd(
              "Drops any locus that's missing in at least one isolate from",
              "the whole analysis, so all isolates are compared over the",
              "same reduced set of loci."
            ),
            tags$dt("Treat missing as allele variant"),
            tags$dd(
              "Keeps every locus and treats a missing call as its own",
              "allele state, so it counts as a difference against any",
              "called allele."
            )
          ),
          easyClose = TRUE,
          footer = modalButton("Close")
        )
      ))
    }))

    # ------------------------------------------------------------ engine ---
    # One engine per tab, chosen by the fixed plot type. Every engine server
    # takes named, defaulted reactives, so a single do.call covers the
    # differences between their signatures.
    engine_args <- c(
      list("engine"),
      list(
        db_path = gate(db_path),
        # Not gated: it is a bus, not a reactive, and the engines that read the
        # database directly (AMR hits, the tree's AMR matrix, the MST's scheme
        # overview) need it to know when those reads went stale.
        db_rev = db_rev,
        # Resolved, never NULL - see engine_isolates. Declared by every engine
        # but read only by the two that compute a distance matrix.
        selected_isolates = gate(engine_isolates),
        na_handling = gate(reactive(input$na_handling %||% "ignore_na")),
        # Not the button itself: ticks once a press has taken effect.
        generate = gate(applied_generate),
        plot_type = gate(reactive(plot_type)),
        field_profiles = gate(viz_field_profiles)
      )
    )
    engine_args <- c(
      engine_args,
      if (needs_distance) {
        list(
          viz_metadata = gate(viz_metadata_selected_all),
          imported_sets = gate(imported_sets),
          # Not gated, like db_rev: plain memory shared across tabs, not a
          # reactive this tab owns.
          dist_cache = dist_cache
        )
      } else {
        list(viz_metadata = gate(viz_metadata_selected))
      }
    )
    if (identical(plot_type, "Tree")) {
      engine_args <- c(
        engine_args,
        list(algo = gate(reactive(input$algo)))
      )
    }
    if (identical(plot_type, "Map")) {
      # Leaflet comes up at zero size in a hidden tab and never recomputes on
      # its own; the engine turns this into an invalidateSize() nudge.
      engine_args <- c(engine_args, list(visible = gate(is_active)))
    }
    eng <- do.call(spec$mod$server, engine_args)

    # An engine may ask for the missing-value policy to be changed: the MST's
    # cluster-definition picker does, because a saved definition names a
    # policy as well as a distance and showing one without the other would put
    # a saved name on a partition it does not describe. The control belongs to
    # this tab, so the engine asks and this applies, rather than reaching
    # across into a sibling module's input.
    if (!is.null(eng$request_na_handling)) {
      reg(observeEvent(eng$request_na_handling(), {
        want <- eng$request_na_handling()
        req(length(want) == 1L, !is.na(want), nzchar(want))
        if (!identical(want, input$na_handling %||% "ignore_na")) {
          updatePickerInput(session, "na_handling", selected = want)
        }
      }, ignoreNULL = TRUE))
    }

    # ------------------------------------------------------------ export ---
    # The engine declares what it can produce and how to write it (its `export`
    # contract); this owns the sidebar panel, the settings, and the single
    # download the user actually clicks. Keeping the panel here rather than in
    # each engine is what lets one plot type's export look and behave like
    # another's.
    exporter <- eng$export
    export_widget <- identical(exporter$kind, "widget")

    # A plain string for most engines; the AMR views make it a reactive, since
    # their three modes are different plots and the file name has to say which.
    export_label <- function() {
      lbl <- exporter$label
      if (is.function(lbl)) lbl() else lbl
    }

    export_format <- reactive(input$export_filetype %||% "png")

    # An engine that draws at a known physical size exports at that size, and
    # the figure-size picker is dropped for it: its plot is fitted to one
    # canvas, so any other width is either a different figure or a stretched
    # one. Everything else keeps the picker.
    export_fixed_size <- is.function(exporter$width_cm)

    # How big the figure is made and — for raster only — how finely it is
    # rasterised. Each falls back to its control's own default, so this never
    # has to represent "nothing chosen yet".
    export_opts <- reactive({
      size <- export_size(input$export_size) %||% export_size("double")
      quality <- input$export_quality
      width_cm <- if (export_fixed_size) {
        tryCatch(exporter$width_cm(), error = or_log("Reading the plot's width", size$width_cm))
      } else {
        size$width_cm
      }
      list(
        width_cm = width_cm,
        dpi = unname(export_qualities[quality %||% "Print"]) %||% 300,
        target_px = unname(
          export_widget_px[quality %||% names(export_widget_px)[[2]]]
        ) %||%
          4000L
      )
    })

    # The printed page a widget is drawn for; NULL without one, and for an engine
    # that has no notion of it.
    export_page <- function() if (is.function(exporter$page)) exporter$page()

    # What the modal's controls hold, mirrored continuously so reopening it
    # restores the last choice however it was dismissed — Cancel, Export, or a
    # click outside it, only the first two of which are observable events.
    export_settings <- reactiveVal(list())

    reg(observe({
      export_settings(Filter(
        Negate(is.null),
        list(
          filetype = input$export_filetype,
          size = input$export_size,
          quality = input$export_quality
        )
      ))
    }))

    # The settings the confirmed export is running with, captured the moment
    # Export is pressed. The controls live in the modal and are gone by the time
    # the file is written, so nothing downstream may read them live.
    export_request <- reactiveVal(NULL)

    # Why the chosen format cannot be written right now, or NULL. An engine
    # without a `blocked` reactive never refuses one.
    export_block_reason <- reactive({
      if (is.function(exporter$blocked)) exporter$blocked()[[export_format()]]
    })

    reg(observeEvent(input$export_open, {
      # Refuse here rather than opening a settings form for a plot that does not
      # exist yet.
      if (!isTRUE(exporter$ready())) {
        showNotification(
          "Generate a plot before saving it.",
          type = "warning"
        )
        return()
      }
      showModal(export_modal(
        ns,
        "export",
        spec$export_kind,
        isolate(export_settings()),
        sizes = !export_fixed_size
      ))
    }))

    reg(observeEvent(input$export_cancel, removeModal()))

    # Resolution is a raster question. A vector file is the same drawing at any
    # size and HTML is the widget as it stands, so for both the control is
    # hidden rather than left sitting there doing nothing.
    reg(observe({
      shinyjs::toggleClass(
        id = "export_quality_wrap",
        class = "d-none",
        condition = export_format() %in% c("pdf", "svg", "html")
      )
    }))

    # Save, disabled with the reason on hover while the chosen format is blocked.
    output$export_save <- renderUI({
      export_save_button(ns, "export", export_block_reason())
    })

    output$export_hint <- renderUI({
      aspect <- if (is.null(exporter$aspect)) {
        0.62
      } else {
        tryCatch(exporter$aspect(), error = or_log("Reading the plot's proportions", 0.62))
      }
      opts <- export_opts()
      hint <- export_hint(
        exporter$kind,
        export_format(),
        opts$width_cm,
        if (export_widget) opts$target_px else opts$dpi,
        aspect,
        export_page()
      )
      # An engine may have something to say about the size that only it can
      # know — the tree reports when the figure's smallest type would print
      # below what a journal accepts.
      note <- if (is.function(exporter$note)) {
        tryCatch(exporter$note(opts$width_cm), error = or_log("Checking the plot's print size"))
      }
      tagList(
        span(hint),
        if (!is.null(note)) {
          div(class = "viz-export-warn small mt-1", note)
        }
      )
    })

    # The finished file, waiting to be handed to the browser. Written before the
    # download link is clicked, never inside the handler — see `stage()`.
    export_ready <- reactiveVal(NULL)

    # Write the file now and only then trigger the download.
    #
    # Doing it the other way round — letting the download handler render — makes
    # every failure unreportable: an engine with nothing to draw fails its own
    # `req()`, and Shiny answers the HTTP request with its 500 page, which the
    # browser dutifully saves under the .png name the user asked for. `ready()`
    # cannot catch that on its own, since it only says Generate was pressed, not
    # that the result had any data in it.
    stage <- function(fmt, opts) {
      previous <- isolate(export_ready())
      if (!is.null(previous)) {
        unlink(previous)
      }
      export_ready(NULL)
      f <- tempfile(fileext = paste0(".", fmt))
      # A req() with nothing to draw is the one expected failure; anything
      # else is a real error, and its message is what the reader needs.
      err <- NULL
      ok <- tryCatch(
        {
          exporter$save(f, fmt, opts)
          file.exists(f) && file.size(f) > 0
        },
        error = function(e) {
          if (!inherits(e, "shiny.silent.error")) {
            err <<- conditionMessage(e)
          }
          FALSE
        }
      )
      if (!ok) {
        unlink(f)
        if (!is.null(err)) {
          message("Export failed (", fmt, "): ", err)
        }
        showNotification(
          if (is.null(err)) {
            "Nothing to export — this plot has no data to draw."
          } else {
            paste("Export failed:", err)
          },
          type = "error"
        )
        return(invisible(FALSE))
      }
      export_ready(f)
      shinyjs::click("export_file")
      invisible(TRUE)
    }

    # The modal's Export button. Settings are read before the modal closes and
    # carried from here on, so nothing downstream depends on controls that no
    # longer exist.
    #
    # The Save click already put the UI on hold (see export_save_button()); every
    # path out of here releases it, except a browser capture, whose hold runs
    # on until the capture observer below has the image.
    reg(observeEvent(input$export_download, {
      fmt <- export_format()
      opts <- export_opts()
      removeModal()
      if (!isTRUE(exporter$ready())) {
        runjs(export_release_js)
        showNotification(
          "Generate a plot before saving it.",
          type = "warning"
        )
        return()
      }
      page <- export_page()
      export_request(list(
        format = fmt,
        label = export_label(),
        # What makes the file's pixels the page's width on paper.
        dpi = if (!is.null(page)) opts$target_px / page$width_in
      ))
      # A widget's raster only exists once the browser has drawn it, so it
      # arrives asynchronously through capture_data() below and is staged there.
      if (export_widget && !identical(fmt, "html")) {
        exporter$capture(fmt, opts)
      } else {
        tryCatch(stage(fmt, opts), finally = runjs(export_release_js))
      }
    }))

    # Arrival of a browser capture: stage the decoded image, then download it.
    if (!is.null(exporter$capture_data)) {
      reg(observeEvent(
        exporter$capture_data(),
        {
          # Ends the hold Save started, whether or not the capture succeeded.
          on.exit(runjs(export_release_js), add = TRUE)
          fmt <- isolate(export_request())$format %||% "png"
          previous <- isolate(export_ready())
          if (!is.null(previous)) {
            unlink(previous)
          }
          export_ready(NULL)
          f <- tempfile(fileext = paste0(".", fmt))
          data <- exporter$capture_data()
          if (!write_data_uri(data, f)) {
            unlink(f)
            # The capture handler sends "error:<reason>" when it fails.
            why <- if (isTRUE(startsWith(data, "error:"))) {
              sub("^error:", "", data)
            } else {
              "no image came back"
            }
            message("Export capture failed (", fmt, "): ", why)
            showNotification(
              paste("The browser could not capture this plot:", why),
              type = "error"
            )
            return()
          }
          dpi <- isolate(export_request())$dpi
          if (!is.null(dpi)) {
            write_image_dpi(f, fmt, dpi)
          }
          export_ready(f)
          shinyjs::click("export_file")
        },
        ignoreInit = TRUE
      ))
    }

    # Purely a handover: whatever `stage()` (or the capture observer) already
    # wrote is what gets sent. The staged file is deliberately not deleted here
    # — a browser is free to request a download URL more than once, and clearing
    # it on the first request would answer the second with an empty file.
    output$export_file <- downloadHandler(
      filename = function() {
        req <- isolate(export_request())
        export_filename(req$label %||% plot_type, req$format %||% "png")
      },
      content = function(file) {
        staged <- isolate(export_ready())
        req(staged)
        file.copy(staged, file, overwrite = TRUE)
        invisible(NULL)
      }
    )

    # Load-bearing, and the reason the Save button did nothing at all before.
    # Shiny hands a download link its URL as an *output value*, and outputs
    # default to being suspended while hidden — which this one always is, since
    # it sits in a `d-none` wrapper so the visible control can be an
    # actionButton that validates first. Suspended, it keeps `href=""` and the
    # `disabled` class for the whole session, so clicking it navigates nowhere
    # and the content function never runs.
    outputOptions(output, "export_file", suspendWhenHidden = FALSE)

    # -------------------------------------------------------------- save ---
    # Identity of this tab. `plot_id` is NULL until the plot has been saved
    # into an Analysis at least once; the coordinator reads it to avoid
    # opening a second tab for a plot that is already on screen.
    plot_id <- reactiveVal(NULL)
    tab_name <- reactiveVal(name %||% paste(plot_type, "plot"))

    # Dirty tracking: a plot is unsaved once it has been generated more
    # recently than it was last saved. Both are plain counters; the save path
    # records which generation it captured, because the client-side thumbnail
    # capture for MST/Map completes asynchronously and a Generate can land in
    # between (in which case the tab correctly stays dirty).
    generated_tick <- reactiveVal(0L)
    saved_tick <- reactiveVal(0L)
    # Set while a restored snapshot's synthetic Generate is in flight, so the
    # generation it produces is booked as already-saved (it is, by definition,
    # what is stored) rather than leaving a freshly reopened plot dirty.
    restore_pending <- reactiveVal(FALSE)

    # Apply what the left sidebar is holding, then tell the engine to draw it.
    # applied_generate() comes last: the engine computes from everything set
    # before it.
    apply_generate <- function(n) {
      sel <- isolate(selected_isolates())
      # A restored plot whose redraw was held back may have been given other
      # isolates since; it is then no longer what is stored.
      as_stored <- isolate(restore_pending()) &&
        identical(sel, isolate(applied_selection()))
      restore_pending(FALSE)
      applied_selection(sel)
      # Pin the metadata to the same instant the engine computes from, so the
      # topology and the table describing it can never disagree afterwards.
      applied_metadata(.subset_meta(isolate(viz_metadata()), sel))
      applied_metadata_all(.subset_meta(isolate(viz_metadata_all()), sel))
      state <- isolate(data_state())
      applied_record(if (!is.null(state)) {
        record_data(
          state,
          isolate(applied_metadata())$isolate,
          isolate(imported_sets())
        )
      })
      generated_once(TRUE)
      selection_touched(FALSE)

      tick <- isolate(generated_tick()) + 1L
      generated_tick(tick)
      if (as_stored) {
        saved_tick(tick)
      }
      applied_generate(n)
    }

    # An engine with a question to ask first (the Map's online lookup) gets the
    # metadata about to be drawn and lets the Generate through, or does not, in
    # which case nothing here changes.
    reg(observeEvent(
      input$generate,
      {
        n <- input$generate
        meta <- .subset_meta(viz_metadata(), selected_isolates())
        if (is.function(eng$before_generate) && !is.null(meta)) {
          eng$before_generate(meta, function() apply_generate(n))
        } else {
          apply_generate(n)
        }
      },
      ignoreInit = TRUE
    ))

    # A target to adopt as soon as the choices contain it. Saving into an
    # Analysis's "+ New plot" writes a row whose id doesn't exist in the
    # picker yet, so the retarget can't be done by writing input$save_target
    # directly — it has to wait for the refreshed choices below.
    preferred_target <- reactiveVal(NULL)

    # Keep the picker in sync with the coordinator's choices, preserving the
    # current selection when still valid. Otherwise nothing is selected and the
    # picker shows its placeholder: character(0) clears the value, so it does
    # not fall back to its first option (an Analysis's "+ New plot").
    reg(observe({
      ch <- picker_choices()
      valid <- unlist(ch, use.names = FALSE)
      pref <- isolate(preferred_target())
      cur <- if (!is.null(pref) && pref %in% valid) {
        preferred_target(NULL)
        pref
      } else {
        isolate(input$save_target)
      }
      sel <- if (!is.null(cur) && cur %in% valid) cur else character(0)
      updateVirtualSelect(
        "save_target",
        session = session,
        choices = ch,
        selected = sel
      )
      shinyjs::toggle("save_no_analysis", condition = !length(valid))
    }))

    # Save only with a target; the name field only for a new plot (an
    # overwrite keeps the saved plot's name).
    reg(observe({
      t <- input$save_target %||% ""
      shinyjs::toggleState("save_plot", condition = grepl("^(analysis|plot):", t))
      shinyjs::toggle("save_name_wrap", condition = startsWith(t, "analysis:"))
    }))

    # The name a new saved plot gets when the field is left blank. Follows the
    # engine's live snapshot, which is also what a save stores.
    default_name <- reactive({
      default_save_name(
        plot_type,
        tryCatch(eng$snapshot(), error = or_log("Reading the plot's settings", list()))
      )
    })

    # Same pattern as the creator form's name field: every default this field
    # was filled with counts as untouched, so it follows the default; a name the
    # user typed is never overwritten.
    issued_save_names <- character(0)
    reg(observe({
      nm <- default_name()
      cur <- trimws(isolate(input$save_name) %||% "")
      if (!identical(cur, nm) && (!nzchar(cur) || cur %in% issued_save_names)) {
        issued_save_names <<- union(issued_save_names, nm)
        updateTextInput(session, "save_name", value = nm)
      }
    }))

    # The Analysis currently targeted by the picker (a "plot:" target resolves
    # to its owning Analysis).
    active_analysis_id <- reactive({
      t <- input$save_target
      if (is.null(t) || !nzchar(t)) {
        return(NULL)
      }
      parts <- strsplit(t, ":", fixed = TRUE)[[1]]
      if (identical(parts[1], "analysis")) {
        return(as.integer(parts[2]))
      }
      if (identical(parts[1], "plot")) {
        row <- guard_db_read(
          "Loading saved plots",
          analysis_store$get_plot(db_path(), as.integer(parts[2]))
        )
        if (!is.null(row)) {
          return(as.integer(row$analysis_id))
        }
      }
      NULL
    })

    # The targeted Analysis's fixed isolate set, or NULL when either no
    # Analysis is targeted or the targeted Analysis doesn't restrict isolates.
    # Some Analyses fix a selection and some don't — this, not merely "is an
    # Analysis targeted", is what gates the per-plot isolate controls.
    # An Analysis stores its fixed set as isolate *names*, so unlike the
    # in-memory selections above it can still be naming isolates that were
    # removed from the database long after it was defined. Reconcile it here,
    # at the one point it is read, rather than rewriting the stored Analysis:
    # the set the user chose is a record of intent, and an isolate that comes
    # back (re-typed, or restored from a backup) should fall back under it.
    #
    # Depends on `isolates` as well as `analyses` for that reason - the stored
    # value has not changed, but what it resolves to has.
    active_analysis_restriction <- reactive({
      db_events$depend(db_rev, "analyses", "isolates")
      aid <- active_analysis_id()
      if (is.null(aid)) {
        return(NULL)
      }
      row <- guard_db_read(
        "Loading saved Analyses",
        analysis_store$get_analysis(db_path(), aid)
      )
      if (is.null(row)) {
        return(NULL)
      }
      stored <- analysis_store$parse_selection(row$isolate_selection)
      if (is.null(stored)) {
        return(NULL)
      }
      # An Analysis whose isolates are all gone stops restricting rather than
      # restricting to nothing, which would render an empty plot with the
      # controls locked and no way for the user to act on it.
      live <- db_events$reconcile_names(stored, viz_metadata()$isolate)
      if (length(live$kept)) live$kept else NULL
    })

    # A restricting Analysis owns the isolate set (defined in the dashboard's
    # setup wizard): apply it and lock the per-plot controls.
    reg(observe({
      sel <- active_analysis_restriction()
      restricted <- !is.null(sel)
      shinyjs::toggleState("selection_button", condition = !restricted)
      shinyjs::toggleClass(
        id = "selection_info",
        class = "viz-disabled-note",
        condition = restricted
      )
      if (restricted) {
        isolate(selected_isolates(sel))
        # Not `applied_selection` once something is drawn: that is the record of
        # what is on screen, and the difference is what offers Generate.
        if (!isolate(generated_once())) {
          isolate(applied_selection(sel))
        }
      }
    }))

    # Holds the snapshot while an async client thumbnail is captured; NULL when
    # idle, which also guards against overlapping saves.
    pending <- reactiveVal(NULL)
    save_seq <- 0L

    # The save's UI hold. Map and MST hand the thumbnail to the browser, so the
    # server goes idle (and the gesture shield drops) before the save is done:
    # the save holds under its own key instead, from the click (hold_on_click
    # on Save) or from here (the coordinator's "Save and close", the overwrite
    # confirmation), until its completion callback runs. Wraps `on_done` so
    # every exit releases.
    save_hold_key <- session$ns(SAVE_HOLD_KEY)
    held <- function(on_done) {
      release <- hold_until(save_hold_key, SAVE_HOLD_MS)
      function(ok) {
        release()
        if (is.function(on_done)) on_done(ok)
      }
    }

    # `b64` is the dashboard card's thumbnail, `figure` the whole plot in print
    # quality for reports; either may be missing.
    finalize_save <- function(b64, figure = NULL) {
      p <- pending()
      if (is.null(p)) {
        return()
      }
      pending(NULL)

      # "" or "error:<reason>" is a failed browser capture: no thumbnail.
      thumb <- if (
        is.null(b64) ||
          length(b64) != 1 ||
          is.na(b64) ||
          !nzchar(b64) ||
          startsWith(b64, "error:")
      ) {
        # Say why, rather than leave an empty card to be found later (PB-41).
        if (is.character(b64) && length(b64) == 1 && isTRUE(startsWith(b64, "error:"))) {
          showNotification(
            paste0("No preview image could be captured: ", sub("^error:", "", b64)),
            type = "warning"
          )
        }
        NA_character_
      } else {
        # Client widgets return a full data URI; store just the base64 payload.
        sub("^data:image/[^;]+;base64,", "", b64)
      }

      new_id <- tryCatch(
        analysis_store$upsert_plot(
          db_path(),
          p$analysis_id,
          p$plot_id,
          p$name,
          p$plot_type,
          p$inputs_json,
          thumb,
          p$data_json,
          # Client widgets return a data URI, the server bare base64.
          if (is.character(figure) && length(figure) == 1L && !is.na(figure)) {
            sub("^data:image/[^;]+;base64,", "", figure)
          }
        ),
        error = identity
      )
      ok <- !inherits(new_id, "error")

      if (ok) {
        plot_id(as.integer(new_id))
        # The tab keeps its own label; overwriting a stored plot preserves that
        # plot's name (see perform_save). Renaming the tab to match would leave
        # the visible nav label stale, since it is built once at insert time.
        # Mark the generation that was actually captured, not "now": a Generate
        # that landed while the browser was rasterising leaves the tab dirty.
        saved_tick(p$gen_at)
        # Point the picker at the row just written. Without this a tab saved
        # into an Analysis's "+ New plot" stays aimed at "+ New plot", so every
        # further Save appends another copy instead of updating this one —
        # easy to trip now that a tab sticks around to be saved repeatedly.
        preferred_target(paste0("plot:", new_id))
        db_events$bump(db_rev, "analyses")
        group <- tryCatch(
          analysis_store$get_analysis(db_path(), p$analysis_id)$name,
          error = or_log("Reading the Analysis name")
        )
        showNotification(
          .save_message(p$name, group, overwrite = !is.null(p$plot_id)),
          type = "message"
        )
      } else {
        showNotification(
          paste("Could not save the plot:", db_failure_reason(new_id)),
          type = "error"
        )
      }

      if (is.function(p$on_done)) {
        p$on_done(ok)
      }
    }

    # Runs the actual save (snapshot + thumbnail dispatch) for a resolved
    # `save_target`. Split out so an overwrite can be confirmed first.
    perform_save <- function(target, on_done = NULL) {
      parts <- strsplit(target, ":", fixed = TRUE)[[1]]
      if (identical(parts[1], "plot")) {
        pid <- as.integer(parts[2])
        existing <- guard_db(
          "Saving the plot",
          analysis_store$get_plot(db_path(), pid)
        )
        if (db_failed(existing)) {
          if (is.function(on_done)) {
            on_done(FALSE)
          }
          return(invisible(FALSE))
        }
        analysis_id <- if (is.null(existing)) {
          NA_integer_
        } else {
          existing$analysis_id
        }
        target_plot_id <- pid
        name <- if (is.null(existing)) {
          .save_name(isolate(input$save_name), isolate(default_name()))
        } else {
          existing$name
        }
      } else {
        analysis_id <- as.integer(parts[2])
        target_plot_id <- NULL
        name <- .save_name(isolate(input$save_name), isolate(default_name()))
      }

      # If the target Analysis fixes an isolate selection, the plot is saved
      # with it (not whatever the sidebar currently shows), so every plot in
      # the Analysis stays consistent.
      static_sel <- if (!is.na(analysis_id)) {
        active_analysis_restriction()
      } else {
        NULL
      }
      # The *applied* selection: a save records the plot that is displayed, not
      # a selection the user has picked and not yet generated.
      effective_selection <- static_sel %||% applied_selection()

      # The figure must be the one the record describes. A plot drawn from other
      # isolates than the Analysis allows has to be drawn again first.
      drawn <- applied_metadata_all()$isolate
      if (
        !is.null(static_sel) && !is.null(drawn) && !setequal(static_sel, drawn)
      ) {
        showNotification(
          paste(
            "This Analysis uses a fixed set of isolates.",
            "Generate the plot again before saving it."
          ),
          type = "warning"
        )
        if (is.function(on_done)) {
          on_done(FALSE)
        }
        return(invisible(FALSE))
      }

      # Nor is a removed isolate written back into the database by a save.
      if (length(plot_missing())) {
        showNotification(
          paste(
            "This plot shows isolates that were removed from the database.",
            "Generate it again before saving it."
          ),
          type = "warning"
        )
        if (is.function(on_done)) {
          on_done(FALSE)
        }
        return(invisible(FALSE))
      }

      # `selection` is the *restriction* (NULL = "all isolates"), which on its
      # own can't distinguish "all" at save time from "all" later — so a plot
      # built before isolates were added would silently look unchanged. Record
      # the concrete set actually used alongside it, so drift (a changed
      # Analysis selection *or* new isolates) is detectable on reopen.
      resolved_selection <- effective_selection
      if (is.null(resolved_selection)) {
        # As drawn, not as the database is now.
        m <- applied_metadata() %||% viz_metadata()
        resolved_selection <- if (is.null(m)) character(0) else m$isolate
      }

      snap <- list(
        plot_type = plot_type,
        selection = effective_selection,
        selection_resolved = resolved_selection,
        na_handling = input$na_handling,
        imported_sets = input$imported_sets,
        algo = input$algo,
        engine = tryCatch(eng$snapshot(), error = or_log("Reading the plot's settings", list()))
      )
      inputs_json <- toJSON(
        snap,
        auto_unbox = TRUE,
        null = "null",
        na = "null"
      )

      save_seq <<- save_seq + 1L
      seq <- save_seq
      pending(list(
        seq = seq,
        inputs_json = as.character(inputs_json),
        data_json = applied_record(),
        plot_type = plot_type,
        analysis_id = analysis_id,
        plot_id = target_plot_id,
        name = name,
        gen_at = isolate(generated_tick()),
        on_done = on_done
      ))

      # Server-rendered ggplot engines write the PNG here and now; client
      # widget engines trigger an async browser capture that returns via
      # thumb_data(). The tab must therefore stay mounted until that lands —
      # see save_now()'s contract with the coordinator.
      if (!is.null(eng$save_thumb)) {
        as_b64 <- function(write) {
          f <- tempfile(fileext = ".png")
          on.exit(unlink(f))
          tryCatch(
            {
              write(f)
              if (file.exists(f)) base64encode(f) else NA_character_
            },
            error = or_log("Drawing the plot's preview", NA_character_)
          )
        }
        finalize_save(
          as_b64(function(f) eng$save_thumb(f, .THUMB_W, .THUMB_H)),
          # The PNG export at screen resolution: the figure as displayed.
          as_b64(function(f) {
            width_in <- exporter$width_cm() / CM_PER_IN
            longest <- width_in * max(1, exporter$aspect())
            exporter$save(
              f,
              "png",
              list(dpi = min(PLOT_RES, FIGURE_MAX_PX / longest))
            )
          })
        )
      } else if (!is.null(eng$request_thumb)) {
        eng$request_thumb()
        # A capture that never answers (tab closed, widget gone) would leave
        # the save pending for good, blocking every later one: give up on the
        # thumbnail and store the plot without it.
        shinyjs::delay(THUMB_TIMEOUT_MS, {
          if (identical(isolate(pending())$seq, seq)) {
            finalize_save(NA_character_)
          }
        })
      } else {
        finalize_save(NA_character_)
      }
    }

    # Target (and completion callback) stashed while an overwrite confirmation
    # modal is open.
    pending_save_target <- reactiveVal(NULL)

    # Shared entry point for both the Save button and the coordinator's
    # "Save and close". Validates, confirms a destructive overwrite, then saves.
    request_save <- function(target, on_done = NULL) {
      done <- held(on_done)

      if (is.null(target) || !nzchar(target)) {
        showNotification("Pick an Analysis to save into.", type = "warning")
        return(done(FALSE))
      }
      if (!is.null(isolate(pending()))) {
        showNotification("A save is already in progress…", type = "message")
        return(done(FALSE))
      }

      parts <- strsplit(target, ":", fixed = TRUE)[[1]]
      if (identical(parts[1], "plot")) {
        # Overwriting an existing saved plot destroys its prior snapshot and
        # thumbnail irreversibly — confirm before proceeding.
        existing <- guard_db(
          "Saving the plot",
          analysis_store$get_plot(db_path(), as.integer(parts[2]))
        )
        if (db_failed(existing)) {
          return(done(FALSE))
        }
        pending_save_target(list(target = target, on_done = on_done))
        # The hold would block the modal too; Overwrite takes it out again.
        release_ui(save_hold_key)
        showModal(modalDialog(
          title = "Overwrite saved plot?",
          paste0(
            "Replace '",
            if (is.null(existing)) "this plot" else existing$name,
            "' with the current plot? This cannot be undone."
          ),
          footer = tagList(
            actionButton(ns("cancel_overwrite_save"), "Cancel"),
            hold_on_click(
              actionButton(
                ns("confirm_overwrite_save"),
                "Overwrite",
                class = "btn-danger"
              ),
              key = save_hold_key,
              max_ms = SAVE_HOLD_MS
            )
          ),
          easyClose = TRUE
        ))
      } else {
        # A new plot in an Analysis is purely additive — nothing to confirm.
        perform_save(target, done)
      }
    }

    reg(observeEvent(input$save_plot, request_save(input$save_target)))

    reg(observeEvent(input$confirm_overwrite_save, {
      removeModal()
      t <- pending_save_target()
      pending_save_target(NULL)
      req(t)
      perform_save(t$target, held(t$on_done))
    }))

    # Cancelling has to report back too, or a "Save and close" that the user
    # backs out of would leave the coordinator waiting forever.
    reg(observeEvent(input$cancel_overwrite_save, {
      removeModal()
      t <- pending_save_target()
      pending_save_target(NULL)
      if (!is.null(t) && is.function(t$on_done)) {
        t$on_done(FALSE)
      }
    }))

    # Completion of an async (client-captured) thumbnail for MST / Map.
    if (!is.null(eng$thumb_data)) {
      reg(observeEvent(
        eng$thumb_data(),
        {
          if (!is.null(pending())) {
            images <- eng$thumb_data()
            # A failed capture is a string saying why.
            if (is.list(images)) {
              finalize_save(images$thumb, images$figure)
            } else {
              finalize_save(images)
            }
          }
        },
        ignoreInit = TRUE
      ))
    }

    # ----------------------------------------------------------- restore ---
    # Apply a saved snapshot to this tab's controls, then let the input
    # updates round-trip to the browser before clicking Generate, so the
    # engine recomputes the identical plot.
    restore_snapshot <- function(snap) {
      if (is.null(snap)) {
        return(invisible(NULL))
      }
      if (!is.null(snap$na_handling)) {
        updatePickerInput(session, "na_handling", selected = snap$na_handling)
      }
      updatePickerInput(
        session,
        "imported_sets",
        selected = snap$imported_sets %||% character(0)
      )
      if (!is.null(snap$algo)) {
        updatePrettyRadioButtons(session, "algo", selected = snap$algo)
      }
      # Both, because a restored plot is not waiting on the user to press
      # Generate: the tab is complete the moment the snapshot is in it, and
      # nothing about it is pending. That is also why the redraw below has to go
      # through click_generate() — it leaves Generate disabled, correctly.
      selected_isolates(snap$selection)
      applied_selection(snap$selection)
      generated_once(TRUE)

      # A failed restore still draws the plot, from whatever it got to; but
      # the reader is told the settings may not be the saved ones.
      if (!is.null(eng$restore)) {
        # With the policy, whose control has not reported back yet.
        vals <- snap$engine
        if (!is.null(snap$na_handling)) {
          vals$.na_handling <- snap$na_handling
        }
        tryCatch(eng$restore(vals), error = function(e) {
          message("Plot restore failed: ", conditionMessage(e))
          showNotification(
            paste(
              "Some plot settings could not be restored:",
              conditionMessage(e)
            ),
            type = "warning",
            duration = 10
          )
        })
      }

      # Booked as already-saved when the click below lands; see restore_pending.
      restore_pending(TRUE)

      # Wait until the updated controls have actually come back from the
      # browser, rather than guessing how long that takes: a fixed delay can
      # run out first on a slow machine and generate the plot from the settings
      # the restore was about to replace (PB-116). The deadline is only there
      # so a control the snapshot names but this tab does not show cannot hold
      # the plot back for good.
      want <- list(
        na_handling = snap$na_handling,
        algo = snap$algo,
        imported_sets = snap$imported_sets %||% character(0)
      )
      want <- want[!vapply(want, is.null, logical(1))]
      deadline <- Sys.time() + 5
      restore_wait <- observe({
        arrived <- all(vapply(
          names(want),
          function(k) {
            identical(
              as.character(input[[k]] %||% character(0)),
              as.character(want[[k]])
            )
          },
          logical(1)
        ))
        if (!arrived && Sys.time() < deadline) {
          invalidateLater(50)
          return()
        }
        restore_wait$destroy()
        click_generate()
      })
      invisible(NULL)
    }

    # Startup: apply whatever the coordinator pre-bound this tab to. A tab
    # opened from a saved plot restores and regenerates; one opened from
    # "Add Plot" only inherits the Analysis target and its fixed selection.
    #
    # Deferred by a beat: this server is constructed in the same flush that
    # nav_insert's this tab's UI, and every call below addresses a control that
    # has to exist in the DOM first (the picker, the accordion, the switch).
    if (!is.null(preset)) {
      # Non-UI state can be set straight away.
      if (!is.null(preset$plot_id)) {
        plot_id(as.integer(preset$plot_id))
      }
      # A reopened plot is generated without anyone pressing Generate, after
      # the two deferrals below. Its loading overlay and UI hold start now,
      # in the same flush that opens the tab, so the dashboard click stays
      # blocked until the plot is on screen instead of freeing the UI over an
      # empty tab for the length of those deferrals. The synthetic Generate
      # click takes the same entry over (app/js/plot-reveal.js).
      if (!is.null(preset$snapshot)) {
        runjs(sprintf(
          "if (window.__ptPlotLoading) window.__ptPlotLoading('%s', true);",
          NS(ns("engine"), "plot_stage")
        ))
      }
      if (!is.null(preset$selection)) {
        selected_isolates(preset$selection)
        applied_selection(preset$selection)
      }
      shinyjs::delay(150, {
        if (!is.null(preset$save_target)) {
          accordion_panel_open("setup_accordion", "Save Analysis")
          updateVirtualSelect(
            "save_target",
            session = session,
            choices = isolate(picker_choices()),
            selected = preset$save_target
          )
        }
        if (!is.null(preset$snapshot)) {
          restore_snapshot(preset$snapshot)
        }
      })
    }

    # ---------------------------------------------------------- teardown ---
    destroy <- function() {
      for (h in handles) {
        try(h$destroy(), silent = TRUE)
      }
      handles <<- list()
      # render* observers have no handle we can reach; suspending them by id
      # is the equivalent.
      for (o in c(
        "imported_picker_ui",
        "selection_info",
        "sel_table",
        "sel_count",
        "export_hint"
      )) {
        try(outputOptions(output, o, suspend = TRUE), silent = TRUE)
      }
      selected_isolates(NULL)
      applied_selection(NULL)
      applied_metadata(NULL)
      applied_metadata_all(NULL)
      applied_record(NULL)
      selection_touched(FALSE)
      generated_once(FALSE)
      pending(NULL)
      pending_save_target(NULL)
      # A capture that never reached its download would otherwise leave its
      # temp file behind for the rest of the session.
      leftover <- export_ready()
      if (!is.null(leftover)) {
        unlink(leftover)
      }
      export_ready(NULL)
      invisible(NULL)
    }

    list(
      plot_type = plot_type,
      plot_id = plot_id,
      name = tab_name,
      dirty = reactive(generated_tick() > saved_tick()),
      # Save on the coordinator's behalf and report the outcome. The callback
      # is what makes "Save and close" safe: MST and Map rasterise in the
      # browser, so the tab must stay mounted until the PNG comes back.
      save_now = function(on_done = NULL) {
        request_save(isolate(input$save_target), on_done)
      },
      destroy = destroy
    )
  })
}
