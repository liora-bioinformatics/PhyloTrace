# app/view/visualization_mst.R
#
# Minimum Spanning Tree (visNetwork) visualization submodule. Owns its own
# control panel, the visNetwork render, and all MST-specific reactive state.
# Mounted by app/view/visualization.R inside a navset_hidden panel; the shared
# Generate button, plot type, na_handling and per-isolate metadata are forwarded
# in as reactives.
#
# What is drawn — geometry, colour, clustering, legend — is app/logic/mst_plot.R.
# This module is the control panel and the reactive wiring, and it holds two
# arrangements worth knowing about before editing it:
#
# * The widget is rebuilt only when its *shell* changes (see `shell` below).
#   Everything that lives in the node and edge tables — colours, sizes, fonts,
#   labels, positions — is pushed into the running network through a
#   visNetworkProxy instead, which skips tearing down and re-creating the canvas.
#
# * Controls the data can decide are decided by the data (`refit_layout`), the
#   way the Tree fits its aspect ratio and label size. Their values are read from
#   mirrors rather than from `input$`, for the reason set out at `fitted`.

box::use(
  bslib[
    accordion,
    accordion_panel,
    as_fill_carrier,
    card,
    card_body,
    input_switch,
    layout_sidebar,
    nav_panel,
    navset_tab,
    sidebar,
    tooltip,
    update_tooltip,
  ],
  igraph[V, vcount],
  shiny,
  shinyWidgets[
    pickerInput,
    updatePickerInput,
    updateVirtualSelect,
    virtualSelectInput,
  ],
  visNetwork[
    renderVisNetwork,
    visNetworkOutput,
    visNetworkProxy,
    visUpdateEdges,
    visUpdateNodes,
  ],
  rlang[`%||%`],
)
box::use(
  app /
    logic /
    clusters[
      CLUSTER_INCOMPLETE,
      CLUSTER_UNCLUSTERED,
      cluster_column,
      cluster_runs,
    ],
  app /
    logic /
    database_functions[
      cluster_distance_source,
      load_db_scheme_overview,
      scheme_cluster_distance
    ],
  app / logic / date_bins[bin_date_values],
  app / logic / db_events,
  app / logic / dist_cache[new_dist_cache],
  app /
    logic /
    field_profile[
      field_profiles_of = field_profiles,
      profile_for,
      scale_categories_for,
    ],
  app / logic / field_labels[CLUSTER_COL_PREFIX],
  app / logic / functions[render_info],
  app /
    logic /
    mapping_engine[
      aesthetic_block_reason,
      assign_mapping_layer,
      granularity_profile,
      is_date_profile,
      max_layers,
      rebalance_layers,
      set_layer_granularity,
    ],
  app /
    logic /
    mst_plot[
      MST_CLUSTER_FIELD,
      MST_CLUSTER_STYLES,
      MST_FIT_DEFAULTS,
      MST_LENGTH_MODES,
      MST_MAX_EDGE_MULT,
      MST_PAGE_ASPECT,
      MST_PAGE_ASPECT_RANGE,
      build_mst_visnetwork,
      mst_fit_drawing,
      mst_frames,
      mst_page,
      mst_print_issues,
      save_mst_html,
    ],
  app / logic / logging[or_log],
  app / logic / phylo[distance_summary, mst_from_distance],
  app / logic / tree_plot[MISSING_LABEL, mapped_values, tree_level_colors],
  app / logic / viz_export[FIGURE_PX, THUMB_PX],
  app / logic / viz_fit[print_status],
  app /
    logic /
    viz_helpers[
      PLOT_SETTLE_MS,
      apply_controls,
      collect_input_snapshot,
      control_families,
      count_label,
      distance_issue_lines,
      end_plot_loading,
      field_select,
      granularity_select,
      mirror_print_target,
      on_confirmed_reset,
      plot_loading_overlay,
      print_status_line,
      print_target_defaults,
      print_target_ids,
      print_target_panel,
      reset_button_row,
      scale_select,
      status_line,
      suitable_scale_categories,
      update_field_select,
      viz_color,
    ],
  app / logic / viz_layers[
    layer_cards,
    layer_color_controls,
    layer_defaults,
    normalize_layers,
    read_layer_colors
  ],
)

# --- Variable mapping layers -------------------------------------------------

# The medium this engine maps onto, in app/logic/mapping_engine.R's terms: node
# fill alone.
MEDIUM <- "mst"

# Canonical shape of one mapping layer, taken from the shared record so the
# snapshot/restore path here and in the other engines rebuild the same thing.
LAYER_DEFAULTS <- layer_defaults(MEDIUM)

# --- Controls fitted to the data ---------------------------------------------

# Which fitted control takes which field of an mst_fit_drawing() fit.
FITTED_FIELDS <- c(
  mst_show_label = "show_label",
  mst_show_edge_label = "show_edge_label",
  mst_length_mode = "length_mode",
  mst_node_size = "node_size",
  mst_node_label_fontsize = "node_font_size",
  mst_edge_font_size = "edge_font_size",
  mst_edge_length_scale = "spread",
  mst_rotation = "rotation",
  mst_cluster_width = "cluster_width",
  mst_cluster_label_size = "cluster_label_size"
)

# The values those controls hold before any data is loaded. Taken from the logic
# module rather than written out again, because they are also the fit's
# calibration anchor — a slider declared with anything else would quietly move
# it.
FITTED_DEFAULTS <- list(
  mst_show_label = MST_FIT_DEFAULTS$show_label,
  mst_show_edge_label = MST_FIT_DEFAULTS$show_edge_label,
  mst_length_mode = MST_FIT_DEFAULTS$length_mode,
  mst_node_size = MST_FIT_DEFAULTS$node_size,
  mst_node_label_fontsize = MST_FIT_DEFAULTS$node_font_size,
  mst_edge_font_size = MST_FIT_DEFAULTS$edge_font_size,
  mst_edge_length_scale = MST_FIT_DEFAULTS$spread,
  mst_rotation = 0,
  mst_cluster_width = 15,
  mst_cluster_label_size = 20
)

# The picker entry meaning "whatever the controls hold". Not an empty string:
# virtual-select treats that as no selection and shows its placeholder, and
# "no cluster definition" and "not a saved one" are different states.
CUSTOM_DEFINITION <- "__this_plot__"

# The placeholder threshold, used only until a database says otherwise
# (database_functions$scheme_cluster_distance reads the scheme's own distance).
THRESHOLD_PLACEHOLDER <- 10L

# Everything the render reads through a mirror: the fitted controls above, the
# label source, the cluster threshold the scheme resolves and the printed page's
# shape. See `fitted`.
MIRRORED_IDS <- c(
  names(FITTED_DEFAULTS),
  "mst_node_label",
  "mst_cluster_threshold",
  "mst_aspect_ratio"
)

# The fitted controls an Auto-fit leaves alone once the reader has set them: what
# the drawing is asked to show and the type it is set in. The rest are the fit's
# own answers for the network on screen.
PINNABLE_IDS <- c(
  "mst_length_mode",
  "mst_show_label",
  "mst_show_edge_label",
  "mst_node_label_fontsize",
  "mst_edge_font_size",
  "mst_cluster_label_size"
)

# --- The sidebar's controls, by widget family --------------------------------
#
# Every control this panel renders, filed under the family whose update path
# restores it, and the value each is declared with. Together they drive both
# "Reset settings" and the Analysis restore -- see control_families() and the
# reset reference at the top of viz_helpers.R.
#
# Two ids are deliberately absent. `mst_layer_add` clears itself the moment it
# is picked from. `mst_node_label` is metadata-backed: a catalogue restores a
# control by value alone, and a value is no use to a picker whose *choices* the
# loaded database replaced (populate_metadata_selects does that one).
#
# `mst_node_size` is here even though the panel does not declare it -- it is
# rendered server-side, one handle or two depending on "Scale by duplicates"
# (output$mst_node_size_ui), and the fit is what puts a value back in it.
MST_CONTROLS <- control_families(
  switches = c(
    "mst_show_clusters",
    "mst_show_label",
    "mst_scale_nodes",
    "mst_shadow",
    "mst_shorten_long",
    "mst_show_edge_label",
    "mst_background_transparent",
    "mst_show_legend",
    "mst_legend_clusters",
    "mst_legend_layers",
    "mst_show_scale_caption",
    print_target_ids("mst_")[["on"]]
  ),
  pickers = c(
    "mst_cluster_style",
    "mst_cluster_col_scale",
    "mst_length_mode",
    "mst_legend_ori"
  ),
  sliders = c(
    "mst_cluster_width",
    "mst_cluster_label_size",
    "mst_node_label_fontsize",
    "mst_node_size",
    "mst_edge_length_scale",
    "mst_cap_mult",
    "mst_edge_font_size",
    "mst_rotation",
    "mst_aspect_ratio"
  ),
  numerics = c(
    "mst_cluster_threshold",
    "mst_collapse_threshold",
    unname(print_target_ids("mst_")[-1])
  ),
  colors = c(
    "mst_text_color",
    "mst_color_node",
    "mst_color_edge",
    "mst_edge_font_color",
    "mst_background_color"
  )
)

# Every catalogued control's coded default, taken from the named constant where
# there is one so the reset and the widget cannot disagree.
MST_CONTROL_DEFAULTS <- c(
  FITTED_DEFAULTS,
  print_target_defaults("mst_"),
  list(
    mst_show_clusters = TRUE,
    mst_cluster_style = "fill",
    mst_cluster_threshold = THRESHOLD_PLACEHOLDER,
    mst_cluster_col_scale = "turbo",
    mst_collapse_threshold = 0,
    mst_scale_nodes = TRUE,
    mst_shadow = FALSE,
    mst_shorten_long = TRUE,
    mst_cap_mult = MST_MAX_EDGE_MULT,
    mst_background_transparent = TRUE,
    mst_show_legend = TRUE,
    mst_legend_clusters = TRUE,
    mst_legend_layers = TRUE,
    mst_legend_ori = "left",
    mst_show_scale_caption = TRUE,
    mst_aspect_ratio = MST_PAGE_ASPECT,
    mst_text_color = "#000000",
    mst_color_node = "#C3C3C3",
    mst_color_edge = "#000000",
    mst_edge_font_color = "#000000",
    mst_background_color = "#ffffff"
  )
)

# --- MST control tabs --------------------------------------------------------

# `options_ui`: the tab's distance-computation controls, namespaced to the tab
# and rendered here rather than in the left sidebar. See visualization_tree.R.
mst_controls <- function(ns, options_ui = NULL) {
  shiny$tagList(
    navset_tab(
      if (!is.null(options_ui)) {
        nav_panel(
          "Options",
          icon = shiny$icon("gear"),
          options_ui,
          accordion(
            open = "clustering",
            accordion_panel(
              "Clustering",
              icon = shiny$icon("tag"),
              input_switch(ns("mst_show_clusters"), "Show clusters", TRUE),
              # The bridge to the stored nomenclature (Database > cgMLST
              # Clusters). Picking a saved definition sets the two
              # controls that decide the shading - the distance and the
              # missing-value policy - so the picture is of the assignment
              # that was named, not of something near it. Moving either
              # afterwards drops back to "This plot": exploring a threshold
              # here is the point of the slider, and the picker's job is only
              # to say whether what is on screen is the saved definition.
              virtualSelectInput(
                ns("mst_definition"),
                "Cluster definition",
                choices = c("This plot" = CUSTOM_DEFINITION),
                selected = CUSTOM_DEFINITION,
                hideClearButton = TRUE,
                dropboxWrapper = "body",
                showDropboxAsPopup = TRUE,
                popupDropboxBreakpoint = "10000px",
                width = "100%"
              ),
              # Where the default came from is in the tooltip, filled in once
              # the database's scheme is known (apply_scheme_threshold).
              tooltip(
                shiny$numericInput(
                  ns("mst_cluster_threshold"),
                  "Threshold (allelic distance)",
                  value = THRESHOLD_PLACEHOLDER,
                  min = 1,
                  max = 10000
                ),
                "Allelic distance at which isolates are linked into one cluster.",
                id = ns("mst_threshold_tip"),
                # Hover only: while a number is being typed, a focus-triggered
                # tip would sit over the field.
                options = list(trigger = "hover")
              ),
              pickerInput(ns("mst_cluster_style"), "Style", MST_CLUSTER_STYLES),
              # Greyed out under "Outline", which draws every boundary in the
              # edge colour.
              shiny$div(
                id = ns("mst_cluster_scale_wrap"),
                class = "mst-cluster-scale",
                scale_select(ns, "mst_cluster_col_scale", selected = "turbo")
              ),
            ),
            accordion_panel(
              "Cluster Options",
              icon = shiny$icon("sliders"),
              shiny$sliderInput(
                ns("mst_cluster_width"),
                "Width",
                0,
                60,
                FITTED_DEFAULTS$mst_cluster_width,
                ticks = FALSE
              ),
              shiny$sliderInput(
                ns("mst_cluster_label_size"),
                "Label size (0 = off)",
                0,
                48,
                FITTED_DEFAULTS$mst_cluster_label_size,
                ticks = FALSE
              )
            ),
            accordion_panel(
              "Collapsing",
              icon = shiny$icon("arrows-to-dot"),
              shiny$numericInput(
                ns("mst_collapse_threshold"),
                "Collapse branches ≤ (allelic distance)",
                value = 0,
                min = 0,
                max = 10000
              ),
              shiny$div(
                id = ns("mst_collapse_note"),
                class = "text-muted small mb-2"
              )
            )
          )
        )
      },
      # Nodes -----------------------------------------------------------------
      nav_panel(
        "Nodes",
        icon = shiny$icon("circle"),
        accordion(
          open = "Size",
          accordion_panel(
            "Size",
            icon = shiny$icon("arrows-up-down"),
            tooltip(
              input_switch(ns("mst_scale_nodes"), "Scale by duplicates", TRUE),
              "Node area is proportional to the number of isolates it holds."
            ),
            shiny$uiOutput(ns("mst_node_size_ui"))
          ),
          accordion_panel(
            "Labels",
            icon = shiny$icon("tag"),
            tooltip(
              input_switch(
                ns("mst_show_label"),
                "Show node labels",
                FITTED_DEFAULTS$mst_show_label
              ),
              paste(
                "A node holding several identical isolates lists the first few",
                "and counts the rest. Hover any node for all of them."
              )
            ),
            field_select(
              ns,
              "mst_node_label",
              "Label source",
              extra = c(Isolate = "isolate"),
              selected = "isolate"
            ),
            shiny$sliderInput(
              ns("mst_node_label_fontsize"),
              "Font size",
              6,
              30,
              FITTED_DEFAULTS$mst_node_label_fontsize,
              ticks = FALSE
            )
          ),
          accordion_panel(
            "Shadow",
            icon = shiny$icon("circle-dot"),
            input_switch(ns("mst_shadow"), "Show shadow", FALSE)
          )
        )
      ),
      # Edges -----------------------------------------------------------------
      nav_panel(
        "Edges",
        icon = shiny$icon("grip-lines-vertical"),
        accordion(
          open = c("Length"),
          accordion_panel(
            "Length",
            icon = shiny$icon("grip-lines"),
            # Edge length is a named transform, not a multiplier on an unnamed
            # one. See mst_plot$MST_LENGTH_MODES for why these three.
            pickerInput(
              ns("mst_length_mode"),
              "Length",
              choices = MST_LENGTH_MODES,
              selected = FITTED_DEFAULTS$mst_length_mode
            ),
            shiny$sliderInput(
              ns("mst_edge_length_scale"),
              "Spread",
              3,
              60,
              MST_FIT_DEFAULTS$spread,
              ticks = FALSE
            ),
            tooltip(
              shiny$div(
                id = ns("mst_shorten_wrap"),
                input_switch(
                  ns("mst_shorten_long"),
                  "Shorten long branches",
                  TRUE
                )
              ),
              paste(
                "Applies only while branch length carries the allelic distance.",
                "With equal lengths there is nothing to shorten."
              )
            ),
            tooltip(
              shiny$div(
                id = ns("mst_cap_mult_wrap"),
                class = "viz-slider-row",
                shiny$sliderInput(
                  ns("mst_cap_mult"),
                  "Cap at (x median)",
                  2,
                  20,
                  MST_MAX_EDGE_MULT,
                  step = 1,
                  ticks = FALSE
                )
              ),
              paste(
                "A branch longer than this multiple of the median is capped",
                "and dashed rather than drawn to scale; its distance stays on",
                "the label."
              )
            )
          ),
          accordion_panel(
            "Labels",
            icon = shiny$icon("code-branch"),
            input_switch(
              ns("mst_show_edge_label"),
              "Show allelic distances",
              FITTED_DEFAULTS$mst_show_edge_label
            ),
            shiny$sliderInput(
              ns("mst_edge_font_size"),
              "Font size",
              6,
              30,
              FITTED_DEFAULTS$mst_edge_font_size,
              ticks = FALSE
            )
          )
        )
      ),
      # Variable mapping -------------------------------------------------------
      nav_panel(
        "Mapping",
        icon = shiny$icon("map-pin"),
        # One picker, the same arrangement as the Tree, though the MST has only
        # one channel to give a variable: node fill. Picking a variable adds a
        # layer and app/logic/mapping_engine.R decides its palette, from the
        # variable's own profile.
        tooltip(
          field_select(ns, "mst_layer_add", "Map a variable"),
          paste(
            "A node can stand for several identical isolates; fill shows",
            "every value they carry, as a pie."
          )
        ),
        shiny$uiOutput(ns("mst_layers_ui"))
      ),
      # colors ----------------------------------------------------------------
      nav_panel(
        "Colors",
        icon = shiny$icon("palette"),
        shiny$div(
          class = "viz-color-grid",
          viz_color(ns, "mst_text_color", "Text", "#000000"),
          viz_color(ns, "mst_color_node", "Nodes", "#C3C3C3"),
          # No separate node-border swatch: the outline is the branch colour, so
          # the graph's linework is one decision instead of two that had to be
          # kept in agreement by hand.
          viz_color(ns, "mst_color_edge", "Edges & node borders", "#000000"),
          viz_color(ns, "mst_edge_font_color", "Edge Font", "#000000"),
          viz_color(ns, "mst_background_color", "Background", "#ffffff"),
          input_switch(
            ns("mst_background_transparent"),
            "Transparent background",
            TRUE
          )
        )
      ),
      # Layout -----------------------------------------------------------------
      nav_panel(
        "Layout",
        icon = shiny$icon("sliders"),
        open = c("Orientation", "Legend", "Caption"),
        accordion(
          accordion_panel(
            "Orientation",
            icon = shiny$icon("compass"),
            # Signed degrees say nothing about which way the drawing turns, so
            # the slider's two ends are named instead of numbered.
            shiny$div(
              class = "mst-rotation",
              shiny$sliderInput(
                ns("mst_rotation"),
                "Rotation",
                -180,
                180,
                0,
                step = 5,
                post = "°",
                ticks = FALSE
              ),
              shiny$div(
                class = "mst-rotation-ends",
                shiny$span(shiny$icon("rotate-left"), "Anti-clockwise"),
                shiny$span("Clockwise", shiny$icon("rotate-right"))
              )
            )
          ),
          accordion_panel(
            "Legend",
            icon = shiny$icon("list"),
            input_switch(ns("mst_show_legend"), "Show legend", TRUE),
            # Which sections the legend lists; the regions and the mapping are
            # drawn whether or not they are named here.
            shiny$tags$label(class = "control-label", "Include"),
            input_switch(ns("mst_legend_clusters"), "Clusters", TRUE),
            input_switch(ns("mst_legend_layers"), "Mapped variables", TRUE),
            pickerInput(
              ns("mst_legend_ori"),
              "Position",
              c(Left = "left", Right = "right")
            )
          ),
          accordion_panel(
            "Caption",
            icon = shiny$icon("closed-captioning"),
            input_switch(
              ns("mst_show_scale_caption"),
              "Show caption",
              TRUE
            )
          ),
          # On screen the network fills its panel; a page has a shape of its own.
          print_target_panel(
            ns,
            "mst_",
            shiny$sliderInput(
              ns("mst_aspect_ratio"),
              "Aspect ratio",
              min = MST_PAGE_ASPECT_RANGE[[1]],
              max = MST_PAGE_ASPECT_RANGE[[2]],
              value = MST_PAGE_ASPECT,
              step = 0.05,
              ticks = FALSE
            ),
            shiny$uiOutput(ns("mst_page_ui"), class = "small text-muted mb-2")
          )
        )
      )
    ),
    reset_button_row(
      ns,
      paste(
        "Re-solve node and font sizes, the edge-length model and the label",
        "switches for the network currently drawn. The print target, colours,",
        "mappings and any length model, label switch or font size you set",
        "yourself are kept."
      )
    )
  )
}

#' MST Status for the Setup Sidebar
#'
#' The network's summary and any data problems, mounted by
#' app/view/visualization_plot.R at the bottom of the plot tab's left sidebar.
#' Rendered by this module's `output$mst_status_ui`.
#'
#' @param id The engine's namespaced id, the same one passed to `ui()`.
#' @return A `uiOutput`.
#' @export
setup_ui <- function(id) {
  shiny$uiOutput(shiny$NS(id, "mst_status_ui"), class = "map-geocode-status")
}

# The status lines for a drawn network: the distance matrix's problems first,
# then how the isolates came out as nodes, the mean pairwise distance and how
# many clusters the threshold finds. The cluster line counts what the threshold
# finds, not what is painted, so it stays true with the regions switched off.
mst_status <- function(fr, dist, threshold, na_handling) {
  isolates <- sum(fr$counts)
  n_clusters <- nrow(fr$cluster_table)
  shiny$tagList(
    distance_issue_lines(dist, na_handling),
    status_line(sprintf(
      "%s in %s",
      count_label(isolates, "isolate"),
      count_label(length(fr$counts), "node")
    )),
    if (!is.null(dist) && is.finite(dist$mean)) {
      status_line(sprintf("Mean pairwise distance %s alleles", format(round(dist$mean, 1))))
    },
    if (is.finite(threshold %||% NA_real_)) {
      status_line(
        if (n_clusters == 0L) {
          sprintf("No clusters at \u2264 %s alleles", format(threshold))
        } else {
          sprintf("%s at \u2264 %s alleles", count_label(n_clusters, "cluster"), format(threshold))
        }
      )
    }
  )
}

#' @export
ui <- function(id, options_ui = NULL) {
  ns <- shiny$NS(id)

  layout_sidebar(
    # `padding`, not a CSS id: layout_sidebar has no `id` formal, so an `id`
    # would be spliced onto the inner .main div — and with one engine instance
    # per plot tab that id is no longer unique anyway.
    padding = 0,
    border = FALSE,
    sidebar = sidebar(
      id = ns("controls_sidebar"),
      class = "viz-controls-sidebar",
      position = "right",
      width = 380,
      open = TRUE,
      fillable = TRUE,
      as_fill_carrier(
        shiny$div(
          id = ns("controls_wrap"),
          class = "viz-nav-wrap",
          mst_controls(ns, options_ui)
        )
      )
    ),
    shinyjs::useShinyjs(),
    # Loads waiter.js so the flower spinner used in the loading overlay is styled.
    waiter::useWaiter(),
    card(
      full_screen = TRUE,
      class = "plot-card",
      # Reports its size (see canvas_px() in the server). Shiny makes an
      # output `display: contents`, which has no box: its size would stay at the
      # first one reported, whatever the sidebars did since.
      card_body(shiny$uiOutput(
        ns("plot_area"),
        class = "shiny-report-size",
        style = "display: flex;",
        fill = TRUE
      ))
    )
  )
}

#' @export
server <- function(
  id,
  db_path = shiny$reactive(NULL),
  db_rev = db_events$new_bus(),
  viz_metadata = shiny$reactive(NULL),
  # Per-column profile of the metadata: declared type, distinct-value count,
  # coverage and group, built once by the coordinator
  # (app/logic/field_profile.R). Field pickers read it so every engine
  # describes a variable the same way.
  field_profiles = shiny$reactive(NULL),
  selected_isolates = shiny$reactive(NULL),
  na_handling = shiny$reactive("ignore_na"),
  generate = shiny$reactive(0L),
  plot_type = shiny$reactive("MST"),
  # Staged peer typing results (Database > Import) folded into the distance
  # matrix; NULL means local isolates only.
  imported_sets = shiny$reactive(NULL),
  # The session's distance matrix cache (app/logic/dist_cache.R), shared with
  # every other distance tab.
  dist_cache = new_dist_cache(db_rev)
) {
  shiny$moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Mirrors of the fitted controls, and the only thing the render reads for
    # them — never input$mst_node_size and friends directly.
    #
    # updateSliderInput does not set an input; it sends a message to the browser,
    # which applies it and echoes the new value back as an input change a flush
    # later. A widget built from the inputs is therefore built once with the
    # stale values and again with the fitted ones — once more per control, since
    # each echoes separately. Writing the fit into these mirrors *before* the
    # graph is published makes the first build the correct one; the echo that
    # follows then assigns a mirror the value it already holds, which shiny does
    # not treat as a change. No delays and no ordering assumptions, so there is
    # nothing to race.
    fitted <- do.call(
      shiny$reactiveValues,
      c(
        FITTED_DEFAULTS,
        list(
          mst_node_label = "isolate",
          mst_cluster_threshold = THRESHOLD_PLACEHOLDER,
          mst_aspect_ratio = MST_PAGE_ASPECT
        )
      )
    )

    # all.equal, not identical: the browser can echo 0.6 back as 0.6000000000001
    # and a bit-exact test would read that as a fresh user edit.
    set_fitted <- function(id, value) {
      if (!isTRUE(all.equal(shiny$isolate(fitted[[id]]), value))) {
        fitted[[id]] <- value
      }
    }

    # A user drag lands in the same mirror the fit writes to, so the two are
    # indistinguishable downstream and whichever happened last simply wins.
    # Only the reader's own value differs from the mirror when it arrives, which
    # is what pins it (PINNABLE_IDS).
    pinned <- shiny$reactiveVal(character(0))
    lapply(MIRRORED_IDS, function(id) {
      shiny$observeEvent(input[[id]], {
        value <- input[[id]]
        if (id %in% PINNABLE_IDS && !isTRUE(all.equal(fitted[[id]], value))) {
          pinned(union(pinned(), id))
        }
        set_fitted(id, value)
      })
    })

    # The printed page the network is drawn for, if any. Going on it, off it or
    # to another page is a re-fit.
    print_mirror <- mirror_print_target(input, "mst_")
    print_mirror$on_change(function(target) {
      refit_layout(mst_obj())
      reframe_view()
    })

    # The printed page's width and shape, or NULL for the screen.
    page <- shiny$reactive(mst_page(print_mirror$target(), fitted$mst_aspect_ratio))

    output$mst_page_ui <- shiny$renderUI({
      p <- shiny$req(page())
      sprintf(
        "Prints at %.0f \u00d7 %.0f mm%s",
        p$width_in * 25.4,
        p$width_in * p$aspect * 25.4,
        if (p$capped) ", the tallest a page allows." else "."
      )
    })

    # Whether a plot has been generated for this engine. Retained across
    # plot-type switches (only session reset clears it).
    generated <- shiny$reactiveVal(FALSE)

    # The mapping layers, in draw order. Written only by explicit user action
    # (add, delete, edit) and by a restore, which is why — unlike the fitted
    # controls — they need no mirror: there is no server-sent value for the
    # browser to echo back a flush later.
    mst_layers <- shiny$reactiveVal(list())
    mst_layer_seq <- shiny$reactiveVal(0L)

    # The cluster assignment as a profile row, so it is offered and mapped like
    # any database column even though no database has it. Written as a blanked
    # copy of a real row rather than built from scratch, so it keeps whatever
    # columns field_profiles() happens to produce.
    .cluster_profile <- function(prof, threshold, stored = NULL) {
      row <- prof[1, , drop = FALSE]
      row[] <- lapply(row, function(x) x[NA_integer_])
      row$field <- MST_CLUSTER_FIELD
      # Named for what it is. The stored clusters are a variable of their own
      # ("Cluster <= 10", group "Clustering"), computed over the whole database
      # and carrying a label that survives a recompute; this one follows the
      # slider over whatever the plot is showing. Two different answers must
      # not wear one name in the same picker.
      row$label <- if (is.null(stored)) {
        "Cluster (this plot)"
      } else {
        sprintf("Cluster \u2264 %s (saved)", threshold %||% "?")
      }
      row$group <- "Clustering"
      row$subgroup <- ""
      row$role <- ""
      row$type <- "category"
      row$type_label <- "Category"
      # Its own sub-text: how many clusters there turn out to be is not known
      # until the frames are built, so the usual "N values" would be a guess.
      row$description <- if (is.null(stored)) {
        sprintf(
          paste(
            "At \u2264 %s alleles \u00b7 unclustered nodes in grey \u00b7",
            "numbered by size, not stored"
          ),
          threshold %||% "?"
        )
      } else {
        sprintf(
          paste(
            "The saved definition's own labels, read from %s \u00b7 nodes it",
            "did not cluster, and those its gate left out, in grey"
          ),
          stored
        )
      }
      # The only thing this number decides is a qualitative palette rather than
      # a gradient, and two is the floor: a cluster and everything outside it.
      row$levels <- 2L
      row$coverage <- 1
      row$n <- nrow(prof)
      row$numeric <- FALSE
      row$continuous <- FALSE
      row$groupable <- TRUE
      row$shapeable <- FALSE
      row$heatmapable <- FALSE
      row$rank <- 0
      row
    }

    # Every column's profile, for the variable pickers and the mapping engine.
    profiles <- shiny$reactive({
      meta <- viz_metadata()
      if (is.null(meta) || !length(names(meta))) {
        return(NULL)
      }
      prof <- field_profiles() %||% field_profiles_of(meta)
      if (is.null(prof) || !nrow(prof)) {
        return(prof)
      }
      # First, not last: it is the one variable in this picker that describes
      # the drawing rather than the isolates, and the reason to reach for it —
      # "which nodes did the threshold leave out?" — is a question about the
      # plot in front of you.
      prof$description <- NA_character_
      rbind(
        .cluster_profile(
          prof,
          fitted$mst_cluster_threshold,
          stored = stored_column()
        ),
        prof
      )
    })

    # A profile frame fit to label the node label source itself picker.
    #
    # `field_profiles()` marks a column `groupable` only while it partitions
    # isolates into more than one bucket, which `isolate` never does — every
    # row is its own value. That is the right rule for a *mapping* (fill has
    # nothing to show for a variable that cannot group), and the wrong one
    # for a *label*: any column can caption a node, grouping or not, and
    # Isolate is the one column that has to stay pickable. update_field_select()
    # disables whatever `!groupable` names, so a copy with every row forced
    # groupable is what keeps the label picker from greying out its own
    # default.
    label_profile <- function() {
      prof <- profiles()
      if (is.null(prof) || !nrow(prof)) {
        return(NULL)
      }
      prof$groupable <- TRUE
      # The cluster assignment is a mapping, not a caption: it exists only while
      # the frames are being built, so a node label asking for it would find no
      # column and silently fall back to the isolate name.
      prof[prof$field != MST_CLUSTER_FIELD, , drop = FALSE]
    }

    # mst_node_label's and mst_layer_add's *choices* are swapped out for the
    # loaded database's actual metadata columns — the UI-declared choices are
    # placeholders shown before any data is loaded. This is why neither is in
    # the reset catalogue: a catalogue restores a control by value alone, and a
    # value is no use to a picker whose choices no longer contain it.
    # force_default = TRUE (Reset settings) always jumps to Isolate;
    # force_default = FALSE (Generate, a fresh database) keeps a still-valid
    # selection, so re-Generating does not clobber a deliberate choice.
    populate_metadata_selects <- function(force_default = FALSE) {
      prof <- profiles()
      label_prof <- label_profile()
      if (is.null(prof) || !nrow(prof)) {
        return(invisible(NULL))
      }

      label_choice <- if (
        !force_default && isTRUE(input$mst_node_label %in% prof$field)
      ) {
        input$mst_node_label
      } else {
        "isolate"
      }
      update_field_select(
        session,
        "mst_node_label",
        label_prof,
        selected = label_choice
      )
      set_fitted("mst_node_label", label_choice)

      # `isolate` names every node uniquely; it cannot group them, so it is
      # left out of the *mapping* picker specifically.
      mappable <- prof[prof$field != "isolate", , drop = FALSE]
      if (nrow(mappable)) {
        update_field_select(session, "mst_layer_add", mappable)
      }
    }

    # Fill the pickers as soon as a database is loaded rather than waiting for a
    # Generate: until then every variable picker lists the placeholder names
    # viz_helpers declares them with — "Isolation Date", "Host", "Country" —
    # which are not columns of any real database.
    shiny$observeEvent(
      profiles(),
      populate_metadata_selects(force_default = FALSE),
      ignoreNULL = TRUE
    )

    # --- Cluster threshold from the scheme ---------------------------------

    # The distance this database opens on, and who chose it. Two sources, and
    # the tooltip has to tell them apart: a figure cgMLST.org published with
    # the scheme and a definition this laboratory pinned as its default are
    # not the same kind of fact, and attributing the second to the provider
    # would be worse than attributing it to nobody.
    scheme_threshold <- shiny$reactive({
      db_events$depend(db_rev, "schema", "clusters")
      path <- db_path()
      if (is.null(path) || !nzchar(path) || !file.exists(path)) {
        return(NULL)
      }
      overview <- tryCatch(
        load_db_scheme_overview(path),
        error = or_log("Reading the cgMLST scheme")
      )
      if (is.null(overview) || !nrow(overview)) {
        return(NULL)
      }
      value <- scheme_cluster_distance(overview, fallback = NA_integer_)
      if (is.na(value)) {
        return(NULL)
      }
      list(value = value, source = cluster_distance_source(overview))
    })

    # Default the threshold to the scheme's own number, and say where it came
    # from — a threshold of 12 the user did not choose has to be attributable,
    # or it reads as an arbitrary default.
    apply_scheme_threshold <- function(force_default = FALSE) {
      default <- scheme_threshold()
      value <- default$value
      update_tooltip(
        "mst_threshold_tip",
        if (is.null(default)) {
          paste(
            "cgMLST.org publishes no cluster distance for this scheme;",
            THRESHOLD_PLACEHOLDER,
            "is a placeholder. Set the distance your cluster definition uses."
          )
        } else if (identical(default$source, "local")) {
          sprintf(
            paste(
              "%d is this database's default distance, set in",
              "Database > cgMLST Clusters."
            ),
            value
          )
        } else {
          sprintf(
            "%d is the cluster distance cgMLST.org publishes for this scheme.",
            value
          )
        },
        session = session
      )
      if (is.null(default)) {
        return(invisible(NULL))
      }
      # Only while the user has not moved it: an explicit threshold is the whole
      # point of the control.
      untouched <- force_default ||
        isTRUE(all.equal(
          shiny$isolate(fitted$mst_cluster_threshold),
          THRESHOLD_PLACEHOLDER
        ))
      if (untouched) {
        shiny$updateNumericInput(
          session,
          "mst_cluster_threshold",
          value = value
        )
        set_fitted("mst_cluster_threshold", value)
      }
      # Open on the definition saved at that distance, with the missing-value
      # policy it was saved under, so the plot carries its names from the
      # start. Never over a choice, or a plot already drawn.
      if (
        force_default ||
          (!definition_settled &&
            !isTRUE(shiny$isolate(generated())) &&
            isTRUE(all.equal(
              shiny$isolate(fitted$mst_cluster_threshold),
              value
            )))
      ) {
        show_definition(shiny$isolate(saved_definition(value)))
      }
      invisible(NULL)
    }

    # The definition saved at a distance, as its row, or NULL.
    saved_definition <- function(threshold) {
      runs <- definitions()
      hit <- which(runs$threshold == suppressWarnings(as.integer(threshold)))
      if (length(hit)) runs[hit[[1]], , drop = FALSE]
    }

    # Show a saved definition, asking for its missing-value policy when another
    # is in force; NULL is "This plot".
    show_definition <- function(row) {
      chosen(if (!is.null(row)) as.character(row$threshold[[1]]))
      policy <- row$na_policy[[1]]
      wanted_policy(
        if (!identical(policy, shiny$isolate(na_handling()))) policy
      )
    }

    # TRUE once the user or a restored plot has decided the definition.
    definition_settled <- FALSE

    shiny$observeEvent(
      scheme_threshold(),
      apply_scheme_threshold(),
      ignoreNULL = FALSE
    )

    # --- Saved cluster definitions -----------------------------------------

    # The definitions stored in this database (app/logic/clusters.R). The MST
    # keeps its own live clustering - that is what the slider is for - but it
    # should be able to show the one that was named, and say when it is.
    definitions <- shiny$reactive({
      path <- db_path()
      if (is.null(path) || !nzchar(path) || !file.exists(path)) {
        return(cluster_runs(NULL))
      }
      db_events$depend(db_rev, "clusters")
      tryCatch(cluster_runs(path), error = function(e) cluster_runs(NULL))
    })

    # Which saved definition is being shown, as a character threshold, or NULL
    # for "This plot". Held rather than derived: deriving it from the controls
    # and then writing the controls from it - which is what this did - is a
    # loop, and the client's echo of a programmatic selection arrives as an
    # ordinary pick.
    chosen <- shiny$reactiveVal(NULL)

    # Exactly what was last pushed to the widget, so the echo can be told from
    # a pick.
    shown <- shiny$reactiveVal(NULL)

    # Whether the widget is in the page yet. This server is built in the same
    # flush that nav_insert's the tab, and the client applies input messages
    # before it inserts the tab - so the fill carrying the saved definitions
    # is addressed to a control that does not exist and is dropped, leaving
    # the picker on the one static choice it was built with. Shiny reports an
    # input only once its binding is live, so the first report is the one
    # signal that cannot be early; `want` carries it, which makes the fill
    # repeat exactly once, when it can land. visualization_plot.R meets the
    # same ordering with a 150ms delay; this does not have to guess.
    mounted <- shiny$reactiveVal(FALSE)
    shiny$observeEvent(input$mst_definition, mounted(TRUE), once = TRUE)

    # The policy the shown definition needs, from asking for it until it is in
    # force. The parent owns that control (visualization_plot.R) and applies
    # it, which takes a round trip through the browser; the control sits in the
    # same panel as the picker, so it can only be asked for once that is there.
    wanted_policy <- shiny$reactiveVal(NULL)
    request_na_handling <- shiny$reactive(if (mounted()) wanted_policy())

    # A policy nobody here asked for is the user's own choice, which a default
    # definition must not take back.
    policy_seen <- NULL
    shiny$observe({
      now <- na_handling()
      if (identical(now, wanted_policy())) {
        wanted_policy(NULL)
      } else if (!is.null(policy_seen) && !identical(now, policy_seen)) {
        definition_settled <<- TRUE
      }
      policy_seen <<- now
    })

    # The column a saved definition wrote, which is where its clusters are
    # read from. NULL whenever the plot is on its own clustering, or when the
    # definition that was picked has since been deleted.
    stored_column <- shiny$reactive({
      pick <- chosen()
      if (is.null(pick)) {
        return(NULL)
      }
      runs <- definitions()
      if (!nrow(runs) || !pick %in% as.character(runs$threshold)) {
        return(NULL)
      }
      cluster_column(as.integer(pick))
    })

    shiny$observe({
      runs <- definitions()
      choices <- c("This plot" = CUSTOM_DEFINITION)
      if (nrow(runs)) {
        saved <- as.character(runs$threshold)
        names(saved) <- sprintf(
          "\u2264 %d alleles \u00b7 %d cluster(s)",
          runs$threshold,
          runs$clusters
        )
        choices <- c(choices, saved)
      }
      want <- list(
        mounted = mounted(),
        choices = choices,
        selected = chosen() %||% CUSTOM_DEFINITION
      )
      if (identical(want, shiny$isolate(shown()))) {
        return()
      }
      shown(want)
      updateVirtualSelect(
        "mst_definition",
        session = session,
        choices = want$choices,
        selected = want$selected
      )
    })

    definition_reported <- FALSE
    shiny$observeEvent(input$mst_definition, {
      picked <- input$mst_definition
      shiny$req(length(picked) == 1L, nzchar(picked))
      # The control's first report is the static choice it was built with, not
      # a pick, and must not undo the definition the plot opened on.
      first <- !definition_reported
      definition_reported <<- TRUE
      if (first && identical(picked, CUSTOM_DEFINITION)) {
        return()
      }
      if (identical(picked, shiny$isolate(shown())$selected)) {
        return()
      }
      # The widget already shows what it reports, so a report is never answered
      # with an update. With two updates in transit, the late echo of the first
      # is indistinguishable from a pick; answering it sent another update,
      # whose echo was late in turn, and the picker flipped without end.
      shown(utils::modifyList(shiny$isolate(shown()), list(selected = picked)))
      definition_settled <<- TRUE
      if (identical(picked, CUSTOM_DEFINITION)) {
        chosen(NULL)
        return()
      }
      runs <- definitions()
      row <- runs[as.character(runs$threshold) == picked, , drop = FALSE]
      shiny$req(nrow(row) == 1L)
      show_definition(row)
      # The distance and the policy are set to the definition's own, even
      # though its clusters are now read rather than recomputed: the number on
      # screen has to be the number the definition used, and the policy
      # decides the distances the tree itself is built from.
      shiny$updateNumericInput(
        session,
        "mst_cluster_threshold",
        value = row$threshold[[1]]
      )
      set_fitted("mst_cluster_threshold", row$threshold[[1]])
    })

    # Moving either control leaves the definition: the clusters shown would no
    # longer be the ones those controls describe. One direction only - this
    # can clear the selection, never make one - so there is no way back into
    # the loop the picker used to be in.
    shiny$observe({
      pick <- chosen()
      shiny$req(!is.null(pick))
      runs <- shiny$isolate(definitions())
      row <- runs[as.character(runs$threshold) == pick, , drop = FALSE]
      still <- nrow(row) == 1L &&
        isTRUE(all.equal(fitted$mst_cluster_threshold, row$threshold[[1]])) &&
        # In force, or asked for and on its way.
        row$na_policy[[1]] %in% c(na_handling(), wanted_policy())
      if (!still) {
        chosen(NULL)
      }
    })

    # While a definition is shown the distance is a fact about it, not a
    # control: its clusters come from the column it wrote, so typing another
    # number here would change nothing about them. Picking "This plot" gives
    # the slider back.
    shiny$observe({
      # Again once the control is in the page: a plot can open on a definition.
      mounted()
      shinyjs::toggleState(
        id = "mst_cluster_threshold",
        condition = is.null(chosen())
      )
    })

    # --- Node size: one slider, one or two handles -------------------------

    output$mst_node_size_ui <- shiny$renderUI({
      scaled <- isTRUE(input$mst_scale_nodes)
      value <- shiny$isolate(fitted$mst_node_size)
      shiny$sliderInput(
        ns("mst_node_size"),
        if (scaled) "Size (smallest – largest)" else "Size",
        1,
        60,
        value = if (scaled) {
          if (length(value) >= 2L) {
            value
          } else {
            c(MST_FIT_DEFAULTS$node_size_min, value[[1]])
          }
        } else {
          value[[length(value)]]
        },
        ticks = FALSE
      )
    })

    # The cap only matters under "Proportional": "Equal length" has no distance
    # in the branch to shorten, and "Logarithmic" already compresses the range
    # so the cap would not fire (see mst_plot$mst_length_mode). Disabled rather
    # than hidden, so the tooltip on its wrapper can say why. The cap multiplier
    # is the same question one level down: it means nothing while the cap
    # itself is off, whether that is because of the length mode or because the
    # user switched it off directly.
    apply_capping_state <- function() {
      capping <- identical(fitted$mst_length_mode, "real")
      shinyjs::toggleState(id = "mst_shorten_long", condition = capping)
      shinyjs::toggleClass(
        id = "mst_shorten_wrap",
        class = "is-disabled",
        condition = !capping
      )
      capping <- capping && isTRUE(input$mst_shorten_long)
      shinyjs::toggleState(id = "mst_cap_mult", condition = capping)
      shinyjs::toggleClass(
        id = "mst_cap_mult_wrap",
        class = "is-disabled",
        condition = !capping
      )
    }
    shiny$observe(apply_capping_state())
    # The observer's very first run fires before this tab's freshly-inserted
    # markup has reached the browser, so the toggleState message it sends has
    # nothing to attach to and is silently dropped — same race as
    # populate_metadata_selects() below. One isolated, deferred re-application
    # after mount is enough; every later change is a live reactive update with
    # the DOM already in place.
    shinyjs::delay(400, shiny$isolate(apply_capping_state()))

    # Grey out the cluster colour scale while clusters are outlined: every
    # boundary is drawn in the edge colour, so the scale has nothing to colour.
    apply_cluster_style_state <- function() {
      shinyjs::toggleClass(
        id = "mst_cluster_scale_wrap",
        class = "is-disabled",
        condition = identical(input$mst_cluster_style, "outline")
      )
    }
    shiny$observe(apply_cluster_style_state())
    # Same mount race as apply_capping_state() above.
    shinyjs::delay(400, shiny$isolate(apply_cluster_style_state()))

    # Grey out the node colour swatch while a mapping layer owns the fill: a
    # fixed colour loses to the per-node one, so the swatch is genuinely dead.
    shiny$observe({
      owned <- any(vapply(
        mst_layers(),
        function(l) identical(l$aesthetic, "node_fill"),
        logical(1)
      ))
      shinyjs::toggleClass(
        id = "mst_color_node_row",
        class = "is-disabled",
        condition = owned
      )
    })

    # --- Reset --------------------------------------------------------------

    # Reset settings: restore every control in this engine's own sidebar to its
    # coded default, and drop the state that is not a control at all -- the
    # mapping layers.
    #
    # The catalogue (MST_CONTROLS / MST_CONTROL_DEFAULTS above) is what makes
    # that complete. This used to be shinyjs::reset() plus a hand-written patch
    # list, which returned the sliders and switches and silently left both
    # pickerInputs -- "Length" and the legend's "Position" -- exactly as the
    # reader had set them. See the reference at the top of viz_helpers.R for
    # which widget families that helper cannot reach and why.
    #
    # Order matters at the end: the two data-fitted answers (the label source
    # and the scheme's own cluster threshold) are applied after the catalogue,
    # so the fit wins over the coded placeholder, and the layout fit runs last
    # for the same reason -- for the fitted controls the default *is* the fit,
    # and returning a two-hundred-node network to the sizes meant for a dozen
    # would hand back a picture no setting in the panel had produced.
    reset_mst_settings <- function() {
      mst_layers(list())
      mst_layer_seq(0L)

      apply_controls(session, MST_CONTROL_DEFAULTS, MST_CONTROLS)
      for (id in MIRRORED_IDS) {
        value <- MST_CONTROL_DEFAULTS[[id]]
        if (!is.null(value)) {
          set_fitted(id, value)
        }
      }
      print_mirror$set(MST_CONTROL_DEFAULTS)

      populate_metadata_selects(force_default = TRUE)
      apply_scheme_threshold(force_default = TRUE)
      refit_layout(mst_obj(), keep = FALSE)
    }

    on_confirmed_reset(
      input,
      session,
      reset_mst_settings,
      "Mapped variables are removed with the rest of the settings."
    )

    # Auto-fit: re-solve the layout for the network on screen -- the same solve
    # Generate runs, on demand.
    #
    # It exists because every fitted control is also the reader's to set, and a
    # hand-set one goes stale as soon as anything else about the graph moves: a
    # spread that suited fifty nodes crowds two hundred, and a font size chosen
    # for short labels is unreadable once the source is a long metadata field.
    # Only the geometry -- colours, mappings and the clustering settings are
    # deliberate choices and are not the fit's to overrule, and neither is a
    # control of PINNABLE_IDS the reader has set.
    shiny$observeEvent(input$auto_fit, {
      graph <- mst_obj()
      if (is.null(graph)) {
        shiny$showNotification(
          "Generate a network first \u2014 there is nothing to fit yet.",
          type = "warning"
        )
        return()
      }
      refit_layout(graph)
      reframe_view()
      shiny$showNotification(
        sprintf("Sizes and spacing fitted to %d nodes.", vcount(graph)),
        type = "message",
        duration = 2
      )
    })

    # Frame the drawing on the canvas again. A fit that changes no value
    # rebuilds nothing, and a reader who panned or zoomed would otherwise keep
    # their own view after asking for the fitted one.
    reframe_view <- function() {
      shinyjs::runjs(paste0(
        "(function(){var el=document.getElementById('",
        ns("mst_plot"),
        "');var r=el&&el.htmlwidget_data_init_result;",
        "if(r&&r.network){r.network.__ptFitted=false;r.network.redraw();}})();"
      ))
    }

    # --- Variable mapping layers -------------------------------------------

    next_layer_id <- function() {
      n <- mst_layer_seq() + 1L
      mst_layer_seq(n)
      paste0("L", n)
    }

    shiny$observeEvent(input$mst_layer_add, {
      field <- input$mst_layer_add
      shiny$req(nzchar(field %||% ""))
      # Clear the picker straight away so the same variable can be re-picked
      # after a delete, and so the selection cannot re-fire on a later flush.
      updateVirtualSelect(
        inputId = "mst_layer_add",
        session = session,
        selected = character(0)
      )

      layers <- mst_layers()
      if (
        any(vapply(layers, function(l) identical(l$field, field), logical(1)))
      ) {
        return()
      }
      # One variable at a time: a new pick replaces the current mapping. The
      # old one is only dropped here, locally, so a pick that cannot be mapped
      # leaves it in place.
      if (length(layers) >= max_layers(MEDIUM)) {
        layers <- list()
      }
      prof <- profile_for(profiles(), field)
      layer <- assign_mapping_layer(
        prof,
        layers,
        next_layer_id(),
        MEDIUM,
        viz_metadata()[[field]]
      )
      if (is.null(layer)) {
        shiny$showNotification(
          aesthetic_block_reason(prof, NULL, MEDIUM) %||%
            "That variable cannot be mapped.",
          type = "warning"
        )
        return()
      }
      mst_layers(c(layers, list(layer)))
    })

    # One delegated handler per action rather than one observer per row: an
    # observeEvent created inside renderUI is re-registered on every render, so
    # the ids push their own value into a single input instead.
    shiny$observeEvent(input$mst_layer_delete, {
      keep <- Filter(
        function(l) !identical(l$id, input$mst_layer_delete),
        mst_layers()
      )
      mst_layers(rebalance_layers(keep, profiles(), MEDIUM, viz_metadata()))
    })

    output$mst_layers_ui <- shiny$renderUI({
      layer_cards(
        ns,
        mst_layers(),
        MEDIUM,
        "mst_layer_edit",
        "mst_layer_delete"
      )
    })

    editing <- shiny$reactiveVal(NULL)

    shiny$observeEvent(input$mst_layer_edit, {
      layers <- mst_layers()
      hit <- Filter(function(l) identical(l$id, input$mst_layer_edit), layers)
      shiny$req(length(hit))
      l <- hit[[1]]
      prof <- profile_for(profiles(), l$field)
      shiny$req(!is.null(prof))
      editing(l$id)

      values <- viz_metadata()[[l$field]]
      # The palette has to suit the variable as the chosen granularity leaves
      # it: binned to months it is a category, not a continuum.
      binned <- granularity_profile(prof, values, l$granularity)
      # Parsed, not raw: an ungrouped date reaches the scale as a continuum,
      # and out of SQLite it is a character column that no test for one can
      # recognise. Left raw, the palette offer came back with Qualitative on it.
      shown <- if (is_date_profile(prof)) {
        bin_date_values(values, l$granularity)
      } else {
        values
      }
      cats <- scale_categories_for(
        if (isTRUE(binned$continuous)) shown else as.character(shown),
        suitable_scale_categories(
          if (isTRUE(binned$continuous)) "Numeric" else "Factor",
          shown
        )
      )

      # No "Show as" picker: node fill is the medium's only channel, so what
      # is left to decide is the palette and, for a date, its grouping.
      shiny$showModal(shiny$modalDialog(
        title = paste("Mapping:", l$title),
        size = "m",
        easyClose = TRUE,
        if (is_date_profile(prof)) {
          granularity_select(
            ns,
            "mst_layer_granularity",
            l$granularity,
            values = values
          )
        },
        layer_color_controls(
          ns,
          "mst_layer",
          l,
          layers,
          viz_metadata(),
          categories = cats,
          drawn = tree_level_colors(levels(mapped_values(shown)), l$palette),
          reserved = MISSING_LABEL
        ),
        footer = shiny$tagList(
          shiny$modalButton("Cancel"),
          shiny$actionButton(ns("mst_layer_apply"), "Apply")
        )
      ))
    })

    shiny$observeEvent(input$mst_layer_apply, {
      id <- editing()
      shiny$req(!is.null(id))
      layers <- lapply(mst_layers(), function(l) {
        if (!identical(l$id, id)) {
          return(l)
        }
        l <- read_layer_colors(input, "mst_layer", l, viz_metadata())
        l <- set_layer_granularity(
          l,
          input$mst_layer_granularity,
          viz_metadata()[[l$field]]
        )
        # Pinned: rebalance_layers() rebuilds automatic layers from scratch and
        # would discard the palette just chosen.
        l$auto <- FALSE
        l
      })
      mst_layers(rebalance_layers(layers, profiles(), MEDIUM, viz_metadata()))
      editing(NULL)
      shiny$removeModal()
    })

    # --- The graph ---------------------------------------------------------

    # The computed MST. Held in a reactiveVal (not an eventReactive) so a
    # Generate for the *other* engine — which also ticks the shared `generate()`
    # — leaves this engine's last result untouched. It is (re)computed only by
    # the guarded Generate observer below when MST is the active engine.
    mst_obj <- shiny$reactiveVal(NULL)

    # What the last Generate's distance matrix looked like (see
    # phylo$distance_summary()), for output$mst_status_ui.
    distance_status <- shiny$reactiveVal(NULL)

    # Fit the controls the data can decide: the length transform (a scheme whose
    # distances span three orders of magnitude cannot be drawn proportionally),
    # the node and font sizes (which follow from the shortest edge), and whether
    # labels can be drawn at all.
    # How long the labels will be, for the half of the fit that is about whether
    # they fit at all. The label source is a metadata column; `isolate` is the
    # node's own newline-joined membership list, whose longest *line* is what
    # matters rather than its total length.
    label_chars <- function(graph) {
      field <- shiny$isolate(fitted$mst_node_label)
      meta <- shiny$isolate(viz_metadata())
      vals <- if (
        !identical(field, "isolate") &&
          !is.null(meta) &&
          isTRUE(field %in% names(meta))
      ) {
        meta[[field]]
      } else {
        unlist(strsplit(V(graph)$name, "\n", fixed = TRUE))
      }
      suppressWarnings(max(nchar(as.character(vals)), 1L))
    }

    # Set by a restore and spent by the next Generate (see the tree's).
    keep_layout <- FALSE

    # Solve every geometry control against the drawing the graph makes on this
    # canvas (mst_plot$mst_fit_drawing) and push the answers into the mirrors
    # and the sidebar. `keep` leaves what the reader has pinned; Generate and a
    # reset start over instead.
    refit_layout <- function(graph, keep = TRUE) {
      if (is.null(graph)) {
        return(invisible(NULL))
      }
      if (!keep) {
        pinned(character(0))
      }
      held <- shiny$isolate(pinned())
      fit <- mst_fit_drawing(
        graph,
        shiny$isolate(viz_metadata()),
        shiny$isolate(opts_source()),
        label_chars = label_chars(graph),
        mode = if ("mst_length_mode" %in% held) shiny$isolate(fitted$mst_length_mode)
      )

      for (id in setdiff(names(FITTED_FIELDS), held)) {
        value <- fit[[FITTED_FIELDS[[id]]]]
        if (identical(id, "mst_node_size")) {
          # One slider, one or two handles: the fitted value has to match the
          # shape the slider currently has (see output$mst_node_size_ui).
          value <- if (isTRUE(shiny$isolate(input$mst_scale_nodes))) {
            c(fit$node_size_min, fit$node_size_max)
          } else {
            fit$node_size
          }
        }
        set_fitted(id, value)
        if (id %in% c("mst_show_label", "mst_show_edge_label")) {
          bslib::update_switch(id, value = isTRUE(value), session = session)
        } else if (identical(id, "mst_length_mode")) {
          updatePickerInput(session, id, selected = value)
        } else {
          shiny$updateSliderInput(session, id, value = value)
        }
      }
      invisible(fit)
    }

    # There is deliberately no refit when the label source changes any more. It
    # used to exist because the source decides whether the labels fit —
    # label_chars() above still reflects a source change correctly — but a
    # refit also touched "Show node labels" every time, and a fit that
    # concluded the *new* source's labels were illegible switched the user's
    # own choice back off without being asked. The fit now runs on Generate
    # alone; changing the source after that changes what the labels say, never
    # whether they are shown.

    # Fires on Generate, and on the computation options that now live in this
    # engine's own sidebar rather than the tab's left one — those are on the live
    # side of the split. The isolate selection is not among them: the tab only
    # publishes it once Generate has applied it (see applied_selection in
    # visualization_plot.R). See visualization_tree.R for the same shape.
    shiny$observeEvent(
      list(generate(), na_handling(), imported_sets()),
      {
        if (!identical(plot_type(), "MST")) {
          return()
        }
        if (!isTRUE(generated()) && !isTRUE((generate() %||% 0L) > 0L)) {
          return()
        }
        keep <- keep_layout
        keep_layout <<- FALSE

        populate_metadata_selects()

        distance_status(NULL)
        graph <- tryCatch(
          {
            dist_mat <- dist_cache$get(
              db_path(),
              na_handling(),
              selected_isolates(),
              imported_sets()
            )
            distance_status(distance_summary(dist_mat, selected_isolates()))
            mst_from_distance(dist_mat)
          },
          error = function(e) {
            shiny$showNotification(
              paste("MST computation failed:", conditionMessage(e)),
              type = "error"
            )
            NULL
          }
        )
        if (is.null(graph)) {
          shiny$showNotification(
            "An MST needs at least 2 isolates.",
            type = "warning"
          )
          # No network will render, so the draw that normally ends the loading
          # overlay and the UI hold never comes — end both now.
          end_plot_loading()
        } else if (!keep) {
          # Not for the Generate redrawing a reopened plot: its restored
          # sizes and spacing are the plot, and a fit would overwrite them.
          refit_layout(graph, keep = FALSE)
        }
        mst_obj(graph)

        generated(TRUE)
      }
    )

    # --- Options, frames, widget -------------------------------------------

    # The canvas the legend is arranged against.
    #
    # isolate(), and it has to be explicit: session$clientData is a
    # reactiveValues, so merely reading it inside a reactive takes a dependency
    # on it. Without this every browser report of a new size — the first layout
    # pass, a font finishing loading, a scrollbar appearing, a window drag —
    # invalidates opts_source(), which rebuilds every frame and pushes it into the
    # network again. The comment here used to claim there was no dependency;
    # there was, and it is a large part of what put three "Rendering mst_plot"
    # lines in the log for a single Generate.
    #
    # `live` is for a print target alone, where the canvas is the page: a point
    # on paper is so many of its pixels, and that changes with its width. The
    # settle barrier below answers each new size with one redraw.
    #
    # The size is the stage's, not the network's own: the page of a print target
    # is worked out from it as the stylesheet does (.mst-stage.is-page), where
    # the network's report would trail every change of shape.
    canvas_px <- function(live = FALSE) {
      (if (live) identity else shiny$isolate)({
        w <- session$clientData[[paste0("output_", ns("plot_area"), "_width")]]
        h <- session$clientData[[paste0("output_", ns("plot_area"), "_height")]]
        # Before the first layout pass: a typical panel shape.
        c(
          if (is.null(w) || w < 200) 1200 else w,
          if (is.null(h) || h < 200) 675 else h
        )
      })
    }
    page_px <- function(p) {
      stage <- canvas_px(live = TRUE)
      w <- min(stage[[1]], stage[[2]] / p$aspect)
      c(w, w * p$aspect)
    }

    # Resolved control values as the controls hold them now. The fit reads these;
    # everything drawn reads them through the settle barrier below (`mst_opts`).
    # Fitted controls are read from `fitted`, never from `input`.
    opts_source <- shiny$reactive(
      list(
        # Labels.
        show_label = isTRUE(fitted$mst_show_label),
        field = fitted$mst_node_label,
        label_lines = MST_FIT_DEFAULTS$label_lines,
        show_edge_label = isTRUE(fitted$mst_show_edge_label),
        node_font_size = fitted$mst_node_label_fontsize,
        edge_font_size = fitted$mst_edge_font_size,
        # Colours. The node outline is the edge colour, and the node label the
        # text colour; neither is a control of its own any more.
        node_font_color = input$mst_text_color,
        node_color = input$mst_color_node,
        edge_color = input$mst_color_edge,
        edge_font_color = input$mst_edge_font_color,
        background = input$mst_background_color,
        transparent = input$mst_background_transparent,
        # Sizing.
        scale_nodes = input$mst_scale_nodes,
        node_size = fitted$mst_node_size,
        shadow = input$mst_shadow,
        length_mode = fitted$mst_length_mode,
        spread = fitted$mst_edge_length_scale,
        shorten_long = input$mst_shorten_long,
        cap_mult = input$mst_cap_mult,
        rotation = fitted$mst_rotation,
        collapse_threshold = input$mst_collapse_threshold,
        # Mapping.
        layers = mst_layers(),
        # Clustering.
        show_clusters = input$mst_show_clusters,
        cluster_style = input$mst_cluster_style,
        cluster_threshold = fitted$mst_cluster_threshold,
        # Set only while a saved definition is picked, and then the clusters
        # are that definition's own, read from the column it wrote rather
        # than recomputed here. The tree spans every isolate; the definition
        # clustered only those at or above its completeness gate, so a
        # recomputation over this tree would not be the same partition and
        # the plot would disagree with the database variable of the same
        # name. See mst_stored_clusters().
        cluster_column = stored_column(),
        cluster_not_in = c(CLUSTER_UNCLUSTERED, CLUSTER_INCOMPLETE),
        cluster_col_scale = input$mst_cluster_col_scale,
        cluster_width = fitted$mst_cluster_width,
        cluster_label_size = fitted$mst_cluster_label_size,
        # Legend.
        show_legend = input$mst_show_legend,
        legend_clusters = input$mst_legend_clusters,
        legend_layers = input$mst_legend_layers,
        legend_ori = input$mst_legend_ori,
        show_caption = input$mst_show_scale_caption,
        canvas_px = if (is.null(page())) canvas_px() else page_px(page()),
        # The printed page, or NULL for the screen.
        print = print_mirror$target()
      )
    )

    # Everything the drawing is built from: the graph, the metadata and the
    # resolved options.
    plot_source <- shiny$reactive({
      list(
        generation = generate(),
        graph = shiny$req(mst_obj()),
        metadata = viz_metadata(),
        opts = opts_source()
      )
    })

    # The drawing's inputs as last published, republished only when they settle
    # on a value that differs from what was drawn.
    #
    # frames() used to read the controls directly, so every invalidation re-ran
    # mst_frames() — the layout, the clusters and their regions — whether or not
    # the value had changed: each browser echo of a Generate's update*Input()
    # messages, each picker that re-reported its selection, each value a slider
    # passed through on the way to the one the reader let go of. The pushes
    # downstream were already gated by identical(), but only after the whole
    # computation had run. Settled and value-compared, as the AMR heatmap's
    # `plot_inputs` and the Tree's are, a burst is one computation and an echo
    # none. The graph and the metadata settle with the options, so a Generate
    # never draws its new graph with the controls' pre-fit values first.
    #
    # Nothing here is a live interaction: panning, zooming, hovering and the
    # tooltips are vis.js's own and never reach the server.
    #
    # `generation` keeps a Generate that changes nothing visible: the loading
    # overlay comes down on the widget's draw event. priority: the barrier
    # settles before outputs are recalculated in the same flush.
    plot_inputs <- shiny$reactiveVal(NULL)
    settled_source <- shiny$debounce(plot_source, PLOT_SETTLE_MS)
    shiny$observe(
      {
        current <- settled_source()
        shiny$req(current)
        if (!identical(shiny$isolate(plot_inputs()), current)) {
          plot_inputs(current)
        }
      },
      priority = 100
    )

    # The options the drawing on screen was built from, which the live render,
    # the incremental update and the HTML export share.
    mst_opts <- shiny$reactive(shiny$req(plot_inputs())$opts)

    # Node and edge tables. Everything in here can be pushed into a running
    # network; see `shell` for what cannot.
    frames <- shiny$reactive({
      p <- shiny$req(plot_inputs())
      mst_frames(p$graph, p$metadata, p$opts)
    })

    # How many branches the threshold folded, and into how few nodes — stated
    # plainly because that count is not otherwise visible anywhere on the
    # canvas, and "0 collapsed" says just as clearly that the control is
    # currently a no-op.
    shiny$observe({
      fr <- frames()
      shinyjs::html(
        id = "mst_collapse_note",
        html = if (isTRUE(fr$collapsed > 0L)) {
          sprintf(
            "%d branch%s collapsed, leaving %d node%s.",
            fr$collapsed,
            if (fr$collapsed == 1L) "" else "es",
            nrow(fr$nodes),
            if (nrow(fr$nodes) == 1L) "" else "s"
          )
        } else {
          ""
        }
      )
    })

    # Status pinned to the bottom of the left sidebar (setup_ui()). Reads the
    # frames, so it follows the cluster threshold and collapse threshold live.
    output$mst_status_ui <- shiny$renderUI({
      shiny$req(generated(), mst_obj())
      mst_status(frames(), distance_status(), mst_opts()$cluster_threshold, na_handling())
    })

    # What the widget's *shell* is built from: the parts that live in the
    # widget's options rather than in its data, and so cannot be updated in
    # place — the canvas background, the legend, the custom node renderer, and
    # the beforeDrawing hook that paints the cluster regions. A change to any of
    # these rebuilds the network; a change to anything else is a data push.
    shell <- shiny$reactive({
      p <- shiny$req(plot_inputs())
      o <- p$opts
      list(
        # Which Generate this is the answer to. Everything else here is
        # value-compared, which is the point — but it makes a Generate that
        # changes nothing invisible, and the loading overlay comes down on the
        # widget's draw event: re-confirming the same isolate set computes the
        # same graph, nothing is republished, no network is built, and the
        # spinner runs to its client-side safety timeout over a picture that
        # was already correct. Pressing Generate is an explicit request for the
        # plot, so it draws one; the echoing controls this gate exists to
        # absorb do not touch this field.
        generation = p$generation,
        graph = p$graph,
        # Collapsing changes which nodes exist, not just what is drawn on
        # them — the incremental path only updates and adds rows by id, it
        # never removes one, so a node the threshold has just folded away
        # would be stranded on screen forever without a full rebuild.
        collapse_threshold = o$collapse_threshold,
        transparent = o$transparent,
        background = o$background,
        shadow = o$shadow,
        legend = o$show_legend,
        legend_clusters = o$legend_clusters,
        legend_layers = o$legend_layers,
        legend_ori = o$legend_ori,
        show_caption = o$show_caption,
        # Both the legend's type and an untinted cluster caption are painted by
        # hooks, so the text colour is a shell input as well as node data.
        text_color = o$node_font_color,
        # Any mapping at all installs the pie/border renderer, and the
        # legend's keys come from the layers.
        layers = o$layers,
        # The cluster regions are painted by a hook, and their geometry follows
        # the coordinates and the node radii. Everything the hook is built from
        # belongs here — a beforeDrawing handler is baked into the widget and
        # cannot be pushed through the proxy.
        clusters = o$show_clusters,
        cluster_style = o$cluster_style,
        cluster_threshold = o$cluster_threshold,
        # Picking a saved definition at the distance already on screen changes
        # nothing above, and a re-run renames its clusters under the same
        # column, so both the choice and the labels count.
        cluster_column = o$cluster_column,
        cluster_labels = p$metadata[
          grep(paste0("^", CLUSTER_COL_PREFIX), names(p$metadata))
        ],
        cluster_col_scale = o$cluster_col_scale,
        cluster_width = o$cluster_width,
        cluster_label_size = o$cluster_label_size,
        scale_nodes = o$scale_nodes,
        node_size = o$node_size,
        length_mode = o$length_mode,
        spread = o$spread,
        shorten_long = o$shorten_long,
        cap_mult = o$cap_mult,
        # Rotation moves every coordinate, and the cluster regions are baked
        # from those coordinates at build time — so it belongs here for the
        # same reason spread and length_mode do.
        rotation = o$rotation,
        # On a print target every size is solved against the framing, which is
        # baked in as well, so there any option rebuilds.
        page = if (!is.null(o$print)) o
      )
    })

    # Whether the network holds its print target, and what it left off for it.
    print_state <- shiny$reactive({
      o <- mst_opts()
      if (!is.null(o$print)) {
        print_status(o$print, mst_print_issues(frames(), o))
      }
    })
    output$mst_print_ui <- shiny$renderUI(print_status_line(print_state()))

    # The frames currently on the canvas, so an incremental update can tell
    # whether it has anything to do.
    drawn <- shiny$reactiveVal(NULL)

    # The shell the network on the canvas was built from.
    shell_drawn <- NULL

    # The shell as last *published*, republished only when it differs from what
    # it held before.
    #
    # Depending on shell() directly made the rebuild invalidation-driven: shiny
    # never compares a reactive's value, so any control that merely reports a
    # change tore the network down and built it again, whether or not the change
    # meant anything. A Generate touches a great many of them — refit_layout
    # writes six mirrors and then sends six update*Input() messages, each of
    # which the browser echoes back in its own flush — and every echo was a
    # rebuilt canvas. Comparing the resolved value makes it value-driven
    # instead, which no echo can defeat. The shell is read off the settled
    # `plot_inputs`, so this gate is what keeps a change that is only a data
    # push (a colour, a font size) from rebuilding the network as well.
    #
    # priority: the gate has to settle before outputs are recalculated in the
    # same flush, or the widget is built once from the stale value and again
    # from the fresh one — the very thing this exists to stop. This is the
    # arrangement visualization_tree.R uses for the same reason; see
    # `plot_inputs` there.
    shell_built <- shiny$reactiveVal(NULL)
    shiny$observe(
      {
        current <- shell()
        if (!identical(shiny$isolate(shell_built()), current)) {
          shell_built(current)
        }
      },
      priority = 100
    )

    output$mst_plot <- renderVisNetwork({
      render_info("visualization_mst mst_plot")
      shiny$req(shell_built())
      p <- shiny$isolate(plot_inputs())
      fr <- shiny$isolate(frames())
      shiny$isolate(drawn(fr))
      shell_drawn <<- shiny$isolate(shell_built())
      build_mst_visnetwork(p$graph, p$metadata, p$opts, fr)
    })

    # The incremental path: push the new node and edge tables into the network
    # already on screen. This is what a colour, a font size or a label change
    # costs now — no teardown, no re-created canvas, and (since the layout is
    # computed in R) nothing to stabilise.
    shiny$observe({
      fr <- frames()
      previous <- shiny$isolate(drawn())
      # Nothing on screen yet: the render above will draw it.
      if (is.null(previous) || identical(previous, fr)) {
        return()
      }
      # A new shell is about to replace this network. Pushing into it first
      # would move the nodes off the cluster regions, which are baked in, and
      # show that until the new one is drawn.
      if (!identical(shell_drawn, shiny$isolate(shell_built()))) {
        return()
      }
      shiny$isolate(drawn(fr))
      proxy <- visNetworkProxy(ns("mst_plot"))
      visUpdateNodes(proxy, fr$nodes)
      visUpdateEdges(proxy, fr$edges)
    })

    # The plot output element is kept mounted so that each Generate re-renders
    # the *same* output. The "press Generate" prompt is an overlay toggled
    # separately.
    output$plot_area <- shiny$renderUI({
      render_info("visualization_mst plot_area")
      prompt <- shiny$div(
        id = ns("viz_prompt"),
        class = "viz-plot-prompt",
        style = if (isTRUE(shiny$isolate(generated()))) {
          "display:none;"
        } else {
          NULL
        },
        shiny$icon("circle-nodes", class = "viz-plot-icon"),
        shiny$p(
          "Configure the MST options, then press ",
          shiny$tags$strong("Generate Plot"),
          "."
        )
      )

      # Shown while the stage has `.is-loading`; see app/js/plot-reveal.js.
      loading <- plot_loading_overlay()

      # The canvas is sized by CSS (.mst-canvas-wrap), not by
      # clientData and not by a user control.
      #
      # It used to be read right here from session$clientData, which made this
      # output re-render for no user action at all: the width was computed from
      # the height the *browser* reported for mst_plot, so every report
      # re-rendered plot_area, which re-created the visNetworkOutput element,
      # which made the browser report a size again. That loop is the duplicated
      # "Rendering plot_area" / "Rendering mst_plot" pairs in the log, and it
      # re-created the whole widget each time round.
      #
      # On screen the canvas fills the stage, so the legend and the caption stay
      # at the panel's edges whichever sidebars are open. On a print target it is
      # the largest page of the target's shape that the stage holds: the file is
      # the picture on screen, so the shape is set here and not at the export.
      # Nothing reactive is left in here, so this renders once per Generate; the
      # observer below reshapes the stage in place.
      p <- shiny$isolate(page())
      shiny$div(
        class = paste("viz-plot-stage mst-stage", if (!is.null(p)) "is-page"),
        style = sprintf("--mst-aspect: %s;", p$aspect %||% 1),
        id = ns("plot_stage"),
        # What app/js/plot-reveal.js waits on before it ends the loading
        # overlay and the UI hold Generate put up.
        `data-pt-output` = ns("mst_plot"),
        `data-pt-reveal` = "drawn",
        prompt,
        loading,
        shiny$div(
          id = ns("mst_canvas_wrap"),
          class = "mst-canvas-wrap",
          visNetworkOutput(ns("mst_plot"), height = "100%", width = "100%")
        )
      )
    })

    shiny$observe({
      p <- page()
      shinyjs::runjs(sprintf(
        paste0(
          "(function(){var s=document.getElementById('%s');if(!s)return;",
          "s.classList.toggle('is-page',%s);",
          "s.style.setProperty('--mst-aspect','%s');})();"
        ),
        ns("plot_stage"),
        if (is.null(p)) "false" else "true",
        p$aspect %||% 1
      ))
    })

    # Hide the prompt overlay once a plot has been generated.
    shiny$observeEvent(
      generated(),
      {
        shinyjs::toggle(id = "viz_prompt", condition = !isTRUE(generated()))
      },
      ignoreNULL = FALSE
    )

    # The background the export paints behind the network. The canvas itself
    # carries only what was drawn on it, so both the HTML wrapper and the raster
    # capture have to be told this separately.
    export_bg <- shiny$reactive({
      if (isTRUE(input$mst_background_transparent)) {
        "rgba(0,0,0,0)"
      } else {
        input$mst_background_color
      }
    })

    # Height of a capture `width` pixels wide: the page's, or NULL for whatever
    # shape the network has on screen.
    capture_height <- function(width) {
      p <- shiny$isolate(page())
      if (!is.null(p)) round(width * p$aspect)
    }

    # ---- Export contract ----------------------------------------------------
    # A browser-drawn engine: the tab's sidebar asks for a raster and the client
    # answers through `capture_data`. HTML is the one format the server can
    # write on its own, and it is built fresh rather than taken from the
    # on-screen widget so an export always carries every incremental update
    # pushed since it was drawn.
    export <- list(
      kind = "widget",
      label = "MST",
      ready = shiny$reactive(isTRUE(generated())),
      save = function(file, format, opts) {
        p <- plot_inputs()
        save_mst_html(
          build_mst_visnetwork(p$graph, p$metadata, p$opts, frames()),
          file,
          export_bg()
        )
      },
      # "visnetwork" mode makes vis.js redraw the whole network into a larger
      # buffer, rather than copying the pixels already on screen. `targetPx`
      # rather than a raw scale is what makes the result reproducible: the
      # handler measures the widget's actual on-screen width itself and works
      # out the multiplier from that, so the same target produces the same
      # output whether the browser window is maximized or half that size. See
      # effectiveScale() in app/view/visualization.R.
      capture = function(format, opts) {
        session$sendCustomMessage(
          "phylotrace_capture",
          list(
            selector = paste0("#", ns("mst_plot")),
            mode = "visnetwork",
            inputId = session$ns("export_capture"),
            targetPx = opts$target_px,
            targetHeightPx = capture_height(opts$target_px),
            format = format,
            background = export_bg()
          )
        )
      },
      capture_data = shiny$reactive(input$export_capture),
      # The size the file has on paper, or NULL.
      page = page,
      # What the picture on screen could not hold of its print target. The file is
      # that picture, so it is the page whatever its pixel width.
      note = function(...) {
        target <- print_state()
        if (!is.null(target) && !target$ok) target$text
      }
    )

    # Keep the outputs reactive while hidden: the panel is nav_remove'd on
    # session reset AND the inactive engine's panel is display:none-hidden by
    # navset_hidden.
    shiny$outputOptions(output, "plot_area", suspendWhenHidden = FALSE)
    shiny$outputOptions(output, "mst_plot", suspendWhenHidden = FALSE)
    # Node size is rendered rather than declared (its range is fitted to the
    # data), which would otherwise let it suspend inside a collapsed accordion
    # panel - and a suspended control is one a restored plot's saved value can
    # never reach. See the fuller note in visualization_epi.R.
    shiny$outputOptions(output, "mst_node_size_ui", suspendWhenHidden = FALSE)

    # ---- Dashboard "Save Analysis" contract ---------------------------------
    # Snapshot every mst_* control for reproduction, plus the mapping layers,
    # which are reactiveVal state rather than an input.
    snapshot <- shiny$reactive(
      c(
        collect_input_snapshot(input, "mst_"),
        list(.layers = mst_layers(), .pinned = pinned())
      )
    )

    # Rebuild a mapping layer from a pre-rewrite snapshot's flat keys. Each
    # saved MST carried one pie-chart mapping in three of them, and rebuilding a
    # layer from those is what stops every saved MST silently losing its mapping
    # on first reopen.
    migrate_legacy_mapping <- function(vals) {
      if (!isTRUE(vals$mst_color_var) || is.null(vals$mst_col_var)) {
        return(NULL)
      }
      prof <- profile_for(profiles(), vals$mst_col_var)
      if (is.null(prof)) {
        return(NULL)
      }
      layer <- assign_mapping_layer(prof, list(), "L1", MEDIUM)
      if (is.null(layer)) {
        return(NULL)
      }
      # The old control offered "Viridis"/"Rainbow"; only the first has a
      # counterpart in the shared palette list, and viridis is the engine's
      # default anyway, so "Rainbow" simply keeps whatever the engine chose.
      if (identical(vals$mst_col_scale, "Viridis")) {
        layer$palette <- "viridis"
      }
      list(layer)
    }

    # Restore controls from a snapshot. Metadata-backed selects get their
    # choices set alongside the value so the saved field sticks even before
    # Generate repopulates them.
    restore <- function(vals) {
      # Same catalogue a reset applies, holding saved values instead of the
      # coded ones.
      apply_controls(session, vals, MST_CONTROLS)
      keep_layout <<- TRUE
      # The mirrors are what the render reads, and a restored input reaches them
      # only via the browser's echo — which never arrives for a control whose
      # value did not change. Writing them here makes a restore take effect on
      # the same flush.
      for (id in MIRRORED_IDS) {
        if (!is.null(vals[[id]])) {
          set_fitted(id, vals[[id]])
        }
      }
      print_mirror$set(vals)
      pinned(as.character(vals$.pinned %||% character(0)))
      # As it was saved, not the default a new plot opens on. A definition
      # saved again since under another policy is no longer the one drawn.
      definition_settled <<- TRUE
      row <- if (
        isTRUE(vals$mst_definition != CUSTOM_DEFINITION) &&
          isTRUE(all.equal(
            as.numeric(vals$mst_definition),
            as.numeric(vals$mst_cluster_threshold)
          ))
      ) {
        shiny$isolate(saved_definition(vals$mst_definition))
      }
      policy <- vals$.na_handling %||% shiny$isolate(na_handling())
      show_definition(if (identical(row$na_policy[[1]], policy)) row)

      layers <- normalize_layers(vals$.layers, LAYER_DEFAULTS, MEDIUM)
      if (is.null(layers)) {
        layers <- migrate_legacy_mapping(vals)
      }
      if (!is.null(layers)) {
        mst_layers(layers)
        mst_layer_seq(length(layers))
      }
      # Likewise for the edge length model: "Scale allelic distance" switched
      # off used to mean every edge the same length, which is now a named
      # transform.
      if (isFALSE(vals$mst_scale_edges)) {
        updatePickerInput(session, "mst_length_mode", selected = "uniform")
        set_fitted("mst_length_mode", "uniform")
      }

      # Fills the pickers' choices and defaults the label source to Isolate;
      # overridden right after by the saved field, if the snapshot has one and
      # the current database still carries it.
      populate_metadata_selects(force_default = TRUE)
      prof <- profiles()
      label_prof <- label_profile()
      if (
        !is.null(prof) &&
          nrow(prof) &&
          isTRUE(vals$mst_node_label %in% prof$field)
      ) {
        update_field_select(
          session,
          "mst_node_label",
          label_prof,
          selected = vals$mst_node_label
        )
        set_fitted("mst_node_label", vals$mst_node_label)
      }
    }

    # Images of a saved plot: the browser redraws the network at figure width
    # and returns it, with a small copy as the thumbnail, in input$thumb_data.
    request_thumb <- function() {
      session$sendCustomMessage(
        "phylotrace_capture",
        list(
          selector = paste0("#", ns("mst_plot")),
          mode = "visnetwork",
          targetPx = FIGURE_PX,
          targetHeightPx = capture_height(FIGURE_PX),
          thumbPx = THUMB_PX,
          background = export_bg(),
          inputId = session$ns("thumb_data")
        )
      )
    }

    list(
      snapshot = snapshot,
      restore = restore,
      save_thumb = NULL,
      request_thumb = request_thumb,
      thumb_data = shiny$reactive(input$thumb_data),
      export = export,
      # The missing-value policy a picked cluster definition needs. The
      # control belongs to the plot tab, not to this engine, so the request
      # goes up rather than the engine reaching across.
      request_na_handling = request_na_handling
    )
  })
}
