# app/view/visualization_epi.R
#
# Epidemiological curve (ggplot2) visualization submodule. Owns its own control
# panel, the plot render, and all Epi-specific reactive state. Mounted by
# app/view/visualization.R inside a navset_hidden panel; the shared Generate
# button, plot type and per-isolate metadata are forwarded in as reactives.
#
# Unlike the MST/Tree engines this one needs no pairwise distances — it bins the
# metadata's collection dates straight into counts — so, like the Map, it takes
# local isolates only and ignores na_handling. Binning is cheap (a group_by over
# the metadata), so unlike those engines nothing here is deferred to Generate
# beyond the first press: once a curve exists, every control re-bins live. See
# epi_data() for why that matters.
#
# The plot is a ggplot rendered by renderImage (through ggsave, so the whole
# frame takes the theme background — see the epi_plot output), like the Tree but
# for that one detail. Playback is prepared once on Play and played by the
# browser (see input$epi_play): re-rendering the curve on a server tick, as it
# once was, held every frame up for a full ggplot draw and image round trip.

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
  ],
  shiny,
  shinyWidgets[
    radioGroupButtons,
    pickerInput,
    updateVirtualSelect
  ],
  jsonlite[toJSON],
  rlang[`%||%`],
  utils[modifyList],
)
box::use(
  app /
    logic /
    date_bins[
      available_granularities,
      bin_date_values,
      first_dated_field,
      timeline_fields
    ],
  app / logic / db_events,
  app / logic / epi_plot,
  app / logic / field_labels[field_label],
  app /
    logic /
    field_profile[
      field_profiles_of = field_profiles,
      profile_for,
      scale_categories_for,
    ],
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
  app / logic / logging[or_log],
  app / logic / viz_anim[render_frames, serve_images],
  app /
    logic /
    viz_export[canvas_export, canvas_image, render_canvas_png, render_canvas_png_panel],
  app /
    logic /
    viz_fit[
      ASPECT_MAX,
      TEXT_SIZE_DEFAULT,
      legibility_note,
      print_status,
      text_scale_percent,
    ],
  app /
    logic /
    viz_helpers[
      PLOT_SETTLE_MS,
      apply_controls,
      collect_input_snapshot,
      control_families,
      end_plot_loading,
      field_select,
      fit_hint,
      granularity_select,
      mirror_print_target,
      on_confirmed_reset,
      plot_loading_overlay,
      print_status_line,
      print_target_defaults,
      print_target_ids,
      print_target_panel,
      reset_button_row,
      suitable_scale_categories,
      text_size_slider,
      update_field_select,
      viz_color,
      zoom_viewport,
    ],
  app /
    logic /
    viz_layers[
      drop_layer,
      find_layer,
      layer_cards,
      layer_color_controls,
      layer_defaults,
      layer_has_field,
      layer_id_source,
      normalize_layers,
      read_layer_colors,
    ],
)

# --- Variable mapping layers -------------------------------------------------

# The medium this engine maps onto, in app/logic/mapping_engine.R's terms: the
# bar fill alone. What used to be the "Stratification" picker is one layer on
# that channel, so the curve offers the same mapping card, palette dialog and
# date grouping as the Tree and the MST rather than its own arrangement.
MEDIUM <- "epi"

# Canonical shape of one mapping layer, taken from the shared record so the
# snapshot/restore path here and in the other engines rebuild the same thing.
LAYER_DEFAULTS <- layer_defaults(MEDIUM)

# Only a fallback for before a dataset is known: the real default is fitted to
# the loaded data's date span (see fitted_interval).
INTERVAL_DEFAULT <- "week"

# "square" is not a distinct curve — it's the stacked curve with square-cell
# bars instead of solid ones (see build_epi_ggplot's mode/square split in
# epi_plot.R). It's offered here as its own choice anyway rather than a
# separate switch, because a switch that only means something for one of three
# modes needs a conditionalPanel to hide it for the other two, and that reads
# as more state than the choice actually has: at any moment there is exactly
# one plot style in effect, and one select says so directly. mode_for()/
# square_for() below translate the UI's three-way choice back to the logic
# layer's two-way one.
PLOT_MODES <- c(
  Stacked = "stacked",
  `Square blocks` = "square",
  Cumulative = "cumulative"
)
PLOT_MODE_DEFAULT <- "stacked"

# How long playback spends on each bin, in milliseconds.
STEP_MS <- 450

# What the aspect slider holds before any data is loaded. Generate replaces it
# with epi_plot$epi_layout()'s fitted answer for the curve actually drawn.
ASPECT_DEFAULT <- 0.55

COL_SCALE_DEFAULT <- "Set2"
# The single-series colour used when the curve is not stratified. Matches Set2's
# first swatch so switching stratification on and off keeps the same base hue.
SINGLE_COLOR_DEFAULT <- "#66C2A5"
BACKGROUND_DEFAULT <- "#ffffff"
TEXT_COLOR_DEFAULT <- "#000000"
# The running-total overlay's line colour. Defaults to black, which is what it
# was drawn in (text_color) before it became its own control.
CUMULATIVE_COLOR_DEFAULT <- "#000000"
# The moving-average trend line's colour. A strong red so the smoothed trend
# reads clearly against the bars it is drawn over, and stays distinct from the
# (black by default) cumulative line when both overlays are shown at once.
MOVING_AVG_COLOR_DEFAULT <- "#c0392b"
# How each moving-average point is placed over its window: "center" (no phase
# lag — the smoothed peak sits over the bars' peak) or "trailing" (the
# surveillance convention, "the last N intervals").
MOVING_AVG_ALIGNMENTS <- c(Centered = "center", Trailing = "trailing")
MOVING_AVG_ALIGN_DEFAULT <- "center"
# Widest smoothing window the slider offers, in intervals. Its default lives in
# the logic layer (epi_plot$EPI_MOVING_AVG_WINDOW_DEFAULT) so the plot and the
# control agree on it.
MOVING_AVG_WINDOW_MIN <- 2L
MOVING_AVG_WINDOW_MAX <- 30L
# The colour a freshly added annotation takes; the orange the period wash used
# before annotations became individually colourable. Kept in step with
# epi_plot$EPI_ANNO_COLOR_DEFAULT, the fallback the plot builder applies.
ANNO_COLOR_DEFAULT <- "#f39c12"

ANNO_PERIOD <- "period"

# --- The sidebar's controls, by widget family --------------------------------
#
# Every control this panel renders, filed under the family whose update path
# restores it, and the value each is declared with. Together they drive both
# "Reset settings" and the Analysis restore -- see control_families() and the
# reset reference at the top of viz_helpers.R.
#
# Three sidebar controls are deliberately absent. `epi_layer_add` clears itself
# the moment it is picked from; `epi_interval` and `epi_daterange` are rendered
# server-side, carrying the fit for the loaded data (interval_ui, daterange_ui),
# so they are returned by a rebuild rather than by a value.
EPI_CONTROLS <- control_families(
  switches = c(
    "epi_show_cumulative",
    "epi_show_moving_avg",
    "epi_label_ends",
    "epi_show_x_label",
    "epi_zoom_axis",
    print_target_ids("epi_")[["on"]]
  ),
  pickers = c("epi_plot_mode", "epi_moving_avg_align", "epi_anno_type"),
  sliders = c("epi_aspect_ratio", "epi_text_size", "epi_moving_avg_window"),
  numerics = unname(print_target_ids("epi_")[-1]),
  texts = "epi_anno_label",
  dates = c("epi_anno_start", "epi_anno_end"),
  colors = c(
    "epi_single_color",
    "epi_text_color",
    "epi_background_color",
    "epi_cumulative_color",
    "epi_moving_avg_color",
    "epi_anno_color"
  )
)

# Every catalogued control's coded default, taken from the named constant where
# there is one so the reset and the widget cannot disagree. The annotation
# composer's own fields are here too: they are the form a reader half-fills,
# and a reset that left a stale label and last year's date behind is a reset
# that did not happen.
epi_control_defaults <- function() {
  c(print_target_defaults("epi_"), list(
    epi_plot_mode = PLOT_MODE_DEFAULT,
    epi_show_cumulative = FALSE,
    epi_show_moving_avg = FALSE,
    epi_moving_avg_window = epi_plot$EPI_MOVING_AVG_WINDOW_DEFAULT,
    epi_moving_avg_align = MOVING_AVG_ALIGN_DEFAULT,
    epi_label_ends = TRUE,
    epi_show_x_label = TRUE,
    epi_aspect_ratio = ASPECT_DEFAULT,
    epi_text_size = TEXT_SIZE_DEFAULT,
    epi_zoom_axis = FALSE,
    epi_anno_type = "milestone",
    # Today, the same as the widget: a date default cannot be a constant.
    epi_anno_start = Sys.Date(),
    epi_anno_end = Sys.Date(),
    epi_anno_label = "",
    epi_single_color = SINGLE_COLOR_DEFAULT,
    epi_text_color = TEXT_COLOR_DEFAULT,
    epi_background_color = BACKGROUND_DEFAULT,
    epi_cumulative_color = CUMULATIVE_COLOR_DEFAULT,
    epi_moving_avg_color = MOVING_AVG_COLOR_DEFAULT,
    epi_anno_color = ANNO_COLOR_DEFAULT
  ))
}

# --- Epi control tabs --------------------------------------------------------

epi_controls <- function(ns) {
  shiny$tagList(
    navset_tab(
      # Layout -----------------------------------------------------------------
      nav_panel(
        "Layout",
        icon = shiny$icon("sliders"),
        # The x axis: any Date or Year variable, rendered server-side so it is
        # created carrying this data's choices (see interval_ui).
        shiny$uiOutput(ns("date_field_ui")),
        accordion(
          open = "Plot Mode",
          # Plot Mode ----------------------------------------------------------
          accordion_panel(
            "Plot Mode",
            icon = shiny$icon("chart-column"),
            pickerInput(
              ns("epi_plot_mode"),
              "Plot mode",
              choices = PLOT_MODES,
              selected = PLOT_MODE_DEFAULT
            ),
            # Square blocks/Stacked only: overlays the running total on a
            # secondary axis. Cumulative already *is* that total, drawn as the
            # main curve, so the overlay would just repeat it.
            shiny$conditionalPanel(
              condition = "input.epi_plot_mode != 'cumulative'",
              ns = ns,
              input_switch(
                ns("epi_show_cumulative"),
                "Show cumulative curve",
                FALSE
              )
            ),
            # Square blocks/Stacked only: a smoothed trend line over the bars.
            # Cumulative is a running total — already monotone, with no
            # per-interval counts to smooth — so the option is hidden there,
            # exactly like the cumulative overlay above. The window (in
            # intervals) and its alignment only appear once the line itself is
            # switched on.
            shiny$conditionalPanel(
              condition = "input.epi_plot_mode != 'cumulative'",
              ns = ns,
              input_switch(
                ns("epi_show_moving_avg"),
                "Show moving average",
                FALSE
              ),
              shiny$conditionalPanel(
                condition = "input.epi_show_moving_avg",
                ns = ns,
                shiny$sliderInput(
                  ns("epi_moving_avg_window"),
                  # Refined server-side to name the span in the current
                  # interval's unit ("… 7 weeks") — see the updateSliderInput
                  # observer.
                  "Moving average window",
                  min = MOVING_AVG_WINDOW_MIN,
                  max = MOVING_AVG_WINDOW_MAX,
                  value = epi_plot$EPI_MOVING_AVG_WINDOW_DEFAULT,
                  step = 1,
                  ticks = FALSE
                ),
                pickerInput(
                  ns("epi_moving_avg_align"),
                  "Window alignment",
                  choices = MOVING_AVG_ALIGNMENTS,
                  selected = MOVING_AVG_ALIGN_DEFAULT
                )
              )
            ),
            # Cumulative only: names each line where it currently ends instead
            # of relying on the legend to say which colour is which.
            shiny$conditionalPanel(
              condition = "input.epi_plot_mode == 'cumulative'",
              ns = ns,
              input_switch(ns("epi_label_ends"), "Label lines", TRUE),
              # The layout leaves the labels off where no legible size fits
              # beside the lines, and the legend names them instead.
              fit_hint(
                ns,
                "epi_label_ends_hint",
                "Too many lines to label legibly; the legend names them. ",
                "Try a taller aspect ratio."
              )
            )
          ),
          # Axes & Sizing ------------------------------------------------------
          accordion_panel(
            "Axes & Sizing",
            icon = shiny$icon("ruler-combined"),
            # Off hides the x-axis title ("Date of collection") — the axis is
            # self-evidently dates, so some users would rather reclaim the room.
            input_switch(ns("epi_show_x_label"), "Show x-axis label", TRUE),
            # Height of the plot over its width. Generate fits it to the curve
            # (room for the annotation lanes and the labels at the lines' ends)
            # and keeps it fitted as those change, until the reader sets one of
            # their own. The legend is set below the plot and adds to the
            # canvas rather than taking from this.
            #
            # Square blocks mode fixes the panel's shape to the data grid via
            # coord_fixed, so the aspect ratio has no effect there. The wrapper
            # carries the id the server toggles: disabled and given an
            # explanatory hover title while square mode is active.
            shiny$div(
              id = ns("epi_aspect_ratio_wrap"),
              shiny$sliderInput(
                ns("epi_aspect_ratio"),
                "Aspect ratio",
                min = epi_plot$EPI_ASPECT_MIN,
                max = ASPECT_MAX,
                value = ASPECT_DEFAULT,
                step = 0.05,
                ticks = FALSE
              )
            ),
            # Every piece of type on the curve: axis numbers and titles, the
            # legend, the annotation and end-of-line labels.
            text_size_slider(ns, "epi_text_size")
          ),
          print_target_panel(ns, "epi_")
        )
      ),
      # Time — the same date-range slider, Interval buttons and Play/step
      # controls as the Map's own Time tab (visualization_map.R), adapted to
      # what an epi curve actually has: no Hour granularity (collection dates
      # carry no time of day) and no separate map-mode-specific tabs.
      nav_panel(
        "Time",
        icon = shiny$icon("clock"),
        shiny$uiOutput(ns("daterange_ui")),
        # Rendered server-side so it is *created* carrying the interval fitted
        # to this dataset. Declaring it here with a static default and updating
        # it later loses the update: this panel is only inserted into the DOM
        # once a database has loaded, and the fit is known the moment that
        # happens — so an update fires at a control the browser has not built
        # yet, and the message goes nowhere.
        shiny$uiOutput(ns("interval_ui")),
        # Off (default): the axis stays fixed to the dataset's full span, so
        # dragging the handles or pressing Play windows the curve inside a
        # stable frame. On: the axis zooms to match whatever the handles
        # currently select — see build_epi_ggplot's fixed_axis opt.
        input_switch(ns("epi_zoom_axis"), "Zoom axis to selection", FALSE),
        shiny$div(
          class = "time-step-buttons",
          shiny$div(
            class = "btn-group time-step-group",
            shiny$actionButton(
              ns("epi_step_start_prev"),
              NULL,
              icon = shiny$icon("angle-left"),
              class = "btn-step",
              title = "Move start date back one interval"
            ),
            shiny$actionButton(
              ns("epi_step_start_next"),
              NULL,
              icon = shiny$icon("angle-right"),
              class = "btn-step",
              title = "Move start date forward one interval"
            )
          ),
          shiny$actionButton(
            ns("epi_play"),
            "Play",
            icon = shiny$icon("play"),
            class = "btn-play"
          ),
          shiny$div(
            class = "btn-group time-step-group",
            shiny$actionButton(
              ns("epi_step_end_prev"),
              NULL,
              icon = shiny$icon("angle-left"),
              class = "btn-step",
              title = "Move end date back one interval"
            ),
            shiny$actionButton(
              ns("epi_step_end_next"),
              NULL,
              icon = shiny$icon("angle-right"),
              class = "btn-step",
              title = "Move end date forward one interval"
            )
          )
        ),
        shiny$helpText(
          class = "epi-help",
          "Drag either handle to window the curve to that span, or press Play",
          "to sweep forward from the start handle one interval at a time."
        )
      ),
      # Variable mapping -------------------------------------------------------
      nav_panel(
        "Mapping",
        icon = shiny$icon("layer-group"),
        # One picker over the *variables*, the same arrangement as the Tree and
        # the MST, though a curve has only one channel to give a variable: the
        # bar fill. Picking a variable adds a layer and
        # app/logic/mapping_engine.R decides its palette from the variable's own
        # profile. The plotted collection date is not offered — splitting the
        # curve by its own x axis draws one series per bar.
        field_select(ns, "epi_layer_add", "Map a variable"),
        shiny$uiOutput(ns("epi_layers_ui"))
      ),
      # Colors -------------------------------------------------------------
      nav_panel(
        "Colors",
        icon = shiny$icon("palette"),
        # The single-series colour lives in the same grid as Text and
        # Background so all three colour rows share one gap; only its
        # visibility is conditional. Keeping it in a separate grid would space
        # it differently from the rows below it.
        #
        # It is hidden the moment a variable is mapped, because the mapping's
        # palette is then what colours the bars — the swatch would be a control
        # with no effect. The wrapper carries the id the server toggles (a
        # conditionalPanel cannot see the layer list, which is reactiveVal state
        # rather than an input).
        shiny$div(
          class = "viz-color-grid",
          shiny$div(
            id = ns("epi_single_color_wrap"),
            viz_color(ns, "epi_single_color", "Series", SINGLE_COLOR_DEFAULT)
          ),
          viz_color(ns, "epi_text_color", "Text", TEXT_COLOR_DEFAULT),
          viz_color(
            ns,
            "epi_background_color",
            "Background",
            BACKGROUND_DEFAULT
          ),
          # The running-total overlay only exists in Stacked/Square blocks mode
          # (Cumulative already *is* that total, so there is no separate line to
          # colour) *and* only when the "Show cumulative curve" switch is on — so
          # its picker mirrors both conditions the overlay itself is drawn under,
          # and there is no colour to pick when there is no line.
          shiny$conditionalPanel(
            condition = "input.epi_plot_mode != 'cumulative' && input.epi_show_cumulative",
            ns = ns,
            viz_color(
              ns,
              "epi_cumulative_color",
              "Cumulative line",
              CUMULATIVE_COLOR_DEFAULT
            )
          ),
          # Same idea as the cumulative line: the moving-average line only exists
          # in the bar modes and only when its switch is on, so its picker
          # mirrors both conditions the line is drawn under.
          shiny$conditionalPanel(
            condition = "input.epi_plot_mode != 'cumulative' && input.epi_show_moving_avg",
            ns = ns,
            viz_color(
              ns,
              "epi_moving_avg_color",
              "Moving average line",
              MOVING_AVG_COLOR_DEFAULT
            )
          )
        )
      ),
      # Annotations ------------------------------------------------------------
      nav_panel(
        "Annotations",
        icon = shiny$icon("calendar-plus"),
        pickerInput(
          ns("epi_anno_type"),
          "Type",
          c(Timestamp = "milestone", `Time period` = "period")
        ),
        # startview = "decade" opens the picker on a year grid, so jumping to a
        # collection year (often years before today's default) is one click
        # rather than paging month-by-month. autoclose closes on day selection.
        shiny$dateInput(
          ns("epi_anno_start"),
          "Start date",
          value = Sys.Date(),
          startview = "decade",
          autoclose = TRUE,
          format = "yyyy/mm/dd"
        ),
        shiny$conditionalPanel(
          condition = "input.epi_anno_type == 'period'",
          ns = ns,
          shiny$dateInput(
            ns("epi_anno_end"),
            "End date",
            value = Sys.Date(),
            startview = "decade",
            autoclose = TRUE,
            format = "yyyy/mm/dd"
          )
        ),
        # allow-free-text: an annotation label is display text, so it takes
        # spaces and punctuation — it opts out of the identifier charset
        # restriction in app/js/index.js.
        shiny$div(
          class = "allow-free-text",
          shiny$textInput(ns("epi_anno_label"), "Label", value = "")
        ),
        # Stacked (label above, full-width swatch) to match the Type/date/Label
        # fields around it, rather than the Colors tab's side-by-side row.
        shiny$div(
          class = "epi-anno-color",
          viz_color(ns, "epi_anno_color", "Color", ANNO_COLOR_DEFAULT)
        ),
        shiny$actionButton(
          ns("epi_add_anno"),
          "Add to timeline",
          icon = shiny$icon("plus"),
          width = "100%"
        ),
        shiny$hr(),
        fit_hint(
          ns,
          "epi_anno_hint",
          "Some labels are left off: more lanes than fit above the curve. ",
          "Try a taller aspect ratio or a smaller text size."
        ),
        shiny$uiOutput(ns("active_annotations_ui")),
        shiny$actionButton(
          ns("epi_clear_anno"),
          "Clear all",
          icon = shiny$icon("trash"),
          width = "100%"
        )
      )
    ),
    reset_button_row(
      ns,
      paste(
        "Re-fit the interval and the aspect ratio to the data on screen, and",
        "rewind the window to all of it. The text size, the print target,",
        "colours, mappings and annotations are kept."
      )
    )
  )
}

#' @export
# `options_ui` is accepted for one signature across all engines; this one has no
# distance-computation controls, so the tab never passes any.
ui <- function(id, options_ui = NULL) {
  ns <- shiny$NS(id)

  layout_sidebar(
    # See visualization_mst.R: `padding` replaces the old non-unique
    # `id = "plot-sidebar"`, which layout_sidebar has no formal for.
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
          epi_controls(ns)
        )
      )
    ),
    shinyjs::useShinyjs(),
    waiter::useWaiter(),
    card(
      full_screen = TRUE,
      class = "plot-card",
      card_body(shiny$uiOutput(ns("plot_area")))
    )
  )
}

#' Epi Status for the Setup Sidebar
#'
#' How many isolates the curve could not place, mounted by
#' app/view/visualization_plot.R at the bottom of the plot tab's left sidebar.
#' Rendered by this module's `output$epi_status_ui`.
#'
#' @param id The engine's namespaced id, the same one passed to `ui()`.
#' @return A `uiOutput`.
#' @export
setup_ui <- function(id) {
  shiny$uiOutput(shiny$NS(id, "epi_status_ui"), class = "map-geocode-status")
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
  # Accepted for a uniform `shared` bundle from the coordinator; the Epi curve
  # plots straight from the already-filtered viz_metadata(), so it needs no
  # separate handling.
  selected_isolates = shiny$reactive(NULL),
  # Accepted for the same reason; an epi curve computes no pairwise distances,
  # so missing-value handling never applies (same as the Map).
  na_handling = shiny$reactive("ignore_na"),
  generate = shiny$reactive(0L),
  plot_type = shiny$reactive("MST")
) {
  shiny$moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # PLOT_MODES offers "square" as its own choice, but the logic layer
    # (epi_plot$build_epi_ggplot) only knows the stacked/cumulative curves plus
    # a separate `square` flag — squares are the stacked curve drawn with
    # square cells, not a third kind of curve. These two translate the UI's
    # three-way choice back to that two-way shape; every reader of
    # input$epi_plot_mode goes through one of them rather than re-deriving the
    # mapping (square -> stacked, TRUE) at each call site.
    mode_for <- function() {
      m <- input$epi_plot_mode %||% PLOT_MODE_DEFAULT
      if (identical(m, "square")) "stacked" else m
    }
    square_for <- function() identical(input$epi_plot_mode, "square")

    # The aspect ratio is ignored in Square blocks mode (coord_fixed sizes the
    # panel to the data grid — see the epi_plot height handler), so the slider
    # is disabled there and given a hover title saying why. The title lives on
    # the wrapper div because a disabled slider swallows its own hover events.
    ASPECT_SQUARE_HINT <-
      "Aspect ratio is fixed in Square blocks mode: the layout is sized to the data grid."
    shiny$observeEvent(
      input$epi_plot_mode,
      {
        square <- square_for()
        shinyjs::toggleState("epi_aspect_ratio", condition = !square)
        wrap <- ns("epi_aspect_ratio_wrap")
        shinyjs::runjs(sprintf(
          "var el=document.getElementById('%s'); if(el){%s}",
          wrap,
          if (square) {
            sprintf("el.setAttribute('title','%s');", ASPECT_SQUARE_HINT)
          } else {
            "el.removeAttribute('title');"
          }
        ))
      },
      ignoreNULL = FALSE
    )

    # The switch is hidden once Cumulative is picked (see the conditionalPanel
    # in epi_controls), but its last value survives underneath — guard here too
    # rather than trust the client to have cleared it.
    show_cumulative_for <- function() {
      isTRUE(input$epi_show_cumulative) &&
        !identical(input$epi_plot_mode, "cumulative")
    }

    # The moving-average line, hidden in Cumulative mode for the same reason
    # (see the conditionalPanel in epi_controls): a running total has no per-
    # interval counts to smooth. Guarded server-side too rather than trusting
    # the client to have cleared the switch.
    show_moving_avg_for <- function() {
      isTRUE(input$epi_show_moving_avg) &&
        !identical(input$epi_plot_mode, "cumulative")
    }

    # Keep the window slider's label naming the span it actually smooths, in
    # whatever interval the Time tab currently uses — "Moving average window:
    # 7 weeks" — so the abstract "intervals" count reads as a concrete duration.
    # Tracks both the interval buttons and the slider itself; the label-only
    # update leaves the value untouched, so it can't feed back on the slider it
    # depends on. Falls back to the fitted interval before the buttons render.
    shiny$observe({
      iv <- current_interval()
      n <- input$epi_moving_avg_window %||%
        epi_plot$EPI_MOVING_AVG_WINDOW_DEFAULT
      shiny$updateSliderInput(
        session,
        "epi_moving_avg_window",
        label = sprintf(
          "Moving average window: %d %s",
          as.integer(n),
          epi_plot$epi_interval_noun(iv, n)
        )
      )
    })

    # Whether Generate has been pressed for this engine. Retained across
    # plot-type switches (only session reset clears it). Once TRUE the curve
    # tracks the controls live — see epi_data().
    generated <- shiny$reactiveVal(FALSE)

    # The aspect ratio and text size the curve is drawn at, and the only thing
    # the layout reads for them — never the inputs directly. An update*Input()
    # reaches `input` only once the browser echoes it back a flush later, so a
    # plot built from the input is drawn once at the stale value and again at
    # the fitted one. Same arrangement, and the same reason, as the Tree's
    # `fitted` mirrors and the AMR plot's aspect_mirror.
    aspect_mirror <- shiny$reactiveVal(ASPECT_DEFAULT)
    text_size_mirror <- shiny$reactiveVal(TEXT_SIZE_DEFAULT)

    # Whether the aspect ratio follows the fit as the curve changes shape. On
    # until the reader drags the slider to a ratio of their own; Generate,
    # Auto-fit and a reset turn it back on. A restored plot keeps its saved one.
    aspect_follows_fit <- shiny$reactiveVal(TRUE)

    # A drag lands in the mirror; the echo of a fitted value does not count as
    # the reader's own ratio, since it equals what the mirror already holds.
    shiny$observeEvent(input$epi_aspect_ratio, {
      value <- input$epi_aspect_ratio
      if (!isTRUE(all.equal(shiny$isolate(aspect_mirror()), value))) {
        aspect_mirror(value)
        aspect_follows_fit(FALSE)
      }
    })

    # A drag of the text size lands in its mirror the same way.
    shiny$observeEvent(input$epi_text_size, {
      value <- input$epi_text_size
      if (!isTRUE(all.equal(shiny$isolate(text_size_mirror()), value))) {
        text_size_mirror(value)
      }
    })

    # The printed page the curve is laid out on, if any. Going on it, off it or
    # to another page fits the aspect again.
    print_mirror <- mirror_print_target(input, "epi_")
    print_mirror$on_change(function(target) refit_aspect())

    # Writes an aspect to the slider and to the mirror the plot reads.
    set_aspect <- function(value) {
      shiny$updateSliderInput(session, "epi_aspect_ratio", value = value)
      aspect_mirror(value)
    }

    # Puts the fitted aspect back: the curve takes it at once (see plot_source),
    # the slider once the refitted curve is drawn.
    refit_aspect <- function() {
      aspect_follows_fit(TRUE)
    }

    # Timeline annotations the user has added (see the Annotations tab).
    annotations <- shiny$reactiveVal(epi_plot$empty_epi_annotations())

    # Bumped to rebuild the server-rendered interval picker (Reset settings).
    interval_rebuild <- shiny$reactiveVal(0L)

    # Bumped to rebuild the server-rendered date-axis picker; the value it is
    # rebuilt with, when not the current one, is parked in restore_date_field
    # (consumed on read, for the reason given on restore_interval).
    date_field_rebuild <- shiny$reactiveVal(0L)
    restore_date_field <- shiny$reactiveVal(NULL)

    # The variables mapped onto the curve. At most one — a curve's bars are
    # already a stack, so the mapped variable *is* the stack (see MEDIUM) — but
    # held as a list, because that is the shape every engine's mapping state,
    # snapshot and restore path share.
    epi_layers <- shiny$reactiveVal(list())
    epi_layer_seq <- shiny$reactiveVal(0L)

    # A reopened plot's saved interval, parked here for the renderUI that owns
    # that control to apply on its next rebuild. It cannot be restored with an
    # update*Input() call: the control is renderUI output, and a render replaces
    # it outright, discarding whatever was pushed at the element it replaced.
    # Consumed on read.
    restore_interval <- shiny$reactiveVal(NULL)

    # Set by a restore and spent by the next Generate, which then keeps the
    # saved aspect ratio instead of refitting it (as the AMR engine's).
    keep_layout <- FALSE
    # A reopened plot's saved date window, as two Dates, applied to whatever
    # bins the curve is drawn with (see the epi_bins() observer) -- they can be
    # rebuilt more than once while a restored interval and date axis settle.
    # Dropped once the reader takes over: a slider move, a reset, Auto-fit, or
    # a Generate of their own.
    restore_window <- NULL

    # Whether "Play" is running. Drives the tick loop, the button label, and
    # locking the date-range slider and its step buttons (a manual drag
    # mid-playback is indistinguishable server-side from a tick).
    anim_playing <- shiny$reactiveVal(FALSE)

    # The curve's currently displayed window, as bin *indices* into epi_bins():
    # 0 means "not overridden", i.e. track whatever epi_bins() currently starts
    # or ends at. That sentinel is what makes a reset or a dataset/interval
    # change self-healing — every reader resolves 0 against the *current*
    # epi_bins() rather than a Date captured at some possibly-stale earlier
    # moment, so nothing has to be explicitly re-derived when the bins
    # underneath change; it already reads as "the full span" no matter what
    # the full span now is.
    #
    # These are the source of truth, NOT input$epi_daterange — updateSliderInput
    # only pushes a value to the client and does not update the input until the
    # browser echoes it back on a later flush. Reading the slider back to decide
    # the next step would race that round trip, exactly as documented on the
    # Map's own anim_idx. Tracking the window as plain server state sidesteps
    # it.
    win_start_idx <- shiny$reactiveVal(0L)
    win_end_idx <- shiny$reactiveVal(0L)

    # --- controls fitted to the data ----------------------------------------

    # Date variables the curve can run along: standard metadata first with the
    # collection date on top, then custom Date and Year variables.
    date_choices <- shiny$reactive(
      timeline_fields(profiles(), epi_plot$EPI_DATE_FIELD)
    )

    # The date variable on the x axis: the picked one while this data still has
    # it, otherwise the first holding any readable date, so a database whose
    # collection dates were never filled in opens on one that has dates.
    date_field <- shiny$reactive({
      fields <- date_choices()
      picked <- input$epi_date_field
      if (isTRUE(picked %in% fields)) {
        return(picked)
      }
      first_dated_field(viz_metadata(), fields) %||%
        (if (length(fields)) fields[[1]]) %||%
        epi_plot$EPI_DATE_FIELD
    })

    # The plotted date column's raw values, NULL when this data lacks it.
    date_values <- shiny$reactive({
      meta <- viz_metadata()
      f <- date_field()
      if (is.null(meta) || !nrow(meta) || !f %in% names(meta)) {
        return(NULL)
      }
      meta[[f]]
    })

    # Intervals the plotted date supports: a Year variable offers only "Year".
    allowed_intervals <- shiny$reactive({
      allowed <- available_granularities(date_values())
      epi_plot$EPI_INTERVALS[epi_plot$EPI_INTERVALS %in% allowed]
    })

    # The interval to bin by: the picked one if the plotted date supports it.
    # Switching to a Year variable reaches here before the rebuilt buttons do,
    # and a stale "Week" would bin every bare year away.
    current_interval <- function() {
      iv <- input$epi_interval
      if (isTRUE(iv %in% allowed_intervals())) iv else fitted_interval()
    }

    # The interval that suits this dataset: the finest one that keeps the curve
    # under EPI_MAX_BARS bars. A fixed default can't serve both a month-long
    # outbreak and a decade of surveillance — the same "Week" that reads well on
    # one draws 500 hairlines on the other.
    fitted_interval <- shiny$reactive({
      values <- date_values()
      if (is.null(values)) {
        return(INTERVAL_DEFAULT)
      }
      epi_plot$epi_default_interval(values)
    })

    # The x-axis picker. Rendered rather than updated: the panel enters the DOM
    # only once a database has loaded, and an update sent before then is lost.
    output$date_field_ui <- shiny$renderUI({
      render_info("visualization_epi date_field_ui")
      date_field_rebuild()
      fields <- date_choices()
      pending <- shiny$isolate(restore_date_field())
      if (!is.null(pending)) {
        restore_date_field(NULL)
      }
      if (!length(fields)) {
        return(shiny$div(
          class = "timeline-field timeline-field-empty",
          "No date variable in this database. Fill in collection dates under",
          "Database › Browse, or create a Date or Year variable under",
          "Custom Variables."
        ))
      }
      prof <- profiles()
      shiny$div(
        class = "timeline-field",
        field_select(
          ns,
          "epi_date_field",
          "Date axis",
          profiles = prof[match(fields, prof$field), , drop = FALSE],
          selected = if (isTRUE(pending %in% fields)) {
            pending
          } else {
            shiny$isolate(date_field())
          }
        )
      )
    })

    # A different date axis is a different curve: re-fit its interval and show
    # all of it, and say so at once if the new variable holds no dates. Only on
    # an actual change: date_field() re-evaluates with every metadata refresh.
    shown_date_field <- NULL
    # TRUE while a requested curve is withheld because its axis holds no dates.
    # The tab locks Generate once pressed, so only this lets a re-pick draw.
    awaiting_dates <- FALSE
    shiny$observeEvent(date_field(), {
      f <- date_field()
      if (is.null(shown_date_field) || identical(f, shown_date_field)) {
        shown_date_field <<- f
        return()
      }
      shown_date_field <<- f
      refit_interval()
      no_dates <- is.null(first_dated_field(shiny$isolate(viz_metadata()), f))
      if (isTRUE(shiny$isolate(generated())) && no_dates) {
        notify_no_dates()
        shinyjs::show(id = "viz_prompt")
        awaiting_dates <<- TRUE
        generated(FALSE)
      } else if (awaiting_dates && !no_dates) {
        draw_curve()
      }
    })

    # Why there is no curve: no date variable at all, or none of this one.
    notify_no_dates <- function() {
      fields <- shiny$isolate(date_choices())
      detail <- if (!length(fields)) {
        paste(
          "No dates in this database. Add collection dates under",
          "Database › Browse."
        )
      } else {
        paste0(
          "No valid dates in \"",
          field_label(shiny$isolate(date_field())),
          "\". Choose another date axis under Layout."
        )
      }
      shiny$showNotification(
        shiny$tagList(shiny$tags$b("Nothing to plot."), shiny$br(), detail),
        duration = 10,
        type = "warning"
      )
    }

    # Rebuilt only when the fitted answer itself changes (a new database, a
    # different isolate selection) or on reset, so a deliberate choice of
    # interval sticks through everything else the user does.
    #
    # This is a renderUI rather than an updateRadioGroupButtons for the reason
    # given on interval_ui's placeholder in the Time tab: the Epi panel is
    # inserted into the DOM only once a database has loaded, which is the same
    # moment the fit becomes known. An update sent then arrives before the
    # control exists and is silently dropped, leaving the buttons on their
    # declared default — a week's worth of hairlines over a decade of data.
    # Creating the control already carrying the right value has nothing to
    # lose. Restyled as radioGroupButtons (rather than the plain select this
    # used to be) to match the Map's own "Interval" control.
    output$interval_ui <- shiny$renderUI({
      render_info("visualization_epi interval_ui")
      interval_rebuild()
      # A reopened plot's saved interval, for one render, ahead of the fit. It
      # cannot be restored by an update either: restoring re-invalidates
      # fitted_interval() (the isolate selection it is fitted to has just been
      # written), so this output re-renders in the same flush and would put the
      # fitted answer back over the saved one. Consumed on read.
      pending <- shiny$isolate(restore_interval())
      if (!is.null(pending)) {
        restore_interval(NULL)
      }
      choices <- allowed_intervals()
      radioGroupButtons(
        ns("epi_interval"),
        "Interval",
        choices = choices,
        selected = if (isTRUE(pending %in% choices)) {
          pending
        } else {
          fitted_interval()
        },
        justified = TRUE,
        size = "sm"
      )
    })

    # Anything except the isolate id and the date being plotted is a candidate
    # variable. Splitting the curve by its own x axis draws one series per bar.
    mappable_fields <- shiny$reactive({
      meta <- viz_metadata()
      if (is.null(meta) || !length(names(meta))) {
        return(character())
      }
      setdiff(names(meta), c("isolate", date_field()))
    })

    # Every column's profile, for the variable picker and the mapping engine.
    profiles <- shiny$reactive({
      meta <- viz_metadata()
      if (is.null(meta) || !length(names(meta))) {
        return(NULL)
      }
      field_profiles() %||%
        field_profiles_of(
          meta,
          mlst_cols = attr(meta, "mlst_cols"),
          amr_cols = attr(meta, "amr_cols"),
          custom_cols = attr(meta, "custom_cols")
        )
    })

    # Fill the picker as soon as a database is loaded rather than waiting for a
    # Generate: until then it lists the placeholder names viz_helpers declares
    # it with — "Isolation Date", "Host", "Country" — which are not columns of
    # any real database.
    shiny$observeEvent(
      profiles(),
      {
        prof <- profiles()
        fields <- mappable_fields()
        shiny$req(!is.null(prof), nrow(prof), length(fields))
        update_field_select(
          session,
          "epi_layer_add",
          prof[prof$field %in% fields, , drop = FALSE]
        )
      },
      ignoreNULL = TRUE
    )

    # --- Variable mapping layers --------------------------------------------

    next_layer_id <- layer_id_source(epi_layer_seq)

    shiny$observeEvent(input$epi_layer_add, {
      field <- input$epi_layer_add
      shiny$req(nzchar(field %||% ""))
      # Clear the picker straight away so the same variable can be re-picked
      # after a delete, and so the selection cannot re-fire on a later flush.
      updateVirtualSelect(
        inputId = "epi_layer_add",
        session = session,
        selected = character(0)
      )

      # Checked here and not only when filling the picker: a restored plot and
      # a legacy snapshot both reach the layer list without going past the
      # control, and a curve split by its own x axis draws one series per bar.
      if (!isTRUE(field %in% mappable_fields())) {
        return()
      }
      layers <- epi_layers()
      if (layer_has_field(layers, field)) {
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
      epi_layers(c(layers, list(layer)))
    })

    # One delegated handler per action rather than one observer per row: an
    # observeEvent created inside renderUI is re-registered on every render, so
    # the ids push their own value into a single input instead.
    shiny$observeEvent(input$epi_layer_delete, {
      keep <- drop_layer(epi_layers(), input$epi_layer_delete)
      epi_layers(rebalance_layers(keep, profiles(), MEDIUM, viz_metadata()))
    })

    output$epi_layers_ui <- shiny$renderUI({
      render_info("visualization_epi epi_layers_ui")
      layer_cards(
        ns,
        epi_layers(),
        MEDIUM,
        "epi_layer_edit",
        "epi_layer_delete",
        empty_text = "No mapping yet - the curve is drawn as one series."
      )
    })

    editing <- shiny$reactiveVal(NULL)

    shiny$observeEvent(input$epi_layer_edit, {
      l <- find_layer(epi_layers(), input$epi_layer_edit)
      shiny$req(!is.null(l))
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

      # No "Show as" picker: the bar fill is the medium's only channel, so what
      # is left to decide is the palette and, for a date, its grouping.
      shiny$showModal(shiny$modalDialog(
        title = paste("Mapping:", l$title),
        size = "m",
        easyClose = TRUE,
        if (is_date_profile(prof)) {
          granularity_select(
            ns,
            "epi_layer_granularity",
            l$granularity,
            label = "Group dates by",
            values = values
          )
        },
        layer_color_controls(
          ns,
          "epi_layer",
          l,
          epi_layers(),
          viz_metadata(),
          categories = cats,
          drawn = {
            lv <- as.character(shown)
            lv[is.na(lv) | !nzchar(trimws(lv))] <- epi_plot$EPI_UNKNOWN_LABEL
            lv <- epi_plot$epi_strata_levels(lv)
            epi_plot$epi_palette(lv, epi_plot$epi_fit_scale(l$palette, length(lv)))
          },
          reserved = epi_plot$EPI_UNKNOWN_LABEL
        ),
        footer = shiny$tagList(
          shiny$modalButton("Cancel"),
          shiny$actionButton(ns("epi_layer_apply"), "Apply")
        )
      ))
    })

    shiny$observeEvent(input$epi_layer_apply, {
      id <- editing()
      shiny$req(!is.null(id))
      layers <- lapply(epi_layers(), function(l) {
        if (!identical(l$id, id)) {
          return(l)
        }
        l <- read_layer_colors(input, "epi_layer", l, viz_metadata())
        l <- set_layer_granularity(
          l,
          input$epi_layer_granularity,
          viz_metadata()[[l$field]]
        )
        # Pinned: rebalance_layers() rebuilds automatic layers from scratch and
        # would discard the palette just chosen.
        l$auto <- FALSE
        l
      })
      epi_layers(rebalance_layers(layers, profiles(), MEDIUM, viz_metadata()))
      editing(NULL)
      shiny$removeModal()
    })

    # The mapping the curve is drawn with, or NULL for a single-series curve.
    # Every reader goes through this rather than reaching into the list.
    mapped_layer <- function() {
      layers <- epi_layers()
      if (length(layers)) layers[[1]] else NULL
    }

    # The field the curve splits by, as build_epi_data wants it: a length-0
    # vector when nothing is mapped.
    stratify_selected <- function() {
      l <- mapped_layer()
      if (is.null(l)) character() else l$field
    }

    # The metadata as the builder should see it: a mapped date grouped into the
    # layer's calendar interval, everything else untouched. The plotted date
    # axis has its own interval control and is not affected.
    stratified_meta <- function(meta) {
      l <- mapped_layer()
      if (is.null(l) || is.null(l$granularity)) {
        return(meta)
      }
      meta[[l$field]] <- as.character(
        bin_date_values(meta[[l$field]], l$granularity)
      )
      meta
    }

    # The palette the mapping carries, fitted to how many strata it actually
    # produces. The engine picks a palette off the variable's profile, which
    # counts every value in the database; the curve draws only the isolates in
    # this plot, so a tabulated palette can still come up short here.
    epi_col_scale <- function() {
      l <- mapped_layer()
      if (is.null(l)) COL_SCALE_DEFAULT else l$palette %||% COL_SCALE_DEFAULT
    }

    # The single-series swatch has no effect once a mapping colours the bars,
    # so it is hidden rather than left as a dead control (see the Colors tab).
    shiny$observe({
      shinyjs::toggle(
        id = "epi_single_color_wrap",
        condition = is.null(mapped_layer())
      )
    })

    # --- reset --------------------------------------------------------------

    # Reset settings: restore every control in this engine's own sidebar to its
    # coded default, and drop the state that is not a control at all -- the
    # mapping, the annotations, and wherever playback had got to.
    #
    # The catalogue (EPI_CONTROLS / epi_control_defaults() above) is what makes
    # that complete. This used to be shinyjs::reset() plus a hand-written patch
    # list, which returned the sliders and switches and silently left all three
    # pickerInputs -- plot mode, the moving average's alignment and the
    # annotation type -- exactly as the reader had set them. See the reference
    # at the top of viz_helpers.R for which widget families that helper cannot
    # reach and why.
    #
    # The interval buttons and the date-range slider are server-rendered, so
    # there is no value to send them: bumping their counter rebuilds both,
    # which re-applies the fit and rewinds the window to the whole span.
    reset_epi_settings <- function() {
      restore_window <<- NULL
      annotations(epi_plot$empty_epi_annotations())
      anim_playing(FALSE)
      win_start_idx(0L)
      win_end_idx(0L)
      # The mapping is reactiveVal state, not an input; the seq goes back to
      # zero with it, which is safe only because no card survives to address an
      # id that will be handed out again.
      epi_layers(list())
      epi_layer_seq(0L)

      apply_controls(session, epi_control_defaults(), EPI_CONTROLS)
      # Overrides the Sys.Date() the catalogue just applied above: reset
      # should still land the composer on this curve's own span, not today.
      d <- anno_date_defaults()
      shiny$updateDateInput(session, "epi_anno_start", value = d$start)
      shiny$updateDateInput(session, "epi_anno_end", value = d$end)
      text_size_mirror(TEXT_SIZE_DEFAULT)
      print_mirror$set(epi_control_defaults())
      # Back to the axis the data opens on.
      restore_date_field(first_dated_field(
        shiny$isolate(viz_metadata()),
        shiny$isolate(date_choices())
      ))
      date_field_rebuild(shiny$isolate(date_field_rebuild()) + 1L)
      refit_interval()
      # For the aspect ratio the default *is* the fit: ASPECT_DEFAULT is only
      # what the slider holds before a curve exists.
      refit_aspect()
    }

    on_confirmed_reset(
      input,
      session,
      reset_epi_settings,
      "Mapped variables and timeline annotations are removed with the rest."
    )

    # Re-fit the interval to the span this data covers and rewind the window to
    # all of it. Both controls are server-rendered (interval_ui, daterange_ui),
    # so this is a rebuild rather than an update: the fit is applied as they are
    # created, which is the only way it reaches a control the browser has not
    # built yet.
    refit_interval <- function() {
      win_start_idx(0L)
      win_end_idx(0L)
      interval_rebuild(shiny$isolate(interval_rebuild()) + 1L)
    }

    # Auto-fit: put the interval back to the one this dataset's date span
    # actually calls for, and show all of it.
    #
    # It exists because the interval is the one thing about an epi curve that
    # has a right answer the engine can work out -- the finest bin that keeps
    # the curve under EPI_MAX_BARS -- and it is also the reader's to override.
    # An override goes stale the moment the isolate selection changes: "Day"
    # over a decade is five hundred hairlines, and nothing in the panel says
    # which of the four buttons to press instead. Colours, the mapping and the
    # annotations are deliberate choices and are left alone.
    shiny$observeEvent(input$auto_fit, {
      bins <- epi_bins()
      if (length(bins) < 2L) {
        shiny$showNotification(
          "Generate a curve first \u2014 there is nothing to fit yet.",
          type = "warning"
        )
        return()
      }
      restore_window <<- NULL
      refit_interval()
      # The text size and the print target are what the fit is made for, and
      # stay as the reader set them.
      refit_aspect()
      shiny$showNotification(
        sprintf(
          "Interval and aspect ratio fitted to this data (%s).",
          names(epi_plot$EPI_INTERVALS)[
            match(fitted_interval(), epi_plot$EPI_INTERVALS)
          ]
        ),
        type = "message",
        duration = 5
      )
    })

    # --- annotations -------------------------------------------------------

    shiny$observeEvent(input$epi_add_anno, {
      label <- trimws(input$epi_anno_label %||% "")
      if (!nzchar(label)) {
        shiny$showNotification(
          "Give the annotation a label first.",
          type = "warning"
        )
        return()
      }
      is_period <- identical(input$epi_anno_type, ANNO_PERIOD)
      start <- input$epi_anno_start
      end <- if (is_period) input$epi_anno_end else as.Date(NA)

      if (is_period && end < start) {
        shiny$showNotification(
          "The annotation's end date is before its start date.",
          type = "warning"
        )
        return()
      }
      # Two annotations covering exactly the same span can never be told apart
      # on the plot, however they are drawn — so refuse the duplicate rather
      # than stack a second, unreadable copy on top of the first. (Merely
      # *overlapping* spans are fine: epi_annotation_lanes gives each its own
      # lane.)
      if (.is_duplicate(annotations(), input$epi_anno_type, start, end)) {
        shiny$showNotification(
          "That exact period is already annotated.",
          type = "warning"
        )
        return()
      }

      annotations(rbind(
        annotations(),
        data.frame(
          # Unique per row; the delete handler keys on it.
          id = paste0("a", as.integer(Sys.time()), "_", nrow(annotations())),
          type = input$epi_anno_type,
          start = start,
          end = end,
          label = label,
          color = input$epi_anno_color %||% ANNO_COLOR_DEFAULT,
          stringsAsFactors = FALSE
        )
      ))
      shiny$updateTextInput(session, "epi_anno_label", value = "")
    })

    shiny$observeEvent(input$epi_clear_anno, {
      annotations(epi_plot$empty_epi_annotations())
    })

    # One delegated handler for every row's delete button, rather than
    # registering an observer per row: dynamically created observeEvent()s would
    # be re-registered on every annotations() change (each render adds another
    # observer for ids that already have one), so the button ids instead push
    # their own id into a single input.
    shiny$observeEvent(input$anno_delete, {
      annotations(
        annotations()[annotations()$id != input$anno_delete, , drop = FALSE]
      )
    })

    output$active_annotations_ui <- shiny$renderUI({
      df <- annotations()
      if (!nrow(df)) {
        return(shiny$div(
          class = "text-muted fst-italic mb-2 epi-anno-empty",
          "No active annotations."
        ))
      }
      shiny$div(
        lapply(seq_len(nrow(df)), function(i) {
          anno <- df[i, ]
          is_period <- identical(anno$type, ANNO_PERIOD) && !is.na(anno$end)
          color <- if (
            "color" %in% names(anno) && !is.na(anno$color) && nzchar(anno$color)
          ) {
            anno$color
          } else {
            ANNO_COLOR_DEFAULT
          }
          subtitle <- if (is_period) {
            paste(
              format(anno$start, "%d %b %Y"),
              "–",
              format(anno$end, "%d %b %Y")
            )
          } else {
            format(anno$start, "%d %b %Y")
          }
          shiny$div(
            class = paste(
              "card p-2 mb-2 d-flex flex-row align-items-center",
              "justify-content-between epi-anno-card"
            ),
            # The annotation's own colour, drawn as a left stripe by
            # .epi-anno-card so the list mirrors what is on the curve. Passed as
            # a CSS custom property — the only per-row value the stylesheet needs.
            style = sprintf("--epi-anno-stripe: %s;", color),
            shiny$div(
              class = "epi-anno_body",
              shiny$div(
                class = "epi-anno_label",
                title = anno$label,
                anno$label
              ),
              shiny$div(
                class = "epi-anno_meta",
                paste(
                  if (is_period) "Time period" else "Timestamp",
                  "|",
                  subtitle
                )
              )
            ),
            shiny$tags$button(
              type = "button",
              class = "btn btn-sm epi-anno_delete",
              title = "Remove annotation",
              `aria-label` = paste("Remove annotation", anno$label),
              onclick = sprintf(
                "Shiny.setInputValue('%s', %s, {priority: 'event'})",
                ns("anno_delete"),
                toJSON(anno$id, auto_unbox = TRUE)
              ),
              shiny$icon("xmark")
            )
          )
        })
      )
    })

    # --- data --------------------------------------------------------------

    # The binned curve. Gated on Generate having been pressed once (so the
    # engine still opens on the "press Generate" prompt like its siblings), but
    # reactive to the data controls thereafter: binning 341 isolates is
    # microseconds, and making the interval/stratification wait for another
    # Generate press made them look broken — the tick labels moved but the bars
    # didn't, because only the axis format was live.
    epi_data <- shiny$reactive({
      shiny$req(generated())
      meta <- viz_metadata()
      shiny$req(!is.null(meta), nrow(meta) > 0)
      epi_plot$build_epi_data(
        stratified_meta(meta),
        date_field(),
        stratify_selected(),
        current_interval()
      )
    })

    # How many isolates the curve leaves out for want of a readable date at the
    # current interval, pinned to the bottom of the left sidebar (setup_ui()).
    # Live with the interval, so it never describes a curve no longer drawn.
    output$epi_status_ui <- shiny$renderUI({
      if (!isTRUE(generated())) {
        return(NULL)
      }
      dropped <- attr(epi_data(), "dropped") %||% 0L
      if (dropped == 0L) {
        return(shiny$div(
          class = "mt-2 small text-success",
          shiny$icon("circle-check"),
          " All isolates plotted"
        ))
      }
      tooltip(
        shiny$div(
          class = "mt-2 small text-warning",
          shiny$icon("triangle-exclamation"),
          sprintf(
            " %d isolate%s not plotted",
            dropped,
            if (dropped == 1L) "" else "s"
          )
        ),
        sprintf(
          paste(
            "No \"%s\" readable at this interval",
            "(a date known only to the year shows by year)."
          ),
          field_label(date_field())
        ),
        placement = "top"
      )
    })

    # The bins playback walks.
    epi_bins <- shiny$reactive(epi_plot$epi_bins(epi_data()))

    # First and last date actually collected. Not range(epi_bins()): a bin is
    # named by its first day, so the last bin's name trails the last collection
    # date by up to an interval.
    epi_extent <- shiny$reactive(epi_plot$epi_date_range(epi_data()))

    # The annotation composer's date fields, worked out from the loaded
    # curve rather than fixed: "today" means nothing once historic isolate
    # collection dates are what's plotted. Start lands on the span's
    # midpoint (a reasonable first guess for a period), end on its last
    # collected date. Falls back to today before any curve exists yet,
    # matching the static dateInput values in epi_controls().
    anno_date_defaults <- function() {
      if (!isTRUE(shiny$isolate(generated()))) {
        return(list(start = Sys.Date(), end = Sys.Date()))
      }
      rng <- shiny$isolate(epi_extent())
      if (anyNA(rng)) {
        return(list(start = Sys.Date(), end = Sys.Date()))
      }
      mid <- rng[1] + round(as.numeric(diff(rng)) / 2)
      list(start = mid, end = rng[2])
    }

    # A freshly generated (or regenerated) curve re-lands the annotation
    # composer on its own span -- see anno_date_defaults().
    shiny$observeEvent(epi_extent(), {
      d <- anno_date_defaults()
      shiny$updateDateInput(session, "epi_anno_start", value = d$start)
      shiny$updateDateInput(session, "epi_anno_end", value = d$end)
    })

    # Generate for this engine; a curve withheld for want of dates is kept
    # asked for, so picking a dated axis afterwards draws it (see the date-axis
    # observer) rather than leaving the reader on a Generate the tab has locked.
    shiny$observeEvent(generate(), {
      if (!identical(plot_type(), "Epi")) {
        return()
      }
      keep <- keep_layout
      keep_layout <<- FALSE
      draw_curve(refit = !keep)
    })

    # Bin the curve and publish it, or say why there is nothing to draw. Only
    # called from observeEvent handlers, which already run isolated.
    draw_curve <- function(refit = TRUE) {
      meta <- viz_metadata()
      if (is.null(meta) || !nrow(meta)) {
        shiny$showNotification("No isolate metadata to plot.", type = "warning")
        end_plot_loading()
        return()
      }

      binned <- tryCatch(
        epi_plot$build_epi_data(
          stratified_meta(meta),
          date_field(),
          stratify_selected(),
          current_interval()
        ),
        error = function(e) {
          shiny$showNotification(
            paste("Epi curve failed:", conditionMessage(e)),
            type = "error"
          )
          NULL
        }
      )

      if (is.null(binned) || !nrow(binned)) {
        # An empty collection-date column is the common case for a freshly typed
        # database (the field is only ever filled in by hand), so point at where
        # dates get filled in, or at another date axis, rather than just
        # reporting the curve is empty.
        notify_no_dates()
        # No plot will render, so the paint that normally ends the loading
        # overlay and the UI hold never comes — end both now. The click also
        # hid the prompt, which generated() staying FALSE never re-shows.
        end_plot_loading()
        shinyjs::show(id = "viz_prompt")
        awaiting_dates <<- TRUE
        generated(FALSE)
        return()
      }

      awaiting_dates <<- FALSE
      generated(TRUE)
      # Not for the Generate redrawing a reopened plot, which keeps its ratio
      # and its date window.
      if (refit) {
        restore_window <<- NULL
        refit_aspect()
      } else {
        # The bins may already stand from before this Generate, in which case
        # the epi_bins() observer does not run again to apply the window.
        apply_restore_window(tryCatch(epi_bins(), error = or_log("Binning the epi curve")))
      }
    }

    # --- playback ------------------------------------------------------------

    # Resolve a possibly-0 (sentinel) index against the CURRENT bins, clamped
    # into range. Centralised because every reader — the slider, the step
    # buttons, Play, the plot itself — needs this same "0 means the natural
    # end of that side" resolution, and none of them should be trusted to
    # re-derive it slightly differently.
    resolve_idx <- function(idx, bins, default) {
      if (idx < 1L || idx > length(bins)) default else idx
    }

    # What the slider shows for the window of bins [s, e]. The handles are
    # labelled in collected-date terms rather than bin-identity terms: the left
    # one is bin s's first day (or the first collection date, when s is the
    # opening bin), the right one the last day bin e covers (or the last
    # collection date). Labelling the right handle bins[e] instead reported the
    # span as ending up to an interval early — 2020-12-01 for data collected
    # through 2020-12-12.
    slider_bounds <- function(s, e) {
      bins <- shiny$isolate(epi_bins())
      rng <- shiny$isolate(epi_extent())
      interval <- shiny$isolate(current_interval())
      lo <- bins[s]
      hi <- epi_plot$bin_end_date(bins[e], interval)
      if (!is.na(rng[1])) {
        lo <- max(lo, rng[1])
      }
      if (!is.na(rng[2])) {
        hi <- min(hi, rng[2])
      }
      c(lo, hi)
    }

    win_start_date <- shiny$reactive({
      bins <- epi_bins()
      shiny$req(length(bins) >= 1)
      bins[resolve_idx(win_start_idx(), bins, 1L)]
    })
    win_end_date <- shiny$reactive({
      bins <- epi_bins()
      shiny$req(length(bins) >= 1)
      bins[resolve_idx(win_end_idx(), bins, length(bins))]
    })

    # The date-range slider. Rendered server-side, like interval_ui, because
    # its bounds are this dataset's collected extent — not known until the data
    # exists, and re-derived (via epi_bins()) whenever the interval changes.
    # Goes through slider_bounds() rather than raw bin indices so a rebuild
    # (reset, or a genuinely new bin set) always bakes in "the full span"
    # without needing its own special-cased default.
    #
    # The window indices are read under isolate(), NOT as live
    # dependencies. That is what makes playback flicker-free: the tick loop
    # advances win_end_idx() every frame, and if this renderUI depended on it
    # the whole slider uiOutput would re-render each tick — the browser draws
    # the "recalculating" grey overlay over an output while it rebuilds, which
    # is exactly the defective flashing that was showing. The only things that
    # SHOULD rebuild this control are structural (a new bin set, or a reset —
    # interval_rebuild()/epi_bins()), and on every one of those the window has
    # just been rewound to the full span anyway, so an isolated read still bakes
    # in the correct value. Live window moves (stepping, playback) reach the
    # slider through updateSliderInput instead, never a re-render.
    output$daterange_ui <- shiny$renderUI({
      render_info("visualization_epi daterange_ui")
      interval_rebuild()
      bins <- epi_bins()
      shiny$req(length(bins) >= 2)
      full <- slider_bounds(1L, length(bins))
      win_value <- shiny$isolate(slider_bounds(
        resolve_idx(win_start_idx(), bins, 1L),
        resolve_idx(win_end_idx(), bins, length(bins))
      ))
      shiny$div(
        class = "custom-slider date-slider",
        # Covered while Play is running (see the anim_playing observer): the
        # window is narrated by the on-plot reveal, and the slider stays where
        # it was until the run ends.
        id = ns("daterange_slider_wrap"),
        shiny$sliderInput(
          ns("epi_daterange"),
          NULL,
          min = full[1],
          max = full[2],
          value = win_value,
          step = epi_plot$bin_width_days(
            current_interval()
          ),
          timeFormat = "%Y-%m-%d"
        ),
        shiny$div(
          class = "date-slider_cover",
          shiny$icon("circle-notch", class = "fa-spin"),
          shiny$span("Animating…")
        )
      )
    })

    # A fresh bin set (new database, changed interval) rewinds to fully
    # revealed and stops any playback that was running against the old bins.
    shiny$observeEvent(epi_bins(), {
      anim_playing(FALSE)
      if (!apply_restore_window(epi_bins())) {
        win_start_idx(0L)
        win_end_idx(0L)
      }
    })

    # A reopened plot's saved window, snapped to `bins` the way a drag is, for
    # as long as the reader has not moved on (see restore_window). Whether
    # there was one to apply.
    apply_restore_window <- function(bins) {
      win <- restore_window
      if (is.null(win) || length(bins) < 2L) {
        return(FALSE)
      }
      s <- max(1L, findInterval(win[1], bins))
      e <- max(s, findInterval(win[2], bins))
      win_start_idx(s)
      win_end_idx(e)
      shiny$updateSliderInput(
        session,
        "epi_daterange",
        value = slider_bounds(s, e)
      )
      TRUE
    }

    # Dragging either handle sets the window — but only when a tick isn't
    # already driving it, or the echo of our own update would fight the loop.
    # A Date slider's drag granularity is in whole days even when the bin
    # interval is coarser (a month isn't a fixed number of days), so the
    # dragged value is snapped to its nearest bin rather than trusted exactly.
    shiny$observeEvent(input$epi_daterange, {
      if (isTRUE(anim_playing())) {
        return(invisible(NULL))
      }
      bins <- shiny$isolate(epi_bins())
      if (!length(bins)) {
        return(invisible(NULL))
      }
      restore_window <<- NULL
      vals <- input$epi_daterange
      # The bin a dropped handle lands *inside*. Nearest-bin-start would round
      # a right handle sitting on a bin's last day into the next bin.
      snap <- function(d) max(1L, findInterval(as.Date(d), bins))
      win_start_idx(snap(vals[1]))
      win_end_idx(snap(vals[2]))
    })

    step_start_by <- function(delta) {
      bins <- shiny$isolate(epi_bins())
      if (length(bins) < 1) {
        return(invisible(NULL))
      }
      s <- resolve_idx(shiny$isolate(win_start_idx()), bins, 1L)
      e <- resolve_idx(shiny$isolate(win_end_idx()), bins, length(bins))
      nxt <- min(max(s + delta, 1L), e)
      win_start_idx(nxt)
      shiny$updateSliderInput(
        session,
        "epi_daterange",
        value = slider_bounds(nxt, e)
      )
    }
    step_end_by <- function(delta) {
      bins <- shiny$isolate(epi_bins())
      if (length(bins) < 1) {
        return(invisible(NULL))
      }
      s <- resolve_idx(shiny$isolate(win_start_idx()), bins, 1L)
      e <- resolve_idx(shiny$isolate(win_end_idx()), bins, length(bins))
      nxt <- max(min(e + delta, length(bins)), s)
      win_end_idx(nxt)
      shiny$updateSliderInput(
        session,
        "epi_daterange",
        value = slider_bounds(s, nxt)
      )
    }
    shiny$observeEvent(input$epi_step_start_prev, step_start_by(-1L))
    shiny$observeEvent(input$epi_step_start_next, step_start_by(1L))
    shiny$observeEvent(input$epi_step_end_prev, step_end_by(-1L))
    shiny$observeEvent(input$epi_step_end_next, step_end_by(1L))

    # Play reveals the window's bins one after another from the start handle to
    # the end handle. The whole run is prepared once, here, and handed to the
    # browser (app/js/viz-anim.js), which plays it on its own clock, so no frame
    # waits on the server and the curve never re-renders mid-run. A
    # pressed-again Play pauses where the run has got to.
    #
    # Wherever every frame shares one layout — the fixed date axis — a run is
    # just two renders, the window with nothing revealed and fully revealed,
    # and the browser wipes from one to the other, a continuous sweep rather
    # than a step per bin; the cumulative lines' end labels, which follow the
    # newest bin, are drawn by the browser on top. Where the layout moves with
    # the window (the zoomed axis), every frame is rendered up front and played
    # as a flipbook.

    # Id of the latest run; the browser's reports name the run they are about.
    last_run <- 0L
    # The run the browser is still playing, dropped if playback stops from here.
    open_run <- NULL
    # The latest run's first and last bin index.
    run_window <- NULL
    # What the latest run was drawn from, its window aside.
    run_picture <- NULL

    # The curve's inputs with the window taken out: what a run's images show.
    without_window <- function(p) {
      p$opts$reveal_from <- NULL
      p$opts$reveal_to <- NULL
      p
    }

    # Sends one playback command to the browser's player.
    send_anim <- function(cmd, ...) {
      session$sendCustomMessage(
        "pt-epi-anim",
        list(
          cmd = cmd,
          output = ns("epi_plot"),
          stage = ns("plot_stage"),
          input = ns("anim_event"),
          run = last_run,
          ...
        )
      )
    }

    # The curve `p` with bins `from` to `to` revealed, built at its layout.
    # `label_room` set: built without the end-of-line labels the layout made
    # room for (the browser draws them), its y axis reaching that far below 0.
    reveal_frame <- function(p, from, to, label_room = NULL) {
      opts <- modifyList(p$opts, list(reveal_from = from, reveal_to = to))
      lay <- epi_plot$epi_layout(
        p$data,
        c(
          opts,
          list(
            width_in = epi_plot$EPI_CANVAS_IN,
            aspect = p$aspect,
            text_scale = text_scale_percent(p$text_size)
          )
        )
      )
      drawn <- lay
      if (!is.null(label_room)) {
        drawn$end_drawn <- FALSE
        opts$end_label_room <- label_room
      }
      list(
        plot = epi_plot$build_epi_ggplot(p$data, c(opts, list(layout = drawn))),
        lay = lay,
        opts = opts
      )
    }

    # The end-of-line labels of a wipe over bins s to e, drawn by the browser so
    # they glide with the line ends instead of jumping a bin at a time: each
    # stratum's height in every frame (image fractions from the top, NA where it
    # has none yet), kept inside the axis room the run holds; its colour, the
    # text size and the gap to the line end.
    wipe_labels <- function(p, bins, s, e, lay, geom, room) {
      cats <- epi_plot$epi_strata_levels(p$data$stratum)
      y <- lapply(s:e, function(k) {
        opts <- modifyList(
          p$opts,
          list(reveal_from = bins[s], reveal_to = bins[k], end_label_room = room)
        )
        ends <- epi_plot$epi_end_labels(p$data, opts, lay)$positions
        at <- ends$y_label[match(cats, ends$stratum)]
        I(geom$panel_y[1] + (geom$y_range[2] - at) / diff(geom$y_range) * diff(geom$panel_y))
      })
      day_frac <- diff(geom$panel) / diff(geom$x_range)
      list(
        text = I(cats),
        colour = I(unname(geom$colour_of(cats))),
        y = y,
        size_px = lay$end_pt / 72 * geom$res,
        gap = epi_plot$EPI_LABEL_GAP_IN / lay$day_in * day_frac
      )
    }

    # Renders what one run of bins s to e plays: for a wipe the first and the
    # last frame and where each bin ends across them (fractions of the image
    # width), for a flipbook one image per bin.
    prepare_run <- function(p, bins, s, e) {
      if (isTRUE(p$opts$fixed_axis)) {
        files <- c(tempfile(fileext = ".png"), tempfile(fileext = ".png"))
        # Cumulative lines with their end labels: the images leave the labels
        # out and share the axis the last frame's labels need.
        full <- reveal_frame(p, bins[s], bins[e])
        room <- if (isTRUE(full$lay$end_drawn)) {
          epi_plot$epi_end_labels(p$data, full$opts, full$lay)$bottom_room
        }
        if (!is.null(room)) {
          full <- reveal_frame(p, bins[s], bins[e], label_room = room)
        }
        # The run opens on its first bin alone, as the old stepped Play did. A
        # window revealing nothing at all would also drop the legend keys the
        # moving average and cumulative lines add, and shift the layout.
        first <- reveal_frame(p, bins[s], bins[s], label_room = room)
        geom <- render_canvas_png_panel(
          first$plot,
          files[1],
          first$lay$width_in,
          first$lay$height_in
        )
        render_canvas_png(full$plot, files[2], full$lay$width_in, full$lay$height_in)
        # A bin's bars run from its start to its start plus its calendar width,
        # so the wipe stops at every bin's start and the last bin's end. It
        # starts at the first bin's start although that bin's bars are in both
        # images: the cumulative and moving-average lines begin inside it.
        edges <- as.numeric(c(
          bins[s:e],
          bins[e] + epi_plot$exact_bin_widths(bins[e], p$opts$interval)
        ))
        frac <- geom$panel[1] +
          (edges - geom$x_range[1]) / diff(geom$x_range) * diff(geom$panel)
        return(list(
          kind = "wipe",
          urls = serve_images(session, "epi_anim", files),
          edges = frac,
          labels = if (!is.null(room)) wipe_labels(p, bins, s, e, full$lay, geom, room)
        ))
      }
      # Named here, not in the workers: forked processes share one random
      # state and would pick the same temporary names.
      files <- vapply(s:e, function(k) tempfile(fileext = ".png"), character(1))
      render_frames(
        seq_along(files),
        function(i) {
          frame <- reveal_frame(p, bins[s], bins[s + i - 1L])
          render_canvas_png(frame$plot, files[i], frame$lay$width_in, frame$lay$height_in)
          files[i]
        },
        progress = function(done) send_anim("progress", value = done)
      )
      list(kind = "frames", urls = serve_images(session, "epi_anim", files))
    }

    shiny$observeEvent(input$epi_play, {
      if (isTRUE(anim_playing())) {
        open_run <<- NULL
        send_anim("pause")
        anim_playing(FALSE)
        return(invisible(NULL))
      }
      p <- shiny$isolate(plot_inputs())
      bins <- shiny$isolate(epi_bins())
      shiny$req(p, length(bins) >= 2)
      s <- resolve_idx(shiny$isolate(win_start_idx()), bins, 1L)
      e <- resolve_idx(shiny$isolate(win_end_idx()), bins, length(bins))
      shiny$req(e > s)
      last_run <<- last_run + 1L
      send_anim("prepare")
      run <- tryCatch(prepare_run(p, bins, s, e), error = function(err) err)
      if (inherits(run, "error")) {
        send_anim("abort")
        shiny$showNotification(
          paste("The animation could not be prepared:", conditionMessage(run)),
          type = "error"
        )
        return(invisible(NULL))
      }
      run_window <<- c(s, e)
      run_picture <<- without_window(p)
      open_run <<- last_run
      send_anim(
        "play",
        kind = run$kind,
        urls = I(run$urls),
        # A flipbook has no wipe stops.
        edges = if (!is.null(run$edges)) I(run$edges),
        labels = run$labels,
        step_ms = STEP_MS
      )
      anim_playing(TRUE)
    })

    # The browser's report that a run ended: played to the end, or stopped by
    # Pause at a bin. The window takes the bin it stopped at, and the browser
    # keeps its last frame up until the curve has re-rendered to match.
    shiny$observeEvent(input$anim_event, {
      ev <- input$anim_event
      if (!identical(as.integer(ev$run), last_run) || is.null(run_window)) {
        return(invisible(NULL))
      }
      open_run <<- NULL
      anim_playing(FALSE)
      s <- run_window[1]
      e <- run_window[2]
      k <- min(max(s + as.integer(ev$bins %||% 0L) - 1L, s), e)
      moved <- k != resolve_idx(shiny$isolate(win_end_idx()), shiny$isolate(epi_bins()), e)
      if (moved) {
        win_start_idx(s)
        win_end_idx(k)
        shiny$updateSliderInput(session, "epi_daterange", value = slider_bounds(s, k))
      }
      send_anim("release", wait = moved)
    })

    # A change to anything the curve is drawn from but its window ends the run:
    # the browser is playing images of the curve as it was.
    shiny$observeEvent(plot_inputs(), {
      if (isTRUE(anim_playing()) && !identical(without_window(plot_inputs()), run_picture)) {
        anim_playing(FALSE)
      }
    })

    shiny$observeEvent(anim_playing(), {
      playing <- isTRUE(anim_playing())
      # Stopped from here (a new bin set, a reset, a changed curve): drop the
      # run the browser is still playing.
      if (!playing && !is.null(open_run)) {
        open_run <<- NULL
        send_anim("abort")
      }
      shiny$updateActionButton(
        session,
        "epi_play",
        label = if (playing) "Pause" else "Play",
        icon = shiny$icon(if (playing) "pause" else "play")
      )
      # Lock every other Time control for the duration of playback: a drag,
      # step, interval switch or axis-zoom toggle mid-run would redraw or rebin
      # the curve the browser is playing images of. Play itself stays live so
      # it can pause.
      shinyjs::toggleState("epi_daterange", condition = !playing)
      shinyjs::toggleState("epi_step_start_prev", condition = !playing)
      shinyjs::toggleState("epi_step_start_next", condition = !playing)
      shinyjs::toggleState("epi_step_end_prev", condition = !playing)
      shinyjs::toggleState("epi_step_end_next", condition = !playing)
      shinyjs::toggleState("epi_interval", condition = !playing)
      shinyjs::toggleState("epi_zoom_axis", condition = !playing)
      # Hide the flickering slider behind its cover (see daterange_ui).
      shinyjs::toggleClass(
        id = "daterange_slider_wrap",
        class = "date-slider--playing",
        condition = playing
      )
    })

    # --- plot ----------------------------------------------------------------

    # Every option the curve is drawn with except its layout. Read by both the
    # layout and the build, so the two solve the same figure.
    plot_opts <- function() {
      list(
        mode = mode_for(),
        col_scale = epi_col_scale(),
        col_layer = mapped_layer(),
        single_color = input$epi_single_color %||% SINGLE_COLOR_DEFAULT,
        cumulative_color = input$epi_cumulative_color %||%
          CUMULATIVE_COLOR_DEFAULT,
        background = input$epi_background_color %||% BACKGROUND_DEFAULT,
        text_color = input$epi_text_color %||% TEXT_COLOR_DEFAULT,
        interval = current_interval(),
        # The default axis keeps its wording; any other names its variable.
        x_title = if (!identical(date_field(), epi_plot$EPI_DATE_FIELD)) {
          field_label(date_field())
        },
        square = square_for(),
        fixed_axis = !isTRUE(input$epi_zoom_axis),
        label_ends = isTRUE(input$epi_label_ends),
        show_x_label = isTRUE(input$epi_show_x_label),
        show_cumulative = show_cumulative_for(),
        show_moving_avg = show_moving_avg_for(),
        moving_avg_window = input$epi_moving_avg_window %||%
          epi_plot$EPI_MOVING_AVG_WINDOW_DEFAULT,
        moving_avg_align = input$epi_moving_avg_align %||%
          MOVING_AVG_ALIGN_DEFAULT,
        moving_avg_color = input$epi_moving_avg_color %||%
          MOVING_AVG_COLOR_DEFAULT,
        annos = annotations(),
        print = print_mirror$target(),
        reveal_from = win_start_date(),
        reveal_to = win_end_date()
      )
    }

    # Everything the curve is drawn from, resolved: the binned data, every
    # drawing option, and the aspect and text size it is laid out at.
    plot_source <- shiny$reactive({
      binned <- epi_data()
      shiny$req(nrow(binned) > 0)
      list(
        generation = generate(),
        data = binned,
        opts = plot_opts(),
        # NULL while the aspect follows the fit: the layout then fits it itself,
        # so a curve whose fit changes is drawn once, at the new fit, rather
        # than first at the old ratio and again once the slider has caught up.
        aspect = if (isTRUE(aspect_follows_fit())) NULL else aspect_mirror(),
        text_size = text_size_mirror()
      )
    })

    # The curve's inputs as last published, republished only when they differ
    # from what was drawn.
    #
    # Built straight from the controls, one Generate drew the curve up to four
    # times: the interval, date-axis and date-range controls are renderUI
    # output, and each one mounting reports its value back in a flush of its
    # own, re-running date_field(), current_interval() or the window - each to
    # the same answer, each a full redraw. Settled and value-compared, as the
    # AMR's and the Tree's `plot_inputs` are, no echo can redraw it.
    #
    # `generation` keeps a Generate that changes nothing visible: the loading
    # overlay comes down on the plot's value event, so a re-confirmed identical
    # selection must still draw. priority: the barrier settles before outputs
    # are recalculated in the same flush.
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

    # The curve's canvas and every size on it, solved once for the published
    # inputs (see epi_plot$epi_layout()). The canvas is a physical size, never
    # the width the browser reports, so the preview, the export and a saved
    # Analysis are one drawing.
    epi_layout <- shiny$reactive({
      p <- shiny$req(plot_inputs())
      epi_plot$epi_layout(
        p$data,
        c(
          p$opts,
          list(
            width_in = epi_plot$EPI_CANVAS_IN,
            aspect = p$aspect,
            text_scale = text_scale_percent(p$text_size)
          )
        )
      )
    })

    # The curve, built from the barrier's inputs and nothing else.
    epi_ggplot <- shiny$reactive({
      p <- shiny$req(plot_inputs())
      epi_plot$build_epi_ggplot(p$data, c(p$opts, list(layout = epi_layout())))
    })

    # Keep the slider on the fitted ratio while the aspect follows the fit, as
    # the curve changes shape — an annotation that needs another lane, a
    # mapping whose lines need labelling. The curve itself already took the fit
    # (see plot_source); this only shows it, so the slider's echo redraws
    # nothing.
    shiny$observe({
      shiny$req(aspect_follows_fit())
      fitted <- tryCatch(epi_layout()$fitted_aspect, error = or_log("Laying out the epi curve"))
      shiny$req(fitted)
      if (!isTRUE(all.equal(shiny$isolate(aspect_mirror()), fitted))) {
        set_aspect(fitted)
      }
    })

    # Say why a switch that is on draws nothing: the layout left those labels
    # off because no legible size fits the room they have.
    shiny$observe({
      lay <- tryCatch(epi_layout(), error = or_log("Laying out the epi curve"))
      shinyjs::toggleClass(
        "epi_label_ends_hint",
        "d-none",
        condition = !isTRUE(lay$end_hidden)
      )
      shinyjs::toggleClass(
        "epi_anno_hint",
        "d-none",
        condition = !isTRUE(lay$anno_hidden)
      )
    })

    # Whether the curve holds its print target, and what it left off for it.
    print_state <- shiny$reactive({
      lay <- epi_layout()
      print_status(lay$print, lay$issues)
    })
    output$epi_print_ui <- shiny$renderUI(print_status_line(print_state()))

    # The plot output element is kept mounted so each Generate re-renders the
    # *same* output. The "press Generate" prompt is an overlay toggled
    # separately.
    output$plot_area <- shiny$renderUI({
      render_info("visualization_epi plot_area")
      prompt <- shiny$div(
        id = ns("viz_prompt"),
        class = "viz-plot-prompt",
        style = if (isTRUE(shiny$isolate(generated()))) {
          "display:none;"
        } else {
          NULL
        },
        shiny$icon("chart-column", class = "viz-plot-icon"),
        shiny$p(
          "Configure the Epi options, then press ",
          shiny$tags$strong("Generate Plot"),
          "."
        )
      )

      loading <- plot_loading_overlay()

      shiny$div(
        class = "viz-plot-stage epi-stage",
        id = ns("plot_stage"),
        # What app/js/plot-reveal.js waits on before it ends the loading
        # overlay and the UI hold Generate put up.
        `data-pt-output` = ns("epi_plot"),
        `data-pt-reveal` = "image",
        prompt,
        loading,
        zoom_viewport(shiny$plotOutput(ns("epi_plot"), height = "auto"))
      )
    })

    # Hide the prompt overlay once a plot has been generated.
    shiny$observeEvent(
      generated(),
      {
        shinyjs::toggle(id = "viz_prompt", condition = !isTRUE(generated()))
      },
      ignoreNULL = FALSE
    )

    # Rendered through ggsave (via renderImage) rather than renderPlot so the
    # whole frame takes the chosen background, the coord_fixed letterbox of
    # Square blocks mode included: renderPlot's device background is hardwired
    # white and forced once at module init, whereas ggsave derives it from the
    # theme's plot.background. The pixel size is the layout's canvas at
    # PLOT_RES, so nothing the browser reports about its own width can redraw
    # the curve.
    output$epi_plot <- shiny$renderImage(
      {
        render_info("visualization_epi epi_plot")
        lay <- epi_layout()
        canvas_image(
          epi_ggplot(),
          lay$width_in,
          lay$height_in,
          "Epidemiological curve"
        )
      },
      deleteFile = TRUE
    )

    # ---- Export contract ----------------------------------------------------
    # The tab's sidebar owns the export panel and the download; this engine only
    # says what it can produce and how to write it. The file is the curve on
    # screen, at the size it is on screen — Square blocks mode's true squares
    # included, since the canvas was solved from them.
    export <- canvas_export(
      label = "epi_curve",
      ready = shiny$reactive(isTRUE(generated())),
      canvas = epi_layout,
      plot = epi_ggplot,
      note = function() {
        target <- print_state()
        if (!is.null(target)) {
          return(if (!target$ok) target$text)
        }
        legibility_note(
          epi_layout()$min_pt,
          "Raise the text size or the aspect ratio."
        )
      }
    )

    # `plot_area` is a cheap renderUI gating the "press Generate" prompt, and
    # the plot output has to bind through it, so it stays live while hidden.
    shiny$outputOptions(output, "plot_area", suspendWhenHidden = FALSE)

    # The interval picker is rendered rather than declared, and kept live for
    # the same reason but a more consequential one: it is the only place a
    # restored plot's interval can be applied, and the Time tab it lives in is
    # not on screen when a reopened tab restores. Shiny counts anything under a
    # `display: none` ancestor as hidden - which suspends the render outright.
    # Suspended, the control neither exists in the DOM for an update*Input() to
    # reach nor re-renders to pick a value up, so a saved interval was silently
    # dropped. It is one small select; there is nothing to save by not building
    # it.
    #
    # The mapping needs no such care: a layer is reactiveVal state that
    # restore() writes directly, and the card that shows it is redrawn from
    # that state whenever the tab is next looked at.
    shiny$outputOptions(output, "interval_ui", suspendWhenHidden = FALSE)
    # The curve is a server-side ggplot with no client state to lose — see the
    # matching note in visualization_tree.R for why it may suspend while its
    # plot tab is in the background.
    shiny$outputOptions(output, "epi_plot", suspendWhenHidden = TRUE)

    # ---- Dashboard "Save Analysis" contract ---------------------------------
    # Snapshot the epi_* controls plus the annotation list and the mapping
    # layers, both reactiveVal state rather than inputs.
    snapshot <- shiny$reactive(c(
      collect_input_snapshot(input, "epi_"),
      list(.annotations = annotations(), .layers = epi_layers())
    ))

    # Rebuild a mapping layer from a pre-rewrite snapshot's flat keys. Every
    # saved curve carried its stratification in epi_stratify, its grouping in
    # epi_stratify_granularity and its palette in epi_col_scale, and rebuilding
    # a layer from those is what stops each one silently losing its split on
    # first reopen.
    migrate_legacy_mapping <- function(vals) {
      field <- vals$epi_stratify
      if (is.null(field) || !nzchar(field)) {
        return(NULL)
      }
      if (!isTRUE(field %in% mappable_fields())) {
        return(NULL)
      }
      prof <- profile_for(profiles(), field)
      if (is.null(prof)) {
        return(NULL)
      }
      values <- viz_metadata()[[field]]
      # The saved grouping goes in rather than being applied afterwards: a date
      # the automatic rule cannot group at all is precisely the one the saved
      # coarser grouping rescues, and a layer refused up front cannot be
      # corrected later.
      layer <- assign_mapping_layer(
        prof,
        list(),
        "L1",
        MEDIUM,
        values,
        granularity = vals$epi_stratify_granularity
      )
      if (is.null(layer)) {
        return(NULL)
      }
      if (!is.null(vals$epi_col_scale)) {
        layer$palette <- vals$epi_col_scale
      }
      # Pinned: the saved palette and grouping are the user's choices, and
      # rebalance_layers() rebuilds automatic layers from scratch.
      layer$auto <- FALSE
      list(layer)
    }

    restore <- function(vals) {
      # Same catalogue a reset applies, holding saved values instead of the
      # coded ones.
      apply_controls(session, vals, EPI_CONTROLS)
      keep_layout <<- TRUE
      win <- tryCatch(
        as.Date(unlist(vals$epi_daterange)),
        error = or_log("Reading a saved date range")
      )
      if (length(win) == 2L && !anyNA(win)) {
        restore_window <<- win
      }

      # The mirrors are what the layout reads, and a restored slider reaches
      # them only via the browser's echo — which never arrives for a value that
      # did not change. A saved ratio is the reader's own, so it stops the
      # aspect following the fit.
      if (!is.null(vals$epi_aspect_ratio)) {
        aspect_follows_fit(FALSE)
        aspect_mirror(vals$epi_aspect_ratio)
      }
      if (!is.null(vals$epi_text_size)) {
        text_size_mirror(vals$epi_text_size)
      }
      print_mirror$set(vals)

      # Interval is renderUI-owned too (interval_ui fits it to the data), so it
      # takes the same treatment as the two below rather than an update.
      if (!is.null(vals$epi_interval)) {
        restore_interval(vals$epi_interval)
        interval_rebuild(shiny$isolate(interval_rebuild()) + 1L)
      }
      # The date axis likewise: its picker is renderUI output.
      if (is.character(vals$epi_date_field) && nzchar(vals$epi_date_field)) {
        restore_date_field(vals$epi_date_field)
        date_field_rebuild(shiny$isolate(date_field_rebuild()) + 1L)
      }

      # The mapping is written straight into its reactiveVal — no rebuild
      # dance, and no update*Input() that a re-render could discard, which is
      # what the old renderUI-owned stratify picker needed. A snapshot saved
      # before the mapping rewrite carries no .layers at all, so its flat keys
      # are rebuilt into one.
      layers <- normalize_layers(vals$.layers, LAYER_DEFAULTS, MEDIUM)
      # Counted before any is dropped, so the next id is one no layer has.
      n_saved <- length(layers)
      if (!is.null(layers)) {
        # A saved layer on a column this database no longer has — or on the
        # plotted date, which nothing should be split by — is dropped rather
        # than drawn.
        fields <- mappable_fields()
        layers <- Filter(function(l) isTRUE(l$field %in% fields), layers)
      }
      if (!length(layers)) {
        layers <- migrate_legacy_mapping(vals)
      }
      if (!is.null(layers)) {
        epi_layers(layers)
        epi_layer_seq(max(n_saved, length(layers)))
      }

      # Through as_epi_annotations() rather than straight in: the snapshot came
      # back through JSON, which has no date type, so `start`/`end` arrive as
      # strings the plot code cannot do date arithmetic on.
      if (!is.null(vals$.annotations)) {
        a <- epi_plot$as_epi_annotations(vals$.annotations)
        if (nrow(a)) {
          try(annotations(a), silent = TRUE)
        }
      }
    }

    # Thumbnail: server-render the Epi curve to a small PNG.
    # Drawn on the preview's own canvas, so it looks like the plot it stands
    # for, with the resolution carrying the requested pixel width.
    save_thumb <- function(file, w, h) {
      lay <- epi_layout()
      render_canvas_png(
        epi_ggplot(),
        file,
        lay$width_in,
        lay$height_in,
        res = max(24, round(w / lay$width_in))
      )
    }

    list(
      snapshot = snapshot,
      restore = restore,
      save_thumb = save_thumb,
      request_thumb = NULL,
      thumb_data = NULL,
      export = export
    )
  })
}

# An annotation of the same type covering exactly the same span. NA ends (a
# milestone) match only other NA ends.
.is_duplicate <- function(annos, type, start, end) {
  if (!nrow(annos)) {
    return(FALSE)
  }
  same_end <- if (is.na(end)) {
    is.na(annos$end)
  } else {
    !is.na(annos$end) & annos$end == end
  }
  any(annos$type == type & annos$start == start & same_end)
}
