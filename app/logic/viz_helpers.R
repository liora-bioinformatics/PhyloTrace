# app/logic/viz_helpers.R
#
# Shared, namespace-agnostic UI helpers and option-set constants for visualization
# modules (app/view/visualization_tree.R and app/view/visualization_mst.R).

box::use(
  shiny,
  bslib[accordion_panel, input_switch, tooltip, update_switch],
  RColorBrewer[brewer.pal, brewer.pal.info],
  grDevices[colorRampPalette],
  stats[setNames],
  shinyWidgets[
    colorPickr,
    updateRadioGroupButtons,
    updatePrettyRadioButtons,
    updatePickerInput,
    updateVirtualSelect,
    pickerInput,
    virtualSelectInput
  ],
  viridisLite[viridis],
  jsonlite[toJSON],
  rlang[`%||%`],
  shinyjs[runjs],
  waiter[spin_flower],
)

box::use(
  app /
    logic /
    date_bins[
      available_granularities,
      DATE_GRANULARITY_NONE,
      date_precision,
      mapped_granularity,
    ],
  app / logic / analysis_store[MAP_EVENT_RE],
  app / logic / field_profile[profile_description],
  app /
    logic /
    viz_fit[
      PRINT_DEFAULTS,
      PRINT_RANGE,
      print_target,
      TEXT_SIZE_DEFAULT,
      TEXT_SIZE_MAX,
      TEXT_SIZE_MIN,
      TEXT_SIZE_STEP
    ],
)

#' A Colour as the Colour Pickers Write It
#'
#' Colours read back from a saved plot go into style attributes, so anything
#' else is not used.
#' @export
HEX_COLOR_RE <- "^#[0-9A-Fa-f]{6}([0-9A-Fa-f]{2})?$"

# --- Control Reset Handling Reference ----------------------------------------
#
# "Reset settings" is a per-engine catalogue of every control the sidebar owns
# and the value it is declared with, applied through apply_input_snapshot() --
# the same code path an Analysis restore takes, so the two cannot drift.
#
# It is deliberately *not* shinyjs::reset(). That helper reads each control's
# page-load value out of the DOM and sends it back through shiny's own update
# functions, which silently drops four of the widget families these sidebars are
# built from:
#
#  - virtualSelectInput -- a custom binding whose markup shinyjs does not
#    recognise at all, so it is never even collected.
#  - colorPickr -- likewise; see reset_viz_colors() for the message it does
#    take.
#  - pickerInput -- recognised (it is a <select> underneath) and then sent an
#    updateSelectInput message its own JS binding ignores.
#  - radioGroupButtons -- recognised as a radio group, but the id shinyjs reads
#    lives on an inner <div>, not on the .shiny-input-container it scans, so the
#    control is collected without an id and dropped.
#
# It can say nothing at all about state held outside `input` -- mapping layers,
# heatmap panels, renderUI-backed cards -- which every engine keeps in
# reactiveVals. Those are cleared by hand in the module's own reset function.
#
# Data-fitted controls (anything solved from the loaded data rather than coded)
# are restored last, after the catalogue, so the fit wins over the coded value.

# --- Shared Option Sets ------------------------------------------------------

#' Metadata Column Options for Plot Aesthetic Mapping
#' @export
meta_vars <- c("Isolation Date", "Host", "Country", "City", "Database")

#' Metadata/ID Options for Tip Labeling
#' @export
label_vars <- c("Assembly Name", "Assembly ID", meta_vars)

#' Point Shape Mapping Definitions
#' @export
point_shapes <- c(
  Circle = "circle",
  Square = "square",
  Diamond = "diamond",
  Triangle = "triangle",
  Cross = "cross",
  Asterisk = "asterisk"
)

#' Color Palette Definitions Grouped by Scale Category
#' @export
color_scales <- list(
  Qualitative = c(
    "Set1",
    "Set2",
    "Set3",
    "Pastel1",
    "Paired",
    "Dark2",
    "Accent"
  ),
  Sequential = c(
    "Blues",
    "Greens",
    "Reds",
    "Purples",
    "Oranges",
    "Greys",
    "YlGnBu"
  ),
  Gradient = c(
    "viridis",
    "magma",
    "plasma",
    "inferno",
    "cividis",
    "turbo",
    "mako"
  ),
  Diverging = c("Spectral", "RdYlGn", "RdBu", "PuOr", "PRGn", "PiYG", "BrBG")
)

# Inline `style` swatch for one palette's <option>, previewing the actual
# colours it renders (RColorBrewer's tabulated stops, or a sampled viridis
# ramp) rather than a value hardcoded separately from the plotting code. Brewer
# families get hard-edged bands (they're discrete palettes); viridis families
# blend smoothly (they're continuous ones). Passed through pickerInput's
# `style` choicesOpt, which bootstrap-select sets as the `style` attribute of
# the rendered <a class="dropdown-item">) itself — the option row's real,
# full-width box — rather than on some nested span that would only ever cover
# its own shrink-wrapped content. The picker's toggle button doesn't inherit
# an option's style this way, so app/js/viz-scale-swatch.js mirrors it across
# on selection.
.scale_swatch_style <- function(name) {
  gradient <- name %in% color_scales$Gradient
  cols <- if (gradient) {
    viridis(20, option = name)
  } else {
    brewer.pal(brewer.pal.info[name, "maxcolors"], name)
  }
  stops <- if (gradient) {
    paste(cols, collapse = ", ")
  } else {
    n <- length(cols)
    step <- 100 / n
    paste(
      vapply(seq_len(n), function(i) {
        sprintf("%s %g%%, %s %g%%", cols[i], (i - 1) * step, cols[i], i * step)
      }, character(1)),
      collapse = ", "
    )
  }
  sprintf(
    "background: linear-gradient(to right, %s); color: %s;",
    stops,
    if (gradient) "white" else "black"
  )
}

#' Resolve a Palette Name a Colour-Ramp Builder Actually Recognises
#'
#' `leaflet::colorNumeric()`/`colorFactor()` only special-case `"viridis"`,
#' `"magma"`, `"inferno"` and `"plasma"` as built-in continuous gradients
#' (besides any RColorBrewer name); the rest of this app's Gradient family --
#' `"cividis"`, `"turbo"`, `"mako"` -- falls straight through that lookup and
#' gets treated as one literal, unparseable CSS colour, so every value renders
#' the same (typically black, with an empty legend). Expanding those three
#' into an explicit 256-stop ramp up front sidesteps the gap; every other name
#' (a Brewer palette, or one of the four leaflet already knows) passes through
#' unchanged.
#'
#' @param name Character. A palette name, typically from `color_scales`.
#' @return Character. Either `name` unchanged, or a vector of hex colours.
#' @export
resolve_gradient_palette <- function(name) {
  leaflet_native <- c("viridis", "magma", "inferno", "plasma")
  if (isTRUE(name %in% color_scales$Gradient) && !name %in% leaflet_native) {
    return(viridis(256, option = name))
  }
  name
}

#' Resolve a Qualitative Palette Name to Enough Distinct Colours
#'
#' Companion to `resolve_gradient_palette()`. RColorBrewer's qualitative
#' palettes are tabulated, not generated -- Set1/Pastel1 stop at 9 colours,
#' Set2/Dark2/Accent at 8, Set3/Paired at 12 -- and a caller that asks a
#' Brewer-backed palette function (leaflet's `colorFactor()`, ggplot2's
#' `scale_*_brewer()`, ...) for more than that only finds out via a
#' `brewer.pal()` warning the first time the palette is actually used to
#' colour values, since building the palette function and invoking it are two
#' separate steps -- wrapping the *construction* call in `suppressWarnings()`
#' does nothing, because the warning fires later, from inside the returned
#' function. Expanding the palette to an explicit n-colour vector up front --
#' the fix `tree_discrete_colors()` applies for the Tree engine -- sidesteps
#' the call (and the warning) entirely, interpolating through the tabulated
#' colours instead of asking Brewer for more than it has.
#'
#' @param name Character. A palette name, typically from `color_scales`.
#' @param n Integer. Number of distinct levels the palette will colour.
#' @return Either `name` unchanged (not a single Brewer name, or `n` within
#'   its tabulated capacity), or a character vector of `n` hex colours.
#' @export
resolve_qualitative_palette <- function(name, n) {
  n <- max(as.integer(n), 1L)
  if (length(name) != 1 || !isTRUE(name %in% rownames(brewer.pal.info))) {
    return(name)
  }
  max_n <- brewer.pal.info[name, "maxcolors"]
  if (n <= max_n) {
    return(name)
  }
  colorRampPalette(brewer.pal(max_n, name))(n)
}

#' Determine Suitable Color Scale Categories
#'
#' Filters available color scale families based on variable type and value distribution.
#' Categorical data defaults to Qualitative; continuous data defaults to Sequential/Gradient,
#' adding Diverging only when values cross zero.
#'
#' @param resolved_type Character. Data type classification ("Factor", "Numeric", etc.).
#' @param vals Vector. Data values for the mapped variable.
#' @return Character vector of suitable palette category names.
#' @export
suitable_scale_categories <- function(resolved_type, vals) {
  if (identical(resolved_type, "Factor")) {
    return("Qualitative")
  }
  num <- suppressWarnings(as.numeric(vals))
  num <- num[!is.na(num)]
  diverging <- length(num) > 0 && any(num < 0) && any(num > 0)
  if (diverging) {
    c("Sequential", "Gradient", "Diverging")
  } else {
    c("Sequential", "Gradient")
  }
}

#' Validate Input Dates
#'
#' Evaluates date inputs to ensure they are single, non-NA Date objects, avoiding
#' runtime evaluation crashes.
#'
#' @param ... Date inputs or vectors to evaluate.
#' @return Logical scalar; TRUE if any input date is invalid or NA, FALSE otherwise.
#' @export
any_invalid_date <- function(...) {
  any(vapply(list(...), function(x) length(x) != 1 || is.na(x), logical(1)))
}

# --- UI Components -----------------------------------------------------------

# Custom JS handler emitting 'changestop' events for pickr color inputs.
# Programmatic pickr.setColor() calls emit 'save' rather than 'changestop', which
# leaves Shiny bindings and UI swatch state out of sync without this listener.
viz_color_reset_script <- shiny$singleton(shiny$tags$script(shiny$HTML(
  "if (!window.__vizColorResetHandlerRegistered) {
    window.__vizColorResetHandlerRegistered = true;
    Shiny.addCustomMessageHandler('viz-reset-color', function(msg) {
      var el = document.getElementById(msg.id);
      if (!el) return;
      var entry = Shiny.inputBindings.bindingNames['shinyWidgets.colorPickr'];
      if (!entry) return;
      var pickr = entry.binding.getPickr(el);
      if (!pickr) return;
      pickr.setColor(msg.value);
      pickr._emit('changestop', null);
    });
  }"
)))

#' Labelled Color Picker UI Row
#'
#' Renders a single-row color picker widget paired with a label.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param id Character. Input ID.
#' @param label Character. Field label display text.
#' @param value Character. Initial hex color string.
#' @param opacity Logical. Show an alpha slider in the picker itself, so the
#'   input value carries transparency as an 8-digit hex (`#RRGGBBAA`) once it
#'   is lowered from 1. Lets one control stand in for a separate opacity
#'   slider wherever a single flat colour is all a plot draws with.
#' @return Shiny UI tag list.
#' @export
viz_color <- function(ns, id, label, value, opacity = FALSE) {
  shiny$div(
    class = "viz-color-row",
    # The row carries an id so a module can grey out a swatch whose element is
    # switched off. It has to be the *row*: colorPickr puts `id` on a hidden
    # input and renders the swatch as a sibling, so shinyjs::toggleState() on
    # the input disables nothing the user can see or click.
    id = ns(paste0(id, "_row")),
    shiny$tags$label(label, class = "viz-color-label"),
    shiny$div(
      class = "viz-color-pick",
      colorPickr(
        inputId = ns(id),
        label = NULL,
        selected = value,
        update = "changestop",
        opacity = opacity,
        interaction = list(clear = FALSE, save = FALSE),
        position = "right-start",
        width = "100%"
      )
    ),
    viz_color_reset_script
  )
}

# --- Metadata field pickers ---------------------------------------------------

# Turn a profile frame into virtual-select choices, optionally prefixed with a
# sentinel entry ("No stratification", "No annotation") that is not a field.
#
# Assembled in virtual-select's own nested format rather than through
# prepare_choices(): that helper puts *every* row in a group, so the sentinel
# could only travel as a one-entry group of its own, and virtual-select draws a
# title row for every group it is given. A blank group label therefore rendered
# as a blank, unselectable row above the sentinel. Here the sentinel is a
# plain top-level option and only the profile rows carry groups.
#
# The structure reaches the widget untouched (an unrecognised `type` is passed
# through verbatim by the JS binding), so each option has to be a complete
# object rather than the column-wise form prepare_choices() emits.
.field_choices <- function(profiles, extra = NULL) {
  # `alias` is searched but never drawn (virtual-select lowercases it and asks
  # `includes`). It carries the heading, so typing a drug class finds the class
  # column *and* every gene in it — searching only labels found the one row
  # whose name happened to be the class, which is the opposite of what someone
  # typing "carbapenemase" is after.
  option <- function(label, value, description, alias = "") {
    list(
      label = label,
      value = value,
      description = description,
      alias = alias
    )
  }
  description <- profile_description(profiles)
  # One heading per group, except where a group hands out its own: an AMR screen
  # is dozens of columns under "AMR screening", and a flat list of them is the
  # thing this picker exists to avoid. `subgroup` files each one under its drug
  # class instead, so the class and the genes in it arrive together and a reader
  # can see what belongs to what. Blank for every other column, which is how
  # those keep their single group heading.
  sub <- as.character(profiles$subgroup %||% rep("", nrow(profiles)))
  sub[is.na(sub)] <- ""
  heading <- ifelse(nzchar(sub), sub, as.character(profiles$group))
  # `unique()` and not `sort()`: the frame arrives in the order the pickers
  # present it (see field_profiles()), and re-sorting here would split a drug
  # class from the group it was filed under.
  choices <- lapply(unique(heading), function(name) {
    rows <- which(heading == name)
    list(
      label = name,
      options = lapply(rows, function(i) {
        option(
          profiles$label[[i]],
          profiles$field[[i]],
          description[[i]],
          alias = sub[[i]]
        )
      })
    )
  })
  if (length(extra)) {
    sentinels <- lapply(seq_along(extra), function(i) {
      option(names(extra)[[i]], unname(extra)[[i]], "")
    })
    choices <- c(sentinels, choices)
  }
  structure(
    list(choices = choices, type = "formatted"),
    class = c("list", "vs_choices")
  )
}

#' Metadata Field Picker
#'
#' A grouped, searchable single-select over the database's own columns, each
#' option carrying its distinct-value count and declared type as a second line
#' ("46 values · Text"). Shared by every visualization engine so a variable
#' describes itself identically wherever it is offered.
#'
#' Columns that cannot group the isolates are listed but disabled, with the
#' reason in their sub-text — hiding them is what left users hunting for a
#' variable that was simply absent.
#'
#' @param ns Function. Module namespace function.
#' @param id Character. Input ID.
#' @param label Character. Control label.
#' @param profiles Data frame from `field_profile$field_profiles()`, or NULL.
#' @param selected Character. Initially selected value.
#' @param extra Named character vector of sentinel entries (name = label).
#' @param placeholder Character. Empty-state text.
#' @param multiple Logical. Allow several fields at once.
#' @param max_values Integer. Most fields a multiple select takes; 0 for no cap.
#' @param update_on Character. `"change"` (default) pushes every click straight
#'   to the server; `"close"` waits until the dropdown closes, so a multi-select
#'   the user is still clicking through doesn't trigger a rebuild per click (and
#'   sidesteps a fast run of clicks racing the dropdown's own open state).
#' @return A `virtualSelectInput`.
#' @export
field_select <- function(
  ns,
  id,
  label,
  profiles = NULL,
  selected = NULL,
  extra = NULL,
  placeholder = "Pick a variable ...",
  multiple = FALSE,
  max_values = 0L,
  update_on = c("change", "close")
) {
  update_on <- match.arg(update_on)
  has <- !is.null(profiles) && nrow(profiles) > 0L
  virtualSelectInput(
    ns(id),
    label,
    choices = if (has) .field_choices(profiles, extra) else as.list(extra),
    selected = selected %||% character(0),
    multiple = multiple,
    search = TRUE,
    searchPlaceholderText = "Search variables ...",
    placeholder = placeholder,
    updateOn = update_on,
    # Not a formal — reaches the widget config through `...`. Turns on the
    # second line of each option.
    hasOptionDescription = TRUE,
    # Defaults to TRUE for a single select, which would silently pick whatever
    # sorts first the moment the choices land.
    autoSelectFirstOption = FALSE,
    # A capped select disables "select all" on its own; the count keeps a long
    # selection from pushing the toggle button onto several lines.
    maxValues = as.integer(max_values),
    noOfDisplayValues = 2,
    # The clear button empties a multi-select outside the confirm/cancel step
    # (app/js/virtual-select-popup-confirm.js), so a multi picker drops it.
    hideClearButton = multiple,
    # Eight rows, not five: with the AMR screen filed one drug class per
    # heading, a five-row box shows barely one class at a time.
    optionsCount = 8,
    dropboxWrapper = "body",
    showDropboxAsPopup = TRUE,
    popupDropboxBreakpoint = "10000px",
    width = "100%"
  )
}

#' Refill a `field_select()` from a profile frame.
#'
#' @param session Shiny session object.
#' @param id Character. Input ID (unnamespaced).
#' @param profiles Data frame from `field_profile$field_profiles()`.
#' @param selected Character. Value to select.
#' @param extra Named character vector of sentinel entries.
#' @param disable_ungroupable Logical. Grey out columns that cannot group the
#'   isolates. Off for pickers that only *show* a value, such as a popup, where a
#'   column unique per isolate is exactly what a reader wants to see.
#' @param label Character. New label, or NULL to keep the current one.
#' @export
update_field_select <- function(
  session,
  id,
  profiles,
  selected = NULL,
  extra = NULL,
  disable_ungroupable = TRUE,
  label = NULL
) {
  if (is.null(profiles) || !nrow(profiles)) {
    return(invisible(NULL))
  }
  # Note the argument order: updateVirtualSelect() takes `inputId` first and
  # `session` last, the opposite of updatePickerInput(). Naming both is what
  # keeps a copy-paste from the picker version from silently passing the
  # session in as an id.
  updateVirtualSelect(
    inputId = id,
    session = session,
    label = label,
    choices = .field_choices(profiles, extra),
    selected = selected %||% character(0),
    disabledChoices = if (disable_ungroupable) {
      profiles$field[!profiles$groupable]
    }
  )
}

#' Grouped Palette Selector UI Component
#'
#' Renders a dropdown picker for selecting grouped visual color scales, each
#' option previewing its own colours via an inline gradient swatch.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param id Character. Input ID.
#' @param categories Character vector. Palette categories to expose (default: all).
#' @param selected Character. Palette to preselect (default: none, first choice wins).
#' @return Shiny UI tag list.
#' @export
scale_select <- function(ns, id, categories = names(color_scales), selected = NULL) {
  palettes <- unlist(color_scales[categories], use.names = FALSE)
  shiny$div(
    class = "viz-scale-select",
    pickerInput(
      ns(id),
      "Color scale",
      choices = color_scales[categories],
      selected = selected,
      choicesOpt = list(style = vapply(palettes, .scale_swatch_style, character(1))),
      # Rendered into <body> (see main.scss's "Dropdown overflow" rules) so the
      # long option list is capped and scrolled against the viewport instead
      # of expanding whatever small container (often a modal) it opens in.
      options = list(container = "body"),
      width = "100%"
    )
  )
}

#' Refill a `scale_select()` without losing its palette swatches.
#'
#' `updatePickerInput()` re-renders the option list from `choices` alone, so a
#' plain update drops the `choicesOpt` styles the UI was built with and leaves
#' the dropdown as plain text. Every refill of a colour-scale picker has to go
#' through here so the swatches are re-supplied along with the new choices.
#'
#' @param session Shiny session object.
#' @param id Character. Input ID (unnamespaced).
#' @param choices Named list of palette vectors, as `color_scales[cats]`.
#' @param selected Character. Palette to select.
#' @export
update_scale_select <- function(session, id, choices, selected = NULL) {
  palettes <- unlist(choices, use.names = FALSE)
  updatePickerInput(
    session,
    id,
    choices = choices,
    selected = selected,
    choicesOpt = list(style = vapply(palettes, .scale_swatch_style, character(1)))
  )
}

#' Calendar-interval selector for a mapped date variable.
#'
#' A collection date is near-unique per isolate, so raw it groups nothing.
#' This is the control that coarsens it into something a legend, a pie or a
#' palette can carry. Shown only for date columns; every engine uses this one
#' control so the option reads the same wherever a date can be mapped.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param id Character. Input ID.
#' @param selected Character. Granularity to preselect, or NULL to start at
#'   whatever `values` warrants.
#' @param label Character. Control label.
#' Only intervals at or above the column's own precision are offered: a column
#' of bare years groups by year and nothing else, and neither it nor a column of
#' year-months has "Exact date" — a continuous scale would place every value on
#' its first day.
#'
#' @param allow_none Logical. Offer the ungrouped option (a continuous scale).
#' @param values The column's own values, for that starting interval.
#' @return Shiny UI tag.
#' @export
granularity_select <- function(ns, id, selected = NULL, label = "Group dates by",
                               allow_none = TRUE, values = NULL) {
  choices <- as.list(available_granularities(values))
  if (allow_none && identical(date_precision(values), "day")) {
    choices <- c(setNames(list(DATE_GRANULARITY_NONE), "Exact date"), choices)
  }
  # Nothing chosen yet: start at the interval the dates themselves warrant
  # rather than at "Exact date". A collection spanning years has one distinct
  # date per isolate, and exact dates make a scale with a colour per isolate —
  # legible for a fortnight of sampling and useless for anything longer. The
  # rule is `date_bins$mapped_granularity()`, shared with the mapping engine so
  # a date opens the same way whichever engine is asking.
  if (
    is.null(selected) ||
      !nzchar(selected %||% "") ||
      !selected %in% unlist(choices, use.names = FALSE)
  ) {
    selected <- mapped_granularity(values) %||% DATE_GRANULARITY_NONE
  }
  shiny$div(
    class = "viz-granularity-select",
    pickerInput(
      ns(id),
      label,
      choices = choices,
      selected = selected,
      options = list(container = "body"),
      width = "100%"
    )
  )
}

#' Row-action button that reports which record it belongs to.
#'
#' The record id travels in the *value* rather than in the button's own input id,
#' so one observer serves every row however many times the list re-renders — an
#' observeEvent created inside renderUI is re-registered on every render, which
#' is how a two-click delete happens.
#'
#' @param ns Function. Module namespace function.
#' @param input_id Character. Shared input the click writes to.
#' @param record_id Character. Value the click writes.
#' @param icon_name Character. Font Awesome icon name.
#' @param title Character. Tooltip and accessible label.
#' @return A `<button>` tag.
#' @export
layer_action_btn <- function(ns, input_id, record_id, icon_name, title) {
  shiny$tags$button(
    type = "button",
    class = "btn btn-sm tree-layer_btn",
    title = title,
    `aria-label` = title,
    onclick = sprintf(
      "Shiny.setInputValue('%s', %s, {priority: 'event'})",
      ns(input_id),
      # A quoted JS string: ids are read back from saved plots.
      toJSON(as.character(record_id), auto_unbox = TRUE)
    ),
    shiny$icon(icon_name)
  )
}

# --- State Reset Helpers -----------------------------------------------------

#' Reset Color Pickers to Default Hex Values
#'
#' Emits custom JS messages to reset colorPickr elements and force-emit `changestop`.
#'
#' @param session Shiny session object.
#' @param ... Named hex values where parameter names match input IDs.
#' @export
reset_viz_colors <- function(session, ...) {
  defaults <- list(...)
  for (id in names(defaults)) {
    session$sendCustomMessage(
      "viz-reset-color",
      list(id = session$ns(id), value = defaults[[id]])
    )
  }
}

#' Reset Radio Group Buttons to Default Selection
#'
#' Restores radioGroupButtons widgets using their native Shiny binding update path.
#'
#' @param session Shiny session object.
#' @param ... Named choice strings where parameter names match input IDs.
#' @export
reset_viz_radio_buttons <- function(session, ...) {
  defaults <- list(...)
  for (id in names(defaults)) {
    updateRadioGroupButtons(session, id, selected = defaults[[id]])
  }
}

#' Confirmation Dialog for "Reset settings"
#'
#' A reset discards every control the reader has set, including mapping layers
#' and heatmap panels that took several steps to build, and there is no undo --
#' so it asks first. Shared by every visualization engine so the wording, the
#' shape and the confirm button's ID are the same in all of them.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param extra Character. One sentence naming what else goes with the controls
#'   (mapping layers, heatmap panels), or NULL.
#' @param confirm_id Character. Input ID of the confirm button (unnamespaced).
#' @return A `modalDialog`.
#' @export
confirm_reset_modal <- function(
  ns,
  extra = NULL,
  confirm_id = "reset_settings_confirm"
) {
  shiny$modalDialog(
    title = "Reset settings",
    size = "s",
    easyClose = TRUE,
    shiny$tags$p("Return every control in this panel to its default?"),
    if (!is.null(extra)) {
      shiny$tags$p(class = "text-muted fst-italic small mb-0", extra)
    },
    footer = shiny$tagList(
      shiny$modalButton("Cancel"),
      shiny$actionButton(
        ns(confirm_id),
        "Reset",
        icon = shiny$icon("rotate-left")
      )
    )
  )
}

# --- The sidebar control catalogue -------------------------------------------

#' Name Every Sidebar Control, Filed by Widget Family
#'
#' One catalogue per engine, listing each control the panel renders under the
#' family whose update path restores it. It drives both "Reset settings" (with
#' the engine's coded defaults) and the Analysis restore (with a saved
#' snapshot), which is the point: the two used to carry separate hand-written
#' lists, and the reset's was always the shorter one.
#'
#' Which family a control belongs to is not cosmetic -- see the reset reference
#' at the top of this file. A control filed twice, or under the wrong family,
#' is sent an update message its binding ignores and silently does not move.
#'
#' @param switches,pickers,plain_selects,virtual_selects Character vectors of
#'   input IDs, one per widget family.
#' @param sliders,numerics,texts,dates,radio_groups,pretty_radios,colors
#'   Likewise.
#' @return A named list of ID vectors, for `apply_controls()`.
#' @export
control_families <- function(
  switches = character(),
  pickers = character(),
  plain_selects = character(),
  virtual_selects = character(),
  sliders = character(),
  numerics = character(),
  texts = character(),
  dates = character(),
  radio_groups = character(),
  pretty_radios = character(),
  colors = character()
) {
  list(
    switches = switches,
    pickers = pickers,
    plain_selects = plain_selects,
    virtual_selects = virtual_selects,
    sliders = sliders,
    numerics = numerics,
    texts = texts,
    dates = dates,
    radio_groups = radio_groups,
    pretty_radios = pretty_radios,
    colors = colors
  )
}

#' Every Control ID in a Catalogue
#'
#' @param families List from `control_families()`.
#' @return Character vector of input IDs, in family order.
#' @export
control_ids <- function(families) {
  unname(unlist(families, use.names = FALSE))
}

#' Push a Set of Values Into a Catalogued Sidebar
#'
#' The single path a reset and a restore both take. `vals` holding no entry for
#' a control leaves that control alone, so a snapshot saved before a control
#' existed restores everything else.
#'
#' @param session Shiny session object.
#' @param vals Named list of values, keyed by input ID.
#' @param families List from `control_families()`.
#' @export
apply_controls <- function(session, vals, families) {
  if (is.null(vals)) {
    return(invisible(NULL))
  }
  do.call(
    apply_input_snapshot,
    c(list(session = session, vals = vals), families)
  )
}

# --- The sidebar's two footer buttons ----------------------------------------

#' Auto-fit and Reset Settings, the Sidebar's Footer Row
#'
#' The two ways back from a panel that has drifted: Auto-fit puts the engine's
#' own answer for the geometry back into the controls that have one, Reset
#' throws the whole panel away. Shared so all engines carry the same pair, in
#' the same order, under the same input IDs.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param auto_fit_tip Character. What Auto-fit re-solves for this engine, for
#'   the tooltip. NULL leaves the button out (the Map has no fit to re-run).
#' @return A `<div>` for the bottom of the control panel.
#' @export
reset_button_row <- function(ns, auto_fit_tip = NULL) {
  shiny$div(
    class = "reset-buttons",
    if (!is.null(auto_fit_tip)) {
      tooltip(
        shiny$actionButton(
          ns("auto_fit"),
          "Auto-fit",
          icon = shiny$icon("wand-magic-sparkles"),
          width = "100%"
        ),
        auto_fit_tip,
        # Hover only. Bootstrap's default is "hover focus", and clicking a
        # button focuses it — so the tip stayed up after the click, on top of
        # the notification the click had just produced, until something else
        # was clicked. A tooltip on a button that *does* something has no
        # business outliving the doing.
        options = list(trigger = "hover")
      )
    },
    shiny$actionButton(
      ns("reset_settings"),
      "Reset settings",
      icon = shiny$icon("rotate-left"),
      width = "100%"
    )
  )
}

#' "3 isolates" / "1 isolate"
#'
#' @param n Integer count.
#' @param singular Noun for exactly one.
#' @param plural Noun otherwise.
#' @return A character string.
#' @export
count_label <- function(n, singular, plural = paste0(singular, "s")) {
  sprintf("%d %s", as.integer(n), if (as.integer(n) == 1L) singular else plural)
}

#' One Line of an Engine's Setup-Sidebar Status
#'
#' The shared shape of the status pinned under a plot tab's left sidebar (the
#' Map's geocoding summary, the Epi curve's dropped dates, and the lines the
#' other engines add): a plain muted line for a fact about the plot, or an amber
#' line with a warning icon for something the reader should check. Both carry an
#' optional tooltip, whose list of isolates is cut to `max_items` so a long
#' unbroken id list cannot outgrow the screen.
#'
#' @param text The line itself.
#' @param tip Explanation shown on hover; NULL for none.
#' @param items Isolate ids (or other names) listed in the tooltip.
#' @param warn TRUE for the warning style.
#' @param max_items Most `items` listed before "and N more".
#' @return A `<div>`, wrapped in a tooltip when there is one.
#' @export
status_line <- function(text, tip = NULL, items = NULL, warn = FALSE, max_items = 5L) {
  line <- shiny$div(
    class = if (warn) "small text-warning mb-1" else "small text-muted mb-1",
    if (warn) shiny$icon("triangle-exclamation"),
    if (warn) paste0(" ", text) else text
  )
  if (is.null(tip)) {
    return(line)
  }
  shown <- items[seq_len(min(length(items), max_items))]
  more <- length(items) - length(shown)
  tooltip(
    line,
    shiny$div(tip),
    lapply(shown, function(item) shiny$div(class = "geo-tip-item", item)),
    if (more > 0L) shiny$div(class = "geo-tip-more", sprintf("and %d more", more)),
    options = list(customClass = "geo-advisory-tip")
  )
}

#' Status Lines for the Problems a Distance Matrix Can Have
#'
#' The warnings the Tree and MST engines share, read off `phylo$distance_summary()`:
#' selected isolates that have no allele profile and so are not drawn, isolates
#' a missing-value policy leaves uncompared against someone, and a matrix in
#' which every distance is 0.
#'
#' @param d A `distance_summary()` result; NULL gives no lines.
#' @param na_handling The missing-value policy the matrix was built under.
#' @return A list of `status_line()`s, possibly empty.
#' @export
distance_issue_lines <- function(d, na_handling = "ignore_na") {
  if (is.null(d)) {
    return(list())
  }
  Filter(Negate(is.null), list(
    if (length(d$missing)) {
      status_line(
        sprintf("%s left out: no allele profile", count_label(length(d$missing), "isolate")),
        tip = paste(
          "These selected isolates have no allele calls in the database, so",
          "there are no distances to draw them from."
        ),
        items = d$missing,
        warn = TRUE
      )
    },
    # Only under a policy that compares a pair at the loci it shares. Treating
    # a missing call as its own category compares every locus, so sharing none
    # says nothing there and the distances are meaningful as they stand.
    if (length(d$uncompared) && !identical(na_handling, "category")) {
      status_line(
        sprintf(
          "%s share no called locus with another isolate",
          count_label(length(d$uncompared), "isolate")
        ),
        tip = paste(
          "This missing-value policy compares a pair only at the loci both",
          "called. These isolates have none in common with at least one other",
          "isolate, so the distance of 0 between them means nothing was",
          "compared, not that they are alike. They are drawn as separate",
          "nodes for that reason."
        ),
        items = d$uncompared,
        warn = TRUE
      )
    },
    if (isTRUE(d$all_identical)) {
      status_line(
        "All pairwise distances are 0",
        tip = paste(
          "The isolates share every compared allele, so there is no structure to draw.",
          if (identical(na_handling, "omit")) {
            paste(
              "Omitting loci with missing values keeps only loci called in every",
              "isolate, which can leave few or none; try another missing-value handling."
            )
          }
        ),
        warn = TRUE
      )
    }
  ))
}

#' Zoomable Viewport for a Fixed-Canvas Plot
#'
#' Wraps a plot output so app/js/viz-plot-zoom.js can zoom it with the mouse
#' wheel and pan it by dragging. The plot sits in its own scroll box, so the
#' stage's overlays (the Generate prompt, the loading spinner) and the zoom
#' badge stay over the visible area instead of scrolling away with the image.
#' Purely presentation: zooming resizes the finished image and never redraws it.
#'
#' @param plot A `plotOutput()` tag.
#' @return A tag list of the scroll box and the zoom badge, for inside the
#'   plot stage div.
#' @export
zoom_viewport <- function(plot) {
  shiny$tagList(
    shiny$div(class = "viz-plot-scroll", plot),
    # Hidden until the first image loads; the script writes its text.
    shiny$div(class = "viz-zoom-badge", hidden = NA)
  )
}

#' Plot Stage Loading Overlay
#'
#' The spinner every engine's plot stage carries. It is shown while the stage
#' has `.is-loading`, which app/js/plot-reveal.js sets from Generate until the
#' plot has actually painted.
#'
#' @return A tag, for directly inside the plot stage div.
#' @export
plot_loading_overlay <- function() {
  shiny$div(
    class = "viz-loading",
    shiny$div(
      class = "spinner-custom viz-spinner-dark",
      spin_flower(),
      shiny$tags$h5("Generating plot …", class = "viz-loading_text")
    )
  )
}

#' Start a Plot Stage's Loading State
#'
#' Puts up the stage's loading overlay and the UI hold from the server. The
#' Generate click does this in the browser (see `data-pt-stage` in
#' app/js/plot-reveal.js) except for an engine that may first ask the user
#' something, which starts it once they have answered.
#'
#' @param session The engine's session; its `plot_stage` is the stage started.
#' @return Invisible `NULL`.
#' @export
start_plot_loading <- function(session = shiny$getDefaultReactiveDomain()) {
  runjs(sprintf(
    "if (window.__ptPlotLoading) window.__ptPlotLoading('%s', true);",
    session$ns("plot_stage")
  ))
  invisible(NULL)
}

#' End a Plot Stage's Loading State
#'
#' Drops the stage's loading overlay together with the UI hold Generate took
#' out (see app/js/plot-reveal.js). For a Generate that ends without drawing
#' anything, so no paint will ever arrive to end it.
#'
#' @param session The engine's session; its `plot_stage` is the stage ended.
#' @return Invisible `NULL`.
#' @export
end_plot_loading <- function(session = shiny$getDefaultReactiveDomain()) {
  runjs(sprintf(
    "if (window.__ptPlotLoading) window.__ptPlotLoading('%s', false);",
    session$ns("plot_stage")
  ))
  invisible(NULL)
}

#' Milliseconds the Controls Have to Stop Moving Before a Plot Is Rebuilt
#'
#' Long enough that a slider drag is one rebuild rather than a dozen, short
#' enough that letting go of one still feels like it did it.
#' @export
PLOT_SETTLE_MS <- 450

#' Inputs Read Once They Have Stopped Moving
#'
#' A slider reports every value the reader drags through. Read through this, a
#' control whose change re-derives a matrix or redraws a figure costs one
#' rebuild, on the value the reader let go of. A debounce reads its source
#' eagerly, so the source here is the bare input: nothing downstream of it runs
#' while the drag is under way. Call inside a module server.
#'
#' @param input Shiny input object.
#' @param ids Character vector of unnamespaced input ids.
#' @param ms Numeric. Settle time in milliseconds.
#' @return A named list of reactives, one per id.
#' @export
settled_inputs <- function(input, ids, ms = PLOT_SETTLE_MS) {
  setNames(
    lapply(ids, function(id) shiny$debounce(shiny$reactive(input[[id]]), ms)),
    ids
  )
}

#' The "Text size" Slider
#'
#' One control over every piece of type on the figure. A bias on what the
#' engine fitted, not a size: each label still grows only into the room it has
#' and shrinks only to what can be read, and one that fits neither way is left
#' off (see app/logic/viz_fit.R).
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param id Character. Unnamespaced input id.
#' @return A slider input, in percent.
#' @export
text_size_slider <- function(ns, id) {
  shiny$sliderInput(
    ns(id),
    "Text size",
    TEXT_SIZE_MIN,
    TEXT_SIZE_MAX,
    TEXT_SIZE_DEFAULT,
    step = TEXT_SIZE_STEP,
    post = "%",
    ticks = FALSE
  )
}

# --- The print target ---------------------------------------------------------

# The four controls behind a print target, by the setting each carries. Ids are
# the engine's own prefix in front of these.
PRINT_FIELDS <- c(
  on = "print",
  width_mm = "print_width",
  line_pt = "print_line",
  text_pt = "print_text"
)

#' Control Ids of One Engine's Print Target
#'
#' The switch first, then the three numbers, so a catalogue files the first
#' under `switches` and the rest under `numerics`.
#'
#' @param prefix Character. The engine's input prefix, such as `"nj_"`.
#' @return Character vector of four ids, named by setting.
#' @export
print_target_ids <- function(prefix) {
  setNames(paste0(prefix, PRINT_FIELDS), names(PRINT_FIELDS))
}

#' Coded Defaults of One Engine's Print Target
#'
#' @param prefix Character. The engine's input prefix.
#' @return Named list for the engine's `*_CONTROL_DEFAULTS`.
#' @export
print_target_defaults <- function(prefix) {
  setNames(c(list(on = FALSE), PRINT_DEFAULTS), print_target_ids(prefix))
}

#' The Print Target the Reader Has Set
#'
#' @param vals Inputs, mirrors or a named list holding the four controls.
#' @param prefix Character. The engine's input prefix.
#' @return List from `viz_fit$print_target()`, or NULL when switched off.
#' @export
read_print_target <- function(vals, prefix) {
  ids <- print_target_ids(prefix)
  print_target(
    vals[[ids[["on"]]]],
    vals[[ids[["width_mm"]]]],
    vals[[ids[["line_pt"]]]],
    vals[[ids[["text_pt"]]]]
  )
}

#' Mirror One Engine's Print Target
#'
#' The four controls as the engine reads them, never `input` directly: a value
#' the server sends comes back from the browser a flush later, and a figure
#' restored with a target would be drawn for the screen first.
#'
#' @param input Shiny input object.
#' @param prefix Character. The engine's input prefix.
#' @return A list: `target`, a reactive of the target or NULL; `set(vals)`,
#'   which takes the values a reset or a restore sends; and `on_change(fn)`,
#'   which runs `fn(target)` when the *reader* changes the target. `set()` does
#'   not count, since a reset and a restore settle the layout themselves.
#' @export
mirror_print_target <- function(input, prefix) {
  ids <- print_target_ids(prefix)
  held <- do.call(shiny$reactiveValues, print_target_defaults(prefix))
  write <- function(id, value) {
    if (!is.null(value) && !isTRUE(all.equal(shiny$isolate(held[[id]]), value))) {
      held[[id]] <- value
    }
  }
  lapply(unname(ids), function(id) {
    shiny$observeEvent(input[[id]], write(id, input[[id]]))
  })
  target <- shiny$reactive(read_print_target(held, prefix))
  settled <- NULL
  list(
    target = target,
    set = function(vals) {
      for (id in ids) {
        write(id, vals[[id]])
      }
      settled <<- shiny$isolate(read_print_target(held, prefix))
    },
    on_change = function(fn) {
      shiny$observeEvent(
        target(),
        {
          if (!identical(settled, target())) {
            settled <<- target()
            fn(target())
          }
        },
        ignoreNULL = FALSE,
        ignoreInit = TRUE
      )
    }
  )
}

#' The Print Target's Sidebar Section
#'
#' Plot options rather than an export dialog: the figure is re-fitted to the
#' page as they change, so what is judged on screen is what is printed.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param prefix Character. The engine's input prefix.
#' @param ... Controls of the engine's own, shown under the width.
#' @return An `accordion_panel()`. Its status line is the engine's
#'   `output$<prefix>print_ui`, from `print_status_line()`.
#' @export
print_target_panel <- function(ns, prefix, ...) {
  ids <- print_target_ids(prefix)
  number <- function(field, label, step) {
    shiny$numericInput(
      ns(ids[[field]]),
      label,
      PRINT_DEFAULTS[[field]],
      min = PRINT_RANGE[[field]][[1]],
      max = PRINT_RANGE[[field]][[2]],
      step = step,
      width = "100%",
      # Every accepted value is a re-fit, so a number is read once it is typed.
      updateOn = "blur"
    )
  }
  accordion_panel(
    "Print target",
    icon = shiny$icon("print"),
    input_switch(ns(ids[["on"]]), "Fit to a printed page", FALSE),
    shiny$conditionalPanel(
      sprintf("input['%s']", ids[["on"]]),
      ns = ns,
      number("width_mm", "Width (mm)", 5),
      ...,
      number("line_pt", "Minimum line width (pt)", 0.1),
      number("text_pt", "Minimum text size (pt)", 0.5),
      shiny$uiOutput(ns(paste0(prefix, "print_ui")))
    )
  )
}

#' The Line Under a Print Target Saying What Does Not Fit
#'
#' @param status List from `viz_fit$print_status()`, or NULL.
#' @return A `<div>`, or NULL for a figure that fits.
#' @export
print_status_line <- function(status) {
  if (is.null(status$text)) {
    return(NULL)
  }
  shiny$div(
    class = "text-danger small mb-2",
    role = "status",
    status$text
  )
}

#' A Hidden Note Under a Label Switch
#'
#' Shown when the switch asks for labels the fit left off because no legible
#' size fits the room, so a switch that is on but draws nothing is explained
#' rather than reading as a bug. Toggled with `shinyjs::toggleClass(class =
#' "d-none")`.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param id Character. Unnamespaced element id; ends in `_hint`.
#' @param ... Text of the note.
#' @return A `<div>`, hidden.
#' @export
fit_hint <- function(ns, id, ...) {
  shiny$div(
    id = ns(id),
    class = "text-muted fst-italic small mb-2 d-none",
    ...
  )
}

#' Wire "Reset settings" Up Behind Its Confirmation Dialog
#'
#' Installs both halves: the button opens the dialog, and only the dialog's own
#' button runs the reset. A reset discards mapping layers and annotations that
#' took several steps to build, and there is no undo.
#'
#' @param input,session Shiny input and session objects.
#' @param reset_fn Function of no arguments. Performs the reset.
#' @param extra Character. Passed to `confirm_reset_modal()`.
#' @export
on_confirmed_reset <- function(input, session, reset_fn, extra = NULL) {
  ns <- session$ns
  shiny$observeEvent(
    input$reset_settings,
    shiny$showModal(confirm_reset_modal(ns, extra))
  )
  shiny$observeEvent(input$reset_settings_confirm, {
    shiny$removeModal()
    reset_fn()
  })
  invisible(NULL)
}

# --- Plot Snapshot & Restoration Helpers ------------------------------------

#' Collect Module Input Snapshot
#'
#' Filters and captures current values of all inputs sharing a specified prefix
#' for session saving/restoration.
#'
#' @param input Shiny input object.
#' @param prefix Character. Prefix filtering relevant input IDs.
#' @return Named list of matching input values.
#' @export
collect_input_snapshot <- function(input, prefix) {
  vals <- shiny$reactiveValuesToList(input)
  # A leaflet map reports hovers and clicks as inputs under the map's own id.
  # They are no settings, and hold the name and place of the isolate pointed at.
  vals[startsWith(names(vals), prefix) & !grepl(MAP_EVENT_RE, names(vals))]
}

#' Apply Saved Input Snapshot to Restore UI State
#'
#' Restores saved input state across multiple Shiny widget types using their
#' respective specific update procedures.
#'
#' @param session Shiny session object.
#' @param vals Named list. Input values captured by `collect_input_snapshot()`.
#' @param switches Character vector of switch input IDs.
#' @param selects Character vector of standard select input IDs.
#' @param sliders Character vector of slider input IDs.
#' @param numerics Character vector of numeric input IDs.
#' @param texts Character vector of text input IDs.
#' @param dates Character vector of `dateInput` IDs.
#' @param colors Character vector of color pickr input IDs.
#' @param radio_groups Character vector of radio group button input IDs.
#' @param pretty_radios Character vector of pretty radio button input IDs.
#' @param pickers Character vector of picker input IDs.
#' @param plain_selects Character vector of native `selectInput` IDs.
#' @param virtual_selects Character vector of `virtualSelectInput` IDs.
#' @export
apply_input_snapshot <- function(
  session,
  vals,
  switches = character(),
  selects = character(),
  sliders = character(),
  numerics = character(),
  texts = character(),
  dates = character(),
  colors = character(),
  radio_groups = character(),
  pretty_radios = character(),
  pickers = character(),
  plain_selects = character(),
  virtual_selects = character()
) {
  if (is.null(vals)) {
    return(invisible(NULL))
  }
  get <- function(id) if (id %in% names(vals)) vals[[id]] else NULL

  for (id in switches) {
    v <- get(id)
    if (!is.null(v)) update_switch(id, value = isTRUE(v), session = session)
  }
  for (id in selects) {
    v <- get(id)
    if (!is.null(v)) updatePickerInput(session, id, selected = v)
  }
  for (id in sliders) {
    v <- get(id)
    if (!is.null(v)) shiny$updateSliderInput(session, id, value = v)
  }
  for (id in numerics) {
    v <- get(id)
    if (!is.null(v)) shiny$updateNumericInput(session, id, value = v)
  }
  for (id in texts) {
    v <- get(id)
    if (!is.null(v)) shiny$updateTextInput(session, id, value = v)
  }
  for (id in dates) {
    v <- get(id)
    if (!is.null(v)) shiny$updateDateInput(session, id, value = v)
  }
  # A pickerInput's update message leaves a native <select> untouched, so these
  # cannot ride with `pickers` -- and the reverse is just as true, which is what
  # the two separate families are for.
  for (id in plain_selects) {
    v <- get(id)
    if (!is.null(v)) shiny$updateSelectInput(session, id, selected = v)
  }
  for (id in radio_groups) {
    v <- get(id)
    if (!is.null(v)) updateRadioGroupButtons(session, id, selected = v)
  }
  for (id in pretty_radios) {
    v <- get(id)
    if (!is.null(v)) updatePrettyRadioButtons(session, id, selected = v)
  }
  for (id in pickers) {
    v <- get(id)
    if (!is.null(v)) updatePickerInput(session, id, selected = v)
  }
  # A virtualSelectInput ignores a picker's update message entirely, so these
  # cannot ride along in `pickers`: the control would keep whatever it held and
  # the restore would look like it silently did nothing. Note the argument
  # order — `inputId` first, `session` last (see update_field_select()).
  for (id in virtual_selects) {
    v <- get(id)
    if (!is.null(v)) {
      updateVirtualSelect(inputId = id, session = session, selected = v)
    }
  }

  color_vals <- list()
  for (id in colors) {
    v <- get(id)
    if (!is.null(v)) color_vals[[id]] <- v
  }
  if (length(color_vals)) {
    do.call(reset_viz_colors, c(list(session), color_vals))
  }

  invisible(NULL)
}
