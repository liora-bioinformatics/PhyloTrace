# app/logic/viz_layers.R
#
# The variable-mapping layer list, shared by every engine that lets a reader map
# metadata onto a plot. What a layer *means* lives in app/logic/mapping_engine.R
# (which aesthetic, which palette); what a layer *looks like* in the sidebar,
# and how a saved one is rebuilt, lives here — so the Tree, the MST and the AMR
# heatmap present the same card, the same buttons and the same summary line
# rather than three near-copies that drift apart.

box::use(
  bslib[input_switch],
  rlang[`%||%`],
  shiny[conditionalPanel, div, icon, tagList, tags],
  shinyWidgets[radioGroupButtons],
)
box::use(
  app / logic / date_bins[granularity_label],
  app / logic / field_labels[field_labels_for],
  app / logic / field_profile[MAX_QUAL_LEVELS],
  app / logic / mapping_engine[
    aesthetic_labels,
    layer_levels,
    layer_share_peers,
    normalize_layer_records,
    styled_colors
  ],
  app / logic / viz_helpers[
    HEX_COLOR_RE,
    layer_action_btn,
    scale_select,
    viz_color
  ],
)

#' Canonical shape of one mapping layer.
#'
#' Every engine's snapshot/restore path has to rebuild exactly this, so it is
#' written once. An engine whose default channel is not the tree's overrides
#' `aesthetic` on top of this rather than restating the whole record.
#' @export
LAYER_DEFAULTS <- list(
  id = NA_character_,
  field = NA_character_,
  title = NA_character_,
  aesthetic = NA_character_,
  palette = "viridis",
  reverse = FALSE,
  # Colours picked for single values, a list of hex codes named by value.
  colors = NULL,
  family = "Gradient",
  n_levels = 1L,
  continuous = FALSE,
  transform = NULL,
  granularity = NULL,
  # Off for a record that does not say: it was saved before layers could share
  # a scale, and has to reopen in the colours it was saved in.
  share = FALSE,
  auto = TRUE
)

#' Layer defaults for one medium, with its own opening channel filled in.
#'
#' @param medium Name of a `mapping_engine$MAPPING_MEDIA` entry.
#' @param ... Fields to override.
#' @return A named list shaped like `LAYER_DEFAULTS`.
#' @export
layer_defaults <- function(medium, ...) {
  out <- LAYER_DEFAULTS
  out$aesthetic <- names(aesthetic_labels(medium))[[1]]
  overrides <- list(...)
  for (f in names(overrides)) {
    out[[f]] <- overrides[[f]]
  }
  out
}

#' Rebuild a saved snapshot's layers into records this medium can draw.
#'
#' Two things go wrong with a snapshot and both are handled here rather than in
#' each engine: jsonlite hands a JSON array back as a data frame rather than the
#' list-of-lists the reactiveVal holds, and a saved Analysis may name a channel
#' or a column that no longer exists. A layer on a withdrawn channel is handed
#' back to the engine as an automatic one — dropping it would silently lose a
#' mapping the user asked for — while a layer whose *field* is gone cannot be
#' drawn at all and is removed.
#'
#' @param x A list, a data frame, or NULL.
#' @param defaults Named list from `layer_defaults()`.
#' @param medium Name of a `mapping_engine$MAPPING_MEDIA` entry.
#' @return List of layer records, or NULL when `x` carried nothing.
#' @export
normalize_layers <- function(x, defaults, medium) {
  out <- normalize_layer_records(x, defaults)
  if (is.null(out)) {
    return(NULL)
  }
  channels <- names(aesthetic_labels(medium))
  out <- lapply(out, function(l) {
    if (!isTRUE(l$aesthetic %in% channels)) {
      l$aesthetic <- defaults$aesthetic
      l$auto <- TRUE
    }
    l$colors <- .real_colors(l$colors)
    l
  })
  out <- Filter(function(l) !is.na(l$field %||% NA), out)
  # Fresh ids rather than the saved ones: the card buttons address a layer by id,
  # and the engines go on counting from the number of layers.
  for (i in seq_along(out)) {
    out[[i]]$id <- paste0("L", i)
  }
  out
}

# The entries of a picked-colours list that are colours, or NULL for none. A
# saved plot can hold anything, and these reach style attributes and scripts.
.real_colors <- function(x) {
  ok <- vapply(
    x,
    function(v) is.character(v) && length(v) == 1L && grepl(HEX_COLOR_RE, v),
    logical(1)
  )
  if (length(x) && any(ok)) as.list(x)[ok]
}

# The one-line summary under a layer's title: the channel it draws on, how many
# values it carries, the calendar interval a date is grouped by and the palette.
# Assembled here so a mapping reads identically in every sidebar.
.layer_meta <- function(layer, labels, legend_max = NULL) {
  parts <- c(
    labels[[layer$aesthetic]] %||% layer$aesthetic,
    sprintf("%d values", layer$n_levels),
    if (!is.null(granularity_label(layer$granularity))) {
      paste("by", tolower(granularity_label(layer$granularity)))
    },
    if (length(layer$colors)) {
      "picked colours"
    } else {
      c(layer$palette, if (isTRUE(layer$reverse)) "reversed")
    },
    # A guide lists at most `legend_max` values and counts the rest — fewer,
    # where the figure is not tall enough for that many. Said here too, so a
    # short key list beside a long variable does not read as a fault.
    if (!is.null(legend_max) && isTRUE(layer$n_levels > legend_max)) {
      sprintf("%d listed", legend_max)
    }
  )
  paste(parts, collapse = " \u00b7 ")
}

#' The sidebar's list of mapping layers.
#'
#' One card per layer, each with an edit and a remove button. Both buttons carry
#' the layer id in their *value* rather than in their own input id, so one
#' observer per action serves every row however many times the list re-renders
#' (`viz_helpers$layer_action_btn`).
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param layers List of layer records, in draw order.
#' @param medium Name of a `mapping_engine$MAPPING_MEDIA` entry.
#' @param edit_id Character. Input the edit button writes to.
#' @param delete_id Character. Input the remove button writes to.
#' @param empty_text Character. Shown when nothing is mapped yet.
#' @param legend_max Integer or NULL. Most keys a guide will draw before it
#'   starts counting the remainder.
#' @param order_id Character or NULL. Input the dragged order is written to, as
#'   the layer ids. NULL draws the cards without a grip.
#' @return A Shiny tag.
#' @export
layer_cards <- function(
  ns,
  layers,
  medium,
  edit_id,
  delete_id,
  empty_text = "No mappings yet.",
  legend_max = NULL,
  order_id = NULL
) {
  if (!length(layers)) {
    return(div(class = "text-muted fst-italic mb-2 tree-layer-empty", empty_text))
  }
  labels <- aesthetic_labels(medium)
  # One card has nowhere to go.
  grip <- if (!is.null(order_id) && length(layers) > 1L) {
    function(l) {
      tags$button(
        type = "button",
        class = "tree-layer_grip",
        title = "Drag to reorder, or use the arrow keys",
        `aria-label` = paste("Reorder", l$title),
        icon("grip-vertical")
      )
    }
  }
  div(
    class = "tree-layer-list",
    `data-order-input` = if (!is.null(order_id)) ns(order_id),
    lapply(layers, function(l) {
      div(
        class = "tree-layer-card",
        `data-layer-id` = l$id,
        if (!is.null(grip)) grip(l),
        div(
          class = "tree-layer_body",
          div(class = "tree-layer_title", title = l$title, l$title),
          div(class = "tree-layer_meta", .layer_meta(l, labels, legend_max))
        ),
        layer_action_btn(ns, edit_id, l$id, "pen", "Edit mapping"),
        layer_action_btn(ns, delete_id, l$id, "xmark", "Remove mapping")
      )
    })
  )
}

#' The edit dialog's switch for sharing one layer's colours.
#'
#' Offered only where another mapped variable has the same set of values.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param id Character. Input id.
#' @param layers List of layer records.
#' @param layer_id Id of the layer being edited.
#' @param values Metadata frame.
#' @return A Shiny tag, or NULL.
#' @export
share_switch <- function(ns, id, layers, layer_id, values) {
  names <- .share_titles(layers, layer_id, values)
  if (!length(names)) {
    return(NULL)
  }
  input_switch(
    ns(id),
    paste("Same colours as", paste(names, collapse = ", ")),
    length(layer_share_peers(layers, layer_id, values)$shared) > 0L
  )
}

# The variables one layer shares its colours with, or could.
.share_titles <- function(layers, layer_id, values) {
  peers <- layer_share_peers(layers, layer_id, values)
  named <- if (length(peers$shared)) peers$shared else peers$all
  vapply(layers[named], function(l) l$title, character(1))
}

#' The edit dialog's colour controls: a palette and its direction, or a colour
#' for each value.
#'
#' Single colours are offered for a variable with at most `MAX_QUAL_LEVELS`
#' values, and belong to the scale: every layer sharing it is recoloured.
#'
#' @param ns Function. Module namespace function (`session$ns`).
#' @param prefix Character. Start of every input id, e.g. "nj_layer". The
#'   dialog's date grouping and sharing switch, where it has them, are expected
#'   at `<prefix>_granularity` and `<prefix>_share`.
#' @param layer The layer being edited.
#' @param layers List of all layer records.
#' @param metadata Metadata frame.
#' @param categories Palette families to offer.
#' @param drawn Named colours the engine gives the variable's levels before the
#'   layer's own direction and picks. Not evaluated for a continuum.
#' @param reserved Label of the engine's missing-value level.
#' @return A Shiny tag list. Read back with `read_layer_colors()`.
#' @export
layer_color_controls <- function(ns, prefix, layer, layers, metadata, categories,
                                 drawn, reserved = NULL) {
  id <- function(x) paste0(prefix, "_", x)
  note <- function(...) div(class = "small text-muted mb-2", ...)
  palette <- tagList(
    scale_select(
      ns,
      id("palette"),
      categories = categories,
      selected = layer$palette
    ),
    input_switch(
      ns(id("reverse")),
      "Reverse colour direction",
      isTRUE(layer$reverse)
    )
  )
  levels <- layer_levels(layer, metadata[[layer$field]])
  if (!length(levels)) {
    return(palette)
  }
  if (length(levels) > MAX_QUAL_LEVELS) {
    return(tagList(
      palette,
      note(sprintf(
        "Single colours can be picked for up to %d values. This variable has %d.",
        MAX_QUAL_LEVELS,
        length(levels)
      ))
    ))
  }

  # In the legend's order. Each input is numbered by its place in `levels`,
  # which is how read_layer_colors() finds it again.
  cols <- styled_colors(drawn, layer, reserved)
  cols <- cols[!names(cols) %in% reserved]
  at <- match(trimws(names(cols)), levels)
  swatches <- div(
    class = "viz-color-grid mb-3",
    lapply(which(!is.na(at) & !duplicated(at)), function(i) {
      viz_color(
        ns,
        id(paste0("color_", at[[i]])),
        levels[[at[[i]]]],
        # A generated palette carries an alpha byte the picker has no use for.
        substr(cols[[i]], 1L, 7L)
      )
    })
  )
  if (!is.null(layer$granularity)) {
    # The swatches are the intervals of the grouping the dialog opened with.
    same <- sprintf("input.%s == '%s'", id("granularity"), layer$granularity)
    swatches <- tagList(
      conditionalPanel(same, swatches, ns = ns),
      conditionalPanel(
        sprintf("!(%s)", same),
        note("Apply the new grouping first, then pick its colours."),
        ns = ns
      )
    )
  }
  shared <- .share_titles(layers, layer$id, metadata)
  tagList(
    radioGroupButtons(
      ns(id("color_mode")),
      "Colours",
      choiceNames = c("Colour scale", "Pick each"),
      choiceValues = c("scale", "each"),
      selected = if (length(layer$colors)) "each" else "scale",
      justified = TRUE,
      size = "sm",
      width = "100%"
    ),
    conditionalPanel(
      sprintf("input.%s == 'scale'", id("color_mode")),
      palette,
      ns = ns
    ),
    conditionalPanel(
      sprintf("input.%s == 'each'", id("color_mode")),
      swatches,
      if (length(shared)) {
        conditionalPanel(
          sprintf("input.%s", id("share")),
          note(paste0(
            "Recolours ",
            paste(c(layer$title, shared), collapse = ", "),
            "."
          )),
          ns = ns
        )
      },
      ns = ns
    )
  )
}

#' Read `layer_color_controls()` back onto the layer they were drawn for.
#'
#' Call before the dialog's new date grouping is set on the layer.
#'
#' @param input Shiny input object.
#' @param prefix,metadata As passed to `layer_color_controls()`.
#' @param layer The layer as it was when the dialog opened.
#' @return The layer, updated.
#' @export
read_layer_colors <- function(input, prefix, layer, metadata) {
  read <- function(x) input[[paste0(prefix, "_", x)]]
  was <- layer$colors
  layer$palette <- read("palette") %||% layer$palette
  layer$reverse <- isTRUE(read("reverse") %||% layer$reverse)
  layer$colors <- NULL
  # Read only where this dialog offered them: an input outlives the dialog that
  # last drew it.
  levels <- layer_levels(layer, metadata[[layer$field]])
  mode <- read("color_mode") %||% if (length(was)) "each" else "scale"
  if (
    !length(levels) ||
      length(levels) > MAX_QUAL_LEVELS ||
      !identical(mode, "each")
  ) {
    return(layer)
  }
  picked <- lapply(seq_along(levels), function(i) {
    read(paste0("color_", i)) %||% was[[levels[[i]]]]
  })
  names(picked) <- levels
  layer$colors <- .real_colors(picked)
  layer
}

#' Whether a layer set already holds this variable.
#'
#' One variable, one layer: mapping the same column twice draws the same marks
#' over themselves and produces two identical legend entries.
#'
#' @param layers List of layer records.
#' @param field Column name.
#' @return TRUE when the field is already mapped.
#' @export
layer_has_field <- function(layers, field) {
  any(vapply(layers, function(l) identical(l$field, field), logical(1)))
}

#' Drop one layer by id.
#'
#' @param layers List of layer records.
#' @param id Layer id.
#' @return The list without it.
#' @export
drop_layer <- function(layers, id) {
  Filter(function(l) !identical(l$id, id), layers)
}

#' Put the layers in the order their cards were dragged into.
#'
#' Only the order changes. Ids the list does not hold are ignored, and a layer
#' the browser did not name (added since the cards were drawn) goes last.
#'
#' @param layers List of layer records.
#' @param ids Layer ids, in the order wanted.
#' @return The layers, reordered.
#' @export
reorder_layers <- function(layers, ids) {
  have <- vapply(layers, function(l) l$id, character(1))
  at <- match(unique(as.character(unlist(ids))), have)
  at <- at[!is.na(at)]
  layers[c(at, setdiff(seq_along(layers), at))]
}

#' Fetch one layer by id.
#'
#' @param layers List of layer records.
#' @param id Layer id.
#' @return The record, or NULL.
#' @export
find_layer <- function(layers, id) {
  hit <- Filter(function(l) identical(l$id, id), layers)
  if (length(hit)) hit[[1]] else NULL
}

#' A layer id generator backed by a counter reactiveVal.
#'
#' Ids must never be reused: a stale card's button would otherwise address the
#' layer that replaced it.
#'
#' @param seq_val A `shiny::reactiveVal` holding the counter.
#' @return A function returning the next id.
#' @export
layer_id_source <- function(seq_val) {
  function() {
    n <- seq_val() + 1L
    seq_val(n)
    paste0("L", n)
  }
}

#' Default name for a plot saved into an Analysis.
#'
#' "<type> - <variable>" when the snapshot maps exactly one variable, otherwise
#' just "<type>". Variables are the distinct fields of the engine's `.layers`
#' plus, for the Tree, one per AMR heatmap panel (keyed by its element type).
#'
#' @param plot_type The short type key ("MST", "Tree", "Map", "Epi", "AMR").
#' @param snapshot The engine's `snapshot()` list.
#' @return A single string.
#' @export
default_save_name <- function(plot_type, snapshot) {
  fields <- unlist(lapply(snapshot$.layers, function(l) l$field))
  fields <- unique(fields[!is.na(fields) & nzchar(fields)])
  labels <- field_labels_for(fields)
  for (h in snapshot$.heatmaps) {
    key <- h$element %||% NA_character_
    if (is.na(key) || key %in% fields) next
    fields <- c(fields, key)
    title <- h$title %||% NA_character_
    labels <- c(labels, if (is.na(title) || !nzchar(title)) key else title)
  }
  if (length(fields) == 1L) paste(plot_type, "-", labels) else plot_type
}
