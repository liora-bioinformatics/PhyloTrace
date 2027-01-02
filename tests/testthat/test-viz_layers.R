box::use(
  testthat[
    expect_identical,
    expect_length,
    expect_match,
    expect_null,
    expect_true,
    test_that
  ],
)
box::use(
  app / logic / viz_layers,
)

impl <- attr(viz_layers, "namespace")

ns <- function(id) paste0("mod-", id)

a_layer <- function(...) {
  rec <- list(
    id = "L1",
    field = "country",
    title = "Country",
    aesthetic = "annotation",
    palette = "Set1",
    family = "Qualitative",
    n_levels = 3L,
    continuous = FALSE,
    transform = NULL,
    granularity = NULL,
    auto = TRUE
  )
  overrides <- list(...)
  for (f in names(overrides)) rec[[f]] <- overrides[[f]]
  rec
}

test_that("layer_defaults opens each medium on a channel it actually has", {
  expect_identical(viz_layers$layer_defaults("amr")$aesthetic, "annotation")
  expect_identical(viz_layers$layer_defaults("mst")$aesthetic, "node_fill")
  # An engine may override the opening channel without restating the record.
  tree <- viz_layers$layer_defaults("tree", aesthetic = "tiplab_color")
  expect_identical(tree$aesthetic, "tiplab_color")
  expect_identical(tree$auto, TRUE)
})

test_that("normalize_layers rebuilds records from a data frame", {
  # jsonlite hands a saved JSON array back as a data frame, not a list of lists.
  saved <- data.frame(
    id = c("L1", "L2"),
    field = c("country", "host"),
    title = c("Country", "Host"),
    aesthetic = "annotation",
    palette = c("Set1", "Set2"),
    n_levels = c(3L, 2L),
    stringsAsFactors = FALSE
  )
  out <- viz_layers$normalize_layers(
    saved,
    viz_layers$layer_defaults("amr"),
    "amr"
  )
  expect_length(out, 2L)
  expect_identical(out[[2]]$field, "host")
  # Anything the snapshot did not carry comes from the defaults.
  expect_identical(out[[1]]$auto, TRUE)
})

test_that("normalize_layers hands a withdrawn channel back to the engine", {
  out <- viz_layers$normalize_layers(
    list(a_layer(aesthetic = "tippoint_shape", auto = FALSE)),
    viz_layers$layer_defaults("amr"),
    "amr"
  )
  # The AMR heatmap has no tip points, so the saved channel cannot be honoured —
  # but dropping the layer would silently lose a mapping the user asked for.
  expect_identical(out[[1]]$aesthetic, "annotation")
  expect_identical(out[[1]]$auto, TRUE)
})

test_that("normalize_layers drops a record with no field to draw", {
  out <- viz_layers$normalize_layers(
    list(a_layer(), a_layer(id = "L2", field = NA_character_)),
    viz_layers$layer_defaults("amr"),
    "amr"
  )
  expect_length(out, 1L)
  expect_null(viz_layers$normalize_layers(NULL, list(), "amr"))
})

test_that("the card's summary line names channel, count, grouping and palette", {
  meta <- impl$.layer_meta(
    a_layer(granularity = "month", n_levels = 30L),
    c(annotation = "Annotation strip"),
    legend_max = 9L
  )
  expect_identical(
    meta,
    "Annotation strip · 30 values · by month · Set1 · 9 listed"
  )
  # Nothing absent leaves a stray separator behind.
  expect_identical(
    impl$.layer_meta(a_layer(), c(annotation = "Annotation strip")),
    "Annotation strip · 3 values · Set1"
  )
})

test_that("the summary line says when a palette is reversed or replaced", {
  line <- function(...) {
    impl$.layer_meta(a_layer(...), c(annotation = "Annotation strip"))
  }
  expect_match(line(reverse = TRUE), "Set1 · reversed$")
  expect_match(line(colors = list(a = "#112233")), "· picked colours$")
})

# --- Picking a colour for each value -----------------------------------------

three <- data.frame(country = c("b", "a", "", "c", NA), stringsAsFactors = FALSE)
PAL <- c(a = "#111111FF", b = "#222222FF", c = "#333333FF", none = "#9E9E9E")

controls <- function(layer, md, drawn = PAL, layers = list(layer)) {
  as.character(viz_layers$layer_color_controls(
    ns, "x", layer, layers, md, "Qualitative", drawn, "none"
  ))
}

test_that("each value gets a swatch in the colour it has, missing ones none", {
  html <- controls(a_layer(colors = list(b = "#ABCDEF")), three)
  expect_match(html, 'id="mod-x_color_3"', fixed = TRUE)
  expect_true(!grepl("x_color_4", html, fixed = TRUE))
  expect_match(html, '"default":"#111111"', fixed = TRUE)
  expect_match(html, '"default":"#ABCDEF"', fixed = TRUE)
  expect_true(!grepl("#9E9E9E", html, fixed = TRUE))
})

test_that("past the cap the dialog says why, and a continuum needs no reason", {
  many <- data.frame(country = letters[1:10])
  html <- controls(a_layer(), many, stop("not needed"))
  expect_match(html, "up to 9 values. This variable has 10.", fixed = TRUE)
  expect_true(!grepl("x_color_", html, fixed = TRUE))
  html <- controls(a_layer(continuous = TRUE), many, stop("not needed"))
  expect_match(html, "mod-x_reverse", fixed = TRUE)
  expect_true(!grepl("up to", html, fixed = TRUE))
})

test_that("the dialog names every variable a pick recolours", {
  md <- data.frame(country = c("a", "b"), host = c("b", "a"))
  one <- a_layer(share = TRUE)
  two <- a_layer(id = "L2", field = "host", title = "Host", share = TRUE)
  html <- controls(one, md, PAL[1:2], list(one, two))
  expect_match(html, "Recolours Country, Host.", fixed = TRUE)
})

test_that("only what the dialog offered is read back", {
  input <- list(
    x_palette = "Dark2", x_reverse = TRUE, x_color_mode = "each",
    x_color_1 = "#AA0000", x_color_2 = "#00AA00", x_color_9 = "#0000AA"
  )
  read <- function(input, layer, md = three) {
    viz_layers$read_layer_colors(input, "x", layer, md)
  }
  l <- read(input, a_layer(colors = list(c = "#0A0A0A")))
  expect_identical(l$palette, "Dark2")
  expect_true(l$reverse)
  # The third swatch never reported, so its value keeps what it had.
  expect_identical(l$colors, list(a = "#AA0000", b = "#00AA00", c = "#0A0A0A"))

  input$x_color_mode <- "scale"
  expect_null(read(input, l)$colors)
  # Swatches left over from another variable's dialog.
  input$x_color_mode <- "each"
  expect_null(read(input, a_layer(), data.frame(country = letters[1:10]))$colors)
  expect_null(read(input, a_layer(continuous = TRUE))$colors)
})

test_that("picked colours survive being saved with a plot, and only colours do", {
  keys <- list("R" = "#D7191C", "not tested / n.a." = "#2C7BB6")
  sets <- list(
    list(a_layer(colors = keys)),
    list(a_layer(colors = list(R = "#D7191C"))),
    list(
      a_layer(reverse = TRUE),
      a_layer(id = "L2", colors = keys),
      a_layer(id = "L3", colors = list(x = "#112233"))
    )
  )
  for (layers in sets) {
    json <- jsonlite::toJSON(
      list(.layers = layers), auto_unbox = TRUE, null = "null", na = "null"
    )
    back <- viz_layers$normalize_layers(
      jsonlite::parse_json(json, simplifyVector = TRUE)$.layers,
      viz_layers$layer_defaults("amr"),
      "amr"
    )
    for (i in seq_along(layers)) {
      expect_identical(back[[i]]$colors, layers[[i]]$colors)
      expect_identical(isTRUE(back[[i]]$reverse), isTRUE(layers[[i]]$reverse))
    }
  }
  bad <- viz_layers$normalize_layers(
    list(a_layer(colors = list(a = "red;background:url(//a)", b = "#112233"))),
    viz_layers$layer_defaults("amr"),
    "amr"
  )
  expect_identical(bad[[1]]$colors, list(b = "#112233"))
})

test_that("layer_cards puts the layer id in each button's value", {
  html <- paste(
    as.character(
      viz_layers$layer_cards(ns, list(a_layer()), "amr", "edit", "del")
    ),
    collapse = ""
  )
  expect_match(html, "mod-edit", fixed = TRUE)
  expect_match(html, "mod-del", fixed = TRUE)
  expect_match(html, "&quot;L1&quot;", fixed = TRUE)
})

test_that("an empty layer set renders its own message", {
  html <- paste(
    as.character(
      viz_layers$layer_cards(
        ns, list(), "amr", "edit", "del",
        empty_text = "No variables mapped."
      )
    ),
    collapse = ""
  )
  expect_match(html, "No variables mapped.", fixed = TRUE)
})

test_that("the list helpers find, drop and test membership by id", {
  layers <- list(a_layer(), a_layer(id = "L2", field = "host"))
  expect_identical(viz_layers$find_layer(layers, "L2")$field, "host")
  expect_null(viz_layers$find_layer(layers, "L9"))
  expect_length(viz_layers$drop_layer(layers, "L1"), 1L)
  expect_true(viz_layers$layer_has_field(layers, "host"))
  expect_true(!viz_layers$layer_has_field(layers, "city"))
})

test_that("layer ids are never reused", {
  counter <- local({
    n <- 0L
    function(v) {
      if (missing(v)) n else n <<- v
    }
  })
  nxt <- viz_layers$layer_id_source(counter)
  expect_identical(c(nxt(), nxt(), nxt()), c("L1", "L2", "L3"))
})

# --- default_save_name ------------------------------------------------------

test_that("default_save_name names the one mapped variable, else just the type", {
  lay <- function(field) list(field = field)
  name <- viz_layers$default_save_name

  expect_identical(name("Map", list()), "Map")
  expect_identical(name("Map", list(.layers = list())), "Map")
  expect_identical(
    name("Map", list(.layers = list(lay("geo_loc_name_country")))),
    "Map - Country"
  )
  # The same field twice is still one variable.
  expect_identical(
    name("MST", list(.layers = list(lay("source"), lay("source")))),
    "MST - Source"
  )
  expect_identical(
    name("MST", list(.layers = list(lay("source"), lay("organism")))),
    "MST"
  )
  expect_identical(
    name("Epi", list(.layers = list(lay(NA_character_), lay("source")))),
    "Epi - Source"
  )
  # A Tree's AMR heatmap panels count too, under their title.
  heat <- list(element = "AMR", title = "AMR genes")
  expect_identical(
    name("Tree", list(.layers = list(), .heatmaps = list(heat))),
    "Tree - AMR genes"
  )
  expect_identical(
    name("Tree", list(.layers = list(lay("source")), .heatmaps = list(heat))),
    "Tree"
  )
})

test_that("reorder_layers moves layers and never loses one", {
  ls <- lapply(c("L1", "L2", "L3"), function(id) list(id = id))
  ids <- function(x) vapply(x, function(l) l$id, "")
  expect_identical(
    ids(viz_layers$reorder_layers(ls, list("L3", "L1", "L2"))), c("L3", "L1", "L2")
  )
  # An unknown id is ignored, a repeated one counts once, a missing one trails.
  expect_identical(
    ids(viz_layers$reorder_layers(ls, c("L2", "L9", "L2"))), c("L2", "L1", "L3")
  )
  expect_identical(viz_layers$reorder_layers(list(), "L1"), list())
})
