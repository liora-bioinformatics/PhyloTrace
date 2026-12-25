# A database can come from anywhere. Its text is shown as text, its schema and
# file names are checked, and what it says about the user's choices is ignored.

box::use(
  jsonlite[parse_json, toJSON],
  leaflet[leaflet],
  shiny[NS, reactive, testServer],
  testthat[
    expect_error, expect_false, expect_identical, expect_length, expect_match,
    expect_no_match, expect_null, expect_true, test_that
  ],
  withr[defer, local_options, local_tempdir],
)
box::use(
  app / logic / analysis_data,
  app / logic / analysis_store,
  app / logic / database_functions[load_locus_alleles, read_metadata_table, remove_isolates],
  app / logic / db_compat,
  app / logic / db_connect,
  app / logic / db_import,
  app / logic / db_integrity,
  app / logic / epi_plot,
  app / logic / functions[color_sequence],
  app / logic / geocode_cache,
  app / logic / issue_report,
  app / logic / mlst_scheme,
  app / logic / mst_plot,
  app / logic / overview_ui,
  app / logic / profile_io,
  app / logic / sheet_grid,
  app / logic / viz_export,
  app / logic / viz_helpers,
  app / logic / viz_layers,
  app / view / typing,
  app / view / visualization,
  app / view / visualization_map,
  app / view / visualization_tree,
)

map <- attr(visualization_map, "namespace")
tree <- attr(visualization_tree, "namespace")

MARKUP <- "<img src=x onerror=\"a('b')\">"
QUOTES <- "x'); a(\"b\"); ('"

run <- function(path, ...) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  for (sql in c(...)) DBI::dbExecute(con, sql)
}

new_db <- function(dir, name = "t.db", ...) {
  path <- file.path(dir, name)
  build_db(path, default_local(), metadata = meta_df(c("A", "B")), ...)
  path
}

all_calls <- function(x) {
  if (is.call(x)) {
    c(list(x), unlist(lapply(as.list(x), all_calls), recursive = FALSE))
  } else if (is.expression(x) || is.pairlist(x)) {
    unlist(lapply(as.list(x), all_calls), recursive = FALSE)
  }
}

expect_text <- function(html) {
  html <- paste(as.character(html), collapse = "\n")
  expect_no_match(html, "<img", fixed = TRUE)
  expect_match(html, "&lt;img", fixed = TRUE)
}

# The string a button's onclick hands over, as the browser would read it.
handed_over <- function(button, pattern) {
  js <- button$attribs$onclick
  parse_json(paste0("[", sub(pattern, "\\1", js), "]"))[[1]]
}

# --- Text on the page --------------------------------------------------------

test_that("an allele sequence is drawn as text", {
  expect_text(color_sequence(MARKUP))
  expect_identical(color_sequence("AT"), "<span class='base-a'>A</span><span class='base-t'>T</span>")
})

test_that("a tree node's tooltip is drawn as text", {
  meta <- data.frame(isolate = c(MARKUP, "b", "c"), country = c("x", MARKUP, "y"))
  expect_text(mst_plot$mst_node_titles(MARKUP, meta))
  expect_text(mst_plot$mst_node_titles(paste0(MARKUP, "\nc"), meta))
  expect_text(mst_plot$mst_node_titles("b", meta, fields = "country"))
})

test_that("a map marker's popup is drawn as text", {
  coords <- data.frame(isolate = MARKUP, x = 1)
  names(coords)[2] <- MARKUP
  html <- map$build_popup(coords, names(coords))
  expect_text(html)
  expect_identical(lengths(gregexpr("&lt;img", html)), 2L)
})

legend_options <- function(...) {
  utils::modifyList(
    list(
      legend = TRUE, legend_pos = "topright", legend_title = "", legend_digits = 0,
      chart_type = "pie", chart_size = 40, chart_opacity = 1, chart_cluster = FALSE,
      region_fixed_scale = FALSE,
      layer = list(field = "specimen", palette = "Set1", continuous = FALSE, title = MARKUP)
    ),
    list(...)
  )
}

legend_of <- function(m) {
  call <- Filter(function(x) identical(x$method, "addLegend"), m$x$calls)[[1]]
  list(title = call$args[[1]]$title, labels = call$args[[1]]$labels)
}

test_that("map legends are drawn as text", {
  coords <- data.frame(
    isolate = c("a", "b"), latitude = c(1, 2), longitude = c(1, 2), specimen = c(MARKUP, "Blood")
  )
  o <- legend_options()
  markers <- legend_of(map$marker_legend(leaflet(), map$marker_fill(coords, o), o))
  expect_text(markers$title)
  expect_text(markers$labels)
  own <- legend_options(legend_title = MARKUP)
  expect_text(legend_of(map$marker_legend(leaflet(), map$marker_fill(coords, own), own))$title)
  expect_text(legend_of(map$heat_legend(leaflet(), 3, own))$title)
  expect_match(map$legend_title(legend_options(), MARKUP), "&lt;img", fixed = TRUE)
})

test_that("a sequence type is drawn as text", {
  cell <- attr(typing, "namespace")$st_cell
  expect_text(cell("known", MARKUP, ""))
  expect_text(cell("inferred", MARKUP, ""))
  expect_identical(cell("known", "131", ""), "131")
})

test_that("allele ids are integers, whatever the column holds", {
  path <- new_db(local_tempdir())
  before <- load_locus_alleles(path, "g1")
  run(path, "INSERT INTO mlst VALUES (999, 'A', 'g1', '<img src=x>')")
  expect_identical(load_locus_alleles(path, "g1"), before)
})

# --- Values in page scripts --------------------------------------------------

test_that("a layer button hands over its id unchanged", {
  btn <- viz_helpers$layer_action_btn(NS("x"), "edit", QUOTES, "pen", "Edit")
  expect_identical(
    handed_over(btn, "^Shiny[.]setInputValue\\('x-edit', (.*), \\{priority: 'event'\\}\\)$"),
    QUOTES
  )
})

test_that("a heatmap's gene button hands over its id unchanged", {
  btn <- tree$.heatmap_genes_btn(NS("x"), QUOTES)
  id <- handed_over(btn, "^var e=document[.]getElementById\\((.*)\\);if\\(e&&.*$")
  expect_identical(id, NS("x")(tree$.heatmap_gene_input_id(QUOTES)))
})

test_that("saved layers and annotations get new ids and only real colours", {
  saved <- data.frame(id = QUOTES, field = c("a", "b"))
  layers <- viz_layers$normalize_layers(saved, viz_layers$layer_defaults("tree"), "tree")
  expect_identical(vapply(layers, function(l) l$id, ""), c("L1", "L2"))

  anno <- epi_plot$as_epi_annotations(data.frame(
    id = QUOTES, type = "period", start = "2026-01-01", end = "2026-01-02",
    label = "x", color = c("red;background:url(//a)", "#112233")
  ))
  expect_identical(anno$id, c("a_restored_1", "a_restored_2"))
  expect_identical(anno$color, c(epi_plot$EPI_ANNO_COLOR_DEFAULT, "#112233"))
})

test_that("a saved plot of no known kind is not opened", {
  path <- new_db(local_tempdir())
  analysis_store$ensure_schema(path)
  aid <- analysis_store$add_analysis(path, "a")
  add <- function(json) analysis_store$upsert_plot(path, aid, NULL, "p", "AMR", json, NA, NA)
  request <- shiny::reactiveVal(NULL)
  bad <- c(
    add(toJSON(list(plot_type = MARKUP), auto_unbox = TRUE)),
    add(toJSON(list(plot_type = c("AMR", "MST")))), add("[1]"), add("7"), add("C:/a.json")
  )
  testServer(
    visualization$server,
    args = list(db_path = reactive(path), open_ctx = request),
    {
      session$flushReact()
      for (id in bad) {
        request(list(plot_id = id, nonce = id))
        session$flushReact()
        expect_length(shiny::isolate(tabs()), 0L)
      }
    }
  )
})

test_that("stored lists of isolates are read as JSON, never as a file or address", {
  file <- file.path(local_tempdir(), "x.json")
  writeLines('["A"]', file)
  expect_identical(analysis_store$parse_selection(file), character(0))
  expect_identical(analysis_store$parse_selection("http://127.0.0.1:9/x"), character(0))
  expect_identical(analysis_store$parse_selection('["A","B"]'), c("A", "B"))
  expect_identical(analysis_store$parse_selection("[]"), character(0))
  expect_null(analysis_store$parse_selection(NA_character_))
})

test_that("ids of Analyses are integers, whatever the table holds", {
  path <- new_db(local_tempdir())
  run(
    path,
    "CREATE TABLE phylotrace_analyses (id, name, description, created, modified,
       isolate_selection, isolate_universe)",
    "INSERT INTO phylotrace_analyses (id, name) VALUES (''');a(''1', 'x')"
  )
  expect_length(analysis_store$list_analyses(path)$id, 0L)
})

test_that("a comment mark in a name leaves an exported widget readable", {
  file <- file.path(local_tempdir(), "w.html")
  viz_export$save_widget_html(
    leaflet::addMarkers(leaflet(), 0, 0, popup = "<!--<script>"), file
  )
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "\\u0021--", fixed = TRUE)
  json <- sub('.*<script type="application/json" data-for="[^"]+">(.*?)</script>.*', "\\1", html)
  expect_no_match(json, "<!--", fixed = TRUE)
  expect_match(as.character(toJSON(parse_json(json))), "<!--", fixed = TRUE)
})

test_that("drop-downs draw their options as text", {
  # app/js/virtual-select-text.js wraps these functions of the library; it stops
  # the app's scripts when they are gone, which is better noticed here.
  lib <- list.files(
    system.file(package = "shinyWidgets"), "^virtual-select.*[.]js$",
    recursive = TRUE, full.names = TRUE
  )
  src <- paste(unlist(lapply(lib, readLines, warn = FALSE)), collapse = "\n")
  for (name in c("renderOptions", "getSelectedOptions", "visibleOptions", "fullDetails")) {
    expect_match(src, name, fixed = TRUE)
  }
  root <- box::file("../..")
  bundle <- readLines(file.path(root, "app/static/js/app.min.js"), warn = FALSE)
  expect_true(any(grepl("ptTextOnly", bundle, fixed = TRUE)))
})

# --- The database file -------------------------------------------------------

# SQL that writes a row of sqlite_master directly, as another tool could.
forge <- function(path, type, sql) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "PRAGMA writable_schema = ON")
  DBI::dbExecute(
    con,
    sprintf("INSERT INTO sqlite_master VALUES (%s, 'tr', 'metadata', 0, ?)", type),
    params = list(sql)
  )
}

TRIGGER <- "CREATE TRIGGER tr AFTER UPDATE ON metadata BEGIN DELETE FROM mlst; END"

test_that("a database with triggers, views or virtual tables is refused everywhere", {
  dir <- local_tempdir()
  good <- new_db(dir, "good.db")
  make <- list(
    trigger = function(p) run(p, TRIGGER),
    view = function(p) run(p, "CREATE VIEW v AS SELECT 1"),
    virtual = function(p) run(p, "CREATE VIRTUAL TABLE v USING fts5(a)"),
    upper = function(p) forge(p, "'TRIGGER'", TRIGGER),
    blob = function(p) forge(p, "CAST('trigger' AS BLOB)", TRIGGER),
    null = function(p) forge(p, "NULL", TRIGGER),
    posing = function(p) forge(p, "'table'", TRIGGER)
  )
  for (kind in names(make)) {
    path <- new_db(dir, paste0(kind, ".db"))
    make[[kind]](path)
    # SQLite itself gives up on some of the forged ones, at the first query.
    for (open in list(db_connect$connect, db_compat$connect_ro)) {
      expect_error(
        {
          con <- open(path)
          defer(DBI::dbDisconnect(con))
          DBI::dbGetQuery(con, "SELECT * FROM metadata")
        },
        "triggers|malformed",
        info = kind
      )
    }
    expect_false(db_compat$check_db_loadable(path)$ok, info = kind)
    con <- db_connect$connect(good)
    expect_error(db_compat$attach_ro(con, path, "src"), info = kind)
    DBI::dbDisconnect(con)
  }
  expect_identical(
    db_compat$check_db_loadable(file.path(dir, "view.db"))$reason,
    db_connect$FOREIGN_SCHEMA_REASON
  )
  expect_true(db_compat$check_db_loadable(good)$ok)
})

test_that("a backup with a trigger is not restored", {
  dir <- local_tempdir()
  path <- new_db(dir)
  backup <- paste0(path, ".bak-20260101-000000")
  file.copy(path, backup)
  run(backup, TRIGGER)
  before <- unname(tools::md5sum(path))
  expect_error(db_import$restore_backup(path, backup), "triggers")
  expect_identical(unname(tools::md5sum(path)), before)
})

test_that("a table's name is only ever a name", {
  path <- new_db(local_tempdir())
  run(path, 'CREATE TABLE "x"" WHERE no_such_function(1) --" (a)', "INSERT INTO mlst VALUES (999, 'A', 'g1', 77777)")
  d <- db_integrity$diagnose(path)
  defer(db_integrity$discard_candidate(d))
  expect_no_match(paste(unlist(d[c("kind", "reason", "error")]), collapse = " "), "no_such_function")
  expect_identical(db_connect$quote_ident(c('a"b', "c")), c('"a""b"', '"c"'))
  expect_identical(db_connect$quote_ident(character(0)), character(0))
})

test_that("no connection loads extensions", {
  con <- db_connect$connect(new_db(local_tempdir()))
  defer(DBI::dbDisconnect(con))
  expect_error(DBI::dbGetQuery(con, "SELECT load_extension('x')"), "not authorized|no such function")

  root <- box::file("../../app")
  files <- list.files(root, "[.]R$", recursive = TRUE, full.names = TRUE)
  for (f in files) {
    calls <- Filter(
      function(e) is.call(e) && sub(".*\\$", "", deparse(e[[1]])[1]) == "dbConnect",
      as.list(all_calls(parse(f, keep.source = FALSE)))
    )
    for (call in calls) {
      expect_identical(call$loadable.extensions, FALSE, info = basename(f))
    }
  }
})

# --- Exports -----------------------------------------------------------------

test_that("locus names that are no file names stop a per-locus export", {
  dir <- local_tempdir()
  path <- new_db(dir)
  run(path, "UPDATE mlst SET gene = '../../g1' WHERE gene = 'g1'")
  expect_error(
    profile_io$export_typing_results(
      path, file.path(dir, "out.tsv"), "A",
      format = "tsv", sequences = "per_locus"
    ),
    "file names"
  )
  expect_length(list.files(dir, "fasta$", recursive = TRUE), 0L)
})

test_that("only numbers from a stored scheme reach the file claMLST reads", {
  dir <- local_tempdir()
  path <- new_db(dir)
  mlst_scheme$store_mlst_scheme(
    path,
    list(
      loci = "adk",
      profiles = data.frame(st = 1L, locus = "adk", allele = 1L),
      alleles = data.frame(locus = "adk", allele = 1L, sequence = "ATGAAATAA")
    ),
    list(
      name = "Toy", source = "pubmlst", source_label = "x", version = "1",
      species = "Testus organismus"
    )
  )
  run(
    path,
    "DELETE FROM cla_scheme_profiles",
    "INSERT INTO cla_scheme_profiles (st, locus, allele) VALUES ('2\t7', 'adk', 1)"
  )
  mlst_scheme$materialize_mlst_scheme(path, dir)
  expect_identical(readLines(file.path(dir, "profiles.tsv")), "ST\tadk")
})

test_that("a table for a spreadsheet holds no formulas", {
  file <- file.path(local_tempdir(), "x.csv")
  df <- data.frame(
    name = c("=1+1", "+a", "-b", "@c", "\n=d", "-", "-1.5", NA, "a,\"b\""),
    n = 1:9
  )
  profile_io$write_delim_table(df, file, sep = ",")
  back <- utils::read.csv(file, colClasses = "character")
  expect_identical(
    back$name,
    c("'=1+1", "'+a", "'-b", "'@c", "'\n=d", "-", "-1.5", "", "a,\"b\"")
  )
  expect_identical(profile_io$unguard_cells(back$name[1:7]), df$name[1:7])

  # Every CSV file the app writes goes through that function.
  for (f in list.files(box::file("../../app"), "[.]R$", recursive = TRUE, full.names = TRUE)) {
    expect_false(any(grepl("write[.]csv2?\\(", readLines(f, warn = FALSE))), info = f)
  }
})

# --- Privacy -----------------------------------------------------------------

test_that("consent stored inside a database counts for nothing", {
  local_options(phylotrace.config_dir = local_tempdir())
  dir <- local_tempdir()
  path <- new_db(dir)
  analysis_store$ensure_schema(path)
  run(path, "INSERT INTO phylotrace_meta VALUES ('geocode_online_consent', '2026-01-01T00:00:00Z')")
  expect_false(geocode_cache$read_geocode_consent(path))

  # Given here, it holds for this file at this place only.
  expect_true(geocode_cache$write_geocode_consent(path))
  expect_true(geocode_cache$read_geocode_consent(path))
  copy <- file.path(dir, "copy.db")
  file.copy(path, copy)
  expect_false(geocode_cache$read_geocode_consent(copy))
})

# A database with a finalized Analysis of A and B, its plot and a cached place.
named_db <- function() {
  path <- new_db(local_tempdir(.local_envir = parent.frame()))
  analysis_store$ensure_schema(path)
  aid <- analysis_store$add_analysis(
    path, "Outbreak",
    isolate_selection = '["A"]', isolate_universe = '["A","B"]'
  )
  engine <- list(
    nj_root_isolate = "A", nj_size = 3L, .layers = list(), gone = NULL,
    map_marker_click = list(id = "A", lat = 1)
  )
  snap <- list(plot_type = "Tree", selection = "A", selection_resolved = c("A", "B"), engine = engine)
  pid <- analysis_store$upsert_plot(
    path, aid, NULL, "Tree 1", "Tree",
    as.character(toJSON(snap, auto_unbox = TRUE, null = "null")), "img",
    analysis_data$record_data(analysis_data$read_state(path), c("A", "B")),
    figure_b64 = "full-size-img"
  )
  analysis_store$finalize_analysis(path, aid, "me")
  list(path = path, aid = aid, pid = pid)
}

all_text <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  unlist(lapply(
    c("phylotrace_analyses", "phylotrace_plots", "phylotrace_analysis_log"),
    function(t) unlist(lapply(DBI::dbReadTable(con, t), as.character))
  ))
}

test_that("a removed isolate stays in saved Analyses unless asked otherwise", {
  fx <- named_db()
  before <- all_text(fx$path)
  expect_identical(analysis_store$analyses_naming(fx$path, "A")$finalized, TRUE)
  expect_identical(nrow(analysis_store$analyses_naming(fx$path, "C")), 0L)
  remove_isolates(fx$path, "A")
  expect_identical(all_text(fx$path), before)
})

test_that("a removed isolate can be taken out of the saved Analyses", {
  fx <- named_db()
  state <- analysis_data$read_state(fx$path)
  sum_of <- function(x) x[state$isolates == "A"]
  modified <- analysis_store$get_plot(fx$path, fx$pid)$modified
  remove_isolates(fx$path, "A", forget = TRUE)

  expect_false(any(grepl('"A"', all_text(fx$path), fixed = TRUE)))
  row <- analysis_store$get_analysis(fx$path, fx$aid)
  # Not NULL, which would mean every isolate.
  expect_identical(row$isolate_selection, "[]")
  expect_identical(row$isolate_universe, '["B"]')
  expect_true(analysis_store$seal_intact(fx$path, fx$aid))

  plot <- analysis_store$get_plot(fx$path, fx$pid)
  expect_true(is.na(plot$thumb_b64))
  # The full-size picture shows the names as well.
  expect_false("full-size-img" %in% all_text(fx$path))
  expect_identical(plot$modified, modified)
  snap <- parse_json(plot$inputs_json, simplifyVector = TRUE)
  expect_identical(snap$selection_resolved, c("(removed)", "B"))
  expect_identical(snap$engine$nj_root_isolate, "Automatic")
  expect_identical(snap$engine$nj_size, 3L)
  expect_true("gone" %in% names(snap$engine))
  expect_false("map_marker_click" %in% names(snap$engine))
  expect_no_match(plot$data_json, sum_of(state$fields$sample_collection_date), fixed = TRUE)

  # B is unchanged, and the plot still knows that one isolate is gone.
  changes <- analysis_data$data_changes(
    analysis_data$parse_record(plot$data_json), analysis_data$read_state(fx$path)
  )
  expect_identical(analysis_data$describe_changes(changes), "1 isolate removed")
})

test_that("a name taken out of the Analyses is gone from the file itself", {
  path <- file.path(local_tempdir(), "t.db")
  names <- c("ref", sprintf("Patient-%03d", 1:150))
  alleles <- stats::setNames(rep(list(ref_alleles()), length(names)), names)
  build_db(path, alleles, metadata = meta_df("x")[rep(1, 150), ] |> transform(isolate = names[-1]))
  found <- function() {
    length(grepRaw("Patient-077", readBin(path, "raw", file.size(path)), fixed = TRUE, all = TRUE))
  }
  expect_true(found() > 0L)
  removed <- remove_isolates(path, "Patient-077")
  expect_true(attr(removed, "rewritten"))
  expect_identical(found(), 0L)
})

test_that("a finalized Analysis changed elsewhere does not pass as intact afterwards", {
  fx <- named_db()
  run(fx$path, "UPDATE phylotrace_plots SET name = 'other'")
  remove_isolates(fx$path, "A", forget = TRUE)
  expect_false(analysis_store$seal_intact(fx$path, fx$aid))
})

test_that("unreadable saved plots do not stop a removal", {
  fx <- named_db()
  for (json in c("not json", "7", "[1]", '{"isolates":{"a":[1]},"results":3,"fields":[["A"]]}')) {
    run(fx$path, sprintf("UPDATE phylotrace_plots SET inputs_json = '%s', data_json = '%s'", json, json))
    expect_identical(nrow(analysis_store$analyses_naming(fx$path, "A")), 1L)
  }
  expect_true(remove_isolates(fx$path, "A", forget = TRUE))
})

test_that("a removed isolate's place goes too, unless another is from there", {
  path <- new_db(local_tempdir())
  run(path, "UPDATE metadata SET geo_loc_name_country = 'France' WHERE isolate = 'A'")
  geocode_cache$write_geocodes(
    path, data.frame(place = c("France", "Germany"), latitude = 1, longitude = 1)
  )
  remove_isolates(path, "A")
  expect_identical(geocode_cache$read_geocodes(path)$place, "Germany")
})

test_that("deleting names the copies that still hold the data", {
  dir <- local_tempdir()
  path <- new_db(dir)
  expect_null(overview_ui$copies_note(path))
  file.create(paste0(path, c(".bak-1", ".corrupt-2")))
  note <- as.character(overview_ui$copies_note(path))
  expect_match(note, "t.db.bak-1", fixed = TRUE)
  expect_match(note, "2 older copies", fixed = TRUE)
})

test_that("a saved map holds no record of what was pointed at", {
  input <- list(map_mode = "x", map_marker_click = list(id = "A"), map_shape_mouseover = 1, nj_a = 2)
  input <- do.call(shiny::reactiveValues, input)
  snap <- shiny::isolate(viz_helpers$collect_input_snapshot(input, "map_"))
  expect_identical(names(snap), "map_mode")
})

test_that("reports hold no folders, isolates or genome files", {
  ns <- environment(issue_report$build_report)
  log <- c(
    "Processing Strain: MRSA-Meier", "Processing Strain: MRSA-Meier-2", "Processing Strain: 12",
    "Using Database: /mnt/c/Users/Jane Doe/lab one/db.sqlite",
    "File selected | 1 genome(s) | C:\\Users\\Jane Doe\\My strain.fasta",
    "AMR: done MRSA-Meier-2 (12 elements)", "\\\\nas\\ward 7\\x.db", "see https://pubmlst.org/data/x",
    "Folder selected | C:/Users/jane"
  )
  isolates <- ns$logged_isolates(log)
  expect_identical(isolates, c("MRSA-Meier", "MRSA-Meier-2"))
  out <- ns$redact(log, isolates)
  expect_no_match(paste(out, collapse = "\n"), "Meier|jane|ward|lab one|My strain", ignore.case = TRUE)
  expect_identical(out[6], "AMR: done isolate 1 (12 elements)")
  expect_identical(out[8], log[8])
  expect_identical(ns$redact(rawToChar(as.raw(c(0x61, 0x20, 0xff, 0x20, 0x62)))), "a ? b")
  # A chosen folder is logged with a closing slash, so that its name goes too.
  expect_identical(
    ns$redact("Folder selected | 12 genome(s) | D:/Ward 7/Patient Meier/"),
    "Folder selected | 12 genome(s) | "
  )
  expect_false(grepl("Meier", ns$redact("File selected | /mnt/d/Meier 1.FASTA")))
})

test_that("log entries name no isolate", {
  for (f in c("amr", "genome_hash", "provenance")) {
    src <- parse(file.path(box::file("../../app/logic"), paste0(f, ".R")), keep.source = FALSE)
    logs <- Filter(
      function(e) identical(e[[1]], quote(log_event)),
      Filter(is.call, all_calls(src))
    )
    used <- unlist(lapply(logs, all.vars))
    expect_length(intersect(used, c("strain", "isolate", "isolates")), 0L)
  }
})

test_that("the editable grids escape every cell where it is drawn", {
  expect_match(as.character(sheet_grid$text_cells()$render), "render.text()", fixed = TRUE)
  # Raw data in the browser is only safe together with that renderer.
  root <- box::file("../..")
  for (f in c("database_browser", "database_custom")) {
    src <- paste(readLines(file.path(root, "app/view", paste0(f, ".R")), warn = FALSE), collapse = "\n")
    expect_match(src, "escape = FALSE", fixed = TRUE)
    expect_match(src, "list(sheet_grid$text_cells())", fixed = TRUE)
    expect_match(src, "htmltools::htmlEscape(field_labels_for(cols))", fixed = TRUE)
  }
})

test_that("a plot whose removed isolates lost their names tells of them once", {
  fx <- named_db()
  remove_isolates(fx$path, "A", forget = TRUE)
  plot <- analysis_store$get_plot(fx$path, fx$pid)
  expect_identical(
    analysis_data$plot_changes(plot, "B", \() analysis_data$read_state(fx$path)),
    "1 isolate removed"
  )
})
