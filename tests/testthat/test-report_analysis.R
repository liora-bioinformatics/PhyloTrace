box::use(
  later[run_now],
  shiny[isolate, reactive, testServer],
  testthat[expect_equal, expect_false, expect_identical, expect_match, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / analysis_store,
  app / logic / assembly[ASSEMBLY_DDL],
  app / logic / database_functions[remove_isolates],
  app / logic / db_events,
  app / logic / db_store,
  app / logic / provenance[store_provenance],
  app / logic / report_analysis,
  app / view / analysis_dashboard / group,
)

PAYLOAD <- "<img src=x onerror=alert(1)>"
PNG <- "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="

# Two isolates and an Analysis whose every text is hostile.
fixture <- function(dir) {
  path <- file.path(dir, "db.sqlite")
  build_db(path, default_local(), metadata = meta_df(c("A", "B")))
  s <- analysis_store
  s$ensure_schema(path)
  id <- s$add_analysis(path, PAYLOAD, PAYLOAD)
  snap <- '{"selection_resolved":["A","GONE"],"algo":"UPGMA","na_handling":"omit",
    "engine":{"mst_show_clusters":true,"mst_cluster_threshold":7,"mst_collapse_threshold":0,
              ".layers":[{"field":"geo_loc_name_country"},{"field":"<b>x</b>"}]}}'
  list(
    path = path,
    id = id,
    mst = s$upsert_plot(path, id, NULL, PAYLOAD, "MST", snap, PNG, figure_b64 = PNG),
    tree = s$upsert_plot(path, id, NULL, "Tree", "Tree", snap, PNG),
    none = s$upsert_plot(path, id, NULL, "Imageless", PAYLOAD, "not json", NA),
    note = s$upsert_note(path, id, NULL, PAYLOAD, paste("**bold**", PAYLOAD))
  )
}

context <- function(fx, ...) {
  s <- analysis_store
  utils::modifyList(
    list(
      db_path = fx$path,
      analysis = s$get_analysis(fx$path, fx$id),
      intact = TRUE,
      plots = s$list_plots(fx$path, fx$id),
      notes = s$list_notes(fx$path, fx$id),
      isolates = c("A", "B"),
      missing = "GONE",
      metadata = data.frame(isolate = c("A", "B"), custom_x = c(PAYLOAD, NA)),
      changes = list()
    ),
    list(...)
  )
}

run_all <- function(rep) {
  vapply(rep$steps, function(s) paste(s$run(), collapse = ""), character(1))
}

test_that("elements name every plot and note, and what cannot be included", {
  fx <- fixture(local_tempdir())
  s <- analysis_store
  els <- report_analysis$elements(
    s$list_plots(fx$path, fx$id),
    s$list_notes(fx$path, fx$id),
    s$plot_images(fx$path, fx$id)
  )
  expect_identical(els$id[1:4], c("plot_1", "plot_2", "plot_3", "note_1"))
  expect_identical(which(!is.na(els$unavailable)), 3L)
  expect_identical(anyDuplicated(els$id), 0L)
  expect_match(els$hint[2], "low resolution")
  # An Analysis without plots and notes still has its details.
  empty <- report_analysis$elements(
    s$list_plots(fx$path, 99),
    s$list_notes(fx$path, 99),
    s$plot_images(fx$path, 99)
  )
  expect_identical(unique(empty$group), "Details")
})

test_that("a figure is described as its settings have it", {
  fx <- fixture(local_tempdir())
  s <- analysis_store
  described <- function(type, engine) {
    id <- s$upsert_plot(
      fx$path, fx$id, NULL, "P", type, sprintf('{"engine":%s}', engine), PNG,
      figure_b64 = PNG
    )
    run_all(report_analysis$analysis_report(context(fx), report_analysis$plot_element(id)))[2]
  }
  expect_match(described("MST", '{"mst_collapse_threshold":10}'), "up to 10 loci, which need not be")
  expect_match(described("MST", '{"mst_collapse_threshold":0}'), "identical profiles")
  expect_match(described("Tree", '{"nj_branch_lengths":"cladogram"}'), "has no meaning")
  expect_match(described("Tree", '{"nj_branch_lengths":"shortened"}'), "marked //")
  expect_match(described("Tree", '{"nj_branch_lengths":"scaled"}'), "number of differing loci.<")
  expect_match(described("Epi", '{"epi_plot_mode":"cumulative"}'), "running total")
  range <- '["2024-02-01","2024-03-31"]'
  expect_match(described("Epi", sprintf('{"epi_daterange":%s}', range)), "2024-02-01 to 2024-03-31")
  # The slider has a range even when no date filters the map.
  expect_false(grepl("2024", described("Map", sprintf('{"map_daterange":%s,".time_field":{}}', range))))
  map <- described("Map", sprintf(
    '{"map_daterange":%s,".time_field":"sample_collection_date","map_focus":["DEU"],".focus_names":["Germany"]}',
    range
  ))
  expect_match(map, "2024-02-01 to 2024-03-31")
  expect_match(map, "Countries shown</th><td>Germany<", fixed = TRUE)
  # A gene is named by the layer's title, its field is only a position.
  gene <- described("MST", '{".layers":[{"field":"amr_g17","title":"blaOXA-23"},{"field":"__cluster__","title":"Clusters"}]}')
  expect_match(gene, "Mapped variables</th><td>blaOXA-23<", fixed = TRUE)
})

test_that("plot settings are never read from a file they name", {
  dir <- local_tempdir()
  fx <- fixture(dir)
  file <- file.path(dir, "other.json")
  writeLines('{"algo":"FROM-FILE"}', file)
  id <- analysis_store$upsert_plot(
    fx$path, fx$id, NULL, "P", "Tree", normalizePath(file, "/"), PNG,
    figure_b64 = PNG
  )
  html <- run_all(report_analysis$analysis_report(
    context(fx), report_analysis$plot_element(id)
  ))[2]
  expect_match(html, "<figure", fixed = TRUE)
  expect_false(grepl("FROM-FILE", html, fixed = TRUE))
})

test_that("an isolate taken out of the plots is not listed as missing", {
  fx <- fixture(local_tempdir())
  bus <- db_events$new_bus()
  remove_isolates(fx$path, "A", forget = TRUE)
  testServer(
    group$server,
    args = list(
      analysis_id = fx$id,
      db_path = reactive(fx$path),
      db_rev = bus,
      store = db_store$new_store(db_path = reactive(fx$path), db_rev = bus)
    ),
    {
      session$flushReact()
      expect_identical(covered_isolates(full_plots())$missing, "GONE")
    }
  )
})

test_that("an isolate table of many columns is split, names first", {
  fx <- fixture(local_tempdir())
  meta <- data.frame(isolate = c("A", "B"), matrix("x", 2, 30))
  html <- run_all(report_analysis$analysis_report(context(fx, metadata = meta), "isolates"))[2]
  expect_identical(lengths(regmatches(html, gregexpr("<table>", html))), 3L)
  expect_identical(lengths(regmatches(html, gregexpr("<td>A</td>", html))), 3L)
})

test_that("a report holds what was selected, in order, with nothing unescaped", {
  fx <- fixture(local_tempdir())
  all <- c("plot_1", "plot_2", "note_1", "isolates", "methods", "typing", "history", "glossary")
  rep <- report_analysis$analysis_report(context(fx), all)
  expect_identical(
    unique(vapply(rep$steps, `[[`, "", "section")),
    c("summary", "figures", "notes", "isolates", "methods", "typing", "history", "glossary")
  )
  html <- run_all(rep)
  expect_false(any(grepl("<img src=x|<b>x", html)))
  expect_match(html[1], "1 isolate shown in the plots, but no longer in the database: GONE")
  expect_match(html[2], "Cluster threshold</th><td>7<", fixed = TRUE)
  expect_match(html[2], "Loci with missing values omitted", fixed = TRUE)
  expect_match(html[2], "Country, ", fixed = TRUE)
  expect_false(grepl("Collapsed", html[2]))
  expect_match(html[3], "Low resolution", fixed = TRUE)
  expect_match(html[3], "UPGMA", fixed = TRUE)
  expect_match(html[4], "<strong>bold</strong>", fixed = TRUE)

  few <- report_analysis$analysis_report(context(fx), "isolates")
  expect_identical(vapply(few$steps, `[[`, "", "section"), c("summary", "isolates"))
})

test_that("genomes assembled from reads are described, others are not", {
  fx <- fixture(local_tempdir())
  store_provenance(fx$path, "A", list(pymlst_version = "2.2"))
  store_provenance(fx$path, "B", list(pymlst_version = "2.2"))
  run <- function(section) {
    run_all(report_analysis$analysis_report(context(fx), section))[[2]]
  }
  expect_false(grepl("Assembl(er|ed by)|Read depth", paste(run("methods"), run("typing"))))
  con <- DBI::dbConnect(RSQLite::SQLite(), fx$path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, ASSEMBLY_DDL)
  DBI::dbExecute(con, "INSERT INTO assembly_provenance (isolate, read_type, assembler, depth, warnings)
                       VALUES ('A', 'ont', 'Flye 2.9.7', 61.5, 'One.' || char(10) || ?)", params = list(PAYLOAD))
  expect_match(run("methods"), "Nanopore reads (1)", fixed = TRUE)
  expect_match(run("methods"), "Flye 2.9.7 (1)", fixed = TRUE)
  expect_match(run("typing"), "Assembly warnings")
  expect_match(run("typing"), "One. &lt;img", fixed = TRUE)
})

test_that("typing methods say which isolates a value applies to", {
  fx <- fixture(local_tempdir())
  ctx <- context(fx)
  run <- function(id) run_all(report_analysis$analysis_report(ctx, id))[2]
  expect_match(run("methods"), "not recorded")
  store_provenance(fx$path, "A", list(
    pymlst_version = "2.1", cg_identity = 0.95, total_length = 5000000L, cg_completeness = 98.5
  ))
  expect_match(run("methods"), "2.1<", fixed = TRUE)
  expect_match(run("methods"), "Not recorded for 1 isolate.", fixed = TRUE)
  store_provenance(fx$path, "B", list(pymlst_version = "2.2", cg_identity = 0.95))
  expect_match(run("methods"), "2.1 (1), 2.2 (1)", fixed = TRUE)
  expect_match(run("methods"), "<td>0.95</td>", fixed = TRUE)
  expect_match(run("typing"), "5,000,000", fixed = TRUE)
  # Isolates that are not part of the report stay out of it.
  ctx$isolates <- "A"
  expect_false(grepl("2.2", run("methods"), fixed = TRUE))
})

test_that("changed data and a broken seal are pointed out", {
  fx <- fixture(local_tempdir())
  analysis_store$finalize_analysis(fx$path, fx$id, "me")
  html <- run_all(report_analysis$analysis_report(
    context(fx, intact = FALSE, changes = list("1" = "1 isolate removed")),
    "plot_1"
  ))
  expect_match(html[1], "changed outside PhyloTrace")
  expect_match(html[1], "Finalized .* by me")
  expect_match(html[2], "since this plot was saved: 1 isolate removed.", fixed = TRUE)
})

test_that("the Analysis card creates a report, whose failing part does not end it", {
  dir <- local_tempdir()
  fx <- fixture(dir)
  bus <- db_events$new_bus()
  testServer(
    group$server,
    args = list(
      analysis_id = fx$id,
      db_path = reactive(fx$path),
      db_rev = bus,
      store = db_store$new_store(db_path = reactive(fx$path), db_rev = bus)
    ),
    {
      session$flushReact()
      session$setInputs(`report-open` = 1)
      session$setInputs(`report-fields` = "geo_loc_name_country")
      session$setInputs(`report-create` = 1)
      # Deleted while the report is being made.
      analysis_store$delete_plot(fx$path, fx$tree)
      while (run_now(0)) NULL
      file <- output[["report-file"]]
      html <- paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
      expect_match(html, "Tree could not be added: its image is no longer", fixed = TRUE)
      expect_match(html, "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAAB", fixed = TRUE)
      expect_match(html, "Country</th>", fixed = TRUE)
      expect_match(html, 'id="glossary"', fixed = TRUE)
      expect_false(grepl("<img src=x", html, fixed = TRUE))
      expect_match(basename(file), "_report_.*html$")
    }
  )
})
