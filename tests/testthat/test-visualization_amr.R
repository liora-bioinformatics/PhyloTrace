box::use(
  shiny[isolate, NS, reactive, reactiveVal, testServer],
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_length,
    expect_match,
    expect_null,
    expect_s3_class,
    expect_true,
    test_that
  ],
  withr[local_tempfile],
)
box::use(
  app / logic / field_profile,
  app / logic / viz_helpers[control_ids, PLOT_SETTLE_MS],
  app / view / visualization_amr,
)

impl <- attr(visualization_amr, "namespace")

# The sliders are read once they stop moving (settled_inputs), so a mock
# session has to be walked past that timer before a slider's value lands.
settle <- function(session) {
  session$flushReact()
  session$elapse(PLOT_SETTLE_MS + 50)
  session$flushReact()
}

# A database carrying an AMR screen for three of its four isolates. ISO-4 was
# never screened, which is what a freshly imported isolate looks like.
amr_db <- function(env = parent.frame()) {
  path <- local_tempfile(fileext = ".db", .local_envir = env)
  build_db(
    path,
    list(
      ref = c(acsA = "ACGT"),
      `ISO-1` = c(acsA = "ACGT"),
      `ISO-2` = c(acsA = "ACGA"),
      `ISO-3` = c(acsA = "ACGC"),
      `ISO-4` = c(acsA = "ACGG")
    ),
    metadata = data.frame(
      isolate = paste0("ISO-", 1:4),
      geo_loc_name_country = c("Germany", "France", "Germany", "France"),
      stringsAsFactors = FALSE
    )
  )
  seed_results(path, paste0("ISO-", 1:3), classical = FALSE, amr = TRUE)

  # seed_results gives every isolate the same single gene, which cannot produce
  # a heatmap worth clustering — add a second gene and a virulence hit so the
  # element-type split and the drug-class strip have something to work with.
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  extra <- list(
    list("ISO-1", "gyrA", "AMR", "QUINOLONE"),
    list("ISO-2", "gyrA", "AMR", "QUINOLONE"),
    list("ISO-1", "fimH", "VIRULENCE", NA_character_),
    list("ISO-3", "fimH", "VIRULENCE", NA_character_)
  )
  for (row in extra) {
    DBI::dbExecute(
      con,
      "INSERT INTO amr_results
         (isolate, gene_symbol, element_type, class, method, pct_identity,
          pct_coverage, called_at)
       VALUES (?, ?, ?, ?, 'EXACTX', 99, 100, '2026-01-01')",
      row
    )
  }
  DBI::dbExecute(
    con,
    "INSERT INTO amr_summary (isolate, section, drug_class, genes, called_at)
     VALUES ('ISO-2', 'partials', 'Quinolone', 'gyrA', '2026-01-01')"
  )
  path
}

# A screen wide enough that the fit turns its own labels off: sixty-four
# genes, each the only one in its own drug class, which is the shape that both
# crowds the gene names (past the print floor) and leaves each class title too
# little room beside its neighbour (past the pitch .title_pitch() measures).
crowded_amr_db <- function(env = parent.frame()) {
  path <- local_tempfile(fileext = ".db", .local_envir = env)
  build_db(
    path,
    list(ref = c(acsA = "ACGT"), `ISO-1` = c(acsA = "ACGT")),
    metadata = data.frame(isolate = "ISO-1", stringsAsFactors = FALSE)
  )
  # Creates the amr_results table; its own single gene is harmless alongside
  # the two hundred inserted below - more than even the widest canvas can name
  # legibly.
  seed_results(path, "ISO-1", classical = FALSE, amr = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (i in seq_len(200)) {
    DBI::dbExecute(
      con,
      "INSERT INTO amr_results
         (isolate, gene_symbol, element_type, class, method, pct_identity,
          pct_coverage, called_at)
       VALUES ('ISO-1', ?, 'AMR', ?, 'EXACTX', 99, 100, '2026-01-01')",
      list(sprintf("gene%03d", i), sprintf("CLASS-%03d", i))
    )
  }
  path
}

meta_fixture <- function() {
  data.frame(
    isolate = paste0("ISO-", 1:4),
    geo_loc_name_country = c("Germany", "France", "Germany", "France"),
    stringsAsFactors = FALSE
  )
}

# The controls the plot reads, as a freshly loaded sidebar declares them. The
# gene and annotation pickers are server-rendered, so they have no value until
# the browser reports one — which is exactly the state a test starts in.
set_default_inputs <- function(session) {
  session$setInputs(
    amr_mode = "heatmap",
    amr_elements = c("AMR", "VIRULENCE", "STRESS"),
    amr_sections = c("matches", "partials", "virulence"),
    amr_min_identity = 0,
    amr_min_coverage = 0,
    amr_cluster_rows = TRUE,
    amr_cluster_cols = TRUE,
    amr_cluster_distance = "binary",
    amr_cluster_method = "ward.D2",
    amr_dend_scale = 100,
    amr_aspect_ratio = 0.9,
    amr_show_row_names = FALSE,
    amr_level = "gene",
    amr_top_n = 30
  )
}

anno_meta_fixture <- function() {
  meta <- meta_fixture()
  # Two isolates share a day deliberately: a date with one distinct value per
  # isolate groups nothing and the mapping engine refuses it outright, which is
  # a different case from the one these tests are about.
  meta$enrollment_date <- c(
    "2026-01-05",
    "2026-01-05",
    "2026-01-20",
    "2026-02-21"
  )
  meta
}

anno_profiles_fixture <- function(meta) {
  types <- c(isolate = "text", geo_loc_name_country = "category")
  if ("enrollment_date" %in% names(meta)) {
    types <- c(types, enrollment_date = "date")
  }
  field_profile$field_profiles(meta, types = types)
}

test_that("Generate builds the matrix only while AMR is the active engine", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      expect_true(generated())
      # Every isolate is a row, including the one that was never screened.
      expect_identical(nrow(presence_mat()), 4L)
      expect_identical(
        sort(colnames(presence_mat())),
        c("blaTEST", "fimH", "gyrA")
      )
    }
  )
})

test_that("a sibling engine's Generate leaves this engine alone", {
  # The Generate button is shared by every plot tab's engine, so the guard in
  # the observer is the only thing stopping another type's press landing here.
  path <- amr_db()
  generate <- reactiveVal(0L)
  plot_type <- reactiveVal("MST")

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = plot_type
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      expect_false(generated())
    }
  )
})

test_that("a database with no screening reports it instead of drawing nothing", {
  path <- local_tempfile(fileext = ".db")
  build_db(
    path,
    list(ref = c(acsA = "ACGT"), `ISO-1` = c(acsA = "ACGT")),
    metadata = data.frame(isolate = "ISO-1", stringsAsFactors = FALSE)
  )
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(data.frame(
        isolate = "ISO-1",
        stringsAsFactors = FALSE
      )),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      expect_false(generated())
    }
  )
})

test_that("the element filter narrows the heatmap without another Generate", {
  # Filtering a matrix is microseconds, so the controls track live once a plot
  # exists — the same rule the Epi curve follows for its interval.
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()
      expect_identical(ncol(presence_mat()), 3L)

      session$setInputs(amr_elements = "VIRULENCE")
      expect_identical(colnames(presence_mat()), "fimH")
    }
  )
})

test_that("the identity floor drops hits it was set above", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      # seed_results records no percentages for blaTEST (like a point mutation),
      # so it survives any floor; gyrA and fimH are 99% and do not.
      session$setInputs(amr_min_identity = 100)
      settle(session)
      expect_identical(colnames(presence_mat()), "blaTEST")
    }
  )
})

test_that("each view renders to a ggplot the export path can take", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      for (view in c("heatmap", "prevalence")) {
        session$setInputs(amr_mode = view)
        settle(session)
        expect_s3_class(amr_ggplot(), "ggplot")
      }
    }
  )
})

test_that("an echo that changes nothing the plot is built from does not redraw it", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      drawn <- plot_inputs()
      expect_false(is.null(drawn))

      # What a Generate sets off: the gene picker mounting with every gene
      # selected, and controls reporting the defaults the plot already used.
      session$setInputs(
        amr_genes = colnames(presence_mat()),
        amr_background_color = impl$BACKGROUND_DEFAULT,
        amr_class_vocab = impl$CLASS_VOCABULARY_DEFAULT
      )
      settle(session)
      expect_identical(plot_inputs(), drawn)

      # A real change still draws.
      session$setInputs(amr_background_color = "#123456")
      settle(session)
      expect_false(identical(plot_inputs(), drawn))
    }
  )
})

test_that("the cell border always matches the background, with no picker of its own", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_background_color = "#123456")
      generate(1L)
      session$flushReact()

      expect_identical(heatmap_opts()$grid_color, "#123456")

      session$setInputs(amr_background_color = "#ABCDEF")
      expect_identical(heatmap_opts()$grid_color, "#ABCDEF")
    }
  )
})

test_that("each element-type panel defaults to its own sequential ramp", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      ec <- heatmap_opts()$element_colors
      expect_identical(ec$Resistance$color_mode, "scale")
      expect_identical(ec$Resistance$heat_scale, "Purples")
      expect_identical(ec$Virulence$heat_scale, "Oranges")
      expect_identical(ec$Stress$heat_scale, "Blues")
    }
  )
})

test_that("the per-panel colour modal writes that panel's confidence colors", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      # Open the Resistance panel's modal, switch it to hand-picked tiers.
      session$setInputs(amr_confidence_colors = "Resistance")
      session$setInputs(
        amr_conf_mode = "tiers",
        amr_conf_present = "#111111",
        amr_conf_strong = "#222222",
        amr_conf_partial = "#333333",
        amr_conf_absent = "#444444"
      )
      session$setInputs(amr_conf_apply = 1L)

      res <- heatmap_opts()$element_colors$Resistance
      expect_identical(res$color_mode, "tiers")
      expect_identical(res$present_color, "#111111")
      expect_identical(res$absent_color, "#444444")
      # A panel left alone keeps its ramp default.
      expect_identical(heatmap_opts()$element_colors$Virulence$color_mode, "scale")
    }
  )
})

test_that("the gene-name switch and the class/cluster mode reach the builder", {
  # There is no switch of its own for the drug-class labels any more - whether
  # they draw as text or as a colour strip is amr_cluster_cols's call alone
  # (see grouping() and .gene_panel's top_annotation), so this covers that
  # instead of a dedicated show_class_titles input.
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_cluster_cols = TRUE, amr_show_col_names = TRUE)
      generate(1L)
      session$flushReact()
      expect_identical(heatmap_opts()$column_grouping, "cluster")
      expect_true(heatmap_opts()$show_col_names)

      session$setInputs(
        amr_cluster_cols = FALSE,
        amr_show_col_names = FALSE
      )
      expect_identical(heatmap_opts()$column_grouping, "class")
      expect_false(heatmap_opts()$show_col_names)
    }
  )
})

test_that("a shape with no room for its labels seeds them off, not on", {
  # A roomy screen (amr_db()'s own four genes) leaves the switch exactly as
  # the reader set it - Generate has nothing to correct.
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_show_col_names = TRUE)
      generate(1L)
      session$flushReact()

      expect_true(layout_fit()$titles_legible)
      expect_true(layout_fit()$cols_legible)
      expect_true(heatmap_opts()$show_col_names)
    }
  )
})

test_that("a crowded screen seeds the gene names off on Generate", {
  path <- crowded_amr_db()
  meta <- data.frame(isolate = "ISO-1", stringsAsFactors = FALSE)
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      # Grouped by class rather than clustered, so the two hundred single-gene
      # classes actually draw as two hundred titles rather than one label
      # ("Resistance") spanning the whole panel.
      session$setInputs(
        amr_cluster_cols = FALSE,
        amr_show_col_names = TRUE
      )
      generate(1L)
      session$flushReact()

      # Confirms the fixture actually is the crowded shape this test means to
      # exercise, rather than passing by accident if the fit ever changes.
      expect_false(layout_fit()$titles_legible)
      expect_false(layout_fit()$cols_legible)

      # Gene names: seeded off on this same draw - not merely reported, and
      # not left for a stale updateSwitchInput echo to apply on a later one.
      expect_false(heatmap_opts()$show_col_names)
      # Drug-class titles are never auto-seeded off, illegible or not, and
      # there is no switch to turn them off by hand either any more - the fit
      # still budgets their floor size unconditionally (see refit_labels()).
      expect_identical(heatmap_opts()$column_grouping, "class")

      # A reader's own click still wins: turning one back on over a crowded
      # shape is honoured rather than silently overridden.
      session$setInputs(amr_show_col_names = TRUE)
      expect_true(heatmap_opts()$show_col_names)

      # A later Generate re-seeds it, the same way refit_aspect() re-seeds the
      # aspect ratio on every press rather than only the first.
      generate(2L)
      session$flushReact()
      expect_false(heatmap_opts()$show_col_names)
    }
  )
})

test_that("mapping a variable adds an annotation strip keyed by isolate", {
  path <- amr_db()
  meta <- meta_fixture()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      expect_identical(anno_layers(), list())

      session$setInputs(amr_layer_add_confirm = "geo_loc_name_country")
      session$flushReact()

      layers <- anno_layers()
      expect_identical(length(layers), 1L)
      expect_identical(layers[[1]]$label, "Country")
      expect_identical(layers[[1]]$values[["ISO-1"]], "Germany")
      settle(session)
      expect_s3_class(amr_ggplot(), "ggplot")
    }
  )
})

test_that("the same variable cannot be mapped twice", {
  path <- amr_db()
  meta <- meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_layer_add_confirm = "geo_loc_name_country")
      session$flushReact()
      id <- amr_layers()[[1]]$id

      # Confirming the same set again is not a second strip.
      session$setInputs(amr_layer_add_confirm = "geo_loc_name_country")
      session$flushReact()
      expect_identical(length(amr_layers()), 1L)

      session$setInputs(amr_layer_delete = id)
      session$flushReact()
      expect_identical(length(amr_layers()), 0L)
    }
  )
})

test_that("prevalence counts distinct isolates and honours the top-n cap", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_mode = "prevalence")
      generate(1L)
      session$flushReact()

      df <- prevalence_df()
      expect_identical(df$item[1], "blaTEST")
      expect_identical(df$n[1], 3L)

      session$setInputs(amr_top_n = 1)
      settle(session)
      expect_identical(nrow(prevalence_df()), 1L)

      session$setInputs(amr_level = "class")
      expect_identical(prevalence_df()$item, "Beta-lactam")
    }
  )
})

test_that("switching the drug-class vocabulary re-counts the class-level bars", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_mode = "prevalence", amr_level = "class")
      generate(1L)
      session$flushReact()

      # abritamr's own rollup never got a row for ISO-1's gyrA hit (only
      # ISO-2's), so the curated vocabulary counts Quinolone under just one
      # isolate.
      session$setInputs(amr_class_vocab = "rollup")
      rollup <- prevalence_df()
      expect_identical(rollup$n[rollup$item == "Quinolone"], 1L)

      # AMRFinderPlus's own class field on the gyrA hit itself carries no such
      # gap, so switching vocabularies counts both isolates that actually
      # carry the gene.
      session$setInputs(amr_class_vocab = "amrfinder")
      amrfinder <- prevalence_df()
      expect_identical(amrfinder$n[amrfinder$item == "Quinolone"], 2L)

      # fimH has no rollup row at all (abritamr never summarised it), so it is
      # invisible to the curated vocabulary but counted under AMRFinderPlus's
      # own, falling back to its element type the same way the gene heatmap's
      # own AMRFinderPlus vocabulary would.
      expect_false("Virulence" %in% rollup$item)
      expect_identical(amrfinder$n[amrfinder$item == "Virulence"], 2L)
    }
  )
})

test_that("the snapshot carries the amr_ controls and restore accepts it", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_mode = "heatmap", amr_top_n = 15)
      generate(1L)
      session$flushReact()

      snap <- snapshot()
      expect_identical(snap$amr_mode, "heatmap")
      expect_identical(snap$amr_top_n, 15)
      # `.layers` (annotation strips), `.element_colors` (per-panel confidence
      # colours) and `.pinned` (the label switches set by hand) are reactiveVal
      # state rather than inputs; everything else is an
      # amr_ control.
      expect_true(all(startsWith(
        setdiff(names(snap), c(".layers", ".element_colors", ".pinned")),
        "amr_"
      )))

      # A snapshot taken before a control existed must restore everything else
      # cleanly rather than erroring on the missing id.
      expect_null(restore(list(amr_mode = "heatmap")))
    }
  )
})

# --- restore(): saved annotation strips ---------------------------------------
# The strips are reactiveVal state rather than inputs, so they travel in the
# snapshot's `.layers` key and come back through normalize_layers(). A snapshot
# saved before the rewrite carried one strip in flat amr_anno_* keys instead;
# migrate_legacy_annotation() is what stops those plots losing it on reopen.

test_that("the snapshot carries the strips and restore brings them back", {
  path <- amr_db()
  meta <- anno_meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_layer_add_confirm = "geo_loc_name_country")
      session$flushReact()

      saved <- snapshot()$.layers
      expect_identical(length(saved), 1L)

      amr_layers(list())
      restore(list(.layers = saved))
      session$flushReact()

      expect_identical(length(amr_layers()), 1L)
      expect_identical(amr_layers()[[1]]$field, "geo_loc_name_country")
    }
  )
})

test_that("a saved strip naming a missing column draws nothing", {
  path <- amr_db()
  meta <- anno_meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      restore(list(
        .layers = list(
          list(
            id = "L1",
            field = "gone_from_this_database",
            title = "Gone",
            aesthetic = "annotation",
            palette = "Set1",
            n_levels = 2L,
            auto = TRUE
          )
        )
      ))
      session$flushReact()

      # The record survives the restore — dropping it would lose the mapping if
      # the column comes back — but nothing reaches the builder for it.
      expect_identical(length(amr_layers()), 1L)
      expect_identical(anno_layers(), list())
    }
  )
})

test_that("a pre-rewrite snapshot's single annotation field becomes a strip", {
  path <- amr_db()
  meta <- anno_meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      restore(list(
        amr_anno_field = "enrollment_date",
        amr_anno_granularity = "month",
        amr_anno_scale = "Set3"
      ))
      session$flushReact()

      expect_identical(length(amr_layers()), 1L)
      l <- amr_layers()[[1]]
      expect_identical(l$field, "enrollment_date")
      expect_identical(l$granularity, "month")
      expect_identical(l$palette, "Set3")
    }
  )
})

test_that("the gene axis groups by drug class unless it is clustering", {
  path <- amr_db()
  meta <- meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      expect_identical(grouping(), "cluster")

      session$setInputs(amr_cluster_cols = FALSE)
      expect_identical(grouping(), "class")
    }
  )
})

test_that("a pre-restructure column grouping translates to the cluster switch", {
  expect_true(impl$.legacy_cluster_cols("cluster"))
  expect_false(impl$.legacy_cluster_cols("class"))
  expect_false(impl$.legacy_cluster_cols("none"))
  # "Element type" is structural now, so this old value means "not clustered"
  # exactly like the other two.
  expect_false(impl$.legacy_cluster_cols("element"))
})

# --- aspect ratio -------------------------------------------------------------

test_that("Generate fits the aspect ratio to the matrix", {
  path <- amr_db()
  meta <- meta_fixture()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      # The mirror is what the render reads, and Generate has just written the
      # fit into it — the slider's own echo arrives a flush later, which is the
      # whole reason the mirror exists.
      expect_identical(aspect_mirror(), layout_fit()$aspect)
      expect_identical(plot_aspect(), aspect_mirror())
    }
  )
})

test_that("a reader's aspect ratio overrides the fit and survives a redraw", {
  path <- amr_db()
  meta <- meta_fixture()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      session$setInputs(amr_aspect_ratio = 5)
      settle(session)
      expect_identical(plot_aspect(), 5)
      # Every size that hangs off the row pitch is re-solved against it.
      expect_identical(layout_fit()$aspect, 5)

      # A cosmetic control must not quietly hand the plot back to the fit.
      session$setInputs(amr_show_element_names = FALSE)
      session$flushReact()
      expect_identical(plot_aspect(), 5)
    }
  )
})

test_that("each view follows its own fit until the reader sets a ratio for it", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      settle(session)
      generate(1L)
      session$flushReact()
      heatmap_fit <- aspect_mirror()
      expect_equal(heatmap_fit, fitted_aspect())

      # The bar chart has a fit of its own, taken as soon as it is shown.
      session$setInputs(amr_mode = "prevalence")
      session$flushReact()
      expect_equal(aspect_mirror(), fitted_aspect())
      expect_equal(plot_aspect(), aspect_mirror())

      # A ratio set by hand holds for its view and is not carried to the other.
      session$setInputs(amr_aspect_ratio = 2)
      settle(session)
      expect_equal(aspect_mirror(), 2)
      session$setInputs(amr_mode = "heatmap")
      session$flushReact()
      expect_equal(aspect_mirror(), heatmap_fit)
      session$setInputs(amr_mode = "prevalence")
      session$flushReact()
      expect_equal(aspect_mirror(), 2)

      # Auto-fit returns the view on screen to its fit.
      session$setInputs(auto_fit = 1L)
      session$flushReact()
      expect_null(hand_aspect()$prevalence)
      expect_equal(aspect_mirror(), fitted_aspect())
    }
  )
})

test_that("only the count-by level and the bar count re-fit the bar chart", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      settle(session)
      session$setInputs(amr_mode = "prevalence")
      generate(1L)
      session$flushReact()
      expect_null(hand_aspect()$prevalence)
      # A ratio away from the fit, without marking it the reader's own, so
      # any re-fit shows as a move back to the fit.
      aspect_mirror(2)
      session$flushReact()

      # Text size and the threshold filters change what the bars look like,
      # not how many there are - they resize within the ratio in force.
      session$setInputs(amr_text_size = 200)
      settle(session)
      expect_equal(aspect_mirror(), 2)

      session$setInputs(amr_min_identity = 90)
      settle(session)
      expect_equal(aspect_mirror(), 2)

      # Changing how many bars are kept changes how many rows there are to
      # seat, so the chart goes back to its fit.
      session$setInputs(amr_top_n = 40)
      settle(session)
      expect_equal(aspect_mirror(), fitted_aspect())
      expect_false(isTRUE(all.equal(aspect_mirror(), 2)))
    }
  )
})

test_that("the text size reaches the bar chart, once the slider settles", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      settle(session)
      session$setInputs(amr_mode = "prevalence")
      generate(1L)
      session$flushReact()
      before <- prevalence_fit()

      session$setInputs(amr_text_size = 200)
      settle(session)
      after <- prevalence_fit()
      expect_equal(after$text_scale, 2)
      expect_gt(after$fontsize_row, before$fontsize_row)
      # Text size resizes within the ratio already in force - it does not
      # rank anything, so it never reopens the ratio the fit chose.
      expect_equal(aspect_mirror(), before$aspect)
      expect_equal(after$aspect, aspect_mirror())
      expect_equal(export$aspect(), plot_canvas()$height_in / plot_canvas()$width_in)

      # A drag still under way redraws nothing; the value let go of does.
      session$setInputs(amr_text_size = 60)
      session$flushReact()
      expect_equal(text_size_mirror(), 200)
      settle(session)
      expect_equal(text_size_mirror(), 60)
      expect_s3_class(amr_ggplot(), "ggplot")
    }
  )
})

test_that("a restored aspect ratio reaches the mirror on the same flush", {
  path <- amr_db()
  meta <- meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      restore(list(amr_aspect_ratio = 3.4))
      expect_identical(aspect_mirror(), 3.4)
    }
  )
})

test_that(".echo_log tells the server's own values from a drag", {
  log <- impl$.echo_log(0.9)
  # The slider's initial report, then two writes the settled read skipped to
  # the last of.
  expect_true(log$is_echo(0.9))
  log$note(1)
  log$note(2.25)
  expect_true(log$is_echo(2.25))
  # The skipped 1 can no longer arrive, so a later 1 is the reader's.
  expect_false(log$is_echo(1))
  log$note(3)
  expect_false(log$is_echo(0.5))
  # A drag clears the log: the 3 sent before it is not an echo any more.
  expect_false(log$is_echo(3))
})

test_that("a reopened plot draws once, at its saved layout", {
  path <- amr_db()
  meta <- meta_fixture()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      # The slider's initial values are still settling when the restore lands,
      # as they are on a tab opened from the Analysis Dashboard.
      set_default_inputs(session)
      session$setInputs(amr_text_size = 100)
      restore(list(amr_mode = "heatmap", amr_aspect_ratio = 1, amr_text_size = 200))
      settle(session)
      expect_equal(aspect_mirror(), 1)
      expect_equal(text_size_mirror(), 200)

      # The synthetic Generate keeps the saved layout rather than refitting it.
      generate(1L)
      settle(session)
      expect_equal(aspect_mirror(), 1)
      drawn <- plot_inputs()
      expect_equal(drawn$canvas$height_in / drawn$canvas$width_in, 1)

      # The restore's own echoes arrive late and change nothing.
      session$setInputs(amr_aspect_ratio = 1, amr_text_size = 200)
      settle(session)
      expect_identical(plot_inputs(), drawn)

      # The reader's drag still counts, and the next Generate refits again.
      session$setInputs(amr_aspect_ratio = 2.2)
      settle(session)
      expect_equal(aspect_mirror(), 2.2)
      generate(2L)
      settle(session)
      expect_null(hand_aspect()[["heatmap"]])
      expect_equal(aspect_mirror(), fitted_aspect())
    }
  )
})

test_that("the snapshot carries the aspect ratio", {
  path <- amr_db()
  meta <- meta_fixture()

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      session$setInputs(amr_aspect_ratio = 2.2)
      session$flushReact()

      snap <- snapshot()
      expect_identical(snap$amr_aspect_ratio, 2.2)
    }
  )
})

# --- control tabs ------------------------------------------------------------

test_that("every view names tabs the navset actually has", {
  # A tab name that matches nothing is not an error at runtime — the toggle
  # simply never finds the link, and the tab stays visible in a view that has
  # nothing to put in it (or, the other way round, is hidden for good).
  expect_true(all(names(impl$TABS_BY_MODE) %in% unname(impl$PLOT_MODES)))
  expect_true(all(unname(impl$PLOT_MODES) %in% names(impl$TABS_BY_MODE)))
  for (tabs in impl$TABS_BY_MODE) {
    expect_true(all(tabs %in% impl$ALL_TABS))
  }
})

test_that("prevalence drops the tabs that only describe a matrix", {
  # It has no dendrogram and no row strips, so those two would open on nothing;
  # Data, Colors and the Layout tab's aspect ratio and text size still apply.
  expect_identical(impl$TABS_BY_MODE$prevalence, c("data", "layout", "colors"))
  expect_identical(impl$TABS_BY_MODE$heatmap, impl$ALL_TABS)
})

test_that("the tab toggle carries the view picker's own id", {
  ns <- NS("eng")
  js <- as.character(impl$.mode_tabs_script(ns))

  expect_true(grepl(ns("amr_mode"), js, fixed = TRUE))
  # Written through HTML(): unescaped, or the script's own operators arrive as
  # entities and it silently never runs.
  expect_true(grepl("&&", js, fixed = TRUE))
  expect_false(grepl("&amp;", js, fixed = TRUE))
  for (tab in impl$ALL_TABS) {
    expect_true(grepl(paste0("'", tab, "'"), js, fixed = TRUE))
  }
})

# --- Reset settings and Auto-fit ----------------------------------------------

test_that("every control the sidebar renders is in the reset catalogue", {
  # Checked against the panel rather than against itself: the catalogue exists
  # because shinyjs::reset() silently skipped whole widget families, and only
  # the rendered markup says which families the panel actually holds.
  ids <- rendered_control_ids(
    impl$amr_controls(NS("x")),
    drop = c(
      "auto_fit",
      "reset_settings",
      # Re-ticked from the strip list, so nothing for a catalogue to restore.
      "amr_layer_add"
    )
  )
  expect_catalogued(ids, impl$AMR_CONTROL_DEFAULTS)
})

test_that("every catalogued control is filed under exactly one family", {
  families <- control_ids(impl$AMR_CONTROLS)
  expect_identical(anyDuplicated(families), 0L)
  # Every default is filed, so every default is actually sent.
  expect_equal(
    setdiff(names(impl$AMR_CONTROL_DEFAULTS), families),
    character(0)
  )
  # The one filed id with no default: the gene picker is rendered from this
  # database's own gene list, so a reset rebuilds it rather than sending a value.
  expect_equal(setdiff(families, names(impl$AMR_CONTROL_DEFAULTS)), "amr_genes")
})

test_that("a reset returns the pickers and radios shinyjs::reset() skipped", {
  path <- amr_db()
  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      sent <- record_input_messages(session)

      session$setInputs(reset_settings_confirm = 1)
      session$flushReact()

      ids <- c(
        "amr_mode",
        "amr_class_vocab",
        "amr_elements",
        "amr_sections",
        "amr_cluster_distance",
        "amr_cluster_method",
        "amr_level",
        "amr_cluster_rows",
        "amr_cluster_cols"
      )
      for (id in ids) {
        expect_true(any(endsWith(names(sent()), id)))
      }
    }
  )
})

test_that("a reset clears the mapping strips and the panel colours", {
  path <- amr_db()
  meta <- meta_fixture()
  generate <- reactiveVal(0L)
  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(anno_profiles_fixture(meta)),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()
      session$setInputs(amr_layer_add_confirm = "geo_loc_name_country")
      session$flushReact()
      expect_identical(length(amr_layers()), 1L)

      # The button only opens the confirmation dialog.
      session$setInputs(reset_settings = 1)
      session$flushReact()
      expect_identical(length(amr_layers()), 1L)

      session$setInputs(reset_settings_confirm = 1)
      session$flushReact()
      expect_identical(amr_layers(), list())
      expect_identical(amr_element_colors(), list())
    }
  )
})

test_that("Auto-fit re-solves the aspect and leaves the rest alone", {
  path <- amr_db()
  generate <- reactiveVal(0L)
  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()
      fit <- aspect_mirror()

      session$setInputs(amr_aspect_ratio = 8, amr_text_color = "#FF0000")
      settle(session)
      expect_equal(aspect_mirror(), 8)

      session$setInputs(auto_fit = 1)
      session$flushReact()
      expect_equal(aspect_mirror(), fit)
      # Only the geometry: a colour is a deliberate choice.
      expect_equal(isolate(input$amr_text_color), "#FF0000")
    }
  )
})

test_that("Auto-fit leaves the filters and clustering alone", {
  # The line between Auto-fit and Reset: it re-solves geometry only. Every
  # filter and clustering choice is the reader's, and a fit that quietly reset
  # one would be a reset the reader did not ask for.
  path <- amr_db()
  generate <- reactiveVal(0L)
  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$setInputs(
        amr_elements = "AMR",
        amr_cluster_rows = FALSE,
        amr_min_identity = 90
      )
      session$flushReact()

      session$setInputs(auto_fit = 1)
      session$flushReact()

      expect_identical(isolate(input$amr_elements), "AMR")
      expect_false(isTRUE(as.logical(isolate(input$amr_cluster_rows))))
      expect_equal(isolate(input$amr_min_identity), 90)
    }
  )
})

test_that("a reset's coded default cannot land on top of the re-fit", {
  # The aspect slider is sent twice in a reset's single flush: once with the
  # coded default, then again with the value the fit solved. The browser keeps
  # the last message per input, so the fit has to be that message — a guard
  # that skipped the second send (because the *stale* input already held the
  # fitted value) let the default's echo win.
  path <- amr_db()
  generate <- reactiveVal(0L)
  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()
      fit <- aspect_mirror()

      sent <- record_input_messages(session)
      session$setInputs(reset_settings_confirm = 1)
      session$flushReact()

      key <- grep("amr_aspect_ratio$", names(sent()), value = TRUE)
      expect_identical(length(key), 1L)
      # updateSliderInput formats its value on the way out.
      expect_equal(as.numeric(sent()[[key]]$value), fit)
    }
  )
})

test_that("Generate names the isolates of a screen with room for them", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      # Four isolates have room for their names, so the fit turns them on.
      expect_true(show_row_names_mirror())
      expect_true(heatmap_opts()$show_row_names)

      # The text size reaches the fit, and Auto-fit keeps it, as it does a label
      # switch set by hand.
      session$setInputs(amr_text_size = 150)
      settle(session)
      expect_equal(layout_fit()$text_scale, 1.5)
      session$setInputs(amr_show_row_names = TRUE)
      session$setInputs(amr_show_row_names = FALSE)
      session$setInputs(auto_fit = 1L)
      session$flushReact()
      expect_equal(layout_fit()$text_scale, 1.5)
      expect_false(show_row_names_mirror())

      # The export is the canvas the plot is drawn on.
      settle(session)
      expect_equal(export$width_cm(), plot_canvas()$width_in * 2.54)
      expect_equal(
        export$aspect(),
        plot_canvas()$height_in / plot_canvas()$width_in
      )
    }
  )
})

test_that("the status counts what is plotted and warns about isolates with no hit", {
  html <- as.character(
    impl$amr_status(12L, c("gene", "genes"), 4L, c("ISO-3", "ISO-9"))
  )

  expect_match(html, "2 isolates with no AMR hit", fixed = TRUE)
  expect_match(html, "ISO-9", fixed = TRUE)
  expect_match(html, "12 genes in 4 drug classes", fixed = TRUE)
  expect_false(grepl("Most common", html))
})

test_that("the status leaves out the drug-class split where there is none", {
  one <- as.character(
    impl$amr_status(1L, c("drug class", "drug classes"), NA_integer_, character(0))
  )
  many <- as.character(
    impl$amr_status(11L, c("drug class", "drug classes"), NA_integer_, character(0))
  )
  html <- one

  expect_match(one, "1 drug class<", fixed = TRUE)
  expect_match(many, "11 drug classes<", fixed = TRUE)
  expect_false(grepl("text-warning", html))
})

test_that("the rendered status follows the screen and the unscreened isolate", {
  path <- amr_db()
  generate <- reactiveVal(0L)

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      session$flushReact()

      html <- output$amr_status_ui$html
      # ISO-4 was never screened; three genes, two of them resistance genes
      # filed under two drug classes (gyrA's QUINOLONE and blaTEST's own).
      expect_match(html, "1 isolate with no AMR hit", fixed = TRUE)
      expect_match(html, "ISO-4", fixed = TRUE)
      expect_match(html, "3 genes", fixed = TRUE)

      session$setInputs(amr_mode = "prevalence")
      session$flushReact()
      expect_match(output$amr_status_ui$html, "3 genes<", fixed = TRUE)
    }
  )
})

test_that("the edit dialog shares a palette, leaves the group and rejoins it", {
  path <- amr_db()
  meta <- meta_fixture()
  meta$drug_a <- rep(c("R", "S"), length.out = nrow(meta))
  meta$drug_b <- rep(c("S", "S", "R", "R"), length.out = nrow(meta))

  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta),
      field_profiles = reactive(field_profile$field_profiles(meta)),
      generate = reactiveVal(0L),
      plot_type = reactiveVal("AMR")
    ),
    {
      pal <- function() vapply(amr_layers(), function(l) l$palette, "")
      edit <- function(...) {
        # The button sends an event every time; a mock input only on a change.
        session$setInputs(amr_layer_edit = NULL)
        session$setInputs(amr_layer_edit = amr_layers()[[2]]$id)
        session$setInputs(...)
        session$setInputs(amr_layer_apply = stats::runif(1))
        session$flushReact()
      }
      set_default_inputs(session)
      session$setInputs(amr_layer_add_confirm = c("drug_a", "drug_b"))
      session$flushReact()
      expect_length(unique(pal()), 1L)

      # Dragged into a new order: same layers, same colours.
      was <- amr_layers()
      session$setInputs(amr_layer_order = list(was[[2]]$id, was[[1]]$id))
      session$flushReact()
      expect_identical(amr_layers(), rev(was))
      session$setInputs(amr_layer_order = list(was[[1]]$id, was[[2]]$id))
      session$flushReact()

      edit(amr_layer_palette = "Accent", amr_layer_share = TRUE)
      expect_identical(unname(pal()), c("Accent", "Accent"))

      edit(amr_layer_palette = "Accent", amr_layer_share = FALSE)
      expect_identical(pal()[[1]], "Accent")
      expect_false(pal()[[2]] == "Accent")
      own <- pal()[[2]]

      edit(amr_layer_palette = own, amr_layer_share = TRUE)
      expect_identical(unname(pal()), c("Accent", "Accent"))
      keys <- vapply(anno_layers(), function(l) l$legend_key, "")
      expect_length(unique(keys), 1L)
    }
  )
})

test_that("the print target lays both AMR views out on the page, and gives the screen back", {
  path <- amr_db()
  generate <- reactiveVal(0L)
  testServer(
    visualization_amr$server,
    args = list(
      db_path = reactive(path),
      viz_metadata = reactive(meta_fixture()),
      generate = generate,
      plot_type = reactiveVal("AMR")
    ),
    {
      set_default_inputs(session)
      generate(1L)
      settle(session)
      screen <- plot_canvas()

      session$setInputs(amr_print = TRUE, amr_print_width = 85, amr_print_text = 8)
      settle(session)
      expect_equal(plot_canvas()$width_in * 25.4, 85)
      expect_equal(layout_fit()$print$text_pt, 8)
      session$setInputs(auto_fit = 1L)
      settle(session)
      expect_equal(plot_canvas()$width_in * 25.4, 85)
      saved <- snapshot()

      session$setInputs(amr_mode = "prevalence")
      settle(session)
      expect_equal(plot_canvas()$width_in * 25.4, 85)
      expect_true(print_state()$ok)

      session$setInputs(amr_mode = "heatmap", amr_print = FALSE)
      settle(session)
      expect_equal(plot_canvas(), screen)

      # A reopened plot is on its page ahead of the browser's echo.
      restore(saved)
      settle(session)
      expect_equal(plot_canvas()$width_in * 25.4, 85)
    }
  )
})
