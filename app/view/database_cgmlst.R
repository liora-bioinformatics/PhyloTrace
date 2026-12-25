# app/view/database_cgmlst.R

#' "cgMLST Overview" interface of the Database menu: the scheme, its loci,
#' how completely the isolates were called and the provenance and assembly
#' diagnostics of every isolate in the database.

box::use(
  DT[DTOutput, renderDT],
  bslib[nav_panel, navset_card_tab],
  htmltools[htmlEscape],
  shiny,
  shinyjs[toggleState],
  shinyWidgets[show_toast, updateVirtualSelect],
  stats[median, setNames],
  utils[head],
)

box::use(
  app /
    logic /
    cgmlst_overview[LOW_COMPLETENESS, load_cgmlst_overview],
  app /
    logic /
    clusters[
      CLUSTER_MIN_COMPLETENESS,
      CLUSTER_NA_POLICIES,
      CLUSTER_NA_POLICY,
      cluster_column,
      cluster_history,
      cluster_preview,
      cluster_run_caption,
      cluster_runs,
      cluster_scope,
      cluster_stale,
      cluster_table,
      save_clusters
    ],
  app /
    logic /
    database_functions[
      cluster_distance_source,
      load_allele,
      load_db_scheme_overview,
      load_locus_alleles,
      locus_fasta,
      scheme_cluster_distance,
      set_local_cluster_distance
    ],
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / functions[copy_to_clipboard, render_info, stat_tile],
  app / logic / overview_ui,
  app / logic / profile_io[write_delim_table],
)

# DataTables shown with a loading overlay until their first draw.
TABLE_IDS <- c("cg_loci", "cg_isolates", "cg_clusters")

# Bars shown before the remainder is folded into one "other" row.
TOP_ALLELES <- 6L
TOP_MISSING <- 15L

fmt <- overview_ui$fmt

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)

  navset_card_tab(
    nav_panel(
      "Scheme Info",
      overview_ui$split_layout(
        overview_ui$fill_card(
          "Scheme Metadata",
          DTOutput(ns("scheme_table"), fill = TRUE),
          hint = "The cgMLST scheme as described when the database was created."
        ),
        overview_ui$fill_card(
          "Typing Summary",
          shiny$uiOutput(ns("typing_summary")),
          hint = sprintf(
            paste(
              "Completeness is the share of the scheme's loci called per isolate;",
              "below %s%% an isolate is flagged in Diagnostics. The median completeness shows the collection's average."
            ),
            format(LOW_COMPLETENESS)
          )
        )
      )
    ),
    nav_panel(
      "Loci Info",
      overview_ui$loci_layout(
        ns,
        "cg_loci",
        index_label = "Hash",
        index_icon = "fingerprint",
        table_hint = paste(
          "Allele Count: distinct alleles in this database, the scheme's reference",
          "allele included. Isolates Called and Missing: typed isolates with and",
          "without a call at the locus. Alleles are numbered per database; the",
          "SHA-256 hash identifies one across databases."
        )
      )
    ),
    nav_panel(
      "Distribution",
      overview_ui$split_layout(
        list(
          overview_ui$fill_card(
            "Missing Loci per Isolate",
            shiny$uiOutput(ns("missing_bars")),
            hint = "Typed isolates by how many of the scheme's loci were left without a call."
          ),
          overview_ui$fill_card(
            "Most Often Missing Loci",
            shiny$uiOutput(ns("top_missing")),
            hint = paste(
              "Share of typed isolates without a call at the locus; loci missed this",
              "often may be absent from the population or hard to assemble."
            )
          )
        ),
        overview_ui$fill_card(
          "Alleles per Locus",
          shiny$uiOutput(ns("allele_bins")),
          hint = paste(
            "Loci by number of distinct alleles in this database, the scheme's",
            "reference allele included."
          )
        )
      )
    ),
    nav_panel(
      "Diagnostics",
      overview_ui$split_layout(
        overview_ui$table_card(
          ns,
          "cg_isolates",
          "Isolate Provenance",
          "export_isolates",
          "Loading isolate provenance ...",
          hint = paste(
            "How every isolate was typed: completeness, pyMLST's gene counts",
            "(added, partial, filled, removed), its assembly's contigs and length,",
            "thresholds and tool versions. Flagged rows come first; each flag is",
            "explained in Checks."
          )
        ),
        list(
          overview_ui$fill_card(
            "Checks",
            shiny$uiOutput(ns("checks")),
            hint = overview_ui$CHECKS_HINT
          ),
          overview_ui$fill_card(
            "Typing Settings",
            shiny$uiOutput(ns("settings")),
            hint = paste(
              "Isolates grouped by the scheme version, allele-calling thresholds and",
              "tool versions they were typed with. One group means comparable allele",
              "distances; Current marks the scheme version the database carries now."
            )
          )
        )
      )
    ),
    nav_panel(
      "Clusters",
      overview_ui$split_layout(
        list(
          overview_ui$fill_card(
            "This Assignment",
            shiny$uiOutput(ns("cluster_summary")),
            body_class = "cluster-summary",
            grow = FALSE,
            hint = paste(
              "What the settings beside this produce, and what is saved at this",
              "distance. Previewing changes nothing: a label is only issued when",
              "you save."
            )
          ),
          overview_ui$table_card(
            ns,
            "cg_clusters",
            "Stored Clusters",
            "export_clusters",
            "Loading clusters ...",
            hint = paste(
              "The clusters saved at this distance. The label is issued once per",
              "distance and kept as the cluster grows or absorbs another, so it",
              "does not change meaning between reports. The anchor is the",
              "smallest allele-profile hash in the cluster: another laboratory",
              "holding the same isolates computes the same anchor, which is what",
              "makes a cluster citable outside this database."
            )
          )
        ),
        list(
          overview_ui$fill_card(
            "Cluster Definition",
            shiny$div(
              class = "cluster-settings",
              shiny$numericInput(
                ns("cluster_threshold"),
                "Allelic distance",
                # scheme_cluster_distance()'s default, so the control and the
                # per-database offer below cannot drift apart.
                value = scheme_cluster_distance(NULL),
                min = 0,
                max = 10000,
                step = 1
              ),
              shiny$uiOutput(ns("distance_source")),
              shiny$numericInput(
                ns("cluster_gate"),
                "Completeness gate (% of loci called)",
                value = CLUSTER_MIN_COMPLETENESS,
                min = 0,
                max = 100,
                step = 1
              ),
              shiny$selectInput(
                ns("cluster_na"),
                "Missing values",
                # The same three the plots offer, worded identically: it is the
                # same decision, and a reader comparing a stored cluster with
                # an MST should not have to work out which label means which.
                choices = c(
                  "Ignore for pairwise comparison" = "ignore_na",
                  "Omit loci with missing values" = "omit",
                  "Treat missing as allele variant" = "category"
                ),
                selected = CLUSTER_NA_POLICY
              ),
              shiny$div(
                class = "cluster-actions",
                shiny$actionButton(
                  ns("preview_clusters"),
                  "Preview",
                  class = "btn-outline-secondary btn-sm",
                  icon = shiny$icon("eye")
                ),
                shiny$actionButton(
                  ns("save_clusters"),
                  "Save clusters",
                  class = "btn-primary btn-sm",
                  icon = shiny$icon("object-group")
                )
              )
            ),
            grow = FALSE,
            # Three sentences, because this is a tooltip: the caveats a reader
            # away from the app needs travel in the full caption, which every
            # report carries, and are set out in docs/cgmlst-clusters.md.
            hint = paste(
              "Single linkage over every typed isolate in the database, never a",
              "selection. The distance defaults to the scheme's published",
              "complex-type distance and the gate to the 90% of loci cgMLST.org",
              "calls good targets; the missing-value policy changes the",
              "distances, so all three define the assignment and are stored with",
              "it. Labels are local to this database and this distance - they",
              "are not cgMLST.org complex types, EnteroBase HierCC codes or",
              "BIGSdb LIN codes, and a threshold is a triage trigger, not",
              "evidence of transmission."
            )
          ),
          overview_ui$fill_card(
            "Label History",
            shiny$uiOutput(ns("cluster_log")),
            hint = paste(
              "Every time a label was issued, absorbed another, was split by a",
              "removal or stopped being used. Changing the gate or the",
              "missing-value policy redefines the assignment rather than",
              "evolving it, and is logged as one line, not as a storm of splits.",
              "A label quoted in an older report can be traced here."
            )
          )
        )
      )
    )
  )
}

# Handles server logic for the scheme metadata and the typing summary.
scheme_info_server <- function(input, output, overview) {
  output$scheme_table <- renderDT({
    render_info("output$scheme_table")
    scheme <- overview()$scheme
    if (!is.data.frame(scheme) || !nrow(scheme)) {
      return(overview_ui$message_table(
        "This database carries no description of its cgMLST scheme."
      ))
    }
    # Stored values are user-supplied text: escaped, web addresses linked.
    overview_ui$key_value_table(
      as.character(scheme$key),
      overview_ui$scheme_value_html(scheme$value)
    )
  })

  # Headline figures across every isolate, then how complete their profiles are.
  output$typing_summary <- shiny$renderUI({
    render_info("output$typing_summary")
    ov <- overview()
    iso <- ov$isolates
    typed <- iso[iso$typed, , drop = FALSE]
    if (!nrow(typed)) {
      return(overview_ui$empty_hint(
        "This database holds no typed isolates yet."
      ))
    }
    med <- median(typed$completeness, na.rm = TRUE)

    overview_ui$sections(
      overview_ui$stat_grid(
        stat_tile("Isolates", fmt(nrow(typed)), "vial"),
        stat_tile(
          "Loci",
          if (is.na(ov$locus_count)) "-" else fmt(ov$locus_count),
          "table-columns"
        ),
        stat_tile("Alleles", fmt(sum(ov$loci$`Allele Count`)), "dna"),
        stat_tile(
          "Completeness",
          if (is.na(med)) "-" else sprintf("%.1f%%", med),
          "circle-check"
        )
      ),
      overview_ui$section(
        "Profile Completeness",
        overview_ui$bar_rows(
          ov$completeness$label,
          ov$completeness$n,
          nrow(typed),
          tones = ov$completeness$tone
        )
      )
    )
  })
}

# Handles server logic for the loci table, allele usage and sequence viewer.
loci_info_server <- function(input, output, session, db_path, overview) {
  display_cols <- function(df) df[, setdiff(names(df), ".gene"), drop = FALSE]

  output$cg_loci <- renderDT({
    render_info("output$cg_loci")
    li <- overview()$loci
    if (!nrow(li)) {
      return(overview_ui$message_table(
        "No loci found in this database's scheme."
      ))
    }
    overview_ui$data_table(
      display_cols(li),
      selection = list(mode = "single", selected = 1)
    )
  })

  # The selected locus row (its `.gene` keys the allele lookups).
  selected_row <- overview_ui$selected_row(input, "cg_loci", function() {
    overview()$loci
  })

  # Distinct alleles of the selected locus with their in-database usage.
  alleles <- shiny$reactive({
    shiny$req(db_path())
    gene <- selected_row()$.gene
    guard_db_read(
      "Loading the locus alleles",
      load_locus_alleles(db_path(), gene)
    )
  })

  # The allele shown in the viewer with the locus it belongs to. It is set
  # here as well as by the picker, so the viewer never depends on the browser
  # echoing the picker's refill (which is not sent if the picker was not ready
  # for the first update); following the pair keeps it from drawing a new
  # locus with the previous locus's allele.
  picked <- shiny$reactiveVal(NULL)

  # Refresh the allele dropdown whenever the selected locus changes.
  shiny$observeEvent(alleles(), {
    df <- alleles()
    if (!nrow(df)) {
      updateVirtualSelect("allele_select", session = session, choices = character(0))
      picked(NULL)
      return()
    }
    total <- sum(df$count)
    labels <- ifelse(
      df$present,
      sprintf(
        "Allele %s - %s isolate(s) (%.1f%%)",
        df$seqid,
        fmt(df$count),
        100 * df$count / max(total, 1)
      ),
      sprintf("Allele %s - not present", df$seqid)
    )
    row <- selected_row()
    refill <- function() {
      updateVirtualSelect(
        "allele_select",
        session = session,
        label = paste("Selected Locus:", row$Locus),
        choices = setNames(as.character(df$seqid), labels),
        selected = as.character(df$seqid[1])
      )
    }
    refill()
    # Sent again after the flush: on the tab's first visit the picker can
    # still be initialising when the first update reaches it.
    session$onFlushed(refill, once = TRUE)
    picked(list(gene = row$.gene, seqid = df$seqid[1]))
  })

  # Follow the picker when another allele of the locus is chosen.
  shiny$observeEvent(input$allele_select, {
    shiny$req(input$allele_select)
    picked(list(gene = selected_row()$.gene, seqid = as.integer(input$allele_select)))
  })

  # Most frequent alleles of the selected locus, the rest folded into one row.
  output$allele_bars <- shiny$renderUI({
    df <- alleles()
    df <- df[df$present, , drop = FALSE]
    shiny$req(nrow(df) > 0)
    render_info("output$allele_bars")
    bars <- overview_ui$fold_top(
      paste("Allele", df$seqid),
      df$count,
      TOP_ALLELES,
      "%d other alleles"
    )
    shiny$div(
      class = "overview-allele-bars",
      overview_ui$section_title("Allele Frequency"),
      overview_ui$bar_rows(
        bars$labels,
        bars$counts,
        selected_row()$`Isolates Called`,
        tones = bars$tones
      )
    )
  })

  # The picked allele's sequence and hash, read once for the viewer, the hash
  # line and both copy buttons.
  allele <- shiny$reactive({
    shiny$req(db_path(), picked())
    pick <- picked()
    shiny$req(pick$gene == selected_row()$.gene)
    allele <- guard_db_read(
      "Loading the allele sequence",
      load_allele(db_path(), as.integer(pick$seqid))
    )
    shiny$req(allele)
    allele
  })

  # The picked allele's hash, or a hint while there is no allele to pick.
  output$allele_info <- shiny$renderUI({
    if (!nrow(overview()$loci)) {
      return(overview_ui$empty_hint("No locus is selected - the loci table is empty."))
    }
    if (!nrow(alleles())) {
      return(overview_ui$empty_hint("No alleles are recorded for this locus."))
    }
    overview_ui$allele_info("SHA-256", allele()$hash)
  })

  output$allele_sequence <- shiny$renderUI({
    sequence <- allele()$sequence
    render_info("output$allele_sequence")
    overview_ui$sequence_view(sequence)
  })

  # Copy actions -----------------------------------------------------------
  # The copy buttons and the locus download act on the picked allele's locus, so
  # they stay disabled while none is picked.
  shiny$observe({
    toggleState("copy_seq", condition = !is.null(picked()))
    toggleState("copy_idx", condition = !is.null(picked()))
    toggleState("download_locus", condition = !is.null(picked()))
  })

  # Confirms a copy once the browser reports the clipboard write succeeded.
  shiny$observeEvent(input$copied, {
    show_toast(
      title = "Copied to clipboard",
      type = "success",
      position = "bottom-end",
      timer = 3000
    )
  })

  shiny$observeEvent(input$copy_seq, {
    copy_to_clipboard(allele()$sequence, session$ns("copied"))
  })

  # The allele's hash identifies it across databases, unlike its local id; the
  # id stands in only where the database has no hash for it yet.
  shiny$observeEvent(input$copy_idx, {
    hash <- allele()$hash
    copy_to_clipboard(if (is.na(hash)) picked()$seqid else hash, session$ns("copied"))
  })

  # Downloads --------------------------------------------------------------
  output$download_locus <- shiny$downloadHandler(
    filename = function() paste0(selected_row()$Locus, ".fasta"),
    content = function(file) {
      fasta <- guard_db(
        "Exporting the locus FASTA",
        locus_fasta(db_path(), selected_row()$.gene)
      )
      # No file written means the browser reports the download as failed,
      # rather than saving an empty FASTA.
      shiny$req(!db_failed(fasta), length(fasta) > 0)
      writeLines(fasta, file)
    }
  )

  output$export_loci <- shiny$downloadHandler(
    filename = function() "cgmlst_loci.csv",
    content = function(file) {
      li <- overview()$loci
      shiny$req(nrow(li) > 0)
      write_delim_table(display_cols(li), file, sep = ",")
    }
  )

  shiny$outputOptions(output, "allele_sequence", suspendWhenHidden = FALSE)
}

# Handles server logic for the completeness and allele distributions.
distribution_server <- function(input, output, overview) {
  n_typed <- shiny$reactive(sum(overview()$isolates$typed))

  # How many of the scheme's loci each typed isolate is missing.
  output$missing_bars <- shiny$renderUI({
    render_info("output$missing_bars")
    bins <- overview()$missing_bins
    if (!n_typed()) {
      return(overview_ui$empty_hint(
        "This database holds no typed isolates yet."
      ))
    }
    shiny$tagList(
      overview_ui$bar_rows(
        bins$label,
        bins$n,
        n_typed(),
        tones = ifelse(bins$label == "None", "success", "primary")
      )
    )
  })

  # Loci most often left uncalled, as a share of the typed isolates.
  output$top_missing <- shiny$renderUI({
    render_info("output$top_missing")
    li <- overview()$loci
    li <- li[li$Missing > 0, , drop = FALSE]
    if (!nrow(li)) {
      return(overview_ui$empty_hint(
        "Every locus was called in every typed isolate."
      ))
    }
    li <- head(li[order(-li$Missing), , drop = FALSE], TOP_MISSING)
    shiny$tagList(
      overview_ui$bar_rows(
        li$Locus,
        li$Missing,
        n_typed(),
        tones = rep("warning", nrow(li))
      )
    )
  })

  # How many distinct alleles the database holds per locus.
  output$allele_bins <- shiny$renderUI({
    render_info("output$allele_bins")
    ov <- overview()
    if (!nrow(ov$loci)) {
      return(overview_ui$empty_hint("No loci to show."))
    }
    shiny$tagList(
      overview_ui$bar_rows(
        ifelse(
          ov$allele_bins$label == "1",
          "1 allele",
          paste(ov$allele_bins$label, "alleles")
        ),
        ov$allele_bins$n,
        nrow(ov$loci),
        unit = "loci"
      )
    )
  })
}

# Per-isolate provenance table, flagged rows first.
isolate_rows <- function(iso) {
  flags <- character(nrow(iso))
  add_flag <- function(hit, text) {
    flags[hit] <<- ifelse(
      nzchar(flags[hit]),
      paste(flags[hit], text, sep = "; "),
      text
    )
  }
  add_flag(iso$low_completeness, "low completeness")
  add_flag(iso$duplicate, "duplicate assembly")
  add_flag(iso$other_version, "other scheme version")
  add_flag(iso$odd_size, "unusual size")
  add_flag(iso$other_thresholds, "other thresholds")
  add_flag(iso$fragmented, "fragmented")
  add_flag(iso$typed & !iso$in_prov, "no provenance")

  out <- data.frame(
    Isolate = iso$isolate,
    Flags = flags,
    `Completeness (%)` = iso$completeness,
    Loci = iso$loci,
    Missing = iso$missing,
    # pyMLST's "Added N new MLST genes": calls written for the isolate.
    `Genes Added` = iso$alleles_added,
    Partial = iso$partial,
    Filled = iso$filled,
    Removed = iso$removed,
    Contigs = iso$contigs,
    `Length (bp)` = iso$length,
    Identity = iso$identity,
    Coverage = iso$coverage,
    `Scheme Version` = iso$scheme_version,
    pyMLST = iso$pymlst_version,
    BLAT = iso$blat_version,
    MAFFT = iso$mafft_version,
    `Typed At` = substr(iso$typed_at, 1, 19),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  out[order(!nzchar(flags), out$Isolate), , drop = FALSE]
}

# One entry per combination of settings isolates were typed with.
settings_list <- function(settings, current_version) {
  shiny$div(
    class = "overview-groups",
    lapply(seq_len(nrow(settings)), function(i) {
      version <- settings$scheme_version[i]
      shiny$div(
        class = "overview-group",
        shiny$div(
          class = "overview-group_head",
          shiny$span(
            if (!isTRUE(settings$recorded[i])) {
              "Provenance not recorded"
            } else if (is.na(version)) {
              "Scheme version not recorded"
            } else {
              paste("Scheme version", version)
            }
          ),
          shiny$div(
            class = "overview-group_badges",
            if (!is.na(version) && identical(version, current_version)) {
              shiny$span(class = "overview-badge is-primary", "Current")
            }
          )
        ),
        shiny$div(
          class = "overview-group_meta",
          if (!is.na(settings$thresholds[i])) {
            shiny$span(shiny$icon("sliders"), settings$thresholds[i])
          },
          if (!is.na(settings$tools[i])) {
            shiny$span(shiny$icon("toolbox"), settings$tools[i])
          },
          shiny$span(
            shiny$icon("vial"),
            overview_ui$count_label(settings$isolates[i])
          )
        )
      )
    })
  )
}

# Handles server logic for the provenance checks, settings and isolate table.
diagnostics_server <- function(input, output, overview) {
  isolates <- shiny$reactive(isolate_rows(overview()$isolates))

  output$cg_isolates <- renderDT({
    render_info("output$cg_isolates")
    rows <- isolates()
    if (!nrow(rows)) {
      return(overview_ui$message_table("This database holds no isolates yet."))
    }
    overview_ui$data_table(rows)
  })

  output$checks <- shiny$renderUI({
    render_info("output$checks")
    checks <- overview()$checks
    if (!nrow(checks)) {
      return(overview_ui$empty_hint(
        "Nothing to check yet - no isolate has been typed."
      ))
    }
    overview_ui$checks_ui(checks)
  })

  output$settings <- shiny$renderUI({
    render_info("output$settings")
    ov <- overview()
    if (!nrow(ov$settings)) {
      return(overview_ui$empty_hint("No isolate has been typed yet."))
    }
    settings_list(ov$settings, ov$scheme_version)
  })

  output$export_isolates <- shiny$downloadHandler(
    filename = function() "cgmlst_isolate_provenance.csv",
    content = function(file) {
      rows <- isolates()
      shiny$req(nrow(rows) > 0)
      write_delim_table(rows, file, sep = ",")
    }
  )
}

# Stored cluster assignments: the one place in the app that writes them.
#
# It lives here rather than beside the MST's threshold slider because this is
# a database write, and because this tab already owns completeness - which is
# half of what decides a cluster. The MST keeps its own live, per-drawing
# clustering; the two are deliberately named apart.
clusters_server <- function(
  input,
  output,
  session,
  db_path,
  db_rev,
  overview,
  ui_mounted = shiny$reactive(0L)
) {
  ns <- session$ns
  # The last Preview, cleared whenever a setting moves: a stale count beside a
  # changed control is worse than no count.
  preview <- shiny$reactiveVal(NULL)

  # The gate needs per-isolate completeness, which is the heaviest read this
  # tab does and which `overview()` has already done. The threshold control
  # fires on every keystroke, so re-reading it here would make typing a
  # number re-read the database once per digit.
  scope <- shiny$reactive({
    shiny$req(db_path())
    cluster_scope(db_path(), overview(), gate())
  })

  # Debounced: cluster_stale() digests the whole profile table, so a distance
  # typed digit by digit must not start a hash per keystroke.
  threshold <- shiny$debounce(
    shiny$reactive({
      value <- suppressWarnings(as.integer(input$cluster_threshold))
      shiny$req(length(value) == 1L, !is.na(value), value >= 0L)
      value
    }),
    400
  )

  # Debounced for the same reason, and clamped rather than rejected: a gate
  # typed as 9 on the way to 90 is a transient, not a choice to cluster
  # everything.
  gate <- shiny$debounce(
    shiny$reactive({
      value <- suppressWarnings(as.numeric(input$cluster_gate))
      shiny$req(length(value) == 1L, !is.na(value))
      min(max(value, 0), 100)
    }),
    400
  )

  na_policy <- shiny$reactive({
    shiny$req(input$cluster_na %in% CLUSTER_NA_POLICIES)
    input$cluster_na
  })

  # The scheme's key/value table, which carries the cluster distance. Bumped on
  # "schema" so setting a local distance below is picked up at once.
  scheme <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "schema")
    guard_db_read(
      "Reading the scheme's cluster distance",
      load_db_scheme_overview(db_path())
    )
  })

  # The scheme's own complex-type distance, offered once per database. Opening
  # another database always re-offers it: carrying one scheme's distance over
  # into the next would read as a considered choice when nothing chose it.
  # A scheme we have no distance for falls back to scheme_cluster_distance()'s
  # own default, which is also what the control starts on.
  #
  # Also on ui_mounted(): these panels are put in the page with nav_insert when
  # a database opens, and the client applies a "custom" message before the tab
  # insertion, so an update sent on db_path() alone lands on an input that does
  # not exist yet and is dropped - which is why a scheme publishing 12 still
  # showed 10.
  shiny$observeEvent(list(db_path(), ui_mounted()), {
    shiny$updateNumericInput(
      session,
      "cluster_threshold",
      value = scheme_cluster_distance(scheme())
    )
  })

  # Where that number came from, said plainly under the control: a distance
  # nobody can attribute reads as arbitrary, and the three cases differ in
  # what they licence.
  output$distance_source <- shiny$renderUI({
    render_info("output$distance_source")
    source <- cluster_distance_source(scheme())
    if (identical(source, "published")) {
      return(shiny$p(
        class = "text-muted small cluster-note",
        sprintf(
          "%d is the complex-type distance published with this scheme.",
          scheme_cluster_distance(scheme())
        )
      ))
    }
    if (identical(source, "local")) {
      return(shiny$tagList(
        shiny$p(
          class = "text-muted small cluster-note",
          sprintf(
            paste(
              "%d was set for this database, not published with the scheme.",
              "It is the default here and in the MST."
            ),
            scheme_cluster_distance(scheme())
          )
        ),
        shiny$actionLink(ns("clear_local_distance"), "Clear it", class = "small")
      ))
    }
    shiny$tagList(
      shiny$p(
        class = "text-muted small cluster-note",
        paste(
          "This scheme publishes no complex-type distance, so the distance",
          "above is a placeholder. Set the one your cluster definition uses",
          "and it becomes the default here and in the MST."
        )
      ),
      shiny$actionLink(
        ns("set_local_distance"),
        "Use the distance above for this database",
        class = "small"
      )
    )
  })

  shiny$observeEvent(input$set_local_distance, {
    shiny$req(db_path(), threshold() >= 1L)
    ok <- guard_db(
      "Setting the database's cluster distance",
      set_local_cluster_distance(db_path(), threshold())
    )
    if (db_failed(ok)) {
      return()
    }
    db_events$bump(db_rev, "schema")
    show_toast(
      type = "success",
      title = "Cluster distance set",
      text = sprintf(
        "%d alleles is now this database's default distance.",
        threshold()
      )
    )
  })

  shiny$observeEvent(input$clear_local_distance, {
    shiny$req(db_path())
    ok <- guard_db(
      "Clearing the database's cluster distance",
      set_local_cluster_distance(db_path(), NULL)
    )
    if (!db_failed(ok)) {
      db_events$bump(db_rev, "schema")
    }
  })

  # A setting that moved invalidates the last Preview.
  shiny$observeEvent(
    list(threshold(), gate(), na_policy()),
    preview(NULL),
    ignoreInit = TRUE
  )

  shiny$observeEvent(input$preview_clusters, {
    shiny$req(db_path())
    if (length(scope()$eligible) < 2L) {
      preview(NULL)
      show_toast(
        type = "warning",
        title = "Nothing to cluster",
        text = sprintf(
          "At least two isolates with %g%% of the scheme called are needed.",
          gate()
        )
      )
      return()
    }
    out <- guard_db_read(
      "Previewing the cluster assignment",
      cluster_preview(db_path(), threshold(), gate(), na_policy())
    )
    preview(out)
  })

  stored <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "clusters")
    cluster_table(db_path(), threshold())
  })

  run <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "clusters")
    runs <- cluster_runs(db_path())
    runs[runs$threshold == threshold(), , drop = FALSE]
  })

  # What a save would change about the definition, or NULL when it would
  # simply re-run the stored one over the current isolates.
  redefines <- shiny$reactive({
    this <- run()
    if (!nrow(this)) {
      return(NULL)
    }
    parts <- c(
      if (!isTRUE(all.equal(this$min_completeness[[1]], gate()))) {
        sprintf("the gate from %g%% to %g%%", this$min_completeness[[1]], gate())
      },
      if (!identical(this$na_policy[[1]], na_policy())) {
        "the missing-value policy"
      }
    )
    if (!length(parts)) NULL else paste(parts, collapse = " and ")
  })

  shiny$observeEvent(input$save_clusters, {
    shiny$req(db_path())
    if (length(scope()$eligible) < 2L) {
      show_toast(
        type = "warning",
        title = "Nothing to cluster",
        text = sprintf(
          "At least two isolates with %g%% of the scheme called are needed.",
          gate()
        )
      )
      return()
    }
    # Re-running the same definition is the ordinary case and takes one click.
    # Changing it retires every label at this distance, which a report may
    # already cite, so that one is asked for.
    change <- redefines()
    if (is.null(change)) {
      return(commit())
    }
    shiny$showModal(shiny$modalDialog(
      title = "Redefine this assignment",
      shiny$div(
        class = "custom-modal",
        shiny$p(sprintf(
          paste(
            "Saving changes %s. That is a different cluster definition, not",
            "new data, so the %d label(s) saved at %s cannot carry over."
          ),
          change,
          nrow(stored()),
          cluster_column(threshold())
        )),
        shiny$p(paste(
          "They are retired and kept, so a label quoted in an older report",
          "still resolves, and the new clusters are numbered on from the",
          "highest label ever issued here - no number is ever reused for a",
          "different cluster. Preview instead if you are still comparing",
          "settings."
        ))
      ),
      footer = shiny$tagList(
        shiny$modalButton("Cancel"),
        shiny$actionButton(
          ns("confirm_redefine"),
          "Redefine and save",
          class = "btn-danger"
        )
      ),
      easyClose = TRUE
    ))
  })

  shiny$observeEvent(input$confirm_redefine, {
    shiny$removeModal()
    commit()
  })

  commit <- function() {
    ok <- guard_db(
      "Saving the cluster assignment",
      save_clusters(db_path(), threshold(), gate(), na_policy())
    )
    if (db_failed(ok)) {
      return(invisible(NULL))
    }
    preview(NULL)
    db_events$bump(db_rev, "clusters")
    show_toast(
      type = "success",
      title = "Clusters saved",
      text = sprintf(
        "%d cluster(s) at \u2264 %d alleles, now available as the variable %s.",
        ok$clusters,
        ok$threshold,
        cluster_column(ok$threshold)
      )
    )
    invisible(NULL)
  }

  output$cg_clusters <- renderDT({
    render_info("output$cg_clusters")
    rows <- stored()
    if (is.null(rows) || !nrow(rows)) {
      return(overview_ui$message_table(
        "No assignment saved at this distance yet."
      ))
    }
    overview_ui$data_table(data.frame(
      Label = rows$label,
      Anchor = rows$anchor,
      Isolates = rows$isolates,
      Share = sprintf("%.1f%%", 100 * rows$isolates / sum(rows$isolates)),
      `First seen` = rows$created,
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  })

  # One card for both halves of the question: what the settings would give,
  # and what is actually saved. Tiles rather than a paragraph, because every
  # other panel in this tab answers "how many" with tiles.
  output$cluster_summary <- shiny$renderUI({
    render_info("output$cluster_summary")
    this <- run()
    seen <- preview()
    now <- scope()

    tiles <- if (!is.null(seen)) {
      overview_ui$stat_grid(
        stat_tile("Clusters", fmt(seen$clusters), "object-group"),
        stat_tile("Clustered", fmt(seen$clustered), "vial"),
        stat_tile("Largest", fmt(seen$largest), "arrow-up-wide-short"),
        stat_tile("Unclustered", fmt(seen$unclustered), "circle-minus"),
        stat_tile("Below gate", fmt(seen$excluded), "circle-exclamation")
      )
    } else if (nrow(this)) {
      overview_ui$stat_grid(
        stat_tile("Clusters", fmt(this$clusters), "object-group"),
        stat_tile("Clustered", fmt(this$isolates), "vial"),
        stat_tile("Below gate", fmt(this$excluded), "circle-exclamation")
      )
    } else {
      overview_ui$stat_grid(
        stat_tile("Eligible", fmt(length(now$eligible)), "vial"),
        stat_tile("Below gate", fmt(length(now$excluded)), "circle-exclamation")
      )
    }

    notes <- shiny$tagList(
      if (!is.null(seen)) {
        shiny$p(
          class = "cluster-note text-muted small",
          shiny$icon("eye"),
          sprintf(
            paste(
              " Preview of %d alleles, gate %g%%. Nothing has been written;",
              "save to issue labels."
            ),
            seen$threshold,
            seen$min_completeness
          )
        )
      },
      if (nrow(this) && isTRUE(cluster_stale(db_path(), threshold(), overview()))) {
        shiny$div(
          class = "alert alert-warning p-2 mb-2 small",
          shiny$icon("triangle-exclamation"),
          paste(
            " The isolates have changed since this was saved. The labels still",
            "describe the run that produced them; save again to bring them up",
            "to date."
          )
        )
      },
      if (!is.null(redefines())) {
        shiny$div(
          class = "alert alert-warning p-2 mb-2 small",
          shiny$icon("triangle-exclamation"),
          sprintf(
            paste(
              " The settings change %s. Saving redefines this assignment and",
              "retires its labels; previewing does not."
            ),
            redefines()
          )
        )
      },
      shiny$p(
        class = "cluster-note text-muted small mb-0",
        if (nrow(this)) {
          cluster_run_caption(this, short = TRUE)
        } else {
          "Nothing saved at this distance yet."
        }
      )
    )
    shiny$tagList(tiles, notes)
  })

  output$cluster_log <- shiny$renderUI({
    render_info("output$cluster_log")
    shiny$req(db_path())
    db_events$depend(db_rev, "clusters")
    log <- cluster_history(db_path(), threshold())
    if (!nrow(log)) {
      return(overview_ui$empty_hint("No label has changed yet."))
    }
    overview_ui$key_value_table(
      paste(log$at, log$label),
      htmlEscape(
        ifelse(is.na(log$detail) | !nzchar(log$detail), log$event, log$detail)
      )
    )
  })

  output$export_clusters <- shiny$downloadHandler(
    filename = function() sprintf("cgmlst_clusters_t%d.csv", threshold()),
    content = function(file) {
      rows <- stored()
      shiny$req(nrow(rows) > 0)
      write_delim_table(rows, file, sep = ",")
    }
  )
}

#' @export
server <- function(
  id,
  db_path = shiny$reactive(NULL),
  session_reset = shiny$reactive(0L),
  db_rev = db_events$new_bus(),
  # Advances when these panels are (re-)inserted into the page; the Clusters
  # panel seeds a control from the database and needs the input to exist.
  ui_mounted = shiny$reactive(0L)
) {
  shiny$moduleServer(id, function(input, output, session) {
    # Every cgMLST figure of the database, summarised once per change.
    # `isolates` because typing, removal and merges move every count; `schema`
    # because a merge or restore can replace the scheme itself.
    overview <- shiny$reactive({
      shiny$req(db_path())
      db_events$depend(db_rev, "isolates", "schema")
      guard_db_read(
        "Loading the cgMLST overview",
        load_cgmlst_overview(db_path())
      )
    })

    # Put the loading overlays back while a newly opened database's tables draw.
    shiny$observeEvent(
      db_path(),
      overview_ui$reset_table_overlays(session$ns, TABLE_IDS)
    )

    scheme_info_server(input, output, overview)
    loci_info_server(input, output, session, db_path, overview)
    distribution_server(input, output, overview)
    diagnostics_server(input, output, overview)
    clusters_server(
      input,
      output,
      session,
      db_path,
      db_rev,
      overview,
      ui_mounted
    )
  })
}
