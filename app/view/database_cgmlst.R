# app/view/database_cgmlst.R

#' "cgMLST Overview" interface of the Database menu: the scheme, its loci,
#' how completely the isolates were called and the provenance and assembly
#' diagnostics of every isolate in the database.

box::use(
  DT[DTOutput, renderDT],
  bslib[as_fill_carrier, nav_panel, nav_select, navset_card_tab],
  rlang[`%||%`],
  shiny,
  shinyjs[toggleState],
  shinyWidgets[show_toast, updateVirtualSelect, virtualSelectInput],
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
      CLUSTER_NA_LABELS,
      CLUSTER_NA_POLICIES,
      CLUSTER_NA_POLICY,
      cluster_column,
      cluster_history,
      cluster_preview,
      cluster_runs,
      cluster_scope,
      cluster_stale,
      cluster_table,
      delete_clusters,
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
  app / logic / db_import[ready_profile_hashes],
  app / logic / dist_cache[new_dist_cache],
  app / logic / functions[copy_to_clipboard, render_info, stat_tile],
  app / logic / overview_ui,
  app / view / help,
)

# DataTables shown with a loading overlay until their first draw.
TABLE_IDS <- c("cg_loci", "cg_isolates", "cg_clusters")

# Bars shown before the remainder is folded into one "other" row.
TOP_ALLELES <- 6L
TOP_MISSING <- 15L

fmt <- overview_ui$fmt

# Each cluster's share of the isolates that are in one at all - not of the
# database, which would silently fold the below-gate isolates into the
# denominator and make every cluster look smaller than it is.
share_of <- function(n) share_of_total(n, sum(n))

share_of_total <- function(n, total) sprintf("%.1f%%", 100 * n / total)

# A database whose hashes are not yet complete has no anchors to show. An empty
# cell would read as "this cluster has none"; it means "not computed here yet".
anchor_or_dash <- function(x) ifelse(is.na(x) | !nzchar(x), "\u2014", x)

# The options of the definition picker: the distance, how many clusters it
# gives, and which one the database opens on.
#
# Padded on the left with figure spaces (U+2007, which is exactly the width of
# a digit) so the separators stand in the same column down the list rather
# than stepping right as the numbers grow - a picker is read by scanning one
# field, and a ragged list makes that a search. The dropdown asks for tabular
# figures in CSS, which is what makes U+2007 the right width to pad with.
definition_labels <- function(runs, default_threshold = NA_integer_) {
  if (!nrow(runs)) {
    return(character(0))
  }
  # Padded after the field, not before the number: the option the picker is
  # closed on is shown as this same string, and leading spaces there would
  # indent it away from the box's edge.
  pad <- function(x) {
    s <- as.character(x)
    strrep("\u2007", max(nchar(s)) - nchar(s))
  }
  sprintf(
    "\u2264 %d alleles%s - %d cluster(s)%s%s",
    runs$threshold,
    pad(runs$threshold),
    runs$clusters,
    pad(runs$clusters),
    ifelse(
      !is.na(default_threshold) & runs$threshold == default_threshold,
      " - default",
      ""
    )
  )
}

# Typed isolates up to which the Clusters panel recomputes as the controls
# move. Single linkage is quadratic in the collection, so the wait a change
# of control buys grows quickly; past this the panel asks for the run with a
# button instead. A round number rather than a measured one - what matters is
# that a database small enough to feel instant keeps behaving that way.
CLUSTER_AUTO_MAX <- 500L

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)

  shiny$tagList(
  # Floats over the window (.help-fab is fixed), so it is rendered rather
  # than placed: a button offering help for the Clusters panel has nothing
  # to say while another tab is in front of it.
  shiny$uiOutput(ns("help_fab")),
  navset_card_tab(
    # Named so the Clusters panel can be brought to the front from outside -
    # the prompt a database with no cluster definition shows on opening.
    id = ns("tabs"),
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
      "Clusters",
      overview_ui$split_layout(
        # No overlay of its own. This panel used to veil both result cards
        # together with a custom spinner, which is the one spinner in the app
        # that looked like nothing else: a recomputation here is an output
        # recalculating, exactly as in the visualization tabs, so Shiny's own
        # busy indicator is both the consistent answer and no code at all.
        as_fill_carrier(shiny$div(
          class = "cluster-results",
          overview_ui$fill_card(
            "Definition Summary",
            shiny$uiOutput(ns("cluster_summary")),
            body_class = "cluster-summary",
            grow = FALSE,
            hint = "What the definition beside this gives, before anything is saved."
          ),
          overview_ui$table_card(
            ns,
            "cg_clusters",
            "Clusters",
            "export_clusters",
            "Loading clusters ...",
            # Label history moved to the definition card, beside the other
            # two links: it is about the definition, not about this table.
            hint = "The clusters this definition gives over the isolates in the database now."
          )
        )),
        overview_ui$fill_card(
          "Cluster Definition",
          shiny$div(
            class = "cluster-settings",
            virtualSelectInput(
              ns("definition"),
              label = "Definition",
              # The state a database with nothing saved ends on anyway, so a
              # fill that does not arrive leaves the picker honest rather
              # than empty: "No options found" over a card already showing a
              # saved definition is the worst of the two ways to be wrong.
              choices = c("New definition ..." = "__new__"),
              selected = "__new__",
              hideClearButton = TRUE,
              # Opens as a popup over the window, like every other picker in
              # the app, rather than a dropdown spanning the page.
              dropboxWrapper = "body",
              showDropboxAsPopup = TRUE,
              popupDropboxBreakpoint = "10000px",
              width = "100%"
            ),
            # Three links in one run under the picker, widest scope first:
            # which definition the database opens on, the record of what this
            # one has named, then the one that changes the controls directly
            # below - so the link that acts on them is the one next to them.
            #
            # The default line used to sit below the distance input, where it
            # described a number rather than a definition and changed height
            # on every keystroke, walking the buttons under it up the card.
            shiny$uiOutput(ns("distance_source"), class = "cluster-default"),
            shiny$uiOutput(ns("history_link")),
            # Which definitions exist is what the picker above lists; saying
            # it again underneath was the same sentence twice.
            shiny$uiOutput(ns("definition_edit")),
            shiny$numericInput(
              ns("cluster_threshold"),
              "Allelic distance",
              # scheme_cluster_distance()'s default, so the control and the
              # per-database offer above cannot drift apart.
              value = scheme_cluster_distance(NULL),
              min = 0,
              max = 10000,
              step = 1
            ),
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
            # Only on databases large enough to need it, and rendered from
            # the server because that is where the size is known. Above the
            # save and delete pair rather than among them: it answers the
            # three controls over it, and it writes nothing.
            shiny$uiOutput(ns("compute_ui")),
            # Half the width each, and full height: they are the only two
            # things this card does and there is room for them.
            shiny$div(
              class = "cluster-actions",
              shiny$actionButton(
                ns("save_clusters"),
                "Save definition",
                class = "btn-primary",
                icon = shiny$icon("object-group")
              ),
              # Inert rather than absent while nothing is stored here: a
              # button that comes and goes as the distance is typed moves the
              # Save button out from under the pointer.
              shiny$actionButton(
                ns("delete_clusters"),
                "Delete",
                class = "btn-outline-danger",
                icon = shiny$icon("trash-can")
              )
            ),
            # Under the buttons, not over them. A warning that appears above
            # a control pushes it down the card as the distance is typed -
            # the one place in this card where the pointer must not have to
            # follow the button - and read from above it describes a state
            # rather than the consequence of the click below.
            shiny$uiOutput(ns("definition_state"))
          ),
          # Fills the column, like the aside of every other tab here: nothing
          # else belongs beside the definition, so a content-sized card would
          # only leave the column blank below it.
          # One sentence, because this is a tooltip. What the three settings
          # mean, what a label promises and what a threshold does not are in
          # the help page behind the "?" at the bottom right, where there is
          # room to read them; the caveats a reader away from the app needs
          # travel in the full caption that every report carries, and are set
          # out at length in docs/cgmlst-clusters.md.
          hint = paste(
            "The three settings that decide what counts as a cluster, over",
            "every typed isolate in the database."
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
  },
  # Client-side, like every other table in the app that renders HTML of its
  # own (`escape = FALSE` in `key_value_table()`). Server-side processing
  # re-escapes the cells as it pages them, which turned the linked web
  # addresses here into their own markup shown as text - and it buys nothing
  # on a table of a dozen static rows that is not paged, searched or sorted.
  server = FALSE)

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

  overview_ui$table_exports(
    output,
    "export_loci",
    function() "cgmlst_loci",
    function() display_cols(overview()$loci)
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

  overview_ui$table_exports(
    output,
    "export_isolates",
    function() "cgmlst_isolate_provenance",
    isolates
  )
}

# Stored cluster assignments: the one place in the app that writes them.
#
# It lives here rather than beside the MST's threshold slider because this is
# a database write, and because this tab already owns completeness - which is
# half of what decides a cluster. The MST keeps its own live, per-drawing
# clustering; the two are deliberately named apart.
#
# A definition is identified by its allelic distance; the gate and the
# missing-value policy are properties of it, not further axes to multiply it
# by. That is how every established nomenclature is built - EnteroBase's
# HC5/HC10/HC50, a SNP address's levels, a cgMLST.org complex-type distance -
# and it is what lets one definition be one variable, `cluster_t10`. Holding
# one distance at two gates at once would give an isolate two different names
# at the same level, which is the one thing a nomenclature may not do.
#
# Everything shown is derived from the three controls. The picker sets them
# and is never set from them: it used to be re-derived from the typed
# distance, which the client echoed back as a selection, which rewrote the
# three controls - a loop that overwrote whatever was being typed and left
# the panel showing a distance, a gate and a summary that were each from a
# different moment. A saved definition's controls are locked while it is
# shown, so the only way to change one is to say so.
clusters_server <- function(
  input,
  output,
  session,
  db_path,
  db_rev,
  overview,
  ui_mounted = shiny$reactive(0L),
  # One matrix cache per open module, as the visualization tabs have. It is
  # what lets the figures follow the controls: under a pairwise policy a
  # changed distance reuses the matrix outright and a changed gate slices it,
  # so only a changed policy pays for a recomputation.
  dists = new_dist_cache(db_rev),
  # A formal so a test can put the cut within reach of a mock database
  # instead of building a thousand isolates to cross it.
  auto_max = CLUSTER_AUTO_MAX
) {
  ns <- session$ns

  # One debounced reactive for all three, so the picker - which sets all three
  # at once - costs one run rather than three. 500ms because two of them are
  # number inputs, whose steppers the input shield deliberately does not block
  # (app/js/busy-shield.js): holding an arrow down must not queue a clustering
  # run per frame.
  settings <- shiny$debounce(
    shiny$reactive({
      thr <- suppressWarnings(as.integer(input$cluster_threshold))
      value <- suppressWarnings(as.numeric(input$cluster_gate))
      shiny$req(
        length(thr) == 1L,
        !is.na(thr),
        thr >= 0L,
        length(value) == 1L,
        !is.na(value),
        input$cluster_na %in% CLUSTER_NA_POLICIES
      )
      # The gate is clamped rather than rejected: a 9 typed on the way to 90 is
      # a transient, not a choice to cluster everything.
      list(
        threshold = thr,
        gate = min(max(value, 0), 100),
        policy = input$cluster_na
      )
    }),
    500
  )

  threshold <- shiny$reactive(settings()$threshold)
  gate <- shiny$reactive(settings()$gate)
  na_policy <- shiny$reactive(settings()$policy)

  # The gate needs per-isolate completeness, which is the heaviest read this
  # tab does and which `overview()` has already done.
  scope <- shiny$reactive({
    shiny$req(db_path())
    cluster_scope(db_path(), overview(), gate())
  })

  # Every saved definition, lowest distance first: they nest, so that order
  # reads as the hierarchy it is.
  definitions <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "clusters")
    cluster_runs(db_path())
  })

  # The definition stored at the distance the controls are on, if any.
  run <- shiny$reactive({
    runs <- definitions()
    runs[runs$threshold == threshold(), , drop = FALSE]
  })

  stored <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "clusters")
    cluster_table(db_path(), threshold())
  })

  # What a save would change about the definition stored here, or NULL when it
  # would simply re-run the stored one over the current isolates.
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

  # "stored" when the controls describe exactly what is saved at this distance,
  # so the saved labels are the answer. "live" otherwise - including every
  # distance nothing is saved at - because no label has been issued for these
  # settings and inventing one for a figure on screen is how a provisional
  # number ends up in a report.
  saved <- shiny$reactive(nrow(run()) > 0L && is.null(redefines()))

  # The anchors are read from the profile hashes, which cost about a second on
  # a few hundred isolates and change only when the isolates do - never when a
  # setting moves. Held here rather than re-read inside each recomputation,
  # which is what made a changed distance cost as much as a changed policy
  # even with the matrix already in the cache.
  keys <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "isolates", "schema", "staged")
    got <- guard_db_read(
      "Reading the isolate profile hashes",
      ready_profile_hashes(db_path())
    )
    if (is.null(got)) character(0) else got
  })

  # Whether this database is small enough for the figures to follow the
  # controls. They are meant to: seeing what a distance gives before saving
  # it is the whole point of the card. But a clustering run grows with the
  # square of the collection, and past a few hundred isolates every change
  # of a control buys a wait - so above the cut the run is asked for instead.
  # Counted over typed isolates rather than eligible ones, so the panel does
  # not change its manners as the gate moves.
  auto <- shiny$reactive({
    s <- scope()
    length(s$eligible) + length(s$excluded) <= auto_max
  })

  # The settings a run has actually been asked for, where asking is required.
  asked <- shiny$reactiveVal(NULL)
  shiny$observeEvent(input$compute_clusters, asked(settings()))

  # True when the figures on screen would be of settings nobody asked about.
  # Only ever true on the live side: a saved definition's figures are read
  # from its run row, which costs nothing however large the database is, so
  # browsing the saved definitions stays instant at any size.
  awaiting <- shiny$reactive({
    !saved() && !auto() && !identical(settings(), asked())
  })

  # Computed only when the settings are not the stored ones: browsing the saved
  # definitions must not pay for a clustering run to produce figures that are
  # already on the run row.
  live <- shiny$reactive({
    shiny$req(db_path(), !saved(), !awaiting())
    guard_db_read(
      "Computing the cluster assignment",
      cluster_preview(
        db_path(),
        threshold(),
        gate(),
        na_policy(),
        dist_fn = dists$get,
        overview = overview(),
        keys = keys()
      )
    )
  })

  # The five figures, from whichever side is current, so the tiles never change
  # shape between a saved definition and an edited one.
  figures <- shiny$reactive({
    if (!saved()) {
      return(live()[c(
        "clusters", "clustered", "unclustered", "excluded", "largest"
      )])
    }
    sizes <- stored()$isolates
    clustered <- sum(sizes)
    list(
      clusters = nrow(stored()),
      clustered = clustered,
      unclustered = max(0L, run()$isolates[[1]] - clustered),
      excluded = run()$excluded[[1]],
      largest = if (length(sizes)) max(sizes) else 0L
    )
  })

  # The clusters as the table shows them. Saved ones lead with their label;
  # unsaved ones are numbered by size for the row to be referred to on screen
  # and nothing more - a "#1" is not a name and cannot be quoted as one.
  rows <- shiny$reactive({
    if (saved()) {
      got <- stored()
      shiny$req(!is.null(got), nrow(got) > 0L)
      return(data.frame(
        Label = got$label,
        Anchor = anchor_or_dash(got$anchor),
        Isolates = got$isolates,
        Share = share_of(got$isolates),
        `First seen` = got$created,
        Members = got$members,
        check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    }
    got <- live()$table
    shiny$req(!is.null(got), nrow(got) > 0L)
    data.frame(
      Cluster = sprintf("#%d", seq_len(nrow(got))),
      Anchor = anchor_or_dash(got$anchor),
      Isolates = got$isolates,
      Share = share_of(got$isolates),
      Members = got$members,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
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
    # A definition belongs to the database it was saved in. Carrying the
    # selection over would leave the picker on a threshold the new database
    # has nothing saved at, and - worse - leave its three controls locked
    # against an edit the user never made.
    chosen(NULL)
    locked(FALSE)
    preselect(TRUE)
  })

  # --- The picker, and the one direction it is allowed to act in -----------
  #
  # The picker drives the three controls. The controls do not drive the
  # picker. They used to: an observer re-selected the picker from the typed
  # distance, the client echoed that selection back as `input$definition`, and
  # the handler below wrote all three controls from the stored row - over
  # whatever was being typed. Every keystroke therefore started a round trip
  # that could overwrite it a debounce later, which is why the panel showed a
  # distance of 20 beside a summary of 200, and a gate of 85 beside a summary
  # of 90. Two things stop it, and both are needed.
  #
  # `shown` holds exactly what was last pushed to the widget. A selection that
  # comes back unchanged is this module's own echo and is ignored, so no
  # programmatic refill can ever write to the controls.
  shown <- shiny$reactiveVal(NULL)

  # Which saved definition the user picked, as a character threshold, or NULL
  # for "New definition ...". Set only by a real pick and by a save or delete
  # - never derived from the controls.
  chosen <- shiny$reactiveVal(NULL)

  # A saved definition is shown, not edited: its three controls are locked
  # until the user says otherwise. An existing definition rarely needs
  # changing, and leaving it typeable is how a stray keystroke in the gate
  # turns into a confirmed redefinition that retires every label at this
  # distance.
  locked <- shiny$reactiveVal(FALSE)

  fill_from <- function(row) {
    shiny$updateNumericInput(session, "cluster_threshold", value = row$threshold[[1]])
    shiny$updateNumericInput(
      session,
      "cluster_gate",
      value = row$min_completeness[[1]]
    )
    shiny$updateSelectInput(session, "cluster_na", selected = row$na_policy[[1]])
  }

  # Shows a saved definition: the picker's three controls take its values and
  # lock, which is what a pick of it means.
  select_definition <- function(thr) {
    row <- definitions()
    row <- row[as.character(row$threshold) == thr, , drop = FALSE]
    if (!nrow(row)) {
      return(invisible(NULL))
    }
    chosen(thr)
    locked(TRUE)
    fill_from(row)
    invisible(NULL)
  }

  # Which definition the panel opens on. A database that has one opens on its
  # default rather than on "New definition ...": the reason to come here is
  # nearly always to see what the database already clusters at, and offering
  # an empty form first asks the user to find that out for themselves.
  #
  # One shot, armed per database (see where the selection is dropped above),
  # so this only ever decides the *first* state - a deliberate pick of "New
  # definition ..." afterwards stands, which it could not if the default were
  # simply what an empty selection resolved to.
  #
  # Waits for ui_mounted() because it ends in fill_from(): these panels are
  # inserted with nav_insert after this module's first flush, and an update
  # addressed to a control the page does not hold yet is dropped in silence.
  preselect <- shiny$reactiveVal(TRUE)
  shiny$observe({
    shiny$req(preselect(), ui_mounted() > 0)
    thr <- default_definition()
    shiny$req(!is.na(thr))
    preselect(FALSE)
    select_definition(as.character(thr))
  })

  shiny$observe({
    runs <- definitions()
    want <- list(
      # The mount generation is part of what was sent, not just of when. An
      # update addressed to an input the page does not hold yet is dropped
      # without a word, and these panels are inserted with nav_insert after
      # this module's first flush - so the fill that carries the saved
      # definitions went nowhere, the picker kept the empty choice list it
      # was built with ("No options found"), and the guard below, seeing the
      # same `want` it had already sent, never tried again. The summary card
      # beside it read the same definitions straight from the database and
      # showed them, which is how the two came to disagree on screen. Any
      # later change - a save, a delete - sent a different `want` and the
      # picker filled in, which is why pressing Update appeared to fix it.
      mounted = ui_mounted(),
      choices = setNames(
        c("__new__", as.character(runs$threshold)),
        c("New definition ...", definition_labels(runs, default_definition()))
      ),
      selected = chosen() %||% "__new__"
    )
    # Refilled only when something about it actually changed: resetting a
    # virtual-select's choices makes the client re-report its value, and a
    # refill on every recomputation is what made the echo constant.
    if (identical(want, shiny$isolate(shown()))) {
      return()
    }
    shown(want)
    updateVirtualSelect(
      "definition",
      session = session,
      choices = want$choices,
      selected = want$selected
    )
  })

  shiny$observeEvent(input$definition, {
    picked <- input$definition
    shiny$req(nzchar(picked))
    if (identical(picked, shiny$isolate(shown())$selected)) {
      return()
    }
    # A pick by hand settles what the panel shows, so the opening selection
    # above has nothing left to decide - including on a database that had no
    # definition to open on when it was mounted.
    preselect(FALSE)
    if (identical(picked, "__new__")) {
      chosen(NULL)
      locked(FALSE)
      shiny$updateNumericInput(
        session,
        "cluster_threshold",
        value = scheme_cluster_distance(scheme())
      )
      shiny$updateNumericInput(
        session,
        "cluster_gate",
        value = CLUSTER_MIN_COMPLETENESS
      )
      shiny$updateSelectInput(session, "cluster_na", selected = CLUSTER_NA_POLICY)
      return()
    }
    select_definition(picked)
  })

  # Unlocks the three controls on the definition that is shown, so a gate or a
  # policy can still be changed - deliberately, and never by accident.
  shiny$observeEvent(input$edit_definition, locked(FALSE))

  # Puts the stored values back and locks again. The pair is what makes
  # unlocking safe to offer: there is always a way back that writes nothing.
  shiny$observeEvent(input$cancel_edit, {
    row <- definitions()
    row <- row[as.character(row$threshold) == (chosen() %||% ""), , drop = FALSE]
    shiny$req(nrow(row))
    locked(TRUE)
    fill_from(row)
  })

  # On ui_mounted() as well, like every other message this panel addresses to
  # a control: a shinyjs toggle sent before nav_insert lands on nothing, and
  # a disabled control that never got its message is indistinguishable from
  # one nobody disabled.
  shiny$observe({
    ui_mounted()
    lock <- locked()
    for (id in c("cluster_threshold", "cluster_gate", "cluster_na")) {
      toggleState(id, condition = !lock)
    }
  })

  # What this distance has named over time. Offered only where there is
  # something to show: before a definition is saved the history is empty by
  # construction, and a link to an empty dialog is a link that lies.
  output$history_link <- shiny$renderUI({
    render_info("output$history_link")
    shiny$req(!is.null(chosen()))
    shiny$actionLink(
      ns("show_history"),
      "Label history",
      icon = shiny$icon("clock-rotate-left"),
      class = "cluster-link cluster-edit"
    )
  })

  output$definition_edit <- shiny$renderUI({
    render_info("output$definition_edit")
    if (!locked()) {
      if (is.null(chosen())) {
        return(NULL)
      }
      return(shiny$actionLink(
        ns("cancel_edit"),
        "Discard changes",
        icon = shiny$icon("rotate-left"),
        class = "cluster-link cluster-edit cluster-edit-last"
      ))
    }
    shiny$actionLink(
      ns("edit_definition"),
      "Change these settings",
      icon = shiny$icon("pen"),
      class = "cluster-link cluster-edit cluster-edit-last"
    )
  })

  # What the button will do, on the button itself: the summary card says the
  # same thing, but it is on the other side of the tab and a destructive save
  # should announce itself where the pointer already is.
  shiny$observe({
    ui_mounted()
    shiny$updateActionButton(
      session,
      "save_clusters",
      label = if (!nrow(run())) {
        "Save definition"
      } else if (!is.null(redefines())) {
        "Redefine"
      } else {
        "Update"
      }
    )
    # Nothing to save until the run has been made: the dialog quotes the
    # cluster count, and a definition should not be named on figures nobody
    # has seen. Always enabled where the panel computes as you type.
    toggleState("save_clusters", condition = !awaiting())
  })

  # The distance this database opens on - the Clusters panel's and the MST's
  # starting threshold. A pin set here wins over the scheme's published
  # figure (see `scheme_cluster_distance()`), so once a definition is saved
  # the default is a definition and not a bare number.
  default_distance <- shiny$reactive(scheme_cluster_distance(scheme()))

  # Which saved definition is the default, as a threshold, or NA when none is.
  # The pin decides it; a database whose pin names no saved definition - the
  # scheme published a figure nobody saved at - falls back to the first saved
  # definition, so the picker is never left with no default marked at all.
  default_definition <- shiny$reactive({
    runs <- definitions()
    if (!nrow(runs)) {
      return(NA_integer_)
    }
    here <- default_distance()
    if (here %in% runs$threshold) here else runs$threshold[[1]]
  })

  # Which definition the database opens on, and the one way to change it.
  # Always exactly one line, whatever the state: this sits directly above the
  # three controls, and a line that comes and goes walks them down the card.
  output$distance_source <- shiny$renderUI({
    render_info("output$distance_source")
    runs <- definitions()

    # Nothing saved, so there is no definition to be the default and the line
    # can only describe the number the panel starts at. This is also what a
    # database whose last definition was just deleted falls back to.
    if (!nrow(runs)) {
      source <- cluster_distance_source(scheme())
      return(shiny$p(
        class = "text-muted small cluster-note",
        if (identical(source, "published")) {
          sprintf(
            paste(
              "No definition is saved yet. The panel and the MST open at %d,",
              "published with the scheme by cgMLST.org."
            ),
            default_distance()
          )
        } else if (identical(source, "local")) {
          # A pin with nothing saved under it. Deleting the last definition
          # clears the pin, so this is reachable only from a database pinned
          # by an earlier release - which still needs the way back.
          shiny$tagList(
            sprintf(
              paste(
                "No definition is saved yet. The panel and the MST open at %d,",
                "set for this database."
              ),
              default_distance()
            ),
            " ",
            shiny$actionLink(
              ns("clear_local_distance"),
              "Clear this default",
              class = "cluster-link"
            )
          )
        } else {
          sprintf(
            paste(
              "No definition is saved yet, and no distance is published for",
              "this scheme, so the panel and the MST open at %d."
            ),
            scheme_cluster_distance(NULL)
          )
        }
      ))
    }

    # A distance being typed is not yet a definition, so it cannot be pinned.
    # The picker already marks which saved one is the default; this says it in
    # words, because the picker is closed while it is being read.
    if (is.null(chosen())) {
      return(shiny$p(
        class = "text-muted small cluster-note",
        sprintf(
          "%s is this database's default definition.",
          cluster_column(default_definition())
        )
      ))
    }

    if (identical(as.integer(chosen()), default_definition())) {
      return(shiny$p(
        class = "text-muted small cluster-note",
        "This is the database's default definition."
      ))
    }

    # Inside the same paragraph as the other three states, not beside them:
    # whichever of the four is showing has to occupy exactly the same box, or
    # the controls below move when the picker changes.
    shiny$p(
      class = "text-muted small cluster-note",
      shiny$actionLink(
        ns("set_local_distance"),
        "Make this the default",
        icon = shiny$icon("thumbtack"),
        class = "cluster-link"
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
      title = "Default definition set",
      text = sprintf(
        "This database and its minimum spanning trees now open on %s.",
        cluster_column(threshold())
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

  # Delete acts on the distance the controls are on; the picker is how another
  # definition is reached. Inert while nothing is stored there.
  shiny$observe({
    ui_mounted()
    toggleState("delete_clusters", condition = nrow(run()) > 0L)
  })

  # Every write from this panel is confirmed, saving included. Saving a new
  # definition is not destructive in the ordinary sense, but it mints serials
  # that are never reused and re-running one can retire a label a report
  # already cites, so no version of it is purely additive - and a dialog that
  # appears only for the worst case is a dialog nobody reads. What differs is
  # what each one says, not whether it is asked.
  pending <- shiny$reactiveVal(NULL)

  ask <- function(what, title, body, label, class = "btn-primary") {
    pending(what)
    shiny$showModal(shiny$modalDialog(
      title = title,
      shiny$div(class = "custom-modal", body),
      footer = shiny$tagList(
        shiny$modalButton("Cancel"),
        shiny$actionButton(ns("confirm_action"), label, class = class)
      ),
      easyClose = TRUE
    ))
  }

  shiny$observeEvent(input$confirm_action, {
    what <- pending()
    shiny$removeModal()
    pending(NULL)
    shiny$req(what)
    if (identical(what, "delete")) remove_definition() else commit()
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
    change <- redefines()
    if (!is.null(change)) {
      return(ask(
        "save",
        "Redefine this definition",
        shiny$tagList(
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
            "different cluster. Cancel to keep comparing: the figures follow",
            "the controls whether or not anything is saved."
          ))
        ),
        "Redefine and save",
        "btn-danger"
      ))
    }
    if (nrow(run())) {
      return(ask(
        "save",
        "Update this definition",
        shiny$tagList(
          shiny$p(sprintf(
            paste(
              "Re-runs the definition stored at %s over the isolates in the",
              "database now. The settings are unchanged, so labels carry over:",
              "a cluster that is the same or has only grown keeps its label."
            ),
            cluster_column(threshold())
          )),
          shiny$p(paste(
            "A cluster that absorbed another, or that an isolate left, is",
            "renamed by the same oldest-label rule and logged in the label",
            "history. Nothing already written is lost."
          ))
        ),
        "Update"
      ))
    }
    ask(
      "save",
      "Save this definition",
      shiny$tagList(
        shiny$p(sprintf(
          paste(
            "Issues a label for each of the %d cluster(s) at \u2264 %d alleles",
            "and adds the variable %s to the plots, Browse Entries and the",
            "reports."
          ),
          live()$clusters,
          threshold(),
          cluster_column(threshold())
        )),
        shiny$p(paste(
          "The labels are permanent. A serial is never handed to a second",
          "cluster, so it stays spent even if this definition is later",
          "redefined or deleted - which is what lets a label in an old report",
          "keep meaning what it meant."
        ))
      ),
      "Save definition"
    )
  })

  shiny$observeEvent(input$delete_clusters, {
    shiny$req(db_path(), nrow(run()))
    ask(
      "delete",
      "Delete this definition",
      shiny$tagList(
        shiny$p(sprintf(
          paste(
            "Removes the definition at \u2264 %d alleles and its %d cluster(s),",
            "and takes the variable %s out of the plots, Browse Entries and",
            "the reports. The isolates themselves are untouched."
          ),
          threshold(),
          nrow(stored()),
          cluster_column(threshold())
        )),
        shiny$p(paste(
          "The labels are retired rather than erased, so one quoted in an",
          "older report still resolves and no serial is ever handed to a",
          "different cluster: a definition saved at this distance later",
          "numbers on from the highest issued here. The deletion is recorded",
          "as one line in the label history."
        ))
      ),
      "Delete definition",
      "btn-danger"
    )
  })

  remove_definition <- function() {
    last <- nrow(definitions()) <= 1L
    gone <- guard_db(
      "Deleting the cluster definition",
      delete_clusters(db_path(), threshold())
    )
    if (db_failed(gone)) {
      return(invisible(NULL))
    }
    # The pin names a definition. With the last one gone it names nothing, so
    # it goes too and the database falls back to whatever the scheme
    # publishes - the state it was in before anything was ever saved.
    if (last) {
      guard_db(
        "Clearing the database's default distance",
        set_local_cluster_distance(db_path(), NULL)
      )
      db_events$bump(db_rev, "schema")
    }
    db_events$bump(db_rev, "clusters")
    # Back to a blank definition: the one that was selected no longer exists,
    # and leaving the picker pointing at it would show a locked panel
    # describing nothing.
    chosen(NULL)
    locked(FALSE)
    show_toast(
      type = "success",
      title = "Definition deleted",
      text = sprintf(
        "%s is gone; %d label(s) retired and kept for older reports.",
        cluster_column(threshold()),
        gone
      )
    )
    invisible(NULL)
  }

  commit <- function() {
    first <- !nrow(definitions())
    ok <- guard_db(
      "Saving the cluster definition",
      save_clusters(
        db_path(),
        threshold(),
        gate(),
        na_policy(),
        dist_fn = dists$get
      )
    )
    if (db_failed(ok)) {
      return(invisible(NULL))
    }
    # The first definition saved in a database is the one it opens on. Until
    # there is one, the default can only be a bare distance; once there is,
    # leaving the panel and the MST to start at a number that names no stored
    # assignment would make the one definition in the database the one thing
    # the app does not show you. Later definitions do not take the pin - that
    # is what "Make this the default" is for.
    if (first) {
      guard_db(
        "Setting the database's default distance",
        set_local_cluster_distance(db_path(), ok$threshold)
      )
      db_events$bump(db_rev, "schema")
    }
    db_events$bump(db_rev, "clusters")
    # What was being edited is now what is stored, so the panel goes back to
    # showing it rather than offering to write it again.
    chosen(as.character(ok$threshold))
    locked(TRUE)
    show_toast(
      type = "success",
      title = "Definition saved",
      text = sprintf(
        "%d cluster(s) at \u2264 %d alleles, now available as the variable %s.",
        ok$clusters,
        ok$threshold,
        cluster_column(ok$threshold)
      )
    )
    invisible(NULL)
  }

  # The history the open dialog is showing, so its Copy and Download buttons
  # send exactly what is on the screen rather than re-reading a database that
  # may have been written to in between.
  history_log <- shiny$reactiveVal(NULL)

  # The dialog's own four columns, as a frame, so the history downloads
  # through the same pair of buttons as every other table in the app rather
  # than as a text file of its own shape.
  history_frame <- function(log) {
    if (is.null(log) || !nrow(log)) {
      return(data.frame(
        When = character(0),
        Event = character(0),
        Subject = character(0),
        Detail = character(0),
        stringsAsFactors = FALSE
      ))
    }
    data.frame(
      When = log$at,
      Event = log$event,
      Subject = log$label,
      Detail = ifelse(is.na(log$detail), "", log$detail),
      stringsAsFactors = FALSE
    )
  }

  # Reference material, not a reading: consulted when a label quoted in an old
  # report has to be traced, which is rare enough that it does not earn a card
  # of its own beside the figures.
  shiny$observeEvent(input$show_history, {
    shiny$req(db_path())
    log <- guard_db_read(
      "Reading the label history",
      cluster_history(db_path(), threshold())
    )
    history_log(log)
    # A plain table, not `key_value_table()`. That builds a DT widget, and a
    # widget handed to `showModal()` as a static tag is never initialised -
    # the dialog opened with an empty body, which is what made a history that
    # had entries look like one that had none. Nothing here needs sorting,
    # filtering or paging; four columns of text are the whole requirement.
    #
    # The wrapper div rather than a class on the dialog, which `modalDialog()`
    # has no formal for and would render as body text. A history grows without
    # bound - every label ever issued, grown, split, merged or retired at this
    # distance - so without `.scroll-modal` the dialog outgrows the window and
    # puts a scrollbar on the whole page.
    shiny$showModal(shiny$div(
      class = "scroll-modal",
      shiny$modalDialog(
        title = sprintf("Label history at \u2264 %d alleles", threshold()),
        shiny$div(
          class = "custom-modal",
          if (!nrow(log)) {
            shiny$p(
              class = "text-muted small mb-0",
              paste(
                "Nothing has been recorded at this distance yet. The first",
                "entry is written when a definition is saved here; after that",
                "every label issued, grown, split, merged or retired adds one,",
                "and so does any change to the definition's settings."
              )
            )
          } else {
            # Its own scroll port, rather than the dialog body's. The body
            # carries a padding, and a sticky header stops at the content
            # box - which left a strip above it, the width of that padding,
            # where rows scrolled past went on showing over the header.
            shiny$div(class = "history-scroll", shiny$tags$table(
              class = "history-table",
              shiny$tags$thead(shiny$tags$tr(
                shiny$tags$th("When"),
                shiny$tags$th("Event"),
                shiny$tags$th("Subject"),
                shiny$tags$th("Detail")
              )),
              shiny$tags$tbody(lapply(seq_len(nrow(log)), function(i) {
                shiny$tags$tr(
                  shiny$tags$td(class = "history-when", log$at[[i]]),
                  shiny$tags$td(shiny$span(
                    class = paste0("history-event is-", log$event[[i]]),
                    log$event[[i]]
                  )),
                  shiny$tags$td(shiny$tags$code(log$label[[i]])),
                  shiny$tags$td(if (is.na(log$detail[[i]])) {
                    shiny$span(class = "text-muted", "\u2014")
                  } else {
                    log$detail[[i]]
                  })
                )
              }))
            ))
          }
        ),
        footer = shiny$tagList(
          # Full height, not btn-sm: they stand beside Close, and the same
          # pair in the same two icons as every table header in the app.
          if (nrow(log)) overview_ui$export_buttons(ns("export_history"), small = FALSE),
          shiny$modalButton("Close")
        ),
        easyClose = TRUE,
        size = "l"
      )
    ))
  })

  overview_ui$table_exports(
    output,
    "export_history",
    function() sprintf("label_history_%s", cluster_column(threshold())),
    function() history_frame(history_log())
  )

  output$cg_clusters <- renderDT({
    render_info("output$cg_clusters")
    # The clusters of the last settings are not the clusters of these ones,
    # and leaving them on screen under a changed distance is the one thing
    # this table must never do.
    if (awaiting()) {
      return(overview_ui$message_table(
        "Press Compute clusters to see what these settings give."
      ))
    }
    if (saved()) {
      shiny$req(!is.null(stored()))
      if (!nrow(stored())) {
        return(overview_ui$message_table("No cluster is stored at this distance."))
      }
    } else if (!nrow(live()$table)) {
      return(overview_ui$message_table(
        "No cluster at these settings: every isolate stands alone."
      ))
    }
    overview_ui$data_table(rows())
  })

  # One card for both halves of the question: what the controls give, and
  # whether that is what is saved. Tiles rather than a paragraph, because every
  # other panel in this tab answers "how many" with tiles.
  output$cluster_summary <- shiny$renderUI({
    render_info("output$cluster_summary")
    this <- run()
    state <- if (saved()) {
      c("Saved", "text-bg-success")
    } else if (nrow(this)) {
      c("Modified", "text-bg-warning")
    } else {
      c("Unsaved", "text-bg-secondary")
    }

    # The variable name belongs on this line, beside the badge that says
    # whether it exists yet: it is the name of the thing the whole card
    # describes. It used to have a sentence of its own under the tiles,
    # which also repeated the badge in words.
    headline <- shiny$p(
      class = "cluster-identity",
      shiny$span(class = paste("badge", state[[2]]), state[[1]]),
      shiny$tags$code(cluster_column(threshold()), class = "cluster-variable"),
      shiny$span(sprintf(
        "\u2264 %d alleles \u00b7 gate %g%% \u00b7 %s",
        threshold(),
        gate(),
        CLUSTER_NA_LABELS[[na_policy()]]
      ))
    )

    # The settings are known, so the line above is true; the figures are not,
    # so there are none. Showing the last run's tiles under a changed
    # distance would be a lie the reader has no way to spot.
    if (awaiting()) {
      return(shiny$tagList(
        headline,
        shiny$p(
          class = "cluster-note text-muted small mb-0",
          sprintf(
            paste(
              "Nothing is computed yet. This database holds more than %s",
              "isolates, so the run is made when you ask for it rather than",
              "on every change of a setting."
            ),
            format(auto_max, big.mark = ",")
          )
        )
      ))
    }

    seen <- figures()
    shiny$tagList(
      headline,
      overview_ui$stat_grid(
        stat_tile("Clusters", fmt(seen$clusters), "object-group"),
        stat_tile("Clustered", fmt(seen$clustered), "vial"),
        # Count and share together: 52 isolates means nothing without knowing
        # it is a quarter of everything clustered, and one cluster swallowing
        # most of the collection is the first sign the distance is too loose.
        stat_tile(
          "Largest",
          if (seen$clustered > 0L) {
            sprintf("%s (%s)", fmt(seen$largest), share_of_total(seen$largest, seen$clustered))
          } else {
            fmt(seen$largest)
          },
          "arrow-up-wide-short"
        ),
        stat_tile("Unclustered", fmt(seen$unclustered), "circle-minus"),
        stat_tile("Below gate", fmt(seen$excluded), "circle-exclamation")
      ),
      if (saved() && isTRUE(cluster_stale(db_path(), threshold(), overview()))) {
        shiny$div(
          class = "alert alert-warning p-2 mb-2 small",
          shiny$icon("triangle-exclamation"),
          paste(
            " The isolates have changed since this was saved. The labels still",
            "describe the run that produced them; save again to bring them up",
            "to date."
          )
        )
      }
      # The warning that a save would retire labels is not repeated here. It
      # is about the Save button, it lives beside the Save button, and said
      # in both cards at once it read as two different problems.
      #
      # Nothing else. Everything a closing sentence here could say - the
      # state, the settings, the variable name, the figures - is already on
      # the line above or in the tiles. The run caption, which says it all in
      # prose, travels with every report, where it is the only description
      # there is; on the card it was the same thing a third time.
    )
  })

  # Absent entirely on a database the panel keeps up with, so the common case
  # carries no control it does not need. Present but inert once the figures
  # on screen are of these settings, rather than disappearing: a button that
  # comes and goes under the pointer is how the wrong one gets pressed.
  output$compute_ui <- shiny$renderUI({
    render_info("output$compute_ui")
    if (auto()) {
      return(NULL)
    }
    shiny$div(
      class = "cluster-compute",
      shiny$actionButton(
        ns("compute_clusters"),
        "Compute clusters",
        class = "btn-outline-primary w-100",
        icon = shiny$icon("play")
      )
    )
  })

  shiny$observe({
    ui_mounted()
    toggleState("compute_clusters", condition = awaiting())
  })

  # Only beside the button, and only when the click is destructive: the summary
  # card carries the ordinary state.
  #
  # Styled as a banner rather than a line of coloured text, and carrying the
  # full sentence that used to be said twice: this is the one warning in the
  # panel that precedes an irreversible write, and it should not be able to
  # be mistaken for a caption on the buttons above it.
  output$definition_state <- shiny$renderUI({
    render_info("output$definition_state")
    shiny$req(redefines())
    shiny$div(
      class = "alert alert-warning p-2 small cluster-warning",
      shiny$icon("triangle-exclamation"),
      sprintf(
        paste(
          " Saving changes %s, which retires the %d label(s) stored at this",
          "distance. Nothing is written until you do."
        ),
        redefines(),
        nrow(stored())
      )
    )
  })

  # Inert while a run is still only a request: `rows()` has nothing to give
  # and the download would come back empty rather than say why. Both halves
  # of the pair, or the workbook would offer what the text file refuses.
  shiny$observe({
    ui_mounted()
    for (id in c("export_clusters", overview_ui$xlsx_id("export_clusters"))) {
      toggleState(id, condition = !awaiting())
    }
  })

  overview_ui$table_exports(
    output,
    "export_clusters",
    function() sprintf("cgmlst_clusters_t%d", threshold()),
    rows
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
  ui_mounted = shiny$reactive(0L),
  # Advances to bring the Clusters tab to the front (main.R selects cgMLST
  # Overview itself, from the prompt a database with no definition shows).
  show_clusters = shiny$reactive(0L)
) {
  shiny$moduleServer(id, function(input, output, session) {
    shiny$observeEvent(
      show_clusters(),
      nav_select("tabs", selected = "Clusters"),
      ignoreInit = TRUE
    )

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

    # The help button, on the tabs that have a page. The card-header hints
    # say in a sentence what a card is; this is where the rest of it went,
    # because a tooltip is the wrong place to read six sentences from.
    output$help_fab <- shiny$renderUI({
      shiny$req(identical(input$tabs, "Clusters"))
      help$ui(session$ns("help"))
    })
    help$server("help", topic = "cgmlst_clusters")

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
