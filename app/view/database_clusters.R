# app/view/database_clusters.R

#' "cgMLST Clusters" interface of the Database menu: the cluster definitions
#' stored in the database, the clusters each gives and what became of their
#' labels.

box::use(
  DT[renderDT],
  bslib[as_fill_carrier],
  rlang[`%||%`],
  shiny,
  shinyjs[toggleState],
  shinyWidgets[show_toast, updateVirtualSelect, virtualSelectInput],
  stats[setNames],
  utils[head],
)

box::use(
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
      load_db_scheme_overview,
      scheme_cluster_distance,
      set_local_cluster_distance
    ],
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / db_import[ready_profile_hashes],
  app / logic / dist_cache[new_dist_cache],
  app / logic / functions[render_info, stat_tile],
  app / logic / overview_ui,
  app / view / help,
)

# DataTables shown with a loading overlay until their first draw.
TABLE_IDS <- c("cg_clusters", "cg_history")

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

# What the redefine dialog says: which settings change, and what the clusters
# computed with them do to the saved labels.
redefine_text <- function(change, effect, clusters, stale) {
  kept <- length(effect$kept)
  gone <- length(effect$retired)
  named <- paste(head(effect$retired, 8L), collapse = ", ")
  shiny$tagList(
    shiny$p(sprintf(
      "Changes %s. Compared with the %d cluster(s) saved now:",
      change,
      kept + gone
    )),
    if (!gone && !effect$new) {
      shiny$p("Nothing changes. Every cluster has the same isolates and keeps its label.")
    } else {
      shiny$tags$ul(
        shiny$tags$li(sprintf(
          "%d of the %d computed cluster(s) have the same isolates and keep their label.",
          kept,
          clusters
        )),
        if (effect$new) {
          shiny$tags$li(sprintf("%d cluster(s) get a new label.", effect$new))
        },
        if (gone) {
          shiny$tags$li(sprintf(
            paste(
              "%d label(s) are retired, because no cluster has exactly",
              "their isolates any more: %s%s. They stay in the label history and are never",
              "used again."
            ),
            gone,
            named,
            if (gone > 8L) sprintf(" and %d more", gone - 8L) else ""
          ))
        }
      )
    },
    if (stale) {
      shiny$p(paste(
        "Isolates were also added, removed or changed since this definition",
        "was saved, so not all of this comes from the settings."
      ))
    }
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
    help$ui(ns("help")),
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
          hint = "The clusters this definition gives over the isolates in the database now."
        )
      )),
      as_fill_carrier(shiny$div(
        class = "cluster-aside",
        overview_ui$fill_card(
          "Cluster Definition",
          shiny$div(
            class = "cluster-settings",
            # Nothing selected, and nothing the widget may select by itself:
            # it reports whatever it starts on once the page binds it, which
            # arrives after the server has already chosen the default
            # definition, and is indistinguishable there from the user
            # picking "New definition ...". An empty report is not a pick.
            virtualSelectInput(
              ns("definition"),
              label = "Definition",
              choices = c("New definition ..." = "__new__"),
              selected = NULL,
              autoSelectFirstOption = FALSE,
              placeholder = "New definition ...",
              hideClearButton = TRUE,
              # Opens as a popup over the window, like every other picker in
              # the app, rather than a dropdown spanning the page.
              dropboxWrapper = "body",
              showDropboxAsPopup = TRUE,
              popupDropboxBreakpoint = "10000px",
              width = "100%"
            ),
            shiny$div(
              class = "cluster-links",
              shiny$uiOutput(ns("distance_source")),
              shiny$uiOutput(ns("definition_edit"))
            ),
            shiny$div(
              class = "cluster-pair",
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
                "Completeness gate (%)",
                value = CLUSTER_MIN_COMPLETENESS,
                min = 0,
                max = 100,
                step = 1
              )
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
            shiny$div(
              class = "cluster-actions",
              shiny$actionButton(
                ns("save_clusters"),
                "Save definition",
                class = "btn-primary btn-sm",
                icon = shiny$icon("object-group")
              ),
              # Inert rather than absent while nothing is stored here: a
              # button that comes and goes as the distance is typed moves the
              # Save button out from under the pointer.
              shiny$actionButton(
                ns("delete_clusters"),
                "Delete",
                class = "btn-outline-danger btn-sm",
                icon = shiny$icon("trash-can")
              )
            )
          ),
          # Sized to its controls, so the rest of the column is the history's.
          grow = FALSE,
          # One sentence, because this is a tooltip: the rest is in the help
          # page behind the floating "?" button, and at length in
          # docs/cgmlst-clusters.md.
          hint = paste(
            "The three settings that decide what counts as a cluster, over",
            "every typed isolate in the database."
          )
        ),
        overview_ui$table_card(
          ns,
          "cg_history",
          "Label History",
          "export_history",
          "Loading label history ...",
          hint = paste(
            "Every label issued, changed or retired at this allelic distance,",
            "newest first."
          )
        )
      ))
    )
  )
}

# Stored cluster assignments: the one place in the app that writes them.
#
# It lives here rather than beside the MST's threshold slider because this is
# a database write. The MST keeps its own live, per-drawing clustering; the two
# are deliberately named apart.
#
# A definition is identified by its allelic distance; the gate and the
# missing-value policy are properties of it, not further axes to multiply it
# by. That is how every established nomenclature is built - EnteroBase's
# HC5/HC10/HC50, a SNP address's levels, a cgMLST.org complex-type distance -
# and it is what lets one definition be one variable, `cluster_t10`. Holding
# one distance at two gates at once would give an isolate two different names
# at the same level, which is the one thing a nomenclature may not do.
#
# The allelic distance decides what the panel shows. At one that has a saved
# definition it shows that definition, exactly as if it had been picked: the
# picker names it and its gate and missing-value policy are locked until the
# user asks to change them. At any other it is a new definition. So a distance
# is never defined twice, and the distance itself always stays editable.
#
# The state is held here, not read back from the controls. They report what
# this module wrote to them as if it had been typed, and taking those reports
# for the truth once made the panel overwrite what was being typed.
clusters_server <- function(
  input,
  output,
  session,
  db_path,
  db_rev,
  overview,
  ui_mounted = shiny$reactive(0L),
  # The session's distance matrix cache, shared with the Tree and MST tabs. It
  # is what lets the figures follow the controls: under a pairwise policy a
  # changed distance reuses the matrix outright and a changed gate slices it,
  # so only a changed policy pays for a recomputation.
  dists = new_dist_cache(db_rev),
  keys = profile_keys(db_path, db_rev),
  # A formal so a test can put the cut within reach of a mock database
  # instead of building a thousand isolates to cross it.
  auto_max = CLUSTER_AUTO_MAX
) {
  ns <- session$ns

  # What the three controls say, once they are all valid.
  controls <- shiny$reactive({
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
  })
  # 500ms because two of them are number inputs, whose steppers the input
  # shield deliberately does not block (app/js/busy-shield.js): holding an
  # arrow down must not queue a clustering run per frame.
  typed <- shiny$debounce(controls, 500)

  # The distance shown.
  at <- shiny$reactiveVal(NULL)
  # Gate and policy of the saved definition being changed, NULL while it is
  # only shown.
  editing <- shiny$reactiveVal(NULL)
  # Gate and policy of the new definition. Kept while the distance passes over
  # a saved one, so that stepping from 17 over 18 to 19 does not lose them.
  # NULL when there is none yet: it then starts from what the controls hold.
  draft <- shiny$reactiveVal(NULL)

  threshold <- shiny$reactive(shiny$req(at()))

  settings <- shiny$reactive({
    row <- run()
    own <- if (!nrow(row)) {
      shiny$req(draft())
    } else {
      editing() %||% stored_settings(row)
    }
    list(threshold = threshold(), gate = own$gate, policy = own$policy)
  })
  gate <- shiny$reactive(settings()$gate)
  na_policy <- shiny$reactive(settings()$policy)

  stored_settings <- function(row) {
    list(gate = row$min_completeness[[1]], policy = row$na_policy[[1]])
  }

  # The gate needs per-isolate completeness, which is the heaviest read this
  # interface does and which `overview()` has already done.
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
  definition_at <- function(thr) {
    runs <- definitions()
    runs[runs$threshold == thr, , drop = FALSE]
  }
  run <- shiny$reactive(definition_at(threshold()))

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
        "clusters", "clustered", "unclustered", "excluded", "largest",
        "min_shared", "loci"
      )])
    }
    sizes <- stored()$isolates
    clustered <- sum(sizes)
    list(
      clusters = nrow(stored()),
      clustered = clustered,
      unclustered = max(0L, run()$isolates[[1]] - clustered),
      excluded = run()$excluded[[1]],
      largest = if (length(sizes)) max(sizes) else 0L,
      min_shared = run()$min_shared[[1]],
      loci = run()$loci[[1]]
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
  # "clusters" so setting a local distance below is picked up at once.
  scheme <- shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "schema", "clusters")
    guard_db_read(
      "Reading the scheme's cluster distance",
      load_db_scheme_overview(db_path())
    )
  })

  # The first distance from the scheme's own upwards that has no definition:
  # where a new one starts.
  free_distance <- function() {
    thr <- as.integer(default_distance())
    while (thr %in% definitions()$threshold) {
      thr <- thr + 1L
    }
    thr
  }

  fill_settings <- function(own) {
    shiny$updateNumericInput(session, "cluster_gate", value = own$gate)
    shiny$updateSelectInput(session, "cluster_na", selected = own$policy)
  }

  # Goes to a distance by the panel's own doing. The state changes at once; the
  # controls follow.
  go_to <- function(thr) {
    row <- definition_at(thr)
    fresh <- list(gate = CLUSTER_MIN_COMPLETENESS, policy = CLUSTER_NA_POLICY)
    at(as.integer(thr))
    editing(NULL)
    draft(if (!nrow(row)) fresh)
    shiny$updateNumericInput(session, "cluster_threshold", value = thr)
    fill_settings(if (nrow(row)) stored_settings(row) else fresh)
  }

  # A database opens on its default definition: the reason to come here is
  # nearly always to see what it already clusters at. Without one it opens on
  # the scheme's own distance, never on the last database's.
  #
  # Also on ui_mounted(): these panels are put in the page with nav_insert when
  # a database opens, and an update sent to an input the page does not hold yet
  # is dropped.
  opening <- shiny$reactiveVal(TRUE)
  shiny$observeEvent(list(db_path(), ui_mounted()), {
    thr <- default_definition()
    opening(TRUE)
    go_to(if (is.na(thr)) default_distance() else thr)
  }, priority = 20)

  # A control put in the page reports the number it was built with before it
  # has taken the one sent to it. Until it shows another, that number is
  # nobody's choice.
  built_with <- scheme_cluster_distance(NULL)
  shiny$observeEvent(input$cluster_threshold, {
    if (!isTRUE(input$cluster_threshold == built_with)) {
      opening(FALSE)
    }
  }, priority = 15)

  # Before anything is drawn (`priority`), so that no output sees a distance
  # with the gate and policy of another.
  shiny$observeEvent(typed(), {
    now <- typed()
    if (opening() && now$threshold == built_with && !identical(at(), now$threshold)) {
      return()
    }
    from_saved <- FALSE
    if (!identical(at(), now$threshold)) {
      from_saved <- !is.null(at()) && nrow(definition_at(at())) > 0L
      at(now$threshold)
      editing(NULL)
    }
    own <- now[c("gate", "policy")]
    row <- definition_at(now$threshold)
    if (nrow(row)) {
      if (!is.null(editing())) {
        editing(own)
      } else if (!isTRUE(all.equal(own, stored_settings(row)))) {
        fill_settings(stored_settings(row))
      }
    } else if (from_saved && !is.null(draft())) {
      fill_settings(draft())
    } else {
      draft(own)
    }
  }, priority = 10)

  # --- The picker ----------------------------------------------------------
  #
  # It follows the distance, and the client reports every selection sent to it
  # as if the user had made it. `shown` is what was last sent: a report of that
  # is an echo. `late` is a selection that was replaced before its echo came
  # back, whose echo must not count as a pick either.
  shown <- shiny$reactiveVal(NULL)
  late <- shiny$reactiveVal(NULL)

  shiny$observe({
    shiny$req(ui_mounted() > 0)
    runs <- definitions()
    want <- list(
      # The mount generation is part of what was sent: a picker put in the page
      # again has to be filled again.
      mounted = ui_mounted(),
      choices = setNames(
        c("__new__", as.character(runs$threshold)),
        c("New definition ...", definition_labels(runs, default_definition()))
      ),
      selected = if (nrow(run())) as.character(threshold()) else "__new__"
    )
    was <- shiny$isolate(shown())
    if (identical(want, was)) {
      return()
    }
    late(if (!identical(shiny$isolate(input$definition), was$selected)) was$selected)
    shown(want)
    # The choices only when they changed: sent again they make it flash.
    updateVirtualSelect(
      "definition",
      session = session,
      choices = if (!identical(want[1:2], was[1:2])) want$choices,
      selected = want$selected
    )
  })

  shiny$observeEvent(input$definition, {
    picked <- input$definition
    shiny$req(nzchar(picked))
    echo <- picked %in% c(shown()$selected, late())
    late(NULL)
    if (echo) {
      return()
    }
    # The widget already shows the pick, so it counts as sent.
    sent <- shown()
    if (!is.null(sent)) {
      sent$selected <- picked
      shown(sent)
    }
    go_to(if (identical(picked, "__new__")) free_distance() else as.integer(picked))
  })

  # Unlocks the gate and the policy of the definition shown, so they can still
  # be changed - deliberately, and never by accident.
  shiny$observeEvent(input$edit_definition, {
    shiny$req(nrow(run()) > 0L)
    editing(stored_settings(run()))
  })

  # The way back, which writes nothing.
  shiny$observeEvent(input$cancel_edit, {
    shiny$req(nrow(run()) > 0L)
    editing(NULL)
    fill_settings(stored_settings(run()))
  })

  locked <- shiny$reactive(nrow(run()) > 0L && is.null(editing()))

  # On ui_mounted() as well, like every other message this panel addresses to
  # a control: a shinyjs toggle sent before nav_insert lands on nothing.
  shiny$observe({
    ui_mounted()
    for (id in c("cluster_gate", "cluster_na")) {
      toggleState(id, condition = !locked())
    }
  })

  output$definition_edit <- shiny$renderUI({
    render_info("output$definition_edit")
    if (!nrow(run())) {
      return(NULL)
    }
    if (!locked()) {
      return(shiny$actionLink(
        ns("cancel_edit"),
        "Discard changes",
        icon = shiny$icon("rotate-left"),
        class = "cluster-link"
      ))
    }
    shiny$actionLink(
      ns("edit_definition"),
      "Change settings",
      icon = shiny$icon("pen"),
      class = "cluster-link"
    )
  })

  # Whether the isolates changed under the saved definition on show.
  stale <- shiny$reactive({
    saved() && isTRUE(cluster_stale(db_path(), threshold(), overview(), keys()))
  })

  # What the button will do, on the button itself: the summary card says the
  # same thing, but it is on the other side of the page and a destructive save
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
    #
    # Nor while the settings are the saved ones: running them again would
    # change nothing - unless the isolates did, which is what Update is for.
    toggleState(
      "save_clusters",
      condition = !awaiting() && (!saved() || stale())
    )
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
  # Always one line once a definition exists, whatever the state: this sits
  # directly above the controls, and a line that comes and goes walks them down
  # the card.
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
    if (!nrow(run())) {
      return(shiny$span(
        class = "cluster-link text-muted",
        sprintf("Default: %s", cluster_column(default_definition()))
      ))
    }
    if (identical(threshold(), default_definition())) {
      return(shiny$span(class = "cluster-link text-muted", "Current default"))
    }
    shiny$actionLink(
      ns("set_local_distance"),
      "Make Default",
      icon = shiny$icon("thumbtack"),
      class = "cluster-link"
    )
  })

  # Rendered before the tab is opened, so the card does not settle in view.
  for (id in c("distance_source", "definition_edit")) {
    shiny$outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  shiny$observeEvent(input$set_local_distance, {
    thr <- threshold()
    shiny$req(db_path(), thr >= 1L, nrow(run()) > 0L)
    ok <- guard_db(
      "Setting the database's cluster distance",
      set_local_cluster_distance(db_path(), thr)
    )
    if (db_failed(ok)) {
      return()
    }
    db_events$bump(db_rev, "clusters")
    show_toast(
      type = "success",
      title = "Default definition set",
      text = sprintf(
        "This database and its minimum spanning trees now open on %s.",
        cluster_column(thr)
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
      db_events$bump(db_rev, "clusters")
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

  # False while a control was changed and the panel has not followed yet: a
  # dialog opened then would ask about one distance and act on the next.
  settled <- function() identical(controls(), typed())

  shiny$observeEvent(input$confirm_action, {
    what <- pending()
    shiny$removeModal()
    pending(NULL)
    shiny$req(what)
    if (identical(what, "delete")) remove_definition() else commit()
  })

  shiny$observeEvent(input$save_clusters, {
    shiny$req(db_path(), settled())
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
      effect <- live()$changes
      return(ask(
        "save",
        "Redefine this definition",
        redefine_text(
          change,
          effect,
          live()$clusters,
          # Then not all of the difference comes from the settings.
          isTRUE(cluster_stale(db_path(), threshold(), overview(), keys()))
        ),
        "Redefine and save",
        if (length(effect$retired)) "btn-danger" else "btn-primary"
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
    shiny$req(db_path(), nrow(run()) > 0L, settled())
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
    left <- settings()[c("gate", "policy")]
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
    }
    db_events$bump(db_rev, "clusters")
    # The distance has no definition now, so it is a new one with the settings
    # still in the controls.
    draft(left)
    editing(NULL)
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
        dist_fn = dists$get,
        # What the panel has read already. NULL without hashes, so that the save
        # makes the ones that are missing.
        overview = overview(),
        keys = if (length(keys())) keys()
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
    # is what "Make Default" is for.
    if (first) {
      guard_db(
        "Setting the database's default distance",
        set_local_cluster_distance(db_path(), ok$threshold)
      )
    }
    db_events$bump(db_rev, "clusters")
    # What was being edited is now what is stored, so the panel goes back to
    # showing it rather than offering to write it again.
    editing(NULL)
    draft(NULL)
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

  # What the labels at this distance went through, newest first. Held in a
  # reactiveVal, which ignores a value it already has, so the table is redrawn
  # when the distance or the history changes and not with every other setting.
  history <- shiny$reactiveVal(NULL)
  shiny$observe({
    shiny$req(db_path())
    db_events$depend(db_rev, "clusters")
    log <- guard_db_read(
      "Reading the label history",
      cluster_history(db_path(), threshold())
    )
    history(data.frame(
      When = as.character(log$at),
      Event = as.character(log$event),
      Subject = as.character(log$label),
      Detail = ifelse(is.na(log$detail), "", as.character(log$detail)),
      stringsAsFactors = FALSE
    ))
  })

  output$cg_history <- renderDT({
    render_info("output$cg_history")
    # Another database puts the loading overlay back, so it needs a draw even
    # when its history is the same.
    db_path()
    rows <- shiny$req(history())
    if (!nrow(rows)) {
      return(overview_ui$message_table("No label has been issued at this distance yet."))
    }
    # To the minute on screen; the export has the seconds.
    rows$When <- sub("(:[0-9]{2}):[0-9]{2}$", "\\1", rows$When)
    overview_ui$data_table(rows, filter = "none")
  },
  # Rows sent along with both tables of this panel: fetched by a second request
  # they left the card on an empty table after every change of definition.
  server = FALSE)

  shiny$observe({
    ui_mounted()
    for (id in c("export_history", overview_ui$xlsx_id("export_history"))) {
      toggleState(id, condition = NROW(history()) > 0L)
    }
  })

  overview_ui$table_exports(
    output,
    "export_history",
    function() sprintf("label_history_%s", cluster_column(threshold())),
    function() history()
  )

  output$cg_clusters <- renderDT({
    render_info("output$cg_clusters")
    # The clusters of the last settings are not the clusters of these ones,
    # and leaving them on screen under a changed distance is the one thing
    # this table must never do.
    if (awaiting()) {
      return(overview_ui$message_table(
        "No clusters computed yet"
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
  }, server = FALSE)

  # One card for both halves of the question: what the controls give, and
  # whether that is what is saved. Tiles rather than a paragraph, because every
  # other overview of the database answers "how many" with tiles.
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
    headline <- function(note = NULL) {
      shiny$p(
        class = "cluster-identity",
        shiny$span(class = paste("badge", state[[2]]), state[[1]]),
        shiny$tags$code(cluster_column(threshold()), class = "cluster-variable"),
        shiny$span(sprintf(
          "\u2264 %d alleles \u00b7 gate %g%% \u00b7 %s",
          threshold(),
          gate(),
          CLUSTER_NA_LABELS[[na_policy()]]
        )),
        # How much of the scheme the distances rest on, next to the policy
        # that decides it. Under "omit" the loci compared are those called in
        # *every* isolate, which the gate does not bound and which shrinks as
        # the collection grows: on 253 P. aeruginosa genomes it is 2,398 of
        # 3,867, enough to turn two clusters into one of 252. The figure is
        # the only thing on the card that says so, so it is shown whenever it
        # is known rather than only past some threshold nobody agreed.
        compared(),
        note
      )
    }

    # The settings are known before the figures are. The tiles stay, without a
    # value: the last run's would be wrong here, and a card that empties and
    # fills again moves the table below it.
    waiting <- awaiting()
    seen <- if (!waiting) figures()
    figure <- function(x) if (waiting) "\u2013" else fmt(x)

    # Nothing at all while the figures are pending, and nothing for a run
    # saved before the number was recorded: a blank is honest, a zero is not.
    compared <- function() {
      known <- function(x) length(x) == 1L && !is.na(x)
      if (waiting || !known(seen$min_shared) || !known(seen$loci)) {
        return(NULL)
      }
      shiny$span(
        class = "text-muted",
        sprintf(
          " \u00b7 %s of %s loci compared",
          fmt(seen$min_shared),
          fmt(seen$loci)
        )
      )
    }

    shiny$tagList(
      headline(if (waiting) {
        shiny$span(class = "text-muted", "No clusters computed yet")
      } else if (stale()) {
        # On this line, like every other state, so that it takes no height.
        shiny$span(
          class = "cluster-stale",
          title = paste(
            "The labels still describe the run that produced them.",
            "Update the definition to bring them up to date."
          ),
          shiny$icon("triangle-exclamation"),
          "Isolates changed since this was saved"
        )
      }),
      overview_ui$stat_grid(
        stat_tile("Clusters", figure(seen$clusters), "object-group"),
        stat_tile("Clustered", figure(seen$clustered), "vial"),
        # Count and share together: 52 isolates means nothing without knowing
        # it is a quarter of everything clustered, and one cluster swallowing
        # most of the collection is the first sign the distance is too loose.
        stat_tile(
          "Largest",
          if (!waiting && seen$clustered > 0L) {
            sprintf("%s (%s)", fmt(seen$largest), share_of_total(seen$largest, seen$clustered))
          } else {
            figure(seen$largest)
          },
          "arrow-up-wide-short"
        ),
        stat_tile("Unclustered", figure(seen$unclustered), "circle-minus"),
        stat_tile("Below gate", figure(seen$excluded), "circle-exclamation")
      )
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
  #
  # Held in a reactiveVal so the button is drawn once per database: redrawn
  # with every setting, it flashed between its two states.
  asks <- shiny$reactiveVal(FALSE)
  shiny$observe(asks(!auto()))

  output$compute_ui <- shiny$renderUI({
    render_info("output$compute_ui")
    if (!asks()) {
      return(NULL)
    }
    # Drawn in the right state: the toggle below may have been sent before
    # there was a button to receive it. Without settings yet there is nothing
    # to compute, and the toggle follows once there are.
    # expected: `req()` stops while the settings are not in yet
    needed <- tryCatch(shiny$isolate(awaiting()), error = function(e) FALSE)
    shiny$div(
      class = "cluster-compute",
      shiny$actionButton(
        ns("compute_clusters"),
        "Compute clusters",
        class = "btn-outline-primary btn-sm w-100",
        icon = shiny$icon("play"),
        disabled = !needed
      )
    )
  })

  shiny$observe({
    ui_mounted()
    toggleState("compute_clusters", condition = awaiting())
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

#' The profile hashes the anchors are read from, one per isolate.
#'
#' They take seconds on a thousand isolates and change only when the isolates
#' do, never with a setting, so they are held rather than read again by each
#' recomputation, save and staleness check.
#'
#' @param db_path Reactive path to the database.
#' @param db_rev A bus from `db_events::new_bus()`.
#' @return Reactive with a named character vector, empty when the database
#'   cannot answer without being hashed first.
#' @export
profile_keys <- function(db_path, db_rev) {
  shiny$reactive({
    shiny$req(db_path())
    db_events$depend(db_rev, "isolates", "schema", "staged")
    got <- guard_db_read(
      "Reading the isolate profile hashes",
      ready_profile_hashes(db_path())
    )
    if (is.null(got)) character(0) else got
  })
}

#' @param overview Reactive with the database's `load_cgmlst_overview()`,
#'   loaded once in database.R for this module and cgMLST Typing.
#' @param keys Reactive with the profile hashes, as [profile_keys()].
#' @param dist_cache The session's matrix cache (app/logic/dist_cache.R).
#' @param ui_mounted Advances when this interface is (re-)inserted into the
#'   page: the module seeds controls from the database, and a message to an
#'   input the page does not hold yet is dropped.
#' @export
server <- function(
  id,
  db_path = shiny$reactive(NULL),
  session_reset = shiny$reactive(0L),
  db_rev = db_events$new_bus(),
  overview,
  ui_mounted = shiny$reactive(0L),
  keys = profile_keys(db_path, db_rev),
  dist_cache = new_dist_cache(db_rev)
) {
  shiny$moduleServer(id, function(input, output, session) {
    # Put the loading overlays back while a newly opened database's tables draw.
    shiny$observeEvent(
      db_path(),
      overview_ui$reset_table_overlays(session$ns, TABLE_IDS)
    )

    help$server("help", topic = "cgmlst_clusters")

    clusters_server(
      input,
      output,
      session,
      db_path,
      db_rev,
      overview,
      ui_mounted,
      dists = dist_cache,
      keys = keys
    )
  })
}
