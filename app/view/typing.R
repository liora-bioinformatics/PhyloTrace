# app/view/typing.R

box::use(
  shiny[
    NS,
    moduleServer,
    reactive,
    reactiveVal,
    reactiveValues,
    observe,
    observeEvent,
    outputOptions,
    req,
    invalidateLater,
    renderUI,
    uiOutput,
    renderText,
    isolate,
    textOutput,
    verbatimTextOutput,
    div,
    p,
    span,
    tags,
    tagList,
    icon,
    actionButton,
    actionLink,
    numericInput,
    checkboxInput,
    showNotification,
    showModal,
    removeModal,
    modalDialog,
    modalButton,
    HTML
  ],
  rlang[`%||%`],
  stats[na.omit, setNames],
  bslib[
    page_sidebar,
    sidebar,
    accordion,
    accordion_panel,
    accordion_panel_close,
    accordion_panel_open,
    as_fill_item,
  ],
  shinyWidgets[progressBar, updateProgressBar],
  shinyjs[
    runjs,
    useShinyjs,
    disabled,
    toggleState,
    disable,
    enable,
    addClass,
    removeClass
  ],
  DT[
    DTOutput,
    renderDT,
    datatable,
    dataTableProxy,
    replaceData,
    selectRows,
    JS
  ],
  htmltools[htmlEscape],
)
box::use(
  app / logic / cluster_watch[watch_clusters, watch_modal, watch_summary],
  app / logic / db_connect[LIVE_BUSY_TIMEOUT_MS],
  app / logic / db_events,
  app / logic / db_guard[guard_db_read],
  app / logic / db_staging[staged_isolate_names],
  app / logic / app_meta[APP_VERSION],
  app /
    logic /
    database_functions[load_db_scheme_overview, sync_metadata_table],
  app / logic / functions[render_info],
  app / logic / logging[typing_log_file, log_event, or_log],
  app / logic / provenance[overview_value, scheme_provenance, store_provenance],
  app / logic / ui_hold[hold_on_click, release_ui],
  app /
    logic /
    mlst_scheme[
      describe_resolution,
      materialize_mlst_scheme,
      mlst_scheme_info,
    ],
  app /
    logic /
    pymlst[
      CG_COVERAGE_DEFAULT,
      CG_IDENTITY_DEFAULT,
      CLA_COVERAGE_DEFAULT,
      CLA_IDENTITY_DEFAULT,
      cg_completeness,
      cg_outcome,
      clamlst_alembic,
      conda_env,
      db_species,
      existing_strains,
      new_log_reader,
      parse_tool_meta,
      parse_typing_log,
      read_new_lines,
      scheme_size,
      start_typing,
      store_clamlst_results,
      strains_with_calls,
    ],
  app /
    logic /
    amr[
      db_amr_organism,
      last_amr_versions,
      parse_amr_meta,
      store_amr_results,
    ],
  app /
    logic /
    genome_hash[
      classify_with_digest,
      genome_check_alive,
      genome_hash_map,
      genome_hash_row,
      read_genome_check,
      start_genome_check,
      stop_genome_check,
      store_genome_hash,
    ],
  app / view / file_dialog,
)

# Accepted assembly extensions, mirroring the glob in loop-pymlst.sh.
genome_pattern <- "\\.(fasta|fa|fna)$"

# Only drive the progress bar during the pre-run genome check when the selection
# is large enough that the pass takes visible time; below this the bar just
# stays at 0% while the status line reads "Checking genomes ...".
check_progress_min <- 10L

# How often the pre-run check polls its background hashing process, in ms.
# Between polls R is idle, so the rest of the app stays usable during the check.
check_poll_ms <- 300L

# Above this many skipped-for-a-taken-name files, pause the run for an explicit
# look before committing rather than auto-proceeding past a wall of toast text.
# A large batch of these usually means the wrong folder was picked or a whole
# selection was already typed, which is worth a confirmation click; below the
# threshold the inline warning is legible enough on its own.
name_conflict_gate_min <- 5L

# The Process Log panel shows this many of the run log's last lines. The whole
# log of a long run is megabytes, and re-sending it to the browser on every
# change kept the session busy (PB-68); the full log stays on disk.
log_tail_lines <- 1000L

# The genome tables page only past this many rows (PB-68). A short list
# scrolls as one, as it always has; a long one would redraw thousands of rows in
# the browser on every live update, so it gets one page at a time instead.
table_page_min <- 500L
table_page_len <- 100L

# DT options that page a table of `n` rows, or not. The page controls sit in
# .pt-table-pager, pinned under the rows (see main.scss).
paging_options <- function(n) {
  if (n > table_page_min) {
    list(
      dom = "t<'pt-table-pager'ip>",
      paging = TRUE,
      pageLength = table_page_len
    )
  } else {
    list(dom = "t", paging = FALSE)
  }
}

# A table of the page's accordion, built as soon as its render arrives, even
# while its tab or accordion panel is hidden. By default DT holds such a render
# back until the table is shown, so the pane opened on the outdated table and
# then on an empty one while the rows were fetched (PB-97).
pane_datatable <- function(...) {
  datatable(..., lazyRender = FALSE)
}

# UI hold key (app/logic/ui_hold.R) the start click holds under until its
# handler returns. The genome check after it holds nothing: it hashes in a
# background process, and the app stays usable while it runs.
start_hold_key <- "typing-start"

# Two independent questions decide what a run does with a selected file, and
# they are answered at different points because they cost different amounts:
#
#   name axis    - is the isolate name already in the database? Decides whether
#                  a file can be typed at all: `wgMLST add` keys on the strain
#                  name and rejects a taken one whatever the file holds. Known
#                  from the file name alone, so it is settled the moment a
#                  selection is made - no hashing, nothing to wait for.
#   content axis - does some other isolate already hold this exact assembly?
#                  Advisory only, never blocks, and needs the assembly digest.
#
# Because the name axis alone decides typeability, only the files it clears are
# ever hashed: hashing a file that cannot be typed would buy nothing the run
# acts on. The two report statuses below follow from that split.
typeable_status <- "new"
skipped_status <- "name_taken"

# Why a file was left out, in the user's terms rather than classifier
# vocabulary. One reason only: the name axis is the sole thing that skips a
# file, and it is not hashed, so nothing finer is known about it.
name_taken_reason <- "Isolate name already exists. Rename the file to add it as a new isolate."

# Rows of the pre-run check worth reporting, rendered for display: the outcome
# spelled out per file, plus the reason. Skipped files (name axis) and typed
# files that duplicate stored content (content axis) share one table, so the
# panel is the single place either kind of "duplicate" is explained.
build_dup_report_df <- function(rep) {
  skipped <- rep$status == skipped_status
  outcome <- ifelse(skipped, "Skipped", "Will be typed")
  detail <- ifelse(
    skipped,
    name_taken_reason,
    sprintf(
      "Typed as a new isolate. Identical assembly already stored as \"%s\".",
      htmlEscape(rep$other)
    )
  )
  # Column names match dup_report_columns so the DT `container` header lines up
  # with the data positionally and by name.
  data.frame(
    File = htmlEscape(rep$strain),
    Outcome = vapply(outcome, status_badge, character(1)),
    Why = detail,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Small standalone DT for the duplicate report (and the confirmation modal).
# Built with datatable() directly rather than renderDT so it drops into a modal
# or a static panel without output-id wiring of its own; paging/search only kick
# in once the list is long enough to need them, so a 2-row table still reads as
# a plain list rather than a padded-out widget.
duplicate_dt <- function(df, cols, headers) {
  datatable(
    df[, cols, drop = FALSE],
    colnames = headers,
    rownames = FALSE,
    selection = "none",
    escape = FALSE,
    class = "compact stripe hover",
    options = list(
      dom = if (nrow(df) > 10) "ftp" else "t",
      paging = nrow(df) > 10,
      searching = nrow(df) > 10,
      ordering = FALSE
    )
  )
}

# Logger for the typing module: a thin "TYPING"-tagged wrapper over the central
# log_event() (app/logic/logging.R), so every line lands in the active session
# log file as well as the console. `event` is a short phrase naming what
# happened; `detail` (optional) carries the specifics (counts, paths, params).
log_typing <- function(event, detail = NULL) {
  log_event("TYPING", event, detail)
}


# Classical MLST cell: the registered ST number when known, otherwise a
# badge flagging a novel profile (complete but unregistered), a partial one
# (some loci uncalled) or an ambiguous one (several STs fit the call). Only
# a "known" call has a single ST, so no other state ever prints a number.
# While the strain is still running it shows the step's own state; "—" when
# no classical scheme was used or the search returned nothing usable.
st_cell <- function(status, st, state) {
  if (is.na(status)) {
    return(if (nzchar(state)) status_badge(state) else "—")
  }
  switch(
    status,
    known = htmlEscape(st),
    # Same ST, reached through the scheme's profile table because a locus
    # the scheme itself records as absent was not called.
    inferred = sprintf(
      '<span title="Locus absent - ST read from the scheme profile">%s*</span>',
      htmlEscape(st)
    ),
    novel = '<span class="badge text-bg-warning">Novel</span>',
    partial = '<span class="badge text-bg-secondary">Partial</span>',
    ambiguous = '<span class="badge text-bg-secondary">Ambiguous</span>',
    "—"
  )
}

# Which selected files lose their isolate name to an earlier one. pyMLST names
# the isolate after the file, so A.fasta and A.fa both want to be "A": it types
# the first and refuses the rest with "already present in the base", which the
# app read as a duplicate of a file in the same run (PB-112). `out` marks the
# files that are not being typed anyway; those claim no name, so they never
# push a later file out of the queue.
#' @export
later_duplicate <- function(strains, out = logical(length(strains))) {
  repeated <- logical(length(strains))
  repeated[!out] <- duplicated(strains[!out])
  repeated
}

# Bootstrap badge class per typing outcome. Bootstrap 5 (shipped with bslib)
# provides these `text-bg-*` utilities, so no custom CSS is needed.
status_badge <- function(status) {
  sprintf(
    '<span class="badge %s">%s</span>',
    status_badge_class(status),
    status
  )
}

status_badge_class <- function(status) {
  switch(
    status,
    Added = "text-bg-success",
    Duplicate = "text-bg-secondary",
    Excluded = "text-bg-dark",
    Incompatible = "text-bg-danger",
    Error = "text-bg-danger",
    Running = "text-bg-info",
    Pending = "text-bg-light text-dark",
    Stopped = "text-bg-warning",
    "Will be typed" = "text-bg-success",
    "Name in database" = "text-bg-warning",
    "Name repeated" = "text-bg-warning",
    Skipped = "text-bg-warning",
    "text-bg-light"
  )
}

# Outcomes whose cgMLST badge carries the reason behind it. Pending, Running and
# Stopped say everything in the badge itself; Added carries one only when the
# run was terminated after the strain was saved (see the Terminate handling).
cg_reason_statuses <- c("Error", "Incompatible", "Duplicate", "Added")

# cgMLST badge of the results table. The reason (`detail`, from pymlst.R's
# classify() or the run's post-processing) used to fill a column of its own;
# it now rides on the badge as a tooltip, with an info icon so it is visible
# that there is more to read. The text may hold pyMLST's own error output, so it
# is HTML-escaped.
cg_badge <- function(status, detail) {
  if (
    !status %in% cg_reason_statuses ||
      is.null(detail) ||
      is.na(detail) ||
      !nzchar(trimws(detail))
  ) {
    return(status_badge(status))
  }
  sprintf(
    paste0(
      '<span class="badge %s pt-cg-reason" title="%s" ',
      'data-bs-toggle="tooltip" data-bs-placement="top">%s %s</span>'
    ),
    status_badge_class(status),
    htmlEscape(detail, attribute = TRUE),
    status,
    as.character(icon("circle-info"))
  )
}

# Scheme-completeness (QC) badge: share of the scheme's loci called for a
# strain. Green when near-complete, amber for a mild shortfall, red when a large
# fraction is missing (a sign of a poor assembly or species mismatch).
completeness_badge <- function(pct) {
  if (is.na(pct)) {
    return("—")
  }
  cls <- if (pct >= 99) {
    "text-bg-success"
  } else if (pct >= 90) {
    "text-bg-warning"
  } else {
    "text-bg-danger"
  }
  sprintf('<span class="badge %s">%.1f%%</span>', cls, pct)
}

# Layout of the "Typing Results" table: one entry per column, in display order.
# `name` is the header label, `tip` the hover explanation, `class` an optional
# CSS class (see main.scss) that reserves horizontal space for the columns whose
# cell content changes while a run is in progress - without it the widest badge
# of the moment sets the column width and every column to its right shifts on
# each polling tick.
#
# Each of the three analyses that ride along in a run gets its own column
# reporting that analysis' own state and outcome: cgMLST allele calling
# (`wgMLST add`), classical 7-gene MLST (`claMLST search`) and AMR screening
# (abritamr). They appear in execution order, and the allele-calling metrics
# (loci found through completeness) sit directly behind the cgMLST column they
# belong to rather than after all three analyses.
results_columns <- list(
  list(
    name = "Strain",
    class = "pt-col-strain",
    tip = "Assembly file name, without extension."
  ),
  list(
    name = "cgMLST",
    class = "pt-col-cgmlst",
    tip = paste(
      "Allele calling against the loaded scheme.",
      "Added, Duplicate, Incompatible (no core gene matched) or Error.",
      "Hover a badge marked with an info icon for the cause."
    )
  ),
  list(
    name = "Loci found",
    tip = "Scheme loci located in the assembly by BLAT."
  ),
  list(
    name = "Alleles added",
    tip = "Loci whose allele was stored for this strain."
  ),
  list(
    name = "Partial",
    tip = "Loci matched over less than their full length."
  ),
  list(
    name = "Filled",
    tip = "Partial loci completed from the assembly and kept."
  ),
  list(
    name = "Removed",
    tip = "Loci dropped for low coverage or a failed coding-sequence test."
  ),
  list(
    name = "Completeness",
    tip = paste(
      "Share of the scheme's loci called and kept (Removed ones do not count).",
      "A low value points to a poor assembly or a species mismatch."
    )
  ),
  list(
    name = "MLST",
    class = "pt-col-mlst",
    tip = paste(
      "Classical 7-gene MLST: the Sequence Type, Novel (complete but",
      "unregistered profile), Partial (some loci not called) or Ambiguous",
      "(several STs fit the profile). A starred ST comes from the scheme's",
      "profile table, where the uncalled locus is recorded as absent."
    )
  ),
  list(
    name = "AMR",
    class = "pt-col-amr",
    tip = paste(
      "Resistance screening (abritamr). Hits count all detected elements:",
      "acquired resistance, virulence and stress/metal genes."
    )
  ),
  list(
    name = "Finished",
    class = "pt-col-time",
    tip = "Clock time at which the strain's last step ended."
  ),
  list(
    name = "Elapsed",
    tip = "Total time for this strain: cgMLST, classical MLST and AMR."
  )
)

# Columns of the Duplicate Check table, in the same shape as results_columns so
# both tables are built by the same header helper below. One column per axis of
# the pre-run check (see classify_genome), plus the outcome those two imply.
dup_report_columns <- list(
  list(
    name = "File",
    class = "pt-col-strain",
    tip = "The selected assembly file, named as the isolate it would become."
  ),
  list(
    name = "Outcome",
    class = "pt-col-outcome",
    tip = paste(
      "Whether this file is typed in this run. Files whose isolate name",
      "already exists in the database are skipped."
    )
  ),
  list(
    name = "Why",
    tip = paste(
      "Why the file is skipped, or which isolate has an identical assembly.",
      "Identical assemblies are not necessarily the same isolate, so check",
      "the metadata before merging records."
    )
  )
)

# Header row for a DT `container` so each header cell can carry its explanation
# (a Bootstrap tooltip, falling back to the browser's native `title` tooltip)
# and its width-reserving class. Shared by the results and duplicate tables.
table_header <- function(columns) {
  tags$table(
    class = "display",
    tags$thead(tags$tr(
      lapply(columns, function(col) {
        tags$th(
          class = col$class,
          title = col$tip,
          `data-bs-toggle` = "tooltip",
          `data-bs-placement` = "bottom",
          col$name
        )
      })
    ))
  )
}

results_header <- table_header(results_columns)
dup_report_header <- table_header(dup_report_columns)

# Attach a Bootstrap tooltip to every header cell that carries an explanation.
# Runs once per render (the header survives replaceData, so the live polling
# updates never re-trigger it). `container: body` keeps the tooltip out of the
# accordion body, which scrolls and would otherwise clip it. Falls back to the
# native title tooltip if Bootstrap's JS is unavailable.
header_tooltips <- JS(
  "function(settings, json) {",
  "  if (!window.bootstrap || !window.bootstrap.Tooltip) return;",
  "  $(this.api().table().header())",
  "    .find('th[data-bs-toggle=\"tooltip\"]')",
  "    .each(function() {",
  "      window.bootstrap.Tooltip.getOrCreateInstance(",
  "        this, { container: 'body', trigger: 'hover' });",
  "    });",
  "}"
)

# Attach a Bootstrap tooltip to every cgMLST badge that carries a reason (see
# cg_badge). Unlike the header, the body is rebuilt by each replaceData, so this
# runs on every draw: tooltips left behind by the rows just replaced are removed
# first, since their trigger elements no longer exist. Falls back to the native
# title tooltip if Bootstrap's JS is unavailable.
cell_tooltips <- JS(
  "function(settings) {",
  "  if (!window.bootstrap || !window.bootstrap.Tooltip) return;",
  "  $('body > .tooltip.pt-cell-tooltip').remove();",
  "  $(this.api().table().body())",
  "    .find('[data-bs-toggle=\"tooltip\"]')",
  "    .each(function() {",
  "      window.bootstrap.Tooltip.getOrCreateInstance(this, {",
  "        container: 'body', trigger: 'hover',",
  "        customClass: 'pt-cell-tooltip'",
  "      });",
  "    });",
  "}"
)

# Follow mode for the results table: keep the genome being typed in view.
#
# The server sends the running row's index (-1 when none) as a
# 'pt-typing-current' message; the table is paged server-side, so the browser
# only ever holds the current page and could not find the row itself. While
# following, every update switches to the row's page and scrolls it into view.
# Scrolling or paging away pauses that, and a pill button offers the way back -
# as does scrolling back to the row by hand. Programmatic scrolls never pause it:
# only a scroll right after user input (wheel, touch, key, scrollbar grab)
# counts.
follow_script <- tags$script(HTML(
  "window.ptFollow = window.ptFollow || (function() {
  var S = {};
  function st(id) {
    return S[id] || (S[id] = {on: true, row: -1, intent: 0, paging: false});
  }
  function pane(api) {
    return $(api.table().container()).closest('.datatables')[0];
  }
  function parts(id) {
    var el = document.getElementById(id);
    var t = el && $(el).find('table.dataTable').first();
    if (!t || !t.length || !$.fn.dataTable.isDataTable(t[0])) return null;
    return {pane: el, api: t.DataTable()};
  }
  function rowNode(p, row) {
    var info = p.api.page.info();
    if (row < info.start || row >= info.end) return null;
    return p.api.rows({page: 'current'}).nodes()[row - info.start] || null;
  }
  // Where the row sits relative to the visible part of the pane: 0 in view,
  // -1 above it (or on an earlier page), 1 below it (or on a later page).
  function where(p, row) {
    var info = p.api.page.info();
    if (row < info.start) return -1;
    if (row >= info.end) return 1;
    var node = rowNode(p, row);
    if (!node) return 1;
    var c = p.pane.getBoundingClientRect(), r = node.getBoundingClientRect();
    var head = $(p.pane).find('thead')[0];
    var pager = $(p.pane).find('.pt-table-pager')[0];
    var top = c.top + (head ? head.offsetHeight : 0);
    var bottom = c.bottom - (pager ? pager.offsetHeight : 0);
    if (r.bottom <= top + 1) return -1;
    if (r.top >= bottom - 1) return 1;
    return 0;
  }
  function reveal(id) {
    var p = parts(id), s = st(id);
    if (!p || s.row < 0) return;
    var info = p.api.page.info();
    if (info.length > 0) {
      var page = Math.floor(s.row / info.length);
      if (page !== info.page) {
        s.paging = true;
        p.api.page(page).draw('page');
        return;
      }
    }
    var node = rowNode(p, s.row);
    if (!node || where(p, s.row) === 0) return;
    var c = p.pane.getBoundingClientRect(), r = node.getBoundingClientRect();
    p.pane.scrollTop += r.top - c.top - p.pane.clientHeight / 3;
  }
  function mark(id) {
    var p = parts(id), s = st(id);
    if (!p) return;
    $(p.api.rows({page: 'current'}).nodes()).removeClass('pt-current-row');
    var node = s.row >= 0 ? rowNode(p, s.row) : null;
    if (node) $(node).addClass('pt-current-row');
    var btn = $(p.pane).parent().children('.pt-follow-btn');
    if (!btn.length) {
      btn = $('<button type=\"button\" class=\"btn btn-sm btn-primary ' +
        'rounded-pill shadow pt-follow-btn\"></button>')
        .on('click', function() { st(id).on = true; reveal(id); mark(id); })
        .appendTo($(p.pane).parent());
    }
    if (s.on || s.row < 0) { btn.hide(); return; }
    var dir = where(p, s.row);
    btn.html('Current genome ' + (dir < 0 ? '&uarr;' : '&darr;')).show();
  }
  // After user input: follow again exactly when the row is back in view.
  function judge(id) {
    var p = parts(id), s = st(id);
    if (!p || s.row < 0) return;
    s.on = where(p, s.row) === 0;
    mark(id);
  }
  return {
    current: function(msg) {
      var s = st(msg.id);
      s.row = msg.row;
      if (s.row < 0) s.on = true;
      if (s.on) reveal(msg.id);
      mark(msg.id);
    },
    bind: function(api) {
      var el = pane(api);
      if (!el) return;
      var id = el.id, s = st(id);
      api.on('page.dt', function() {
        if (s.paging) { s.paging = false; return; }
        s.userPage = true;
      });
      if (el.ptFollowBound) return;
      el.ptFollowBound = true;
      var intent = function(e) {
        if (e.type !== 'mousedown' || e.target === el) s.intent = Date.now();
      };
      $(el).on('wheel touchmove keydown mousedown', intent);
      $(el).on('scroll', function() {
        if (Date.now() - s.intent < 1000) judge(id);
      });
      // A hidden pane cannot scroll. This runs before the pane's first paint
      // when it is shown, so it opens on the current row, not a jump away.
      new ResizeObserver(function() { if (s.on) reveal(id); }).observe(el);
    },
    drawn: function(api) {
      var el = pane(api);
      if (!el) return;
      var id = el.id, s = st(id);
      if (s.userPage) { s.userPage = false; judge(id); return; }
      if (s.on) reveal(id);
      mark(id);
    }
  };
})();
if (window.Shiny && Shiny.addCustomMessageHandler) {
  Shiny.addCustomMessageHandler('pt-typing-current', window.ptFollow.current);
}"
))

results_init <- JS(
  "function(settings, json) {",
  paste0("  (", header_tooltips, ").call(this, settings, json);"),
  "  if (window.ptFollow) window.ptFollow.bind(this.api());",
  "}"
)

results_draw <- JS(
  "function(settings) {",
  paste0("  (", cell_tooltips, ").call(this, settings);"),
  "  if (window.ptFollow) window.ptFollow.drawn(this.api());",
  "}"
)

# One step of the typing pipeline, as a sidebar accordion panel. Every genome
# goes through the same steps in this order - pick the input, then the three
# analyses - and each panel owns the settings for its step, so the accordion
# is the process: numbered, in execution order, and named (from step 2 on)
# exactly like the results table's columns, which ties a setting to the step -
# and the column - it governs.
#
# `info_id` is the namespaced id of a click target that opens this step's
# in-depth explanation as a modal (server-side observeEvent, see
# step_info_modal below) rather than a hover tooltip or an always-visible
# paragraph: a step's full explanation is longer than a tooltip comfortably
# holds, and the sidebar is only 320px wide, so keeping it opt-in is what keeps
# the panel a single line tall. `.tooltip-bttn` is the existing "looks like an
# icon, is a button" style already used elsewhere in the app (see
# visualization_plot.R's missing-values help); `.info-modal` (main.scss) is its
# matching modal style.
#
# bslib renders `title` *inside* its own accordion-toggle <button>, which rules
# out a real shiny::actionButton() here twice over:
#
# 1. Browsers do not allow a <button> nested inside another <button> - the outer
#    one is silently closed the moment the HTML parser meets the inner one,
#    corrupting the whole panel's markup before any JS runs. So the trigger is
#    a <span> carrying its input id in a data attribute.
#
# 2. That span is still a *descendant* of the toggle button, and Bootstrap's
#    collapse plugin catches clicks with one delegated listener that walks the
#    clicked element's ancestors for `[data-bs-toggle="collapse"]`. Clicking
#    the icon would therefore open the modal *and* toggle the panel.
#    step_info_click_script below stops that; see its own comment.
step_panel <- function(number, label, info_id, ...) {
  accordion_panel(
    title = tags$span(
      class = "typing-step-title",
      span(label),
      tags$span(
        class = "tooltip-bttn typing-step-info",
        `data-info-id` = info_id,
        role = "button",
        tabindex = "0",
        `aria-label` = "More information",
        onkeydown = paste(
          "if(event.key==='Enter'||event.key===' '){",
          "event.preventDefault();this.click();}"
        ),
        icon("circle-info")
      )
    ),
    value = label,
    icon = span(class = "typing-step-num", number),
    ...
  )
}

# Makes each step's info icon open its modal without also toggling the panel it
# sits in.
#
# Bootstrap's collapse plugin listens for clicks on `document`, so a listener
# on the icon itself is too late to head it off - by the time the event reaches
# the icon in the bubble phase, the panel has already toggled. The one place
# that runs *earlier* is the capture phase on `window`, which sits above
# `document` in the capture path: stopping propagation there means the click
# never reaches Bootstrap's listener at all.
#
# That also stops the click reaching the icon, so Shiny's own click binding
# would never see it either - hence setting the input value directly here. The
# counter mirrors what actionButton() reports, and `priority: 'event'` makes
# every click fire observeEvent even if the value were to repeat.
#
# Keeping the icon in its natural place in the header (rather than repositioning
# it out of the button) is what keeps it painted correctly across collapse and
# re-expand.
step_info_click_script <- tags$script(HTML(
  "window.addEventListener('click', function(e) {",
  "  var t = e.target.closest && e.target.closest('.typing-step-info');",
  "  if (!t) return;",
  "  e.stopPropagation();",
  "  e.preventDefault();",
  "  if (!window.Shiny || !window.Shiny.setInputValue) return;",
  "  var n = (parseInt(t.dataset.clicks || '0', 10) || 0) + 1;",
  "  t.dataset.clicks = n;",
  "  window.Shiny.setInputValue(t.dataset.infoId, n, {priority: 'event'});",
  "}, true);"
))

# Human-readable per-strain analysis duration: seconds -> "3.9s" or "1m 04s".
format_elapsed <- function(secs) {
  if (is.na(secs)) {
    return("—")
  }
  if (secs < 60) {
    return(sprintf("%.1fs", secs))
  }
  sprintf("%dm %02ds", secs %/% 60, round(secs %% 60))
}

#' @export
ui <- function(id) {
  ns <- NS(id)

  page_sidebar(
    useShinyjs(),
    follow_script,
    fillable = TRUE,
    sidebar = sidebar(
      title = NULL,
      width = 320,
      # The pipeline, one panel per step, in the order a genome runs them.
      # Genome input is step 1 - picking the assemblies is as much a required
      # step as any analysis that follows, so it gets a number and a panel like
      # the rest rather than sitting above the accordion as a control of its
      # own. All panels start open: with `multiple = TRUE` they don't compete
      # for space the way the results-table accordion's log/results/selection
      # panels do. The one exception is Classical MLST on a database without a
      # scheme, which the server collapses once the database is known (see
      # cla_panel_state below) - its inputs do nothing there.
      accordion(
        id = ns("steps"),
        class = "typing-steps",
        open = TRUE,
        multiple = TRUE,
        step_panel(
          1,
          "Genome input",
          ns("info_genome"),
          # File and folder do the same job - resolving to a list of
          # assemblies - so they share one row rather than each claiming a
          # full-width row of its own.
          div(
            class = "row g-2",
            div(
              class = "col-6",
              file_dialog$ui(
                ns("genome_file"),
                "File",
                "file-lines",
                width = "100%"
              )
            ),
            div(
              class = "col-6",
              file_dialog$ui(
                ns("genome_dir"),
                "Folder",
                "folder-open",
                width = "100%"
              )
            )
          )
        ),
        step_panel(
          2,
          "cgMLST",
          ns("info_cgmlst"),
          # Each step names what it types against in one muted line
          # (step_summary); details sit in the step's info dialog.
          uiOutput(ns("scheme_info")),
          # Both thresholds are fractions in [0, 1], so they pair naturally in
          # one row - and the panel stays a single line tall when open.
          div(
            class = "row g-2",
            div(
              class = "col-6",
              numericInput(
                ns("identity"),
                "Min. identity",
                value = CG_IDENTITY_DEFAULT,
                min = 0,
                max = 1,
                step = 0.01,
                width = "100%"
              )
            ),
            div(
              class = "col-6",
              numericInput(
                ns("coverage"),
                "Min. coverage",
                value = CG_COVERAGE_DEFAULT,
                min = 0,
                max = 1,
                step = 0.01,
                width = "100%"
              )
            )
          )
        ),
        step_panel(
          3,
          "Classical MLST",
          ns("info_mlst"),
          uiOutput(ns("cla_scheme_status")),
          # Thresholds of their own rather than the cgMLST pair: the searches
          # differ in kind, and pyMLST itself defaults `claMLST search` to a
          # looser identity (0.9) than `wgMLST add` (0.95). The seven classical
          # loci are searched from one fixed reference allele each, so a locus
          # whose reference happens to be divergent can miss a cutoff that suits
          # cgMLST's thousands of loci perfectly well.
          div(
            class = "row g-2",
            div(
              class = "col-6",
              numericInput(
                ns("cla_identity"),
                "Min. identity",
                value = CLA_IDENTITY_DEFAULT,
                min = 0,
                max = 1,
                step = 0.01,
                width = "100%"
              )
            ),
            div(
              class = "col-6",
              numericInput(
                ns("cla_coverage"),
                "Min. coverage",
                value = CLA_COVERAGE_DEFAULT,
                min = 0,
                max = 1,
                step = 0.01,
                width = "100%"
              )
            )
          )
        ),
        step_panel(
          4,
          "AMR screening",
          ns("info_amr"),
          uiOutput(ns("amr_info")),
          checkboxInput(
            ns("run_amr"),
            "Run screening",
            value = TRUE
          )
        )
      ),
      step_info_click_script,
      # The click holds the UI itself (hold_on_click): the start handler runs
      # its name filtering and database reads before anything reaches the
      # browser, and that gap must not take clicks. The handler releases the
      # hold on every exit.
      hold_on_click(
        disabled(actionButton(
          ns("start"),
          "Start Typing",
          icon = icon("play")
        )),
        start_hold_key
      ),
      disabled(actionButton(
        ns("terminate"),
        "Terminate",
        icon = icon("stop"),
        # The one control that must stay usable while a long operation runs, so
        # it opts out of the input shield twice over (busy-shield.js):
        # pt-no-lock keeps a click on it from arming the gesture shield, and
        # pt-shield-passthrough keeps it clickable through a server-driven hold.
        class = "btn-danger pt-no-lock pt-shield-passthrough"
      ))
    ),
    div(
      progressBar(
        ns("progress"),
        value = 0,
        total = 1,
        display_pct = TRUE,
        status = "primary",
        striped = TRUE,
        title = "Typing progress"
      ),
      textOutput(ns("status_line"))
    ),
    as_fill_item(
      accordion(
        id = ns("typing_accordion"),
        open = "Selected Genomes",
        multiple = FALSE,
        class = "typing-accordion",
        accordion_panel(
          title = tags$span(
            class = "typing-accordion-title",
            span("Selected Genomes"),
            uiOutput(ns("selection_summary"), inline = TRUE)
          ),
          value = "Selected Genomes",
          icon = icon("dna"),
          # .typing-scrollpane takes the scrolling off the accordion body so the
          # toolbar stays pinned above the list and the table's sticky header has
          # a scrollport with no padding above it (see main.scss).
          div(
            class = "typing-scrollpane",
            uiOutput(ns("selection_caption")),
            div(
              class = "typing-selection-toolbar",
              actionButton(
                ns("select_all"),
                "All",
                icon = icon("check-double"),
                class = "btn-sm"
              ),
              actionButton(
                ns("select_none"),
                "None",
                icon = icon("xmark"),
                class = "btn-sm"
              ),
              actionButton(
                ns("exclude_selected"),
                "Exclude selected",
                icon = icon("ban"),
                class = "btn-sm"
              ),
              actionButton(
                ns("include_selected"),
                "Include selected",
                icon = icon("rotate-left"),
                class = "btn-sm"
              )
            ),
            DTOutput(ns("selection_table"))
          )
        ),
        # Panel order follows the run: what was selected, what the pre-run check
        # made of it, what typing produced, and finally the raw transcript.
        accordion_panel(
          title = tags$span(
            class = "typing-accordion-title",
            span("Duplicate Check"),
            uiOutput(ns("duplicate_advisories_badge"), inline = TRUE)
          ),
          value = "Duplicate Check",
          icon = icon("clone"),
          div(
            class = "typing-scrollpane",
            uiOutput(ns("duplicate_advisories_caption")),
            DTOutput(ns("duplicate_advisories_table"))
          )
        ),
        accordion_panel(
          "Results",
          icon = icon("table"),
          div(
            class = "typing-scrollpane",
            DTOutput(ns("results_table")),
            uiOutput(ns("results_failures"))
          )
        ),
        accordion_panel(
          "Process Log",
          icon = icon("terminal"),
          verbatimTextOutput(ns("log"))
        )
      )
    )
  )
}

#' @export
server <- function(
  id,
  db_path = reactive(NULL),
  session_reset = reactive(0L),
  db_rev = db_events$new_bus(),
  # Advances once this module's UI is (back) in the page (main.R).
  ui_mounted = reactive(0L)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Typing reactive values
    Typing <- reactiveValues(
      genome_input = NULL,
      files = character(0),
      strains = character(0),
      # Subset of files / strains actually piped into a run: assemblies already
      # present in the database are dropped, so only new genomes are typed.
      queued_files = character(0),
      queued_strains = character(0),
      # Strains manually excluded from typing via the selection table, on top of
      # the automatic "already present" exclusion.
      excluded_strains = character(0),
      # Selected strains left out of the last run because the database already
      # holds that isolate name. Settled from the names alone, before any
      # hashing, so it is known the moment Start is clicked.
      skipped_strains = character(0),
      repeated_strains = character(0),
      # Rows of the last pre-run check worth reporting: files skipped for a
      # taken isolate name, and files typed despite duplicating stored assembly
      # content. Drives the "Duplicate Check" panel, which is the only lasting
      # record of either once the summary toast dismisses.
      dup_report = NULL,
      proc = NULL,
      log_file = NULL,
      # Path to this run's interim claMLST reference DB (built by the typing
      # script from the stored scheme, read once for its schema marker, then
      # deleted).
      cla_db = NULL,
      # The stored scheme this run types against, as materialize_mlst_scheme()
      # read it at launch: its name / version / repository for provenance, the
      # profile table for the ST lookup and the allele sequences to store.
      cla_scheme = NULL,
      # The interim reference DB's pyMLST schema marker, read once.
      cla_alembic = NULL,
      # The database's cgMLST scheme context, stamped onto every isolate typed
      # in this run.
      scheme_context = NULL,
      # Base output dir for this run's AMR screens (one subdir per strain, read
      # once on finalize into amr_results / amr_summary, then deleted).
      amr_out = NULL,
      status = "idle",
      results = NULL,
      # Whether the current run includes classical MLST / AMR screening. Kept
      # separate from cla_db / amr_out (which are cleared on finalize) so the
      # results table can keep telling those columns apart from "not run" once
      # the run is over.
      cla_enabled = FALSE,
      amr_enabled = FALSE,
      # The abritamr `--species` token this run screened against, resolved from
      # the database once at launch. Held here rather than re-read per poll: the
      # value cannot change mid-run, and the database it would be read from is
      # being written by the pyMLST process for the length of the run.
      amr_organism = NA_character_,
      terminated = FALSE,
      refresh = 0L
    )
    log_text <- reactiveVal("")

    # Non-reactive scratch for the pre-run genome check. The checking observe
    # polls the background hashing process (`job`) and classifies its digests
    # as they arrive; its counter and accumulating result table live here, off
    # the reactive graph, so writing them each poll does not re-trigger the
    # observe itself. Plain env also lets onSessionEnded() reach the job.
    chk <- new.env(parent = emptyenv())

    # Which strains each step has already been written to the mother database
    # for, off the reactive graph for the same reason as `chk`: the polling
    # observe both reads and writes it every tick. `tried` is per (step, strain)
    # attempt, so a strain is never written twice while the run is live; `done`
    # records the attempts that actually stored something, so the finalize sweep
    # can retry the rest once the pyMLST process - the only other writer - is
    # gone.
    persisted <- new.env(parent = emptyenv())
    reset_persisted <- function() {
      steps <- list(
        cla = character(0),
        amr = character(0),
        hash = character(0),
        prov = character(0)
      )
      persisted$tried <- steps
      persisted$done <- steps
      # Strains whose allele rows were seen in `mlst`, and - settled by the
      # closing sweep only - those the log called added but that have none.
      persisted$calls <- character(0)
      persisted$missing <- character(0)
      # parse_typing_log()'s memo of the log sections already classified.
      persisted$parsed <- new.env(parent = emptyenv())
      persisted$log <- new_log_reader()
    }
    reset_persisted()

    # Delete an interim claMLST reference DB (SQLite side files and the scheme
    # files it was built from included). Safe to call with NULL / NA / a
    # non-existent path.
    cleanup_cla_db <- function(path) {
      if (!is.null(path) && length(path) == 1 && !is.na(path) && nzchar(path)) {
        unlink(c(path, paste0(path, c("-wal", "-shm"))))
        unlink(paste0(path, ".scheme"), recursive = TRUE)
      }
    }

    # Delete this run's AMR output directory (per-strain abritamr outputs). Safe
    # to call with NULL / NA / a non-existent path.
    cleanup_amr_out <- function(path) {
      if (!is.null(path) && length(path) == 1 && !is.na(path) && nzchar(path)) {
        unlink(path, recursive = TRUE)
      }
    }

    # One detail of the stored scheme this run types against (scheme,
    # repository, version, species), NA when the run has none.
    cla_field <- function(field) {
      value <- Typing$cla_scheme[[field]]
      if (length(value) == 1L) as.character(value) else NA_character_
    }

    # The schema marker of this run's interim claMLST reference, NA until read.
    cla_alembic <- function() {
      if (is.null(Typing$cla_alembic)) NA_character_ else Typing$cla_alembic
    }

    # Writes the results of this run into the mother database, one isolate and
    # one step at a time, as soon as that step is over for that isolate - the
    # treatment allele calling gets for free, since pyMLST writes its own calls
    # per genome. What is persisted is therefore always a prefix of the work
    # actually done: an interrupted run costs at most the genome in flight,
    # rather than leaving every finished isolate with allele calls but no ST, no
    # AMR profile and no assembly hash - a gap that cannot be filled later,
    # because a strain already in the database is refused by `wgMLST add`.
    #
    # Nothing is written for a strain the mother database has not accepted, so no
    # row is ever keyed to a rejected isolate. Every store is per isolate and
    # replaces that isolate's rows, so a repeated attempt is harmless; all are
    # best-effort, and a failure never affects allele calling.
    #
    # These writes share the database with the running pyMLST process, which is
    # why connect() arms a busy timeout. Contention is the exception rather than
    # the rule: a strain's steps report in while pyMLST is busy with the *next*
    # genome's BLAT search or is waiting on that strain's AMR screen, holding no
    # write lock either way. `retry = TRUE` re-attempts the strains that failed
    # anyway, and is used by the finalize sweep once the pyMLST process is gone
    # and nothing else is writing.
    persist_results <- function(results, lines, retry = FALSE) {
      if (is.null(results) || !nrow(results)) {
        return(invisible(NULL))
      }
      # How long the writes below wait on pyMLST's lock. A live pass gives up
      # quickly: R is single-threaded, so every second spent waiting is a second
      # the whole UI is frozen, and a step that gives up is redone by the sweep
      # anyway. The sweep itself keeps the full wait - it runs once the process
      # is gone, and it is the last chance each step gets.
      #
      # Set as an option rather than passed down because it has to reach every
      # connection the calls below open, several functions deep. The scope is
      # exactly this pass: R runs it start to finish without yielding, and
      # `on.exit` restores the previous value however the pass ends. Should any
      # of this ever become asynchronous, that reasoning goes with it and the
      # timeout would have to be threaded through as an argument instead.
      if (!retry) {
        previous <- options(phylotrace.busy_timeout = LIVE_BUSY_TIMEOUT_MS)
        on.exit(options(previous), add = TRUE)
      }
      ready <- cg_outcome(results) == "Added"
      # The log is only pyMLST's word for it. Before anything is keyed to an
      # isolate, confirm its allele calls are actually in `mlst` - a save that
      # failed after DONE used to leave hash and provenance rows for isolates
      # the database never got (PHYL-121). A strain not seen yet is retried on
      # the next poll; only the closing sweep, with pyMLST gone, may conclude
      # that its calls are missing. A failed lookup decides nothing either way.
      unconfirmed <- setdiff(results$strain[ready], persisted$calls)
      if (length(unconfirmed)) {
        found <- tryCatch(
          strains_with_calls(db_path(), unconfirmed),
          error = or_log("Confirming stored allele calls")
        )
        if (!is.null(found)) {
          persisted$calls <- union(persisted$calls, found)
          if (retry) {
            persisted$missing <- union(
              persisted$missing,
              setdiff(unconfirmed, found)
            )
          }
        }
      }
      ready <- ready & results$strain %in% persisted$calls
      if (!any(ready)) {
        return(invisible(NULL))
      }

      pending <- function(step, strain) {
        seen <- if (retry) persisted$done[[step]] else persisted$tried[[step]]
        !(strain %in% seen)
      }
      record <- function(step, strain, stored) {
        persisted$tried[[step]] <- union(persisted$tried[[step]], strain)
        if (isTRUE(stored)) {
          persisted$done[[step]] <- union(persisted$done[[step]], strain)
        }
      }
      # Strains whose provenance row is refreshed at the end of this pass. On
      # the closing sweep that is every accepted strain, so the last figures a
      # step only knows once it is over - elapsed time, elements detected -
      # reach the row even for isolates written several polls ago.
      touched <- if (retry) results$strain[ready] else character(0)

      # Classical MLST: one row per locus, plus the per-allele reference sequence
      # from the stored scheme, the schema marker of this run's interim reference
      # DB and the run-level provenance (scheme, repository and release as
      # stored, pyMLST version as logged, thresholds).
      cla_rows <- which(ready & !is.na(results$cla_status))
      cla_rows <- cla_rows[vapply(
        results$strain[cla_rows],
        pending,
        logical(1),
        step = "cla"
      )]
      if (isTRUE(Typing$cla_enabled) && length(cla_rows)) {
        if (is.null(Typing$cla_alembic) && !is.null(Typing$cla_db)) {
          Typing$cla_alembic <- clamlst_alembic(Typing$cla_db)
        }
        refs <- list(
          sequences = Typing$cla_scheme$sequences,
          alembic = cla_alembic()
        )
        pymlst_version <- parse_tool_meta(lines)$pymlst
        for (i in cla_rows) {
          stored <- tryCatch(
            store_clamlst_results(
              db_path = db_path(),
              results = results[i, , drop = FALSE],
              identity = or_default(input$cla_identity, CLA_IDENTITY_DEFAULT),
              coverage = or_default(input$cla_coverage, CLA_COVERAGE_DEFAULT),
              repository = cla_field("repository"),
              scheme = cla_field("scheme"),
              scheme_version = cla_field("version"),
              pymlst_version = pymlst_version,
              refs = refs
            ),
            error = or_log("Storing classical MLST results", FALSE)
          )
          record("cla", results$strain[i], stored)
          touched <- union(touched, results$strain[i])
        }
      }

      # AMR: read back out of this strain's abritamr output directory, with the
      # tool / database versions and whether point mutations were enabled.
      amr_rows <- which(
        ready & !is.na(results$amr_status) & results$amr_status == "done"
      )
      amr_rows <- amr_rows[vapply(
        results$strain[amr_rows],
        pending,
        logical(1),
        step = "amr"
      )]
      if (
        isTRUE(Typing$amr_enabled) &&
          !is.null(Typing$amr_out) &&
          length(amr_rows)
      ) {
        amr_meta <- parse_amr_meta(lines)
        organism <- Typing$amr_organism
        for (i in amr_rows) {
          strain <- results$strain[i]
          stored <- tryCatch(
            store_amr_results(
              db_path = db_path(),
              strain = strain,
              amr_dir = file.path(Typing$amr_out, strain),
              abritamr_version = amr_meta$abritamr_version,
              amrfinder_version = amr_meta$amrfinder_version,
              amrfinder_db_version = amr_meta$amrfinder_db_version,
              organism = organism,
              point_mutations = !is.na(organism),
              identity = NA_real_
            ),
            error = or_log("Storing AMR results", FALSE)
          )
          record("amr", strain, stored)
          touched <- union(touched, strain)
        }
      }

      # Genome hash: the assembly each isolate was actually typed from. This is
      # the only provenance allele calling has - the calls say nothing about the
      # input they were called from.
      hash_rows <- which(ready)
      hash_rows <- hash_rows[vapply(
        results$strain[hash_rows],
        pending,
        logical(1),
        step = "hash"
      )]
      for (i in hash_rows) {
        strain <- results$strain[i]
        file <- Typing$queued_files[match(strain, Typing$queued_strains)]
        # Reuse the digest from the pre-run check; store_genome_hash backfills
        # the raw-file checksum that pass skipped. A NULL cache entry (unreadable
        # file then, or a check that never ran) makes it reread and rehash.
        cached <- chk$digests[[strain]]
        stored <- if (is.na(file)) {
          FALSE
        } else {
          tryCatch(
            store_genome_hash(db_path(), strain, file, digest = cached),
            error = or_log("Storing the genome hash", FALSE)
          )
        }
        record("hash", strain, stored)
        touched <- union(touched, strain)
      }

      # Provenance: how this isolate was typed - the assembly it came from, the
      # scheme and thresholds each analysis ran against, the tool versions
      # behind them and what allele calling made of it. Refreshed after any step
      # of this pass reported in, so the row grows with the isolate's results
      # instead of being assembled once at the end.
      if (length(touched)) {
        tools <- parse_tool_meta(lines)
        amr_meta <- parse_amr_meta(lines)
        amr_organism <- if (isTRUE(Typing$amr_enabled)) {
          Typing$amr_organism
        } else {
          NA_character_
        }
        # A database with no scheme overview leaves the locus count unknown, so
        # completeness stays NA rather than being derived from nothing.
        locus_count <- Typing$scheme_context$cg_locus_count
        if (is.null(locus_count)) {
          locus_count <- NA_real_
        }

        # What became of each step for this isolate. Without it a NULL column
        # is ambiguous: a step that was never part of the run, one that ran and
        # returned nothing, and one that failed all read the same, while the
        # run-level fields around them (scheme, tool versions) are filled in
        # either way. Left NA mid-run, when a step may simply not have reported
        # yet, and settled on the closing sweep.
        step_status <- function(enabled, observed, unfinished) {
          if (!isTRUE(enabled)) {
            "skipped"
          } else if (!is.na(observed)) {
            observed
          } else if (retry) {
            unfinished
          } else {
            NA_character_
          }
        }

        for (strain in touched) {
          i <- match(strain, results$strain)
          # "screening" is a state the log passes through, never one to record.
          amr_observed <- results$amr_status[i]
          if (
            !is.na(amr_observed) && !(amr_observed %in% c("done", "failed"))
          ) {
            amr_observed <- NA_character_
          }
          # The digest read is inside the guard with the write it feeds: both
          # touch the database pyMLST is writing, and a row assembled from a
          # failed read would record NA digests as if the isolate had none.
          stored <- tryCatch(
            store_provenance(
              db_path(),
              strain,
              c(
                Typing$scheme_context,
                genome_hash_row(db_path(), strain),
                list(
                  run_id = if (is.null(Typing$log_file)) {
                    NA_character_
                  } else {
                    basename(Typing$log_file)
                  },
                  elapsed_seconds = results$elapsed[i],
                  phylotrace_version = APP_VERSION,
                  cg_identity = or_default(input$identity, CG_IDENTITY_DEFAULT),
                  cg_coverage = or_default(input$coverage, CG_COVERAGE_DEFAULT),
                  cg_loci_found = results$found[i],
                  cg_alleles_added = results$added[i],
                  cg_partial_genes = results$partial[i],
                  cg_filled_genes = results$filled[i],
                  cg_removed_genes = results$removed[i],
                  cg_completeness = if (!is.na(results$found[i])) {
                    cg_completeness(
                      results$found[i],
                      results$removed[i],
                      locus_count
                    )
                  } else {
                    NA_real_
                  },
                  cla_status = step_status(
                    Typing$cla_enabled,
                    results$cla_status[i],
                    "failed"
                  ),
                  cla_scheme = cla_field("scheme"),
                  cla_scheme_version = cla_field("version"),
                  cla_alembic_version = cla_alembic(),
                  cla_repository = cla_field("repository"),
                  cla_identity = or_default(
                    input$cla_identity,
                    CLA_IDENTITY_DEFAULT
                  ),
                  cla_coverage = or_default(
                    input$cla_coverage,
                    CLA_COVERAGE_DEFAULT
                  ),
                  amr_status = step_status(
                    Typing$amr_enabled,
                    amr_observed,
                    "incomplete"
                  ),
                  amr_organism = amr_organism,
                  amr_point_mutations = if (isTRUE(Typing$amr_enabled)) {
                    as.integer(!is.na(amr_organism))
                  } else {
                    NA_integer_
                  },
                  amr_elements = results$amr_elements[i],
                  amr_abritamr_version = amr_meta$abritamr_version,
                  amr_amrfinder_version = amr_meta$amrfinder_version,
                  amr_amrfinder_db_version = amr_meta$amrfinder_db_version,
                  pymlst_version = tools$pymlst,
                  blat_version = tools$blat,
                  mafft_version = tools$mafft
                )
              )
            ),
            error = or_log("Storing the typing provenance", FALSE)
          )
          if (isTRUE(stored)) {
            persisted$done$prov <- union(persisted$done$prov, strain)
          }
        }
      }

      invisible(NULL)
    }

    # Non-reactive mirror of the live typing process. onSessionEnded() runs
    # outside the reactive context (it cannot read Typing$proc), so we keep a
    # plain handle here to guarantee the process tree is killed when the app
    # window closes - otherwise pymlst is orphaned and keeps the database
    # locked, breaking the next launch.
    live_proc <- NULL
    # Non-reactive mirror of this run's interim claMLST DB path, for the same
    # out-of-reactive-context cleanup on window close.
    live_cla_db <- NULL
    # Non-reactive mirror of this run's AMR output dir, cleaned up the same way.
    live_amr_out <- NULL
    session$onSessionEnded(function() {
      stop_genome_check(chk$job)
      if (!is.null(live_proc) && live_proc$is_alive()) {
        log_typing("Session ended: killing orphaned typing process")
        # expected: the process may have ended by itself
        tryCatch(live_proc$kill_tree(), error = function(e) NULL)
      }
      cleanup_cla_db(live_cla_db)
      cleanup_amr_out(live_amr_out)
    })

    # Reset server reactives on session reset
    observeEvent(
      session_reset(),
      {
        if (!is.null(Typing$proc) && Typing$proc$is_alive()) {
          log_typing("Killing live process on reset")
          Typing$terminated <- TRUE
          # expected: the process may have ended by itself
          tryCatch(Typing$proc$kill_tree(), error = function(e) NULL)
        }
        stop_genome_check(chk$job)
        chk$job <- NULL
        live_proc <<- NULL
        cleanup_cla_db(live_cla_db)
        live_cla_db <<- NULL
        cleanup_amr_out(live_amr_out)
        live_amr_out <<- NULL
        Typing$genome_input <- NULL
        Typing$files <- character(0)
        Typing$strains <- character(0)
        Typing$queued_files <- character(0)
        Typing$queued_strains <- character(0)
        Typing$excluded_strains <- character(0)
        Typing$proc <- NULL
        Typing$log_file <- NULL
        Typing$cla_db <- NULL
        Typing$cla_scheme <- NULL
        Typing$cla_alembic <- NULL
        Typing$amr_out <- NULL
        Typing$cla_enabled <- FALSE
        Typing$amr_enabled <- FALSE
        Typing$amr_organism <- NA_character_
        Typing$status <- "idle"
        Typing$results <- NULL
        Typing$terminated <- FALSE
        Typing$refresh <- 0L
        reset_persisted()
        log_text("")
        updateProgressBar(
          session,
          "progress",
          value = 0,
          total = 1,
          status = "primary"
        )
        runjs(sprintf(
          "var el = document.getElementById('%s'); if (el) el.classList.remove('is-animating');",
          ns("progress")
        ))
        runjs(sprintf(
          "(function(){
           var acc = document.getElementById('%s');
           if (!acc) return;
           var item = acc.querySelector('[data-value=\"Selected Genomes\"]');
           if (!item) return;
           var btn = item.querySelector('.accordion-button.collapsed');
           if (btn) btn.click();
         })();",
          ns("typing_accordion")
        ))
      },
      ignoreInit = TRUE
    )

    # Condition helper
    or_default <- function(x, default) {
      if (is.null(x) || length(x) != 1 || is.na(x)) default else x
    }

    # Valid db checker reactive
    valid_db <- reactive({
      path <- db_path()
      !is.null(path) &&
        length(path) == 1 &&
        is.character(path) &&
        !is.na(path) &&
        file.exists(path)
    })

    # A selection (file or folder) resolves to the genome_input handed to the
    # typing script plus the ordered list of assemblies / strain names it will
    # produce (strain name = file name without extension, as in loop-pymlst.sh).
    set_selection <- function(path) {
      is_dir <- dir.exists(path)
      # The slash tells an issue report that the last part is a folder.
      logged <- if (is_dir) paste0(path, "/") else path
      if (identical(Typing$status, "running")) {
        log_typing("Selection ignored: run in progress", logged)
        return(invisible())
      }

      files <- if (is_dir) {
        list.files(
          path,
          pattern = genome_pattern,
          full.names = TRUE,
          ignore.case = TRUE
        )
      } else {
        path
      }

      log_typing(
        if (is_dir) "Folder selected" else "File selected",
        sprintf("%d genome(s) | %s", length(files), logged)
      )

      Typing$genome_input <- path
      Typing$files <- files
      Typing$strains <- sub("\\.[^.]*$", "", basename(files))
      Typing$excluded_strains <- character(0)
      Typing$results <- NULL
      log_text("")
      updateProgressBar(
        session,
        "progress",
        value = 0,
        total = 1,
        status = "primary"
      )

      # A fresh pick from either the file or folder chooser goes through here,
      # so open "Selected Genomes" right where the new selection lands instead
      # of leaving the user to notice the summary badge changed while whatever
      # panel they had open (e.g. Results, from a previous run) stays shown.
      runjs(sprintf(
        "(function(){
           var acc = document.getElementById('%s');
           if (!acc) return;
           var item = acc.querySelector('[data-value=\"Selected Genomes\"]');
           if (!item) return;
           var btn = item.querySelector('.accordion-button.collapsed');
           if (btn) btn.click();
         })();",
        ns("typing_accordion")
      ))
    }

    # Genome file and folder choosers.
    picked_file <- file_dialog$server(
      "genome_file",
      mode = "file",
      title = "Choose a genome assembly",
      pattern = genome_pattern
    )
    picked_dir <- file_dialog$server(
      "genome_dir",
      mode = "dir",
      title = "Choose a folder of assemblies",
      pattern = genome_pattern,
      hint = "Every .fasta, .fa and .fna file in the chosen folder is typed."
    )

    observeEvent(picked_file(), {
      path <- picked_file()
      req(length(path) == 1L, file.exists(path))
      set_selection(path)
    })

    observeEvent(picked_dir(), {
      path <- picked_dir()
      req(length(path) == 1L, dir.exists(path))
      set_selection(path)
    })

    # Strains already in the loaded database; re-queried after each run so the
    # selection table's "Already present" flags stay current. Also on any change
    # to the isolate pool from elsewhere - removing isolates in the Database
    # Browser used to leave this list claiming they were still present, so a
    # re-type of a removed isolate was flagged as a duplicate that no longer was.
    # Staged (imported, not merged) isolate names count too: pyMLST would accept
    # one, but distance calculations would then read both as one profile.
    existing <- reactive({
      Typing$refresh
      db_events$depend(db_rev, "isolates", "staged")
      guard_db_read(
        "Loading the isolate list",
        union(existing_strains(db_path()), staged_isolate_names(db_path()))
      )
    })

    # The classical MLST scheme stored in the loaded database, NULL without one.
    cla_scheme_stored <- reactive({
      req(valid_db())
      db_events$depend(db_rev, "schema")
      guard_db_read("Loading the MLST scheme", mlst_scheme_info(db_path()))
    })

    # One muted line under a step header: what the step types against and a
    # key figure or two. It stays one line, ellipsized, with the full text in
    # the tooltip; providers, versions and loci go in the step's info dialog.
    step_summary <- function(..., class = NULL) {
      text <- paste(c(...), collapse = " \u00b7 ")
      div(
        class = paste("typing-step-summary text-muted small", class),
        title = text,
        text
      )
    }

    # Scheme name for the sidebar. Some stored names repeat their leading
    # phrase ("Escherichia spp Escherichia spp MLST"); the repeat is dropped.
    cla_label <- function(info) {
      name <- trimws(info$name %||% "")
      if (!nzchar(name)) {
        return("Classical MLST scheme")
      }
      sub("^(.+?)\\s+\\1(\\s|$)", "\\1\\2", name, perl = TRUE)
    }

    # Names the stored scheme, or links to where one can be added.
    output$cla_scheme_status <- renderUI({
      info <- cla_scheme_stored()
      if (is.null(info)) {
        return(div(
          class = "typing-scheme-status is-missing",
          icon("circle-info"),
          span(
            "No classical MLST scheme in this database. ",
            actionLink(ns("open_scheme_setup"), "Set one up")
          )
        ))
      }
      step_summary(
        cla_label(info),
        sprintf("%d loci", length(info$loci)),
        sprintf("%s STs", format(as.integer(info$profiles), big.mark = ","))
      )
    })

    # Classical MLST starts collapsed on a database without a scheme: its
    # thresholds do nothing there, and the panel's one line still says why and
    # links to Scheme Setup. The user can open it again. Sent only when the
    # database, its scheme state or the mounted sidebar changes, so an
    # unrelated schema bump never undoes a toggle the user made. ui_mounted
    # matters because the sidebar is re-inserted on every database load and
    # arrives open (its static state); a message sent before then is lost.
    cla_panel_state <- reactiveVal(NULL)
    observe({
      key <- list(db_path(), !is.null(cla_scheme_stored()), ui_mounted())
      if (identical(key, isolate(cla_panel_state()))) {
        return()
      }
      cla_panel_state(key)
      if (key[[2]]) {
        accordion_panel_open("steps", "Classical MLST")
      } else {
        accordion_panel_close("steps", "Classical MLST")
      }
    })

    # Total loci in the loaded scheme (denominator of the completeness metric).
    scheme_total <- reactive({
      guard_db_read("Loading the scheme", scheme_size(db_path()))
    })

    # The cgMLST scheme's stored description (scheme_overview), NULL without.
    cg_overview <- reactive({
      req(valid_db())
      db_events$depend(db_rev, "schema")
      guard_db_read("Loading the scheme", load_db_scheme_overview(db_path()))
    })

    # cgMLST scheme name; databases imported without a stored name fall back
    # to genus and species.
    cg_label <- function(overview) {
      name <- overview_value(overview, "Name")
      if (!is.na(name)) {
        return(name)
      }
      taxon <- na.omit(c(
        overview_value(overview, "Genus"),
        overview_value(overview, "Species")
      ))
      if (length(taxon)) {
        paste(paste(taxon, collapse = " "), "cgMLST")
      } else {
        "cgMLST scheme"
      }
    }

    # Scheme name and size (the completeness metric's denominator).
    output$scheme_info <- renderUI({
      total <- scheme_total()
      if (is.na(total) || total == 0) {
        return(div(
          class = "typing-scheme-status is-missing",
          icon("circle-info"),
          span("The cgMLST scheme size could not be read from this database.")
        ))
      }
      step_summary(
        cg_label(cg_overview()),
        sprintf("%s loci", format(total, big.mark = ","))
      )
    })

    # Organism AMRFinderPlus screens point mutations for, NA for genes only.
    amr_organism <- reactive({
      req(valid_db())
      db_events$depend(db_rev, "schema")
      guard_db_read("Loading the AMR settings", db_amr_organism(db_path()))
    })

    # Reference database and organism; greyed out while screening is off.
    output$amr_info <- renderUI({
      organism <- amr_organism()
      step_summary(
        "AMRFinderPlus",
        if (is.na(organism)) {
          "genes only (no point mutations)"
        } else {
          paste(gsub("_", " ", organism), "(+ point mutations)")
        },
        class = if (!isTRUE(input$run_amr)) "is-off"
      )
    })

    # In-depth explanation for one sidebar step, opened by its info button
    # (see step_panel). A modal rather than a tooltip since the explanation is
    # longer than a hover bubble comfortably holds; `.info-modal` (main.scss) is
    # the same "large tooltip" style already used elsewhere in the app (e.g.
    # visualization_plot.R's missing-values help).
    step_info_modal <- function(title, ...) {
      showModal(div(
        class = "info-modal",
        modalDialog(
          title = title,
          tags$dl(...),
          easyClose = TRUE,
          footer = modalButton("Close")
        )
      ))
    }

    # "Label: value" lines for a dialog's scheme / database entry; unknown
    # values (NA or empty) are left out.
    detail_lines <- function(...) {
      rows <- c(...)
      rows <- rows[!is.na(rows) & nzchar(rows)]
      tags$dd(lapply(names(rows), function(key) {
        div(tags$strong(paste0(key, ": ")), rows[[key]])
      }))
    }

    observeEvent(input$info_genome, {
      step_info_modal(
        "Genome input",
        tags$dt("Supported formats"),
        tags$dd("Assembled genomes as .fasta, .fa or .fna files."),
        tags$dt("Single file or folder"),
        tags$dd(
          "Pick one assembly, or a folder - scanned non-recursively - of",
          "several."
        ),
        tags$dt("Duplicate detection"),
        tags$dd(
          "Genomes already in the database - matched by strain name, the",
          "file name without extension - are detected automatically and",
          "skipped."
        ),
        tags$dt("Pipeline"),
        tags$dd(
          "Every selected genome then runs the three steps below, in order."
        )
      )
    })

    observeEvent(input$info_cgmlst, {
      step_info_modal(
        "cgMLST",
        tags$dt("Scheme"),
        {
          overview <- tryCatch(cg_overview(), error = or_log("Reading the cgMLST scheme"))
          total <- scheme_total()
          detail_lines(
            "Name" = cg_label(overview),
            "Source" = overview_value(overview, "Database"),
            "Loci" = if (!is.na(total) && total > 0) {
              format(total, big.mark = ",")
            },
            "Version" = overview_value(overview, "Version"),
            "Imported" = overview_value(overview, "Imported")
          )
        },
        tags$dt("Allele calling"),
        tags$dd(
          "Each genome is BLAT-searched against the loaded scheme and added",
          "via wgMLST add."
        ),
        tags$dt("Min. identity"),
        tags$dd(
          "Minimum sequence identity for BLAT to call a locus: the fraction",
          "of identical bases between the assembly and the reference allele",
          "(-minIdentity). Raise it for stricter matches; lower it to recover",
          "more divergent alleles."
        ),
        tags$dt("Min. coverage"),
        tags$dd(
          "Minimum fraction of a reference locus the alignment must span to",
          "keep a hit (aligned length / locus length). Hits below this are",
          "discarded; partial hits above it are aligned and gap-filled."
        ),
        tags$dt("Result columns"),
        tags$dd(
          "Drives the cgMLST, Loci found, Alleles added, Partial, Filled,",
          "Removed and Completeness columns in Typing Results."
        )
      )
    })

    observeEvent(input$info_mlst, {
      step_info_modal(
        "Classical MLST",
        tags$dt("Scheme"),
        {
          info <- tryCatch(cla_scheme_stored(), error = or_log("Reading the MLST scheme"))
          if (is.null(info)) {
            tags$dd("None stored in this database yet.")
          } else {
            detail_lines(
              "Name" = info$name %||% NA_character_,
              "Provider" = info$source_label %||% "user-supplied",
              "Version" = info$version %||% NA_character_,
              "Loci" = paste(info$loci, collapse = ", "),
              "Sequence types" = format(
                as.integer(info$profiles),
                big.mark = ","
              )
            )
          }
        },
        tags$dd(
          "Its profile table and allele sequences are imported from files",
          "when the database is created or later under Database > MLST",
          "Overview > Scheme Setup."
        ),
        tags$dt("Sequence Type"),
        tags$dd(
          "Derived per genome right after allele calling (claMLST search).",
          "A number is shown only when exactly one ST matches; otherwise the",
          "profile is flagged Novel, Partial or Ambiguous. Where a scheme",
          "records a locus as absent (allele 0, e.g. pstS in Enterococcus",
          "faecium), the ST is read from its profile table and shown starred."
        ),
        tags$dt("Min. identity / Min. coverage"),
        tags$dd(
          "The same BLAT cutoffs as cgMLST, but for the seven classical loci",
          "and set separately - pyMLST itself defaults this search to a looser",
          "identity (0.9) than allele calling (0.95). Each locus is sought from",
          "one fixed reference allele, so a locus whose reference happens to be",
          "divergent can miss a strict cutoff and be reported uncalled while",
          "the other six type normally. A looser cutoff only affects whether a",
          "locus is found at all: the allele number still comes from an exact",
          "sequence match, so it cannot produce a wrong allele - an unmatched",
          "hit is reported as a new allele instead."
        ),
        tags$dt("When it's skipped"),
        tags$dd(
          "No classical MLST is attempted while the database carries no",
          "classical MLST scheme."
        )
      )
    })

    observeEvent(input$info_amr, {
      step_info_modal(
        "AMR screening",
        tags$dt("Reference database"),
        {
          organism <- tryCatch(
            amr_organism(),
            error = or_log("Reading the AMR organism", NA_character_)
          )
          versions <- last_amr_versions(db_path())
          detail_lines(
            "Database" = "NCBI AMRFinderPlus (via abritamr)",
            "Point mutations" = if (is.na(organism)) {
              "genes only (no supported organism)"
            } else {
              gsub("_", " ", organism)
            },
            "Database version (last run)" = versions$db,
            "AMRFinderPlus version (last run)" = versions$amrfinder,
            "abritamr version (last run)" = versions$abritamr
          )
        },
        tags$dd(
          "Matches are looked up against NCBI's curated reference gene",
          "database, so hits come back as standardised gene names rather than",
          "raw sequence matches. Versions are known once a screen has run."
        ),
        tags$dt("Screening"),
        tags$dd(
          "Runs last, after cgMLST and classical MLST, with abritamr /",
          "AMRFinderPlus."
        ),
        tags$dt("Detected elements"),
        tags$dd(
          "Acquired resistance genes, virulence factors and stress/metal",
          "elements. Resistance point mutations are added for the organism",
          "chosen when the database was set up."
        ),
        tags$dt("Storage"),
        tags$dd(
          "Results are stored in the database (amr_results / amr_summary)."
        )
      )
    })

    # Split of the current selection into what a Start click would actually
    # process. Shared by the accordion header badges and the caption above the
    # table so the two can never disagree.
    selection_split <- reactive({
      n_total <- length(Typing$strains)
      is_present <- Typing$strains %in% existing()
      is_excluded <- Typing$strains %in% Typing$excluded_strains & !is_present
      is_repeat <- later_duplicate(Typing$strains, is_present | is_excluded)
      list(
        total = n_total,
        present = sum(is_present) + sum(is_repeat),
        excluded = sum(is_excluded),
        typed = n_total - sum(is_present) - sum(is_excluded) - sum(is_repeat)
      )
    })

    # Selected Genomes accordion header summary, phrased as outcomes rather than
    # file properties (see build_selection_df).
    output$selection_summary <- renderUI({
      s <- selection_split()
      if (s$total == 0) {
        return(NULL)
      }
      tags$span(
        class = "typing-accordion-summary",
        tags$span(
          class = "badge text-bg-success",
          paste(s$typed, "to type")
        ),
        if (s$present > 0) {
          tags$span(
            class = "badge text-bg-warning",
            paste(s$present, "skipped")
          )
        },
        if (s$excluded > 0) {
          tags$span(
            class = "badge text-bg-dark",
            paste(s$excluded, "excluded")
          )
        }
      )
    })
    outputOptions(output, "selection_summary", suspendWhenHidden = FALSE)

    # One plain sentence above the table saying what Start will do, so the
    # question "are the duplicates included or not?" is answered without having
    # to infer it from per-row badges.
    output$selection_caption <- renderUI({
      s <- selection_split()
      if (s$total == 0) {
        return(NULL)
      }
      parts <- c(
        if (s$present > 0) {
          sprintf(
            "%d skipped (isolate name already in this database)",
            s$present
          )
        },
        if (s$excluded > 0) sprintf("%d excluded by you", s$excluded)
      )
      div(
        class = "typing-selection-caption",
        sprintf(
          "%d of %d selected file%s will be typed",
          s$typed,
          s$total,
          if (s$total == 1) "" else "s"
        ),
        if (length(parts)) {
          sprintf(" - %s.", paste(parts, collapse = ", "))
        } else {
          "."
        }
      )
    })
    outputOptions(output, "selection_caption", suspendWhenHidden = FALSE)

    # Badge on the "Duplicate Check" tab title: how many of the last check's
    # files were skipped, so a skip stays visible after its toast has
    # auto-dismissed without having to open the panel.
    output$duplicate_advisories_badge <- renderUI({
      rep <- Typing$dup_report
      if (is.null(rep) || nrow(rep) == 0) {
        return(NULL)
      }
      n_skipped <- sum(rep$status != typeable_status)
      n_same <- sum(rep$status == typeable_status & !is.na(rep$other))
      tags$span(
        class = "typing-accordion-summary",
        if (n_skipped > 0) {
          tags$span(
            class = "badge text-bg-warning",
            paste(n_skipped, "skipped")
          )
        },
        if (n_same > 0) {
          tags$span(
            class = "badge text-bg-secondary",
            paste(n_same, "same assembly")
          )
        }
      )
    })
    outputOptions(
      output,
      "duplicate_advisories_badge",
      suspendWhenHidden = FALSE
    )

    # Spells out the two independent things this panel reports, so "duplicate"
    # is never left to mean whichever of them the reader assumed.
    output$duplicate_advisories_caption <- renderUI({
      rep <- Typing$dup_report
      if (is.null(rep) || nrow(rep) == 0) {
        return(NULL)
      }
      div(
        class = "typing-selection-caption",
        tags$p(
          class = "mb-1",
          tags$strong("Isolate name"),
          " already in the database: the file is skipped."
        ),
        tags$p(
          class = "mb-0",
          tags$strong("Identical assembly"),
          " stored under another name: the file is still typed."
        )
      )
    })
    outputOptions(
      output,
      "duplicate_advisories_caption",
      suspendWhenHidden = FALSE
    )

    # TRUE once the last check produced something to report. Mirrors
    # results_initialized so the structural render below fires on the same
    # transitions the results table does, and no more often.
    dup_report_initialized <- reactiveVal(FALSE)
    observe({
      rep <- Typing$dup_report
      has <- !is.null(rep) && nrow(rep) > 0
      if (!identical(has, isolate(dup_report_initialized()))) {
        dup_report_initialized(has)
      }
    })

    # Everything the last check found worth reporting, one row per file, with
    # the outcome stated outright rather than implied by a classifier name.
    # Structural render only, on the same terms as results_table: it fires when
    # the report appears (initialized flips TRUE) and on reset (flips FALSE).
    # Data goes through replaceData below, which preserves scroll position.
    output$duplicate_advisories_table <- renderDT({
      render_info("output$duplicate_advisories_table")

      if (!dup_report_initialized()) {
        return(pane_datatable(
          data.frame(
            " " = "No duplicates found. Genomes are checked when typing starts.",
            check.names = FALSE
          ),
          rownames = FALSE,
          selection = "none",
          options = list(dom = "t", ordering = FALSE)
        ))
      }

      pane_datatable(
        isolate(build_dup_report_df(Typing$dup_report)),
        container = dup_report_header,
        rownames = FALSE,
        escape = FALSE,
        selection = "none",
        options = list(
          dom = "t",
          paging = FALSE,
          ordering = FALSE,
          initComplete = header_tooltips
        )
      )
    })

    dup_report_proxy <- dataTableProxy(
      "duplicate_advisories_table",
      session = session
    )

    # Push report updates without a full re-render, same as the results table.
    observe({
      rep <- Typing$dup_report
      req(!is.null(rep), nrow(rep) > 0)
      replaceData(
        dup_report_proxy,
        build_dup_report_df(rep),
        resetPaging = FALSE,
        rownames = FALSE
      )
    })

    outputOptions(
      output,
      "duplicate_advisories_table",
      suspendWhenHidden = FALSE
    )

    # Enable/disable controls based on current status.
    # While running: lock the file/folder pickers and the parameter inputs.
    # Terminate mirrors the running state; Start requires a valid ready state.
    observe({
      # "checking" is the pre-run hashing phase - it owns the queue just like a
      # live run, so it locks the same controls and keeps Terminate live.
      running <- identical(Typing$status, "running") ||
        identical(Typing$status, "checking")
      ready <- isTRUE(valid_db()) &&
        length(Typing$strains) > 0 &&
        !running
      toggleState("start", condition = ready)
      toggleState("terminate", condition = running)

      if (running) {
        disable("genome_file-open")
        addClass("genome_file-open", "custom-disable")
        disable("genome_dir-open")
        addClass("genome_dir-open", "custom-disable")
        disable("identity")
        disable("coverage")
        disable("cla_identity")
        disable("cla_coverage")
        disable("run_amr")
      } else {
        enable("genome_file-open")
        removeClass("genome_file-open", "custom-disable")
        enable("genome_dir-open")
        removeClass("genome_dir-open", "custom-disable")
        enable("identity")
        enable("coverage")
        enable("cla_identity")
        enable("cla_coverage")
        enable("run_amr")
      }
    })

    # Exclude / include act on the rows ticked in the selection table, so they
    # stay dead until something is ticked (and while a run owns the queue). Kept
    # apart from the observer above so ticking a row does not re-send that whole
    # block of enable/disable messages for the sidebar on every click.
    observe({
      running <- identical(Typing$status, "running") ||
        identical(Typing$status, "checking")
      picked <- !running && length(input$selection_table_rows_selected) > 0
      toggleState("exclude_selected", condition = picked)
      toggleState("include_selected", condition = picked)
      toggleState(
        "select_all",
        condition = !running && length(Typing$strains) > 0
      )
      toggleState("select_none", condition = picked)
    })

    # Builds the display data frame for the Selected Genomes table. Called by
    # both the initial renderDT and the live replaceData observer so the column
    # structure is always identical.
    build_selection_df <- function(
      files,
      strains,
      results,
      existing_strains,
      excluded_strains
    ) {
      # The name is what decides whether a file can be typed at all (pyMLST
      # rejects a name already in the database), so this verdict is honest
      # before any hashing has happened - which is exactly why it is stated as
      # an outcome ("Will be typed" / "Name in database") rather than as a
      # property of the file ("New" / "Already present"). Which files a Start
      # click will actually process must be readable off this table.
      is_present <- strains %in% existing_strains
      # Manually excluded strains are dropped from the queue same as
      # already-present ones; the database's verdict wins if both apply.
      is_excluded <- strains %in% excluded_strains & !is_present
      # Two files in one selection can carry the same isolate name (A.fasta and
      # A.fa). Only the first is typed, so say so here rather than let the rest
      # come back as duplicates of it (PB-112).
      is_repeat <- later_duplicate(strains, is_present | is_excluded)
      if (!is.null(results) && nrow(results) > 0) {
        status_map <- setNames(results$status, results$strain)
        statuses <- status_map[strains]
        statuses[is.na(statuses)] <- "Pending"
        # Skipped genomes never reach the run, so they never appear in
        # `results`; keep their flag rather than showing "Pending".
        statuses[is_present] <- "Name in database"
        statuses[is_excluded] <- "Excluded"
        statuses[is_repeat] <- "Name repeated"
      } else {
        statuses <- ifelse(
          is_present,
          "Name in database",
          ifelse(
            is_excluded,
            "Excluded",
            ifelse(is_repeat, "Name repeated", "Will be typed")
          )
        )
      }
      # `status_map[strains]` yields NA-named elements for any selected strain
      # absent from `results` (e.g. already-present genomes excluded from the
      # queue). Those NA names would propagate into data.frame() as row names and
      # trigger "row names contain missing values", so drop the names - the table
      # is rendered with rownames = FALSE regardless.
      data.frame(
        File = htmlEscape(basename(files)),
        Status = unname(vapply(statuses, status_badge, character(1))),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }

    # TRUE while at least one file is selected; updated only when the
    # presence of files changes so renderDT is not re-triggered by polling.
    selection_has_files <- reactiveVal(FALSE)
    observe({
      has <- length(Typing$files) > 0
      if (!identical(has, isolate(selection_has_files()))) {
        selection_has_files(has)
      }
    })
    # Whether the selection is long enough to page; a change re-renders.
    selection_paged <- reactiveVal(FALSE)
    observe({
      selection_paged(length(Typing$files) > table_page_min)
    })

    # Structural render only — fires when files appear or disappear.
    # All data reads are wrapped in isolate() so 700 ms polling ticks don't
    # cause a full re-render; live status updates are pushed via replaceData.
    output$selection_table <- renderDT({
      render_info("output$selection_table")
      selection_paged()

      if (!selection_has_files()) {
        return(pane_datatable(
          data.frame(" " = "No genomes selected yet.", check.names = FALSE),
          rownames = FALSE,
          selection = "none",
          options = list(dom = "t", ordering = FALSE)
        ))
      }

      pane_datatable(
        isolate(
          build_selection_df(
            Typing$files,
            Typing$strains,
            Typing$results,
            existing(),
            Typing$excluded_strains
          )
        ),
        rownames = FALSE,
        escape = FALSE,
        # Rows are selected here only as a picker for the Exclude/Include
        # buttons below - the actual exclusion state lives in
        # Typing$excluded_strains and is reflected via the Status column.
        selection = list(mode = "multiple", target = "row"),
        options = c(
          paging_options(length(isolate(Typing$files))),
          list(ordering = FALSE)
        )
      )
    })

    selection_proxy <- dataTableProxy("selection_table", session = session)

    # Push status updates in-place so the accordion body's scroll position
    # is preserved across polling ticks and post-run refreshes.
    observe({
      req(selection_has_files())
      replaceData(
        selection_proxy,
        build_selection_df(
          Typing$files,
          Typing$strains,
          Typing$results,
          existing(),
          Typing$excluded_strains
        ),
        resetPaging = FALSE,
        rownames = FALSE
      )
    })

    # Exclude / include the rows currently picked in the selection table.
    # Picking is a plain row click (mode = "multiple"); the buttons commit that
    # pick into Typing$excluded_strains and clear it so the next click starts
    # fresh.
    observeEvent(input$exclude_selected, {
      rows <- input$selection_table_rows_selected
      req(length(rows))
      log_typing("Excluding strains", sprintf("%d row(s)", length(rows)))
      Typing$excluded_strains <- union(
        Typing$excluded_strains,
        Typing$strains[rows]
      )
      selectRows(selection_proxy, NULL)
    })

    observeEvent(input$include_selected, {
      rows <- input$selection_table_rows_selected
      req(length(rows))
      log_typing("Re-including strains", sprintf("%d row(s)", length(rows)))
      Typing$excluded_strains <- setdiff(
        Typing$excluded_strains,
        Typing$strains[rows]
      )
      selectRows(selection_proxy, NULL)
    })

    # Row-picker helpers: tick every row / clear the tick, independent of the
    # Exclude/Include commit step above.
    observeEvent(input$select_all, {
      selectRows(selection_proxy, seq_along(Typing$strains))
    })

    observeEvent(input$select_none, {
      selectRows(selection_proxy, NULL)
    })

    # Live log
    output$log <- renderText({
      text <- log_text()
      if (!nzchar(text)) "No typing run yet." else text
    })

    # Status line under the progress bar. Reports the module's whole run
    # status - idle, failed-to-start, terminated, complete, or (while running)
    # the live strain / phase - so this one line replaces the sidebar's old
    # standalone status badge; it always renders some text so the line never
    # goes blank and collapses the layout under it.
    #
    # Genomes are processed strictly one at a time, and within a genome the
    # three analyses run in sequence, so exactly one (strain, phase) pair is
    # live at any moment. Reporting only `status == "Running"` used to leave the
    # line blank for most of a genome's run time: that status covers allele
    # calling alone, and the strain flips to its final cgMLST outcome as soon as
    # the AMR sentinel appears - so the line vanished for the whole classical
    # MLST + AMR screening stretch, which is by far the longest part.
    #
    # The phases are read back off the same per-strain log state the results
    # table uses, most-advanced first:
    #   AMR screening   - the strain's "AMR: screening" sentinel is out
    #   Classical MLST  - `wgMLST add` exited cleanly (`cg_done`) but
    #                     the section has not been closed out yet
    #   Allele calling  - the section is open and cgMLST is still working
    output$status_line <- renderText({
      results <- Typing$results
      # Pre-run hashing phase. Static text on purpose: the progress bar already
      # counts genomes as they are checked, so there is no need to re-render this
      # line (and re-flush the module) on every genome in the loop.
      if (identical(Typing$status, "checking")) {
        return("Checking genomes ...")
      }
      if (identical(Typing$status, "terminated")) {
        return("Run terminated.")
      }
      # The process failed before any genome could start, so there is no
      # per-strain phase to read back - report the run-level outcome directly.
      if (identical(Typing$status, "failed")) {
        return("Typing failed to start.")
      }
      if (is.null(results) || nrow(results) == 0) {
        return("Idle")
      }

      screening <- which(
        !is.na(results$amr_status) & results$amr_status == "screening"
      )
      running <- which(results$status == "Running")

      if (length(screening)) {
        return(paste("AMR screening:", results$strain[screening[1]]))
      }
      if (length(running)) {
        i <- running[1]
        phase <- if (isTRUE(Typing$cla_enabled) && isTRUE(results$cg_done[i])) {
          "Classical MLST"
        } else {
          "Allele calling"
        }
        return(paste0(phase, ": ", results$strain[i]))
      }
      if (identical(Typing$status, "done")) {
        return("All genomes processed.")
      }
      # Nothing is running (idle): no phase to report.
      if (!identical(Typing$status, "running")) {
        return("Idle")
      }
      # No phase is live. Either the script has not reached the first genome yet
      # - it is still building this run's classical MLST reference database
      # from the stored scheme and reading tool versions - or it is between two
      # genomes.
      if (all(results$status == "Pending")) {
        "Preparing run ..."
      } else {
        "Starting next genome ..."
      }
    })

    # Builds the display data frame for the results table. Kept as a local
    # function so both the initial renderDT and the live replaceData observer
    # produce identical column structure.
    build_results_df <- function(
      results,
      total,
      cla_on = FALSE,
      amr_on = FALSE
    ) {
      dash <- function(x) ifelse(is.na(x), "—", as.character(x))

      cg_done <- if ("cg_done" %in% names(results)) {
        results$cg_done
      } else {
        rep(FALSE, nrow(results))
      }

      # The three analyses run strictly in sequence within a strain's section of
      # the log (allele calling, then classical MLST, then AMR screening), so a
      # step that has produced no result yet is queued behind the ones before it
      # rather than finished: TRUE while this strain is still working.
      in_flight <- results$status %in% c("Pending", "Running")

      # Report the cgMLST outcome as soon as it is actually known (see
      # cg_outcome): otherwise cgMLST and MLST both sit at "Running", which reads
      # as two steps running at once. The same verdict decides when a strain's
      # results may be written to the mother database.
      cg_status <- cg_outcome(results)

      # Completeness (loci called / scheme size) is a metric of allele calling
      # alone, so it is filled once allele calling is done - in step with the
      # cgMLST outcome and the other allele-calling columns - rather than being
      # held back until the whole strain, AMR screen included, has finished.
      completeness <- cg_completeness(results$found, results$removed, total)
      completeness[cg_status != "Added"] <- NA_real_

      # `claMLST search` is a single call that prints nothing until it returns
      # the ST, so classical MLST has no progress output to key off. Its state is
      # read off the steps around it instead: queued while allele calling is
      # still going, running once allele calling hit its DONE line, and over once
      # the strain has settled or the step *behind* it has started - any AMR
      # sentinel means the search has already returned, whether or not it
      # returned anything usable.
      cla_state <- if (cla_on) {
        settled <- !in_flight | !is.na(results$amr_status)
        ifelse(settled, "", ifelse(cg_done, "Running", "Pending"))
      } else {
        rep("", nrow(results))
      }

      st_column <- if ("cla_status" %in% names(results)) {
        vapply(
          seq_len(nrow(results)),
          function(i) {
            st_cell(results$cla_status[i], results$st[i], cla_state[i])
          },
          character(1)
        )
      } else {
        htmlEscape(dash(results$st))
      }

      # AMR screening cell: a hit count once done, a live "screening …" badge
      # while abritamr runs, a failure flag, the queue state while the strain's
      # earlier steps are still running, or "—" when AMR was not run. The count
      # spans all detected elements (AMR + virulence + stress/metal).
      amr_cell <- function(status, n, pending) {
        if (is.null(status) || is.na(status)) {
          return(if (pending) status_badge("Pending") else "—")
        }
        switch(
          status,
          done = if (!is.na(n) && n > 0) {
            sprintf(
              '<span class="badge text-bg-success">%d hit%s</span>',
              n,
              if (n == 1L) "" else "s"
            )
          } else {
            '<span class="badge text-bg-secondary">None</span>'
          },
          screening = '<span class="badge text-bg-info">Screening …</span>',
          failed = '<span class="badge text-bg-danger">Failed</span>',
          "—"
        )
      }
      amr_column <- if ("amr_status" %in% names(results)) {
        vapply(
          seq_len(nrow(results)),
          function(i) {
            amr_cell(
              results$amr_status[i],
              results$amr_elements[i],
              amr_on && in_flight[i]
            )
          },
          character(1)
        )
      } else {
        rep("—", nrow(results))
      }

      # Strain names are assembly file names and can be long enough to crowd out
      # every other column, so they are clipped to a fixed width (see the
      # .pt-strain rule in main.scss) with the full name on hover.
      strain_names <- htmlEscape(results$strain, attribute = TRUE)
      strain_column <- sprintf(
        '<span class="pt-strain" title="%s">%s</span>',
        strain_names,
        strain_names
      )

      # Column names and their order must stay in step with `results_columns`,
      # which supplies the rendered header (labels, tooltips and width classes).
      data.frame(
        Strain = strain_column,
        cgMLST = vapply(
          seq_along(cg_status),
          function(i) cg_badge(cg_status[i], results$detail[i]),
          character(1)
        ),
        `Loci found` = dash(results$found),
        `Alleles added` = dash(results$added),
        Partial = dash(results$partial),
        Filled = dash(results$filled),
        Removed = dash(results$removed),
        Completeness = vapply(completeness, completeness_badge, character(1)),
        MLST = st_column,
        AMR = amr_column,
        Finished = dash(results$finished),
        Elapsed = vapply(results$elapsed, format_elapsed, character(1)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }

    # TRUE while results exist (typing has started or has run); updated only
    # when results transition NULL → non-NULL or back, so renderDT below is
    # not re-triggered by the 700 ms polling updates.
    results_initialized <- reactiveVal(FALSE)
    observe({
      has <- !is.null(Typing$results) && nrow(Typing$results) > 0
      if (!identical(has, isolate(results_initialized()))) {
        results_initialized(has)
      }
    })

    # Per-strain results — structural render only.
    # Fires when results are first seeded (results_initialized flips TRUE) to
    # build the correct column layout, and on reset (flips FALSE) to show the
    # placeholder. Must not re-run when the tab is shown again: a re-render
    # swaps the finished table for an empty one until its rows arrive, which
    # is a visible flicker (PB-97).
    # Live data is pushed via replaceData below, which preserves scroll
    # position.
    output$results_table <- renderDT({
      render_info("output$results_table")

      if (!results_initialized()) {
        return(pane_datatable(
          data.frame(" " = "No results yet.", check.names = FALSE),
          rownames = FALSE,
          selection = "none",
          options = list(dom = "t", ordering = FALSE)
        ))
      }

      pane_datatable(
        isolate(build_results_df(
          Typing$results,
          scheme_total(),
          Typing$cla_enabled,
          Typing$amr_enabled
        )),
        container = results_header,
        rownames = FALSE,
        escape = FALSE,
        selection = "none",
        options = c(
          paging_options(nrow(isolate(Typing$results))),
          list(
            ordering = FALSE,
            initComplete = results_init,
            drawCallback = results_draw
          )
        )
      )
    })

    # One line under the results table once a run has ended with failed
    # strains, so the cause is discoverable without hovering every row.
    output$results_failures <- renderUI({
      results <- Typing$results
      if (
        is.null(results) ||
          !nrow(results) ||
          !isTRUE(Typing$status %in% c("done", "terminated"))
      ) {
        return(NULL)
      }
      failed <- sum(results$status %in% c("Error", "Incompatible"))
      if (failed == 0) {
        return(NULL)
      }
      p(
        class = "text-muted small mb-0 px-3 pb-3",
        sprintf(
          "%d strain%s failed. Hover the red badge for details.",
          failed,
          if (failed == 1L) "" else "s"
        )
      )
    })

    results_proxy <- dataTableProxy("results_table", session = session)

    # The row of the genome being typed, 0-based for the browser, -1 when no
    # run is going: drives the table's follow mode (see follow_script).
    current_row <- reactiveVal(-1L)
    observe({
      results <- Typing$results
      i <- if (identical(Typing$status, "running") && !is.null(results)) {
        which(results$status == "Running")[1]
      } else {
        NA
      }
      current_row(if (is.na(i)) -1L else i - 1L)
    })
    observe({
      session$sendCustomMessage(
        "pt-typing-current",
        list(id = session$ns("results_table"), row = current_row())
      )
    })

    # Push live data updates without a full re-render so scroll position is
    # preserved across polling ticks.
    observe({
      results <- Typing$results
      req(!is.null(results), nrow(results) > 0)
      replaceData(
        results_proxy,
        build_results_df(
          results,
          scheme_total(),
          Typing$cla_enabled,
          Typing$amr_enabled
        ),
        resetPaging = FALSE,
        rownames = FALSE
      )
    })

    # Keep selection_table and results_table reactive while their panel is absent
    # from the DOM (after nav_remove on reset). Without this, outputs suspend when
    # the panel is removed and still hold the stale pre-reset cached value; when
    # the panel is re-inserted Shiny re-sends that stale cache first, causing a
    # one-frame flicker before the reset state arrives.
    outputOptions(output, "selection_table", suspendWhenHidden = FALSE)
    outputOptions(output, "results_table", suspendWhenHidden = FALSE)
    outputOptions(output, "log", suspendWhenHidden = FALSE)
    outputOptions(output, "status_line", suspendWhenHidden = FALSE)

    # Start typing
    observeEvent(input$start, {
      # Ends the hold the click took out (hold_on_click), whichever way this
      # handler exits: req() failing, an early return, the skip gate's modal,
      # an error, or the hand-over to the checking phase.
      on.exit(release_ui(start_hold_key), add = TRUE)
      req(valid_db(), length(Typing$strains) > 0)
      log_typing(
        "Start requested",
        sprintf("%d strain(s) selected", length(Typing$strains))
      )
      # A run is already owning the queue - either still hashing its selection
      # (checking) or typing it (running); ignore the click.
      if (
        identical(Typing$status, "running") ||
          identical(Typing$status, "checking")
      ) {
        log_typing("Start ignored: run already in progress", Typing$status)
        return()
      }

      # Both decisions here are made on names alone, which is why they can be
      # made now: the isolate name settles whether pyMLST can accept a file at
      # all, and exclusions are the user's own. No assembly has been read yet.
      excluded <- Typing$strains %in% Typing$excluded_strains
      # A.fasta and A.fa both want to be isolate "A". pyMLST types the first
      # and refuses the rest with "already present in the base", which the app
      # then read as a duplicate of a file in this very run (PB-112). Keep the
      # repeats out of the queue so the first one's result stands.
      repeated <- later_duplicate(Typing$strains, excluded)
      name_taken <- Typing$strains %in% existing() & !excluded & !repeated
      typeable <- !excluded & !name_taken & !repeated

      Typing$queued_files <- Typing$files[typeable]
      Typing$queued_strains <- Typing$strains[typeable]
      # Skipped files are reported without ever being hashed - the name already
      # says everything the run acts on.
      Typing$skipped_strains <- Typing$strains[name_taken]
      Typing$repeated_strains <- Typing$strains[repeated]
      log_typing(
        "Queue filtered",
        sprintf(
          "%d to type, %d name already in database, %d repeated, %d excluded",
          sum(typeable),
          sum(name_taken),
          sum(repeated),
          sum(excluded)
        )
      )

      # Seed the report now, so the Duplicate Check panel is populated whether
      # the user goes ahead, cancels at the gate, or nothing is typeable at all.
      # The hashing phase adds its content-axis rows to this later.
      Typing$dup_report <- data.frame(
        strain = Typing$skipped_strains,
        status = rep(skipped_status, sum(name_taken)),
        other = rep(NA_character_, sum(name_taken)),
        stringsAsFactors = FALSE
      )

      if (length(Typing$queued_files) == 0) {
        log_typing("Start aborted: nothing typeable in the selection")
        showNotification(
          if (sum(repeated) > 0 && sum(name_taken) == 0) {
            paste(
              "Every selected file shares its isolate name with another one.",
              "Rename the files to add them as separate isolates."
            )
          } else if (sum(name_taken) > 0) {
            paste(
              "All selected genomes are already in the database. Rename files",
              "to add them as new isolates."
            )
          } else {
            "All selected genomes are excluded."
          },
          id = ns("empty_queue"),
          type = "warning",
          duration = 8
        )
        return()
      }

      # A big skip list usually means the wrong folder was picked, so confirm
      # before spending a run on the remainder. This lands before any hashing:
      # the skip verdict needed no digests, so there is nothing to wait for.
      if (sum(name_taken) > name_conflict_gate_min) {
        log_typing(
          "Skip list requires confirmation",
          sprintf(
            "%d (gate threshold %d)",
            sum(name_taken),
            name_conflict_gate_min
          )
        )
        show_skip_gate(sum(name_taken), length(Typing$strains), sum(typeable))
        return()
      }

      if (sum(repeated) > 0) {
        showNotification(
          HTML(paste0(
            "<strong>",
            sum(repeated),
            " file(s) skipped, another selected file already uses the ",
            "isolate name:</strong><br>",
            paste(htmlEscape(Typing$repeated_strains), collapse = "<br>"),
            "<br><em>Only the first file of each name is typed. Rename the ",
            "others to add them as separate isolates.</em>"
          )),
          type = "error",
          duration = NULL
        )
      }

      if (sum(name_taken) > 0) {
        showNotification(
          HTML(paste0(
            "<strong>",
            sum(name_taken),
            " genome(s) skipped, isolate name already exists:",
            "</strong><br>",
            paste(htmlEscape(Typing$skipped_strains), collapse = "<br>"),
            "<br><em>Rename the files to add them as new isolates.</em>"
          )),
          type = "error",
          duration = NULL
        )
      }

      start_checking_phase()
    })

    # Cluster alerts (app/logic/cluster_watch.R). Run once the finalize above
    # has announced the new isolates, which is the first moment the database
    # is both changed and consistent - a clustering begun any earlier would be
    # reading a half-written `mlst`.
    #
    # Not deferred to the next tick and not put behind a button: the point of
    # an alert is that nobody has to go and look for it, and the run is over,
    # so the few seconds this costs are seconds the user is reading the
    # results table anyway. A database with no saved definition returns
    # immediately and shows nothing, which is most databases.
    #
    # Wrapped whole: an alert is an addition to a typing run, and no failure
    # of it may take down the run's own reporting. `watch_clusters()` already
    # catches a single definition's failure and reports it in the dialog; this
    # catches the rest - an unreadable runs table, a database locked by
    # another window.
    raise_cluster_alerts <- function() {
      watch <- tryCatch(
        watch_clusters(db_path()),
        error = function(e) {
          log_typing("Cluster alert failed", conditionMessage(e))
          list()
        }
      )
      if (!length(watch)) {
        return(invisible(NULL))
      }
      log_event(
        "CLUSTER",
        "phylotrace_cluster_runs",
        paste(watch_summary(watch), collapse = "; ")
      )
      showModal(watch_modal(watch))
      invisible(NULL)
    }

    # The confirmation gate raised when a selection is mostly already-named
    # files. Cancel abandons the click entirely; confirming drops through to the
    # hashing phase, so the queue it acts on is the one already narrowed above.
    show_skip_gate <- function(n_skipped, n_total, n_typeable) {
      showModal(modalDialog(
        title = "Some genomes will be skipped",
        size = "l",
        easyClose = FALSE,
        tags$p(sprintf(
          paste(
            "%d of %d selected genomes will be skipped because their isolate",
            "name already exists. Rename the files to add them as new isolates."
          ),
          n_skipped,
          n_total
        )),
        div(
          class = "typing-scrollpane",
          duplicate_dt(
            build_dup_report_df(Typing$dup_report),
            c("File", "Why"),
            c("File", "Why it is skipped")
          )
        ),
        footer = tagList(
          actionButton(ns("cancel_typing_gate"), "Cancel"),
          hold_on_click(
            actionButton(
              ns("confirm_typing_gate"),
              sprintf("Type the other %d", n_typeable),
              class = "btn-warning"
            ),
            start_hold_key
          )
        )
      ))
    }

    # Digest the queued assemblies (see app/logic/genome_hash.R). Only files the
    # name check already cleared reach this, so the digest is asked one thing
    # only: does some other isolate already hold this exact assembly? That is
    # advisory and never changes the queue.
    #
    # Hashing several hundred assemblies takes minutes, so it runs in a
    # background process (start_genome_check) and becomes its own phase: seed
    # the non-reactive check state here, flip to "checking", and let the
    # checking observe below poll the digests in (filling the progress bar,
    # interruptible via Terminate) before handing off to launch_typing(). The
    # rest of the app stays usable meanwhile.
    start_checking_phase <- function() {
      # The pass's database reads, taken before any state is touched: a typing
      # process orphaned by an earlier session can still hold this file's lock,
      # and an error escaping here would end the session rather than the click.
      known <- tryCatch(
        list(recorded = genome_hash_map(db_path()), strains = existing()),
        error = function(e) e
      )
      if (inherits(known, "error")) {
        log_typing(
          "Database unreadable, check not started",
          conditionMessage(known)
        )
        reset_to_idle()
        showNotification(
          paste("Could not read the database:", conditionMessage(known)),
          type = "error",
          duration = 6
        )
        return(invisible(FALSE))
      }
      job <- tryCatch(
        start_genome_check(Typing$queued_files),
        error = function(e) e
      )
      if (inherits(job, "error")) {
        log_typing("Genome check not started", conditionMessage(job))
        reset_to_idle()
        showNotification(
          paste("Could not start the genome check:", conditionMessage(job)),
          type = "error",
          duration = 6
        )
        return(invisible(FALSE))
      }
      chk$job <- job
      chk$recorded <- known$recorded
      chk$known <- known$strains
      chk$out <- data.frame(
        strain = Typing$queued_strains,
        file = Typing$queued_files,
        digest = NA_character_,
        status = typeable_status,
        other = NA_character_,
        stringsAsFactors = FALSE
      )
      chk$i <- 0L
      chk$n <- length(Typing$queued_strains)
      # Full digests kept as they are computed, keyed by strain, so the
      # post-typing store step does not hash each assembly a second time.
      chk$digests <- list()
      # Small selections check almost instantly, so advancing the bar just makes
      # it flicker to 100% and back; only drive it for larger batches.
      chk$show_bar <- chk$n >= check_progress_min

      Typing$terminated <- FALSE
      Typing$status <- "checking"
      log_typing(
        "Checking phase started",
        sprintf("hashing %d typeable genome(s) in the background", chk$n)
      )
      runjs(sprintf(
        "var el = document.getElementById('%s'); if (el) el.classList.add('is-animating');",
        ns("progress")
      ))
      updateProgressBar(
        session,
        "progress",
        value = 0,
        total = if (chk$show_bar) chk$n else 1,
        # A prior terminated run may have left the bar recoloured "warning"
        # (see the finalize handler below) - shinyWidgets only touches the
        # bar's class list when `status` is non-NULL, so every fresh start
        # must restate "primary" itself or the old colour (and its black
        # text) carries over silently.
        status = "primary"
      )
    }

    # Poll the background hashing processes, classifying each digest it has
    # written against the database (see classify_with_digest). R is idle
    # between polls, so the app stays usable and a Terminate click lands at
    # once. When every file is in, hand the classification off to
    # launch_typing(); if Terminate fired, kill the processes and reset to idle.
    observe({
      if (!identical(Typing$status, "checking")) {
        return(NULL)
      }

      if (isTRUE(Typing$terminated)) {
        stop_genome_check(chk$job)
        chk$job <- NULL
        log_typing(
          "Checking phase terminated",
          sprintf("%d/%d done", chk$i, chk$n)
        )
        reset_to_idle()
        showNotification(
          "Genome check terminated.",
          id = ns("check_terminated"),
          type = "warning",
          duration = 4
        )
        return(NULL)
      }

      # Read before the output: once the check is over, all its processes wrote
      # is in their files, so lines still missing mean one of them failed.
      alive <- genome_check_alive(chk$job)
      digests <- read_genome_check(chk$job$out, from = chk$i)
      for (k in seq_along(digests)) {
        i <- chk$i + k
        r <- classify_with_digest(
          chk$out$strain[i],
          digests[[k]],
          chk$recorded,
          chk$known
        )
        chk$out$digest[i] <- r$digest
        chk$out$status[i] <- r$status
        chk$out$other[i] <- r$other
        # Hold the full digest for the post-typing store so the assembly is not
        # rehashed there. NULL (an unreadable file) is left out, and that store
        # falls back to a reread.
        if (!is.null(digests[[k]])) {
          chk$digests[[chk$out$strain[i]]] <- digests[[k]]
        }
      }
      chk$i <- chk$i + length(digests)

      # The worker died before hashing everything. The digest only feeds the
      # duplicate-assembly advisory, so the run goes ahead: the files it did
      # not reach keep their seeded row, exactly as an unreadable file would,
      # and the post-typing store hashes them itself.
      if (chk$i < chk$n && !alive) {
        log_typing(
          "Genome check stopped early",
          sprintf(
            "%d/%d hashed | %s",
            chk$i,
            chk$n,
            paste(stop_genome_check(chk$job), collapse = " ")
          )
        )
        showNotification(
          sprintf(
            paste(
              "Only %d of %d genomes were checked for duplicate assemblies.",
              "Typing continues."
            ),
            chk$i,
            chk$n
          ),
          type = "warning",
          duration = 8
        )
        chk$i <- chk$n
      }

      # Whole selection classified: proceed to the typing run.
      if (chk$i >= chk$n) {
        stop_genome_check(chk$job)
        chk$job <- NULL
        log_typing(
          "Checking phase complete",
          sprintf(
            "%d hashed | %d share an assembly with a stored isolate",
            nrow(chk$out),
            sum(!is.na(chk$out$other))
          )
        )
        launch_typing(chk$out)
        return(NULL)
      }

      # Advance the bar (a targeted widget message, not a reactive write, so it
      # does not re-flush the module) and poll again. Skipped for small
      # selections, which stay at 0%.
      if (chk$show_bar) {
        updateProgressBar(session, "progress", value = chk$i, total = chk$n)
      }
      invalidateLater(check_poll_ms, session)
    })

    # Shared reset back to idle once a run is abandoned after the progress bar
    # has already started animating: the checking-terminated path above and the
    # name-conflict gate's Cancel button below both need it.
    reset_to_idle <- function() {
      Typing$status <- "idle"
      updateProgressBar(
        session,
        "progress",
        value = 0,
        total = 1,
        status = "primary"
      )
      runjs(sprintf(
        "var el = document.getElementById('%s'); if (el) el.classList.remove('is-animating');",
        ns("progress")
      ))
    }

    # Kick off the typing run once its selection has been checked. `checked` is
    # the hashed queue from the checking phase. Every file here is already
    # cleared to be typed - the name check did that before hashing started - so
    # all this adds is the content-axis advisory. Split out of the Start handler
    # so the checking phase can call it asynchronously on completion rather than
    # everything running in one blocking event.
    launch_typing <- function(checked) {
      # The queue was settled before hashing began and does not change here -
      # the digest answers an advisory question only. Files whose assembly is
      # already stored under a different isolate name join the skipped files in
      # the report, so both senses of "duplicate" live in one panel.
      same_assembly <- checked[!is.na(checked$other), , drop = FALSE]
      Typing$dup_report <- rbind(
        Typing$dup_report,
        same_assembly[, c("strain", "status", "other")]
      )

      if (nrow(same_assembly)) {
        log_typing(
          "Advisory: assemblies already in DB under another name",
          sprintf("%d", nrow(same_assembly))
        )
        showNotification(
          HTML(paste0(
            "<strong>",
            nrow(same_assembly),
            " genome(s) already stored under another isolate name.</strong><br>",
            "<em>They will still be typed. See \"Duplicate Check\" for details.</em>"
          )),
          type = "warning",
          duration = 8
        )
      }

      begin_typing_run()
    }

    # Resume from the skip confirmation gate: dismiss the modal and either
    # abandon the click entirely, or drop into the hashing phase the gate was
    # raised in front of.
    observeEvent(input$cancel_typing_gate, {
      removeModal()
      log_typing("Skip gate cancelled")
      reset_to_idle()
    })

    observeEvent(input$confirm_typing_gate, {
      on.exit(release_ui(start_hold_key), add = TRUE)
      removeModal()
      log_typing("Skip gate confirmed - proceeding")
      start_checking_phase()
    })

    # Second half of launch_typing(): actually starts the background typing
    # process against the already-queued, already-checked selection. Reached
    # either straight from launch_typing() or, once a name-conflict gate was
    # shown, from the "Continue typing" button above.
    begin_typing_run <- function() {
      # Click the "Results" accordion button
      runjs(sprintf(
        "(function(){
           var acc = document.getElementById('%s');
           if (!acc) return;
           var item = acc.querySelector('[data-value=\"Results\"]');
           if (!item) return;
           var btn = item.querySelector('.accordion-button.collapsed');
           if (btn) btn.click();
         })();",
        ns("typing_accordion")
      ))

      # Persistent per-run log under app_local_share_path/logs (see
      # logging.R). loop-pymlst.sh streams its combined stdout/stderr - the raw
      # output of every external command in the pipeline - here, and it is kept
      # after the run rather than discarded like the old tempfile.
      Typing$log_file <- typing_log_file()
      file.create(Typing$log_file)
      log_typing("Run log file", Typing$log_file)
      log_text("")
      Typing$terminated <- FALSE
      # Nothing of this run has reached the database yet.
      reset_persisted()
      # Everything this run needs out of the database, read before anything is
      # launched: the scheme every isolate is typed against - a snapshot, so a
      # later scheme refresh cannot rewrite what these calls were made against -
      # and the scheme's species. Read together and guarded together, because
      # both fail the same way: an orphaned writer from an earlier run still
      # holding the file's lock. Unguarded that error would leave the observer
      # and end the session; here it is a run that refuses to start, and says
      # why. Degrading to "unreadable" is not an option - it would silently type
      # the whole run with no scheme provenance and no classical MLST.
      preflight <- tryCatch(
        list(
          scheme = scheme_provenance(db_path()),
          species = db_species(db_path())
        ),
        error = function(e) e
      )
      if (inherits(preflight, "error")) {
        log_typing(
          "Database unreadable, run not started",
          conditionMessage(preflight)
        )
        # Stops the bar that has been animating since the checking phase.
        reset_to_idle()
        Typing$status <- "failed"
        showNotification(
          paste("Could not read the database:", conditionMessage(preflight)),
          type = "error",
          duration = 6
        )
        return()
      }
      Typing$scheme_context <- preflight$scheme
      Typing$cla_alembic <- NULL
      # Seed an all-Pending table so the queue is visible immediately.
      Typing$results <- parse_typing_log(character(0), Typing$queued_strains)

      # Classical MLST rides along in the same run, against the scheme stored
      # in the mother DB: its profile table and allele files are written to a
      # private folder here, the script builds the claMLST reference from them
      # at this temp path, and the ST is derived per genome. The profiles and
      # allele sequences read for those files are kept for the ST lookup and the
      # stored calls; the reference DB is only read for its schema marker, then
      # deleted together with the scheme files. A database without a stored
      # scheme skips classical MLST for the whole run. A stored scheme that
      # cannot be written out stops the run instead: typing it without STs would
      # look like a database that has no scheme.
      species <- preflight$species
      cla_db <- tempfile(fileext = ".clamlst.db")
      scheme_dir <- paste0(cla_db, ".scheme")
      dir.create(scheme_dir)
      cla_scheme <- tryCatch(
        materialize_mlst_scheme(db_path(), scheme_dir),
        error = function(e) e
      )
      if (inherits(cla_scheme, "error")) {
        log_typing(
          "Classical MLST scheme unreadable, run not started",
          conditionMessage(cla_scheme)
        )
        cleanup_cla_db(cla_db)
        reset_to_idle()
        Typing$status <- "failed"
        showNotification(
          paste(
            "Could not prepare the classical MLST scheme:",
            conditionMessage(cla_scheme)
          ),
          type = "error",
          duration = 10
        )
        return()
      }
      if (isTRUE(cla_scheme$resolved)) {
        Typing$cla_db <- cla_db
        Typing$cla_scheme <- cla_scheme
      } else {
        cleanup_cla_db(cla_db)
        Typing$cla_db <- NULL
        Typing$cla_scheme <- NULL
      }
      live_cla_db <<- Typing$cla_db
      Typing$cla_enabled <- !is.null(Typing$cla_db)

      # Why classical MLST will or won't run this time, and against which stored
      # scheme and version, worded for the run's own transcript rather than the
      # internal session log - the only log a user inspecting a finished run
      # actually has open. This note is the run's record of the scheme; the
      # script itself reports none. Written straight into the log file
      # now, before the subprocess launches: start_typing() connects the
      # subprocess's stdout to this same path in *append* mode precisely so a
      # note written here survives instead of being raced by the child's own
      # first write.
      cat(
        strrep("-", 48),
        "\n",
        describe_resolution(cla_scheme),
        "\n",
        sep = "",
        file = Typing$log_file,
        append = TRUE
      )

      # AMR screening rides along too (opt-out via the sidebar checkbox). Each
      # genome is screened into a per-strain subdir of this run's temp AMR dir,
      # read back on finalize. The organism for point mutations is the one
      # chosen when the database was set up; none means acquired genes only.
      run_amr <- isTRUE(input$run_amr)
      amr_sp <- if (run_amr) db_amr_organism(db_path()) else NA_character_
      Typing$amr_out <- if (run_amr) {
        d <- tempfile("amr_")
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
        d
      } else {
        NULL
      }
      live_amr_out <<- Typing$amr_out
      Typing$amr_enabled <- run_amr
      Typing$amr_organism <- amr_sp

      log_typing(
        "Launching typing run",
        sprintf(
          paste(
            "%d genome(s) | species=%s | cgMLST id=%s cov=%s |",
            "claMLST=%s (%s) id=%s cov=%s | AMR=%s (%s)"
          ),
          length(Typing$queued_files),
          if (is.na(species)) "NA" else species,
          or_default(input$identity, CG_IDENTITY_DEFAULT),
          or_default(input$coverage, CG_COVERAGE_DEFAULT),
          if (Typing$cla_enabled) "on" else "off",
          if (isTRUE(cla_scheme$resolved)) {
            sprintf("%s: %s", cla_scheme$repository, cla_scheme$scheme)
          } else {
            "no scheme"
          },
          or_default(input$cla_identity, CLA_IDENTITY_DEFAULT),
          or_default(input$cla_coverage, CLA_COVERAGE_DEFAULT),
          if (run_amr) "on" else "off",
          if (is.na(amr_sp)) "acquired-only" else amr_sp
        )
      )

      proc <- tryCatch(
        start_typing(
          db_path = db_path(),
          genome_files = Typing$queued_files,
          log_file = Typing$log_file,
          identity = or_default(input$identity, CG_IDENTITY_DEFAULT),
          coverage = or_default(input$coverage, CG_COVERAGE_DEFAULT),
          env = conda_env,
          cla_identity = or_default(input$cla_identity, CLA_IDENTITY_DEFAULT),
          cla_coverage = or_default(input$cla_coverage, CLA_COVERAGE_DEFAULT),
          cla_db = if (is.null(Typing$cla_db)) NA_character_ else Typing$cla_db,
          cla_dir = if (is.null(Typing$cla_scheme)) {
            NA_character_
          } else {
            Typing$cla_scheme$dir
          },
          # The scheme's own species, the database's where the scheme names none.
          cla_species = if (is.na(cla_field("species"))) {
            species
          } else {
            cla_field("species")
          },
          cla_version = cla_field("version"),
          amr_env = if (run_amr) conda_env else NA_character_,
          amr_species = amr_sp,
          amr_out = if (is.null(Typing$amr_out)) {
            NA_character_
          } else {
            Typing$amr_out
          }
        ),
        error = function(e) e
      )

      if (inherits(proc, "error")) {
        log_typing("Typing failed to start", conditionMessage(proc))
        cleanup_cla_db(Typing$cla_db)
        cleanup_amr_out(Typing$amr_out)
        Typing$cla_db <- NULL
        Typing$cla_scheme <- NULL
        Typing$amr_out <- NULL
        live_cla_db <<- NULL
        live_amr_out <<- NULL
        Typing$status <- "failed"
        # The bar has been animating since the checking phase - stop it and
        # empty it so a failed start does not leave a striped bar running.
        runjs(sprintf(
          "var el = document.getElementById('%s'); if (el) el.classList.remove('is-animating');",
          ns("progress")
        ))
        updateProgressBar(
          session,
          "progress",
          value = 0,
          total = 1,
          status = "primary"
        )
        showNotification(
          paste("Could not start typing:", conditionMessage(proc)),
          type = "error",
          duration = 6
        )
        return()
      }

      Typing$proc <- proc
      live_proc <<- proc
      Typing$status <- "running"
      log_typing(
        "Typing process started",
        sprintf("pid=%s, log=%s", proc$get_pid(), Typing$log_file)
      )
      runjs(sprintf(
        "var el = document.getElementById('%s'); if (el) el.classList.add('is-animating');",
        ns("progress")
      ))
      updateProgressBar(
        session,
        "progress",
        value = 0,
        total = length(Typing$queued_strains),
        status = "primary"
      )
      # Only what this run is actually doing. Why anything was left out is the
      # job of the skip notification and the Duplicate Check panel, both raised
      # in launch_typing() - restating it here risks two toasts disagreeing.
      showNotification(
        sprintf(
          "Typing %d genome(s) of %d selected.",
          length(Typing$queued_strains),
          length(Typing$strains)
        ),
        type = "message",
        duration = 3
      )
    }

    # Terminate a running or checking batch. During checking the checking
    # observe sees the flag, kills the hashing process and abandons the pass;
    # during a run the process tree is killed and the poll loop finalises the
    # results.
    observeEvent(input$terminate, {
      if (identical(Typing$status, "checking")) {
        log_typing("Terminate requested during checking phase")
        Typing$terminated <- TRUE
        return()
      }
      req(identical(Typing$status, "running"), !is.null(Typing$proc))
      log_typing("Terminate requested: killing typing process")
      Typing$terminated <- TRUE
      # expected: the process may have ended by itself
      tryCatch(Typing$proc$kill_tree(), error = function(e) NULL)
    })

    # Incremented whenever a typing run (completed or terminated) has written at
    # least one new strain to the database. Read by main.R, which turns it into
    # the "New isolates added" prompt offering a full database reload — the
    # heavy path that also re-runs the allele-hash backfill and releases the
    # modules that hold back automatic refresh while they carry unsaved edits.
    # What the other modules re-read on their own goes through db_rev instead.
    db_updated <- reactiveVal(0L)

    # Poll the background process: tail the log, refresh the results table and
    # the progress bar, and finalise once the process exits. invalidateLater
    # returns control to the event loop each tick so updates reach the browser
    # live and the UI stays responsive while typing runs.
    observe({
      if (!identical(Typing$status, "running")) {
        return(NULL)
      }

      proc <- Typing$proc
      alive <- !is.null(proc) && proc$is_alive()

      lines <- if (is.null(Typing$log_file)) {
        character(0)
      } else {
        read_new_lines(persisted$log, Typing$log_file)
      }

      log_text(paste(
        c(
          if (length(lines) > log_tail_lines) {
            sprintf(
              "... %d earlier line(s) omitted, full log: %s",
              length(lines) - log_tail_lines,
              Typing$log_file
            )
          },
          utils::tail(lines, log_tail_lines)
        ),
        collapse = "\n"
      ))

      # The stored scheme's profile table, read at launch, resolves the STs
      # claMLST leaves undetermined - including profiles with a locus recorded
      # as absent (allele 0), which claMLST create drops from its reference.
      results <- parse_typing_log(
        lines,
        Typing$queued_strains,
        Typing$cla_scheme$profiles,
        cache = persisted$parsed
      )
      Typing$results <- results

      # Bank each isolate's results the moment its step is over, rather than
      # holding the whole run's worth until the process exits.
      #
      # Nothing this poll does may take the session down with it. This tick runs
      # every 700ms for the length of a run, it shares the database file with
      # the pyMLST process, and an error escaping an observer ends the Shiny
      # session - which kills the typing process with it, losing a run that may
      # be hours in. Every store below is individually guarded already; this
      # catches whatever a future step adds around them, and the pass is simply
      # left for the next poll (or, failing that, the closing sweep) to redo.
      tryCatch(
        persist_results(results, lines),
        error = function(e) {
          log_typing("Persisting results failed", conditionMessage(e))
        }
      )
      # Genomes whose whole pipeline is over - allele calling, classical MLST and
      # the AMR screen alike. The bar counts genomes, so a genome still being
      # screened is not one of them; the phase it is in is named by the status
      # line underneath instead of being rounded up into the bar.
      done <- sum(
        results$status %in% c("Added", "Duplicate", "Incompatible", "Error")
      )
      updateProgressBar(
        session,
        "progress",
        value = done,
        total = max(1L, length(Typing$queued_strains))
      )

      if (alive) {
        invalidateLater(700, session)
        return(NULL)
      }

      # Finished (completed or killed)
      Typing$status <- if (isTRUE(Typing$terminated)) "terminated" else "done"
      log_typing(
        "Process exited",
        sprintf(
          "status=%s, %d/%d genome(s) finished",
          Typing$status,
          done,
          length(Typing$queued_strains)
        )
      )
      runjs(sprintf(
        "var el = document.getElementById('%s'); if (el) el.classList.remove('is-animating');",
        ns("progress")
      ))
      # A killed run stops short of its queue, so the bar is left part-filled.
      # Recolour it to say so - a half-full primary bar otherwise reads as a run
      # that is still going.
      if (isTRUE(Typing$terminated)) {
        updateProgressBar(
          session,
          "progress",
          value = done,
          total = max(1L, length(Typing$queued_strains)),
          status = "warning"
        )
      }
      Typing$refresh <- Typing$refresh + 1L

      # Everything the run produced has been banked isolate by isolate as it
      # came in; this is the closing sweep. It re-attempts only what failed
      # earlier - by now the pyMLST process is gone, so a write that lost the
      # race for the database lock can go through - and picks up the last
      # genome, whose steps finished after the final poll. Both the interim
      # reference DB and the AMR output directory are still around at this
      # point, so a retry has everything it needs; they are deleted below.
      tryCatch(
        persist_results(results, lines, retry = TRUE),
        error = function(e) {
          log_typing("Final persistence sweep failed", conditionMessage(e))
        }
      )

      if (Typing$cla_enabled) {
        log_typing(
          "Classical MLST results persisted",
          sprintf(
            "%d isolate(s) | repo=%s scheme=%s",
            length(persisted$done$cla),
            cla_field("repository"),
            cla_field("scheme")
          )
        )
      }
      cleanup_cla_db(Typing$cla_db)
      Typing$cla_db <- NULL
      Typing$cla_scheme <- NULL
      Typing$cla_alembic <- NULL
      live_cla_db <<- NULL

      # A strain the log called added but whose allele calls never reached the
      # database failed, whatever pyMLST printed: count it as such, so the run
      # summary cannot report it as added (PHYL-121).
      lost <- results$strain %in% persisted$missing
      if (any(lost)) {
        results$status[lost] <- "Error"
        results$cg_done[lost] <- FALSE
        results$detail[lost] <-
          "pyMLST reported the strain as typed, but no allele calls were saved."
        Typing$results <- results
        log_typing(
          "Allele calls missing",
          sprintf("%d strain(s)", sum(lost))
        )
      }

      # cg_outcome, not status: a run terminated during classical MLST / AMR
      # leaves a genome "Running" although `wgMLST add` already put it in the
      # database. Counting status alone missed it, so the metadata sync, the
      # db_rev bump and the reload prompt below never fired (PB-44).
      added <- sum(cg_outcome(results) == "Added")
      duplicate <- sum(results$status == "Duplicate")
      failed <- sum(results$status %in% c("Incompatible", "Error"))
      log_typing(
        "Run outcome",
        sprintf("%d added, %d duplicate, %d failed", added, duplicate, failed)
      )

      log_typing(
        "Genome hashes persisted",
        sprintf("%d strain(s)", length(persisted$done$hash))
      )

      amr_enabled <- !is.null(Typing$amr_out)
      amr_screened <- length(persisted$done$amr)
      amr_elements <- 0L
      if (amr_enabled) {
        # Total detected elements, scraped from the script's per-strain sentinel.
        el <- regmatches(
          lines,
          regexec("AMR: done .* \\(([0-9]+) elements\\)", lines)
        )
        amr_elements <- sum(vapply(
          el,
          function(m) if (length(m) > 1) as.integer(m[2]) else 0L,
          integer(1)
        ))
        log_typing(
          "AMR results persisted",
          sprintf(
            "%d screened, %d element(s) detected",
            amr_screened,
            amr_elements
          )
        )
        # The per-run AMR output dir is a disposable artifact: every screen it
        # holds has been read into amr_results / amr_summary by now.
        cleanup_amr_out(Typing$amr_out)
        Typing$amr_out <- NULL
        live_amr_out <<- NULL
      }

      # Bring the metadata table up to date - one row per isolate `added`
      # above just put into `mlst` - before announcing the change below.
      # Explicit and synchronous, not left for whichever reactive across
      # whichever module happens to read the metadata table next: that used
      # to be how this row got backfilled, and since two different modules
      # could each be the one to trigger it, one could catch a table the
      # other had not backfilled yet and the two would disagree about which
      # isolates existed. Doing it here means every reader downstream of the
      # bump - regardless of which one runs first - sees the same, already
      # -synced table. See `sync_metadata_table()`'s docs for the full case.
      if (added > 0L) {
        tryCatch(
          sync_metadata_table(db_path()),
          error = function(e) {
            log_typing("Metadata sync failed", conditionMessage(e))
          }
        )
      }

      # Signal other modules that the DB has new data.
      #
      # Announced once here, at the end of the run, rather than per strain: the
      # allele calls are written by pyMLST in a separate process, so for the
      # whole run the database is a moving target that no reader should be
      # invalidated onto. Writing early and announcing early are separate
      # concerns - the per-isolate persistence above deliberately stays silent.
      # By this point the pyMLST process has exited, every in-process write has
      # committed and the metadata sync above has run, so this is the first
      # moment the database is both changed and consistent.
      #
      # `schema` because new isolates bring new allele rows into `sequences`;
      # `metadata` because the sync above just back-filled a row per new
      # isolate. `amr` only when screening actually stored something.
      if (added > 0L) {
        domains <- c("isolates", "metadata", "schema")
        if (amr_screened > 0L) {
          domains <- c(domains, "amr")
        }
        do.call(db_events$bump, c(list(db_rev), as.list(domains)))
        db_updated(db_updated() + 1L)
        raise_cluster_alerts()
      }

      # A killed run freezes its table mid-flight: the genome that was being
      # worked on, and everything still queued behind it, will never produce a
      # result. Retire those rows to "Stopped" so no badge keeps claiming work is
      # in progress - the tables, their per-step columns (which key off Pending /
      # Running) and the selection list all follow from this one rewrite. It is
      # applied last, so the persistence above still sees the run as it happened.
      if (isTRUE(Typing$terminated)) {
        # A genome killed during its AMR screen has a closed cgMLST section, so
        # it is not "Running" - the live screening marker is what makes it
        # unfinished.
        screening <- !is.na(results$amr_status) &
          results$amr_status == "screening"
        frozen <- results$status %in% c("Pending", "Running") | screening
        # A genome killed after `wgMLST add` exited cleanly was still added to
        # the database, so it keeps that verdict; only the steps behind it are
        # lost. Everything else never got a cgMLST result at all.
        results$status[frozen & results$cg_done] <- "Added"
        results$status[frozen & !results$cg_done] <- "Stopped"
        # The killed screen produced nothing, so drop its marker rather than let
        # the AMR column keep advertising work in progress.
        results$amr_status[screening] <- NA_character_
        results$detail[frozen & results$cg_done] <-
          "Run terminated before classical MLST / AMR finished."
        results$detail[frozen & !results$cg_done] <- "Run terminated."
        Typing$results <- results
      }

      showNotification(
        HTML(paste(
          c(
            if (identical(Typing$status, "terminated")) {
              "Typing terminated"
            } else {
              "Typing complete"
            },
            sprintf(
              "%d added, %d duplicate, %d failed.",
              added,
              duplicate,
              failed
            ),
            if (amr_enabled) {
              sprintf(
                "AMR: %d genome(s) screened, %d element(s) detected.",
                amr_screened,
                amr_elements
              )
            }
          ),
          collapse = "<br>"
        )),
        type = if (failed > 0) "warning" else "message",
        duration = 5
      )
    })

    # TRUE while a run is under way, for modules that must not read the
    # database as if it were settled.
    #
    # "checking" as well as "running": the genome-hash pass is the last moment
    # before pyMLST starts writing, and a distance computation begun there
    # would still be in flight when it does. `db_updated` says "new isolates
    # have landed, and the database is consistent again"; this says the
    # opposite, for the window in between - during a run pyMLST writes `mlst`
    # from a separate process, and nothing bumps db_rev until finalize, so a
    # reader that queried `mlst` directly right now would see half a run.
    typing_active <- reactive(
      Typing$status %in% c("checking", "running")
    )

    # Clicks on the "Set one up" link of the Classical MLST step; main.R takes
    # the user to Database > Classical MLST > Scheme Setup.
    open_scheme_setup <- reactive(input$open_scheme_setup)

    list(
      db_updated = db_updated,
      typing_active = typing_active,
      open_scheme_setup = open_scheme_setup
    )
  })
}
