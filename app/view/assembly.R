# app/view/assembly.R
#
# "Assemble raw reads" on Add Isolates: for users who have FASTQ files instead
# of genome assemblies. Pick the reads' folder, check the isolates found in it,
# and the finished FASTA files are handed to the typing module, which takes
# them like any other selection (app/view/typing.R).

box::use(
  bslib[accordion_panel, tooltip],
  DT[datatable, dataTableProxy, DTOutput, JS, renderDT, replaceData, selectRows],
  htmltools[htmlEscape],
  rlang[`%|%`, `%||%`],
  shiny[
    actionButton,
    checkboxInput,
    debounce,
    div,
    HTML,
    icon,
    invalidateLater,
    isolate,
    isTruthy,
    modalButton,
    modalDialog,
    moduleServer,
    NS,
    numericInput,
    observe,
    observeEvent,
    p,
    reactive,
    reactiveVal,
    reactiveValues,
    removeModal,
    renderText,
    renderUI,
    req,
    showModal,
    showNotification,
    span,
    tagList,
    tags,
    textOutput,
    uiOutput,
    updateNumericInput,
  ],
  shinyjs[disabled, toggleState],
)
box::use(
  app /
    logic /
    assembly[
      find_read_sets,
      free_names,
      name_problems,
      parse_assembly_log,
      READ_PATTERN,
      species_limits,
      start_assembly,
      stop_assembly,
    ],
  app / logic / logging[assembly_log_file, log_event],
  app / view / file_dialog,
)

KIND_LABELS <- c(illumina = "Illumina", ont = "Nanopore", hybrid = "Illumina + Nanopore")

STEP_LABELS <- c(
  read = "Reading files",
  trim = "Trimming Illumina reads",
  filter = "Filtering Nanopore reads",
  assemble = "Assembling",
  polish = "Correcting with Illumina reads",
  orient = "Orienting circular contigs",
  check = "Checking the assembly"
)

LOG_TAIL <- 400L

# Only names can be edited. DT opens a greyed-out editor in the other cells, so
# their double-clicks are caught before DT sees them.
ONLY_NAMES_EDITABLE <- JS(
  "table.table().container().addEventListener('dblclick', function(e) {",
  "  var cell = e.target.closest('tbody td');",
  "  if (cell && cell.cellIndex !== 0) e.stopPropagation();",
  "}, true);"
)

badge <- function(label, tone) {
  sprintf("<span class=\"badge text-bg-%s\">%s</span>", tone, htmlEscape(label))
}

# "1.4 GB"; the read files of one isolate are what decides how long it takes.
format_bytes <- function(x) {
  unit <- c("B", "KB", "MB", "GB", "TB")
  i <- pmin(floor(log(pmax(x, 1), 1000)), 4)
  sprintf(ifelse(i < 2, "%.0f %s", "%.1f %s"), x / 1000^i, unit[i + 1])
}

# The rows of the dialog's table, with what is wrong with an isolate, if
# anything, in place of its read type. `was` holds the name an isolate had
# before it was renamed, NA for the others.
sets_table <- function(sets, names, was = rep(NA_character_, length(names))) {
  problem <- ifelse(is.na(sets$problem), name_problems(names), sets$problem)
  data.frame(
    Isolate = names,
    Reads = ifelse(
      is.na(problem),
      paste0(
        KIND_LABELS[sets$kind],
        ifelse(
          is.na(was),
          "",
          paste0(" (renamed, was ", htmlEscape(was), ")")
        )
      ),
      paste0("<span class=\"text-danger\">", htmlEscape(problem), "</span>")
    ),
    Files = sets$files,
    Size = format_bytes(sets$bytes),
    stringsAsFactors = FALSE
  )
}

# What was renamed and why, NULL when nothing was.
rename_note <- function(names, was) {
  i <- which(!is.na(was))
  if (!length(i)) {
    return(NULL)
  }
  if (length(i) == 1L) {
    sprintf(
      paste(
        "%s was renamed to %s, because the database already has an isolate named %s.",
        "If it is the same isolate, click its row to leave it out."
      ),
      was[i], names[i], was[i]
    )
  } else {
    sprintf(
      paste(
        "%d isolates were renamed (for example %s to %s), because the database already has",
        "isolates with their names. If they are the same isolates, click their rows to leave them out."
      ),
      length(i), was[i[1]], names[i[1]]
    )
  }
}

is_open <- function(status) status %in% c("Pending", "Running")
is_done <- function(status) status %in% c("Assembled", "Reused", "Failed")

# The isolate the progress bar follows, as a row of `results`. Isolates are
# assembled side by side, but a bar can only fill for one: it stays with one
# until that has been shown finished (it was in `before`, the results of the
# last look), then takes the first of those still running.
next_shown <- function(results, shown, before) {
  running <- which(results$status == "Running")
  if (length(running) && (is.null(shown) || is_done(before$status[shown]))) running[1] else shown
}

# The rows of the results table while and after a run.
results_table <- function(results) {
  number <- function(x, format) ifelse(is.na(x), "\u2014", sprintf(format, x))
  tone <- c(
    Pending = "light", Running = "primary", Assembled = "success",
    Reused = "success", Failed = "danger", Stopped = "secondary"
  )
  label <- results$status
  running <- results$status == "Running" & !is.na(results$step)
  label[running] <- STEP_LABELS[results$step[running]]
  label[is.na(label)] <- "Running"
  warned <- !is.na(results$warnings)
  data.frame(
    Isolate = htmlEscape(results$isolate),
    Status = mapply(badge, label, ifelse(warned, "warning", tone[results$status])),
    Depth = number(results$depth, "%.0f\u00d7"),
    Contigs = number(results$contigs, "%.0f"),
    `Length (Mb)` = number(results$total_length / 1e6, "%.2f"),
    `N50 (kb)` = number(results$n50 / 1e3, "%.0f"),
    `GC (%)` = number(results$gc, "%.1f"),
    Notes = gsub("\n", "<br>", htmlEscape(
      ifelse(is.na(results$reason), ifelse(warned, results$warnings, ""), results$reason)
    )),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Raw Reads Button for the Genome Input Step
#' @param id Character string. Module id.
#' @export
ui <- function(id) {
  ns <- NS(id)
  file_dialog$ui(ns("reads"), "Assemble raw reads", "puzzle-piece", width = "100%")
}

#' Accordion Panel Showing an Assembly Run
#' @param id Character string. Module id.
#' @export
panel <- function(id) {
  ns <- NS(id)
  accordion_panel(
    title = tags$span(
      class = "typing-accordion-title",
      span("Assembly"),
      uiOutput(ns("summary"), inline = TRUE)
    ),
    value = "Assembly",
    icon = icon("puzzle-piece"),
    div(
      class = "typing-scrollpane",
      DTOutput(ns("results"))
    )
  )
}

#' Assembly Module Server
#'
#' @param id Character string. Module id.
#' @param species Reactive. The loaded database's species, `NA` when unknown.
#' @param taken Reactive. The isolate names the loaded database already has.
#' @param busy Reactive. `TRUE` while typing runs: both would compete for the
#'   same cores.
#' @return List of reactives: `finished`, a list with the FASTA `files` of the
#'   last run, whether to `type` them right away and the run's number `n`
#'   (`NULL` before the first), `active`, `TRUE` while a run is going, `log`,
#'   the tools' output, `queue`, a data frame of the last run's isolates with
#'   their `input`, `status` and share of the work done (`at`), and `progress`,
#'   a list for the page's progress bar: the `percent` of the isolate it follows,
#'   the number of isolates `done` and in `total`, the status line's `text` and
#'   whether there is something to `warn` of; the last two are `NULL` before the
#'   first run. `terminate` is a function that ends the run.
#' @export
server <- function(
  id,
  species = reactive(NA_character_),
  taken = reactive(character(0)),
  busy = reactive(FALSE)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    Run <- reactiveValues(status = "idle", results = NULL, inputs = NULL, shown = NULL, stopped = FALSE, type = FALSE)
    sets <- reactiveVal(NULL)
    isolate_names <- reactiveVal(character(0))
    # The names isolates had before they were renamed, NA for the others.
    old_names <- reactiveVal(character(0))
    finished <- reactiveVal(NULL)
    log_text <- reactiveVal("")
    # Plain handle, as onSessionEnded() cannot read reactive values.
    live <- new.env(parent = emptyenv())

    active <- reactive(identical(Run$status, "running"))

    log_run <- function(event, detail = NULL) log_event("ASSEMBLY", event, detail)

    # --- Choosing the reads ----------------------------------------------------

    picked <- file_dialog$server(
      "reads",
      mode = "dir",
      title = "Choose a folder of sequencing reads",
      pattern = READ_PATTERN,
      hint = paste(
        "FASTQ files of Illumina pairs or Nanopore reads, subfolders included.",
        "For Nanopore runs, pick MinKNOW's fastq_pass folder."
      )
    )
    out_dir <- file_dialog$server(
      "out",
      mode = "dir",
      title = "Choose where to save the assemblies"
    )
    chosen_out <- reactiveVal("")
    observeEvent(out_dir(), chosen_out(out_dir()))

    observeEvent(picked(), {
      dir <- picked()
      req(length(dir) == 1L, dir.exists(dir))
      if (active() || isTRUE(busy())) {
        showNotification("Wait for the current run to finish, or terminate it.", type = "warning")
        return()
      }
      found <- tryCatch(find_read_sets(dir), error = function(e) e)
      if (inherits(found, "error") || !nrow(found)) {
        log_run("No reads found", paste0(dir, "/"))
        showNotification(
          "No sequencing reads (.fastq, .fastq.gz or .bam) were found in this folder.",
          type = "warning"
        )
        return()
      }
      # The slash tells an issue report that the last part is a folder.
      log_run("Reads found", sprintf("%d isolate(s) | %s/", nrow(found), dir))
      sets(found)
      set_names(found$isolate, which(is.na(found$problem)))
      chosen_out(file.path(dir, "assemblies"))
      show_setup()
    })

    # Takes over the isolates' names, those of `rows` changed where the
    # database already has them: the assembly takes minutes, and could then
    # not be typed.
    set_names <- function(names, rows, was = rep(NA_character_, length(names))) {
      free <- free_names(names, taken(), rows)
      was[rows] <- ifelse(free[rows] == names[rows], NA, names[rows])
      if (!all(is.na(was[rows]))) {
        log_run("Renamed", sprintf("%d isolate(s) whose name is in the database", sum(!is.na(was[rows]))))
      }
      isolate_names(free)
      old_names(was)
    }
    output$rename_note <- renderUI({
      note <- req(rename_note(isolate_names(), old_names()))
      div(class = "alert alert-warning small py-2 px-3 mb-2", role = "status", note)
    })

    # Middle of the species' usual range, 5 Mb when that is not known.
    usual_size <- reactive({
      limits <- species_limits(species())
      if (length(limits)) round((limits$size_min + limits$size_max) / 2e6, 2) else 5
    })

    show_setup <- function() {
      known <- length(species_limits(species())) > 0
      # In the footer, beside the buttons, so that it moves nothing when it
      # comes and goes.
      problem <- div(
        class = "me-auto text-danger small",
        `aria-live` = "polite",
        textOutput(ns("setup_problem"), inline = TRUE)
      )
      showModal(div(class = "scroll-modal modal-wide", modalDialog(
        title = "Assemble raw reads",
        easyClose = FALSE,
        p(
          "Selected isolates are assembled. Double-click a name to change it: it",
          "becomes the isolate's name in the database."
        ),
        div(
          class = "d-flex align-items-center gap-2 mb-2",
          actionButton(ns("all"), "All", icon = icon("check-double"), class = "btn-sm"),
          actionButton(ns("none"), "None", icon = icon("xmark"), class = "btn-sm"),
          span(class = "small text-muted", textOutput(ns("selected"), inline = TRUE))
        ),
        uiOutput(ns("rename_note")),
        div(class = "assembly-sets", DTOutput(ns("sets"))),
        div(
          class = "mt-3",
          tags$label(class = "control-label", "Save assemblies to"),
          div(
            class = "d-flex align-items-center gap-2",
            file_dialog$ui(ns("out"), "Change", "folder-open", class = "btn-sm text-nowrap flex-shrink-0"),
            tags$code(class = "small text-break", textOutput(ns("out_path"), inline = TRUE))
          )
        ),
        div(
          class = "mt-3",
          disabled(numericInput(
            ns("size"),
            span(
              "Expected genome size (Mb)",
              tooltip(
                span(tabindex = "0", `aria-label` = "More information", icon("circle-info")),
                paste(
                  if (known) {
                    "Set to the usual size for the species of the loaded database."
                  } else {
                    "No usual size is known for the species of the loaded database, so 5 Mb is assumed."
                  },
                  "It decides how many reads are used and which warnings you get.",
                  "Change it only if you know that your isolates differ."
                )
              )
            ),
            value = usual_size(),
            min = 0.1,
            max = 20,
            step = 0.1
          )),
          checkboxInput(ns("own_size"), "Use another genome size (experts)", value = FALSE)
        ),
        checkboxInput(ns("type_after"), "Type the genomes when they are assembled", value = TRUE),
        footer = tagList(
          problem,
          modalButton("Cancel"),
          actionButton(ns("start"), "Start assembly", icon = icon("play"), class = "btn-primary")
        )
      )))
    }

    observeEvent(input$own_size, {
      toggleState("size", condition = input$own_size)
      if (!input$own_size) updateNumericInput(session, "size", value = usual_size())
    })
    genome_size <- reactive(if (isTRUE(input$own_size)) input$size else usual_size())

    output$out_path <- renderText(chosen_out())

    output$sets <- renderDT({
      found <- req(sets())
      was <- isolate(old_names())
      datatable(
        sets_table(found, isolate(isolate_names()), was),
        rownames = FALSE,
        # Isolate names are escaped, the read column holds this module's markup.
        escape = c(1, 3, 4),
        editable = list(target = "cell", disable = list(columns = 1:3)),
        selection = list(mode = "multiple", selected = which(is.na(found$problem))),
        callback = ONLY_NAMES_EDITABLE,
        options = list(
          dom = "t",
          paging = FALSE,
          ordering = FALSE,
          # What the rest of the dialog leaves of the window, so that only the
          # table scrolls.
          scrollY = sprintf("max(10rem, calc(100vh - %drem))", if (all(is.na(was))) 43 else 47),
          scrollCollapse = TRUE
        )
      )
    })
    sets_proxy <- dataTableProxy("sets", session = session)

    observeEvent(input$all, selectRows(sets_proxy, which(is.na(sets()$problem))))
    observeEvent(input$none, selectRows(sets_proxy, NULL))
    output$selected <- renderText({
      sprintf("%d of %d selected", length(input$sets_rows_selected), nrow(req(sets())))
    })

    observeEvent(input$sets_cell_edit, {
      edit <- input$sets_cell_edit
      req(edit$col == 0L)
      changed <- isolate_names()
      changed[edit$row] <- trimws(edit$value)
      set_names(changed, edit$row, old_names())
      replaceData(
        sets_proxy,
        sets_table(sets(), isolate_names(), old_names()),
        rownames = FALSE,
        resetPaging = FALSE,
        clearSelection = "none"
      )
    })

    # Why the chosen rows cannot be started, NULL when they can.
    setup_problem <- reactive({
      rows <- input$sets_rows_selected
      if (!length(rows)) {
        return("Select at least one isolate.")
      }
      if (any(!is.na(sets()$problem[rows]))) {
        return("Some selected isolates have unusable reads. Click their rows to leave them out.")
      }
      if (any(!is.na(name_problems(isolate_names()[rows])))) {
        return("Some selected isolates need another name.")
      }
      if (!isTruthy(genome_size()) || genome_size() < 0.1 || genome_size() > 20) {
        return("Enter an expected genome size between 0.1 and 20 Mb.")
      }
      NULL
    })
    # The two clicks of a double-click unselect the row and select it again,
    # which is no problem worth showing.
    shown_problem <- debounce(setup_problem, 400)
    output$setup_problem <- renderText(shown_problem())
    observe(toggleState("start", condition = is.null(shown_problem())))

    # --- Running ---------------------------------------------------------------

    observeEvent(input$start, {
      req(is.null(setup_problem()), !active())
      rows <- sort(input$sets_rows_selected)
      chosen <- sets()[rows, , drop = FALSE]
      chosen$isolate <- isolate_names()[rows]
      log_file <- assembly_log_file()
      proc <- tryCatch(
        {
          dir.create(chosen_out(), recursive = TRUE, showWarnings = FALSE)
          if (file.access(chosen_out(), 2L) != 0L) {
            stop("The folder for the assemblies cannot be written to.")
          }
          file.create(log_file)
          start_assembly(
            chosen,
            chosen_out(),
            log_file,
            genome_size = genome_size() * 1e6,
            limits = species_limits(species())
          )
        },
        error = function(e) e
      )
      if (inherits(proc, "error")) {
        log_run("Not started", conditionMessage(proc))
        showNotification(
          paste("Could not start the assembly:", conditionMessage(proc)),
          type = "error",
          duration = 8
        )
        return()
      }
      removeModal()
      live$proc <- proc
      live$log_file <- log_file
      live$isolates <- chosen$isolate
      live$over <- FALSE
      Run$inputs <- unname(KIND_LABELS[chosen$kind])
      Run$shown <- NULL
      log_text("")
      Run$stopped <- FALSE
      Run$type <- isTRUE(input$type_after)
      Run$results <- parse_assembly_log(character(0), chosen$isolate)
      Run$status <- "running"
      log_run("Started", sprintf("%d isolate(s) | log=%s", nrow(chosen), log_file))
    })

    stop_run <- function() stop_assembly(live$proc)
    # Not `stop`, which would hide R's own in this module.
    terminate <- function() {
      log_run("Stop requested")
      Run$stopped <- TRUE
      stop_run()
    }
    session$onSessionEnded(stop_run)

    observe({
      req(active())
      alive <- live$proc$is_alive()
      lines <- readLines(live$log_file, warn = FALSE)
      results <- parse_assembly_log(lines, live$isolates)
      log_text(paste(utils::tail(lines[!startsWith(lines, "@assembly ")], LOG_TAIL), collapse = "\n"))
      stopped <- isolate(Run$stopped)
      Run$shown <- next_shown(results, isolate(Run$shown), isolate(Run$results))
      # The last isolate, too, is shown at 100% for a moment.
      if (alive || !(live$over || stopped)) {
        live$over <- !alive
        Run$results <- results
        invalidateLater(1000, session)
        return()
      }
      # Whatever was still open when the process ended did not get a result.
      open <- is_open(results$status)
      results$status[open] <- if (stopped) "Stopped" else "Failed"
      if (!stopped) {
        results$reason[open] <- "The assembly ended unexpectedly. See the log."
      }
      Run$results <- results
      Run$status <- "done"
      done <- !is.na(results$fasta)
      log_run("Ended", sprintf("%d of %d assembled%s", sum(done), nrow(results), if (stopped) ", stopped" else ""))
      showNotification(
        sprintf("%d of %d genome(s) assembled.", sum(done), nrow(results)),
        type = if (all(done)) "message" else "warning",
        duration = 8
      )
      if (any(done)) {
        # By name, not by the path in the log: on Windows that is WSL's.
        files <- file.path(isolate(chosen_out()), paste0(results$isolate[done], ".fasta"))
        finished(list(
          files = files,
          type = isolate(Run$type) && !stopped,
          n = (isolate(finished())$n %||% 0L) + 1L
        ))
      }
    })

    # --- Panel -----------------------------------------------------------------

    output$summary <- renderUI({
      results <- req(Run$results)
      done <- sum(!is.na(results$fasta))
      div(
        class = "typing-accordion-summary",
        HTML(badge(sprintf("%d/%d assembled", done, nrow(results)), if (active()) "primary" else "secondary")),
        if (any(results$status == "Failed")) {
          HTML(badge(sprintf("%d failed", sum(results$status == "Failed")), "danger"))
        }
      )
    })

    has_results <- reactive(!is.null(Run$results))
    output$results <- renderDT({
      if (!has_results()) {
        return(datatable(
          data.frame(" " = "No reads assembled yet.", check.names = FALSE),
          rownames = FALSE,
          selection = "none",
          options = list(dom = "t", ordering = FALSE)
        ))
      }
      # A new run can hold other isolates, so it draws the table anew; progress
      # within a run is pushed below and keeps the scroll position.
      Run$status
      datatable(
        results_table(isolate(Run$results)),
        rownames = FALSE,
        escape = FALSE,
        selection = "none",
        options = list(dom = "t", paging = FALSE, ordering = FALSE)
      )
    })
    results_proxy <- dataTableProxy("results", session = session)
    observe({
      replaceData(results_proxy, results_table(req(Run$results)), rownames = FALSE, resetPaging = FALSE)
    })

    queue <- reactive({
      results <- req(Run$results)
      cbind(results[c("isolate", "status", "at")], input = Run$inputs)
    })

    progress <- reactive({
      results <- Run$results
      if (is.null(results)) {
        return(NULL)
      }
      total <- nrow(results)
      assembled <- sum(!is.na(results$fasta))
      shown <- Run$shown
      status <- if (is.null(shown)) "Pending" else results$status[shown]
      list(
        percent = if (is.null(shown)) 0 else if (is_done(status)) 100 else round(100 * results$at[shown]),
        done = sum(is_done(results$status)),
        total = total,
        warn = status == "Failed" || (!active() && assembled < total),
        text = if (!active()) {
          sprintf(
            "Assembly %s: %d of %d genome(s) assembled.",
            if (Run$stopped) "terminated" else "finished",
            assembled,
            total
          )
        } else if (is.null(shown)) {
          "Preparing the assembly ..."
        } else {
          sprintf(
            "%s (%d of %d): %s",
            results$isolate[shown],
            shown,
            total,
            if (is_done(status)) status else STEP_LABELS[results$step[shown]] %|% "Starting"
          )
        }
      )
    })

    list(
      finished = finished,
      active = active,
      log = log_text,
      queue = queue,
      progress = progress,
      terminate = terminate
    )
  })
}
