# app/view/assembly.R
#
# "Assemble raw reads" on Add Isolates: for users who have FASTQ files instead
# of genome assemblies. Pick the reads' folder, check the isolates found in it,
# and the finished FASTA files are handed to the typing module, which takes
# them like any other selection (app/view/typing.R).

box::use(
  bslib[accordion_panel],
  DT[datatable, dataTableProxy, DTOutput, renderDT, replaceData],
  htmltools[htmlEscape],
  rlang[`%||%`],
  shiny[
    actionButton,
    checkboxInput,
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
    verbatimTextOutput,
  ],
  shinyjs[toggleState],
)
box::use(
  app /
    logic /
    assembly[
      find_read_sets,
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
# anything, in place of its read type.
sets_table <- function(sets, names) {
  problem <- ifelse(is.na(sets$problem), name_problems(names), sets$problem)
  data.frame(
    Isolate = names,
    Reads = ifelse(
      is.na(problem),
      unname(KIND_LABELS[sets$kind]),
      paste0("<span class=\"text-danger\">", htmlEscape(problem), "</span>")
    ),
    Files = sets$files,
    Size = format_bytes(sets$bytes),
    stringsAsFactors = FALSE
  )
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
      div(
        class = "typing-selection-toolbar",
        actionButton(ns("stop"), "Stop assembly", icon = icon("stop"), class = "btn-sm btn-danger")
      ),
      DTOutput(ns("results")),
      verbatimTextOutput(ns("log"))
    )
  )
}

#' Assembly Module Server
#'
#' @param id Character string. Module id.
#' @param species Reactive. The loaded database's species, `NA` when unknown.
#' @param busy Reactive. `TRUE` while typing runs: both would compete for the
#'   same cores.
#' @param session_reset Reactive whose change stops a run.
#' @return List of reactives: `finished`, a list with the FASTA `files` of the
#'   last run, whether to `type` them right away and the run's number `n`
#'   (`NULL` before the first), and `active`, `TRUE` while a run is going.
#' @export
server <- function(
  id,
  species = reactive(NA_character_),
  busy = reactive(FALSE),
  session_reset = reactive(0L)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    Run <- reactiveValues(status = "idle", results = NULL, stopped = FALSE, type = FALSE)
    sets <- reactiveVal(NULL)
    isolate_names <- reactiveVal(character(0))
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
        showNotification("Wait for the current run to finish, or stop it.", type = "warning")
        return()
      }
      found <- tryCatch(find_read_sets(dir), error = function(e) e)
      if (inherits(found, "error") || !nrow(found)) {
        log_run("No reads found", dir)
        showNotification(
          "No sequencing reads (.fastq, .fastq.gz or .bam) were found in this folder.",
          type = "warning"
        )
        return()
      }
      log_run("Reads found", sprintf("%d isolate(s) | %s", nrow(found), dir))
      sets(found)
      isolate_names(found$isolate)
      chosen_out(file.path(dir, "assemblies"))
      show_setup()
    })

    show_setup <- function() {
      limits <- species_limits(species())
      showModal(modalDialog(
        title = "Assemble raw reads",
        size = "l",
        easyClose = FALSE,
        p(
          "These isolates were found. Double-click a name to change it: it",
          "becomes the isolate's name in the database. Selected rows are assembled."
        ),
        DTOutput(ns("sets")),
        div(
          class = "row g-3 mt-1",
          div(
            class = "col-md-5",
            numericInput(
              ns("size"),
              "Expected genome size (Mb)",
              value = if (length(limits)) round((limits$size_min + limits$size_max) / 2e6, 2) else 5,
              min = 0.1,
              max = 20,
              step = 0.1,
              width = "100%"
            )
          ),
          div(
            class = "col-md-7",
            tags$label(class = "control-label", "Save assemblies to"),
            div(
              class = "d-flex align-items-center gap-2",
              file_dialog$ui(ns("out"), "Change", "folder-open", class = "btn-sm"),
              tags$code(class = "small text-break", textOutput(ns("out_path"), inline = TRUE))
            )
          )
        ),
        checkboxInput(ns("type_after"), "Type the genomes when they are assembled", value = TRUE),
        uiOutput(ns("setup_problem")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("start"), "Start assembly", icon = icon("play"), class = "btn-primary")
        )
      ))
    }

    output$out_path <- renderText(chosen_out())

    output$sets <- renderDT({
      found <- req(sets())
      datatable(
        sets_table(found, found$isolate),
        rownames = FALSE,
        # Isolate names are escaped, the read column holds this module's markup.
        escape = c(1, 3, 4),
        editable = list(target = "cell", disable = list(columns = 1:3)),
        selection = list(mode = "multiple", selected = which(is.na(found$problem))),
        options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollY = "40vh", scrollCollapse = TRUE)
      )
    })
    sets_proxy <- dataTableProxy("sets", session = session)

    observeEvent(input$sets_cell_edit, {
      edit <- input$sets_cell_edit
      req(edit$col == 0L)
      changed <- isolate_names()
      changed[edit$row] <- trimws(edit$value)
      isolate_names(changed)
      replaceData(
        sets_proxy,
        sets_table(sets(), changed),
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
      if (!isTruthy(input$size) || input$size < 0.1 || input$size > 20) {
        return("Enter an expected genome size between 0.1 and 20 Mb.")
      }
      NULL
    })
    output$setup_problem <- renderUI({
      problem <- setup_problem()
      if (!is.null(problem)) p(class = "text-danger small mb-0", problem)
    })
    observe(toggleState("start", condition = is.null(setup_problem())))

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
            genome_size = input$size * 1e6,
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
      Run$stopped <- FALSE
      Run$type <- isTRUE(input$type_after)
      Run$results <- parse_assembly_log(character(0), chosen$isolate)
      Run$status <- "running"
      log_run("Started", sprintf("%d isolate(s) | log=%s", nrow(chosen), log_file))
    })

    observeEvent(input$stop, {
      req(active())
      log_run("Stop requested")
      Run$stopped <- TRUE
      stop_run()
    })

    stop_run <- function() stop_assembly(live$proc)
    session$onSessionEnded(stop_run)
    observeEvent(session_reset(), ignoreInit = TRUE, {
      stop_run()
      Run$status <- "idle"
      Run$results <- NULL
      log_text("")
    })

    observe({
      req(active())
      alive <- live$proc$is_alive()
      lines <- readLines(live$log_file, warn = FALSE)
      results <- parse_assembly_log(lines, live$isolates)
      log_text(paste(utils::tail(lines[!startsWith(lines, "@assembly ")], LOG_TAIL), collapse = "\n"))
      if (alive) {
        Run$results <- results
        invalidateLater(1000, session)
        return()
      }
      # Whatever was still open when the process ended did not get a result.
      open <- results$status %in% c("Pending", "Running")
      stopped <- isolate(Run$stopped)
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

    observe(toggleState("stop", condition = active()))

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

    output$log <- renderText(log_text())

    list(finished = finished, active = active)
  })
}
