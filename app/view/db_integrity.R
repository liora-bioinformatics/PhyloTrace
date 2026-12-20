# app/view/db_integrity.R
#
# The one place a damaged database is reported (PHYL-124/PHYL-125). Once the
# file is flagged, main.R stops handing its path to the modules, so no view
# keeps spinning or showing a partial table, and this modal offers the way out:
# diagnose, save the report, repair after confirmation, or go back to the start
# screen. The full check is also run on demand from Isolates > Diagnostics.

box::use(
  shiny[
    actionButton, div, downloadButton, downloadHandler, icon, isolate, modalButton,
    modalDialog, moduleServer, observeEvent, reactiveVal, removeModal, showModal,
    tableOutput, tagList, tags, withReactiveDomain,
  ],
  utils[head],
  waiter[Waiter, spin_flower],
)
box::use(
  app / logic / db_integrity,
  app / logic / logging[log_event],
)

overlay <- function(stage) {
  div(class = "spinner-custom", spin_flower(), tags$h5(stage))
}

counts_table <- function(before, after) {
  if (is.null(before)) return(NULL)
  rows <- before[, c("table", "isolates")]
  names(rows)[2] <- "Isolates"
  if (!is.null(after)) rows[["After repair"]] <- after$isolates[match(rows$table, after$table)]
  names(rows)[1] <- "Table"
  tags$table(
    class = "table table-sm w-auto",
    tags$thead(tags$tr(lapply(names(rows), tags$th))),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      tags$tr(lapply(rows[i, ], function(v) tags$td(ifelse(is.na(v), "unreadable", format(v)))))
    }))
  )
}

retype_list <- function(isolates) {
  if (!length(isolates)) return(NULL)
  tagList(
    tags$p(tags$strong(sprintf(
      "%d isolate%s to retype:", length(isolates), if (length(isolates) == 1) "" else "s"
    ))),
    tags$pre(class = "small", style = "max-height: 10em; overflow: auto;", paste(isolates, collapse = "\n"))
  )
}

#' @export
server <- function(id, leave) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    damaged <- reactiveVal(NULL)
    diag <- NULL

    damaged_modal <- function(reason) {
      modalDialog(
        title = tagList(icon("triangle-exclamation"), " Database damaged"),
        tags$p(
          "PhyloTrace found damage in the database file and has stopped reading it,",
          "so no view shows partial or wrong data."
        ),
        tags$pre(class = "small", style = "max-height: 8em; overflow: auto;", paste(head(reason, 10), collapse = "\n")),
        tags$p(
          "Diagnose it to see what is damaged, which isolates are affected and whether",
          "it can be repaired. Nothing is changed until you confirm a repair."
        ),
        easyClose = FALSE,
        footer = tagList(
          actionButton(ns("leave"), "Back to Start Screen"),
          actionButton(ns("diagnose"), "Diagnose", icon = icon("stethoscope"), class = "btn-primary")
        )
      )
    }

    report_modal <- function(d) {
      broken <- !is.null(damaged()) || d$kind != "ok"
      objects <- d$objects
      modalDialog(
        title = tagList(icon(if (broken) "triangle-exclamation" else "circle-check"), " Database integrity"),
        size = "l",
        tags$p(tags$strong(db_integrity$verdict(d))),
        if (!is.null(d$error)) tags$div(class = "alert alert-danger p-2", d$error),
        if (!is.null(objects) && nrow(objects)) {
          tags$p("Damaged: ", paste(sprintf("%s %s", objects$type, objects$name), collapse = ", "))
        },
        if (isTRUE(d$header$truncated)) tags$p("The file is shorter than its header says: a write was cut off."),
        counts_table(d$counts, d$after),
        retype_list(d$retype),
        if (!is.null(d$candidate)) {
          tags$p(class = "text-muted small",
            "The repaired database has been built and checked; it replaces the damaged file only when you confirm.")
        },
        easyClose = FALSE,
        footer = tagList(
          downloadButton(ns("report"), "Save Report"),
          if (broken) actionButton(ns("leave"), "Back to Start Screen") else modalButton("Close"),
          if (!is.null(d$candidate)) actionButton(ns("repair"), "Repair ...", icon = icon("wrench"), class = "btn-primary")
        )
      )
    }

    run_diagnosis <- function(path) {
      removeModal()
      w <- Waiter$new(id = NULL, html = overlay("Checking the database ..."))
      w$show()
      later::later(function() {
        withReactiveDomain(session, isolate({
          d <- tryCatch(
            db_integrity$diagnose(path, progress = function(stage) w$update(html = overlay(stage))),
            error = function(e) list(path = path, kind = "unreadable", error = conditionMessage(e), header = list())
          )
          w$hide()
          if (!is.null(diag)) db_integrity$discard_candidate(diag)
          diag <<- d
          if (d$kind != "ok" && is.null(damaged())) {
            flag(c(db_integrity$verdict(d), head(d$integrity, 5)), show = FALSE)
          }
          showModal(report_modal(d))
        }))
      }, 0.1)
    }

    # Flags the loaded database as damaged and shows the modal (once).
    flag <- function(reason, show = TRUE) {
      if (!is.null(damaged())) return(invisible())
      log_event("DB", "Database flagged as damaged", paste(head(reason, 3), collapse = " / "))
      damaged(reason)
      if (show) showModal(damaged_modal(reason))
    }

    current_path <- reactiveVal(NULL)

    observeEvent(input$diagnose, run_diagnosis(current_path()))

    observeEvent(input$leave, {
      if (!is.null(diag)) db_integrity$discard_candidate(diag)
      diag <<- NULL
      removeModal()
      leave()
    })

    observeEvent(input$repair, {
      d <- diag
      kept <- paste0(basename(d$path), ".corrupt-<date-time>")
      showModal(modalDialog(
        title = "Repair the database?",
        tags$p(
          "The damaged file is kept next to the database as ", tags$code(kept),
          " and never deleted. The repaired database takes its place."
        ),
        if (length(d$retype)) {
          tags$p(sprintf(
            "%d isolate%s will be removed with all their records and need retyping.",
            length(d$retype), if (length(d$retype) == 1) "" else "s"
          ))
        } else {
          tags$p("No isolate is lost.")
        },
        easyClose = FALSE,
        footer = tagList(
          actionButton(ns("back_to_report"), "Cancel"),
          actionButton(ns("confirm_repair"), "Repair", icon = icon("wrench"), class = "btn-danger")
        )
      ))
    })

    observeEvent(input$back_to_report, showModal(report_modal(diag)))

    observeEvent(input$confirm_repair, {
      d <- diag
      kept <- tryCatch(db_integrity$apply_repair(d), error = function(e) e)
      if (inherits(kept, "error")) {
        log_event("DB", "Repair failed", conditionMessage(kept))
        showModal(modalDialog(
          title = tagList(icon("triangle-exclamation"), " Repair failed"),
          tags$p(conditionMessage(kept)),
          tags$p("The database file was not changed."),
          easyClose = FALSE,
          footer = actionButton(ns("leave"), "Back to Start Screen")
        ))
        return()
      }
      diag <<- NULL
      showModal(modalDialog(
        title = tagList(icon("circle-check"), " Database repaired"),
        size = "l",
        tags$p("The repaired database passed the integrity check. The damaged file was kept as:"),
        tags$pre(class = "small", kept),
        counts_table(d$counts, d$after),
        retype_list(d$retype),
        tags$p("Open the database again from the start screen", if (length(d$retype)) " and retype the isolates listed above", "."),
        easyClose = FALSE,
        footer = tagList(
          if (length(d$retype)) downloadButton(ns("retype"), "Save Retype List"),
          actionButton(ns("leave_repaired"), "Back to Start Screen", class = "btn-primary")
        )
      ))
      # Kept for the retype download below.
      diag <<- d["retype"]
    })

    observeEvent(input$leave_repaired, {
      diag <<- NULL
      removeModal()
      leave()
    })

    output$report <- downloadHandler(
      filename = function() format(Sys.time(), "phylotrace_integrity_%Y%m%d_%H%M%S.txt"),
      content = function(file) writeLines(db_integrity$format_report(diag), file)
    )

    output$retype <- downloadHandler(
      filename = function() "isolates_to_retype.txt",
      content = function(file) writeLines(diag$retype, file)
    )

    list(
      damaged = damaged,
      # Called with the database path whenever it changes, so a flag raised
      # from anywhere knows which file to diagnose.
      set_path = function(path) current_path(path),
      flag = flag,
      check = function() {
        p <- isolate(current_path())
        if (length(p) && !is.na(p) && nzchar(p)) run_diagnosis(p)
      }
    )
  })
}
