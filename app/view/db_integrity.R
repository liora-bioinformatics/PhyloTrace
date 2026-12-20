# app/view/db_integrity.R
#
# The one place a damaged database is reported (PHYL-124/PHYL-125). Once the
# file is flagged, main.R stops handing its path to the modules, so no view
# keeps spinning or showing a partial table, and this modal offers the way out:
# diagnose, save the report, repair after confirmation, or go back to the start
# screen. The full check is also run on demand from the Database Browser
# sidebar, in a background process the user can cancel.

box::use(
  shiny[
    actionButton, div, downloadButton, downloadHandler, icon, invalidateLater, isolate,
    modalButton, modalDialog, moduleServer, observe, observeEvent, reactiveVal, removeModal,
    showModal, showNotification, tagList, tags,
  ],
  shinyjs[html],
  utils[head],
  waiter[Waiter, spin_flower],
)
box::use(
  app / logic / db_integrity,
  app / logic / logging[log_event],
)

# The overlay of a running check, styled like the Create Database build's: the
# stage and elapsed time are filled in by the poll below.
overlay <- function(ns, path) {
  div(
    class = "spinner-custom",
    spin_flower(),
    div(
      class = "setup-build",
      tags$h5(id = ns("stage"), "Checking the database ..."),
      div(id = "scheme-load", basename(path)),
      div(id = ns("elapsed"), "0:00 elapsed"),
      tags$button(
        type = "button",
        class = "btn btn-primary",
        onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("cancel")),
        "Cancel"
      )
    )
  )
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
# Kinds of diagnosis that mean the file is damaged. "orphans" (records without
# allele calls) is offered a repair but leaves the database usable; "busy"
# means the check could not run.
BROKEN <- c("index", "table", "unreadable")

#' @param leave Function returning to the start screen.
#' @param busy Function, TRUE while a typing run writes to the database: the
#'   full check would hold a read lock for minutes and make pyMLST's commits
#'   fail, and a repair would swap the file under it.
#' @param unsaved Function giving the unsaved work leaving would discard, one
#'   line per item.
#' @export
server <- function(id, leave, busy = function() FALSE, unsaved = function() character(0)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    damaged <- reactiveVal(NULL)
    diag <- NULL

    # Refuses while a typing run is under way; TRUE when it did.
    refuse_while_busy <- function(what) {
      if (!isTRUE(busy())) return(FALSE)
      showNotification(
        paste(what, "has to wait until the typing run has finished or been stopped."),
        type = "warning",
        duration = 8
      )
      TRUE
    }

    unsaved_note <- function() {
      lost <- unsaved()
      if (!length(lost)) return(NULL)
      div(
        class = "alert alert-warning p-2 small",
        icon("triangle-exclamation"),
        " Returning to the start screen discards: ",
        paste(lost, collapse = "; "),
        "."
      )
    }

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
        unsaved_note(),
        easyClose = FALSE,
        footer = tagList(
          actionButton(ns("leave"), "Back to Start Screen"),
          actionButton(ns("diagnose"), "Diagnose", icon = icon("stethoscope"), class = "btn-primary")
        )
      )
    }

    report_modal <- function(d) {
      broken <- !is.null(damaged()) || d$kind %in% BROKEN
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

    # The running check, if any: a job from start_diagnosis() and its overlay.
    job <- reactiveVal(NULL)
    waiter <- NULL
    session$onSessionEnded(function() {
      j <- isolate(job())
      if (!is.null(j)) db_integrity$cancel_diagnosis(j)
    })

    run_diagnosis <- function(path) {
      if (!is.null(isolate(job())) || refuse_while_busy("The integrity check")) return()
      removeModal()
      if (!is.null(diag)) db_integrity$discard_candidate(diag)
      diag <<- NULL
      started <- tryCatch(db_integrity$start_diagnosis(path), error = function(e) e)
      if (inherits(started, "error")) {
        showNotification(paste("The check could not be started:", conditionMessage(started)), type = "error")
        return()
      }
      log_event("DB", "Integrity diagnosis started", path)
      waiter <<- Waiter$new(id = NULL, html = overlay(ns, path))
      waiter$show()
      job(started)
    }

    # Polls the running check once a second: its stage and elapsed time while it
    # runs, the report once it is done.
    observe({
      j <- job()
      if (is.null(j)) return()
      if (j$proc$is_alive()) {
        stage <- db_integrity$diagnosis_stage(j)
        if (!is.null(stage)) html("stage", stage)
        secs <- as.integer(difftime(Sys.time(), j$started, units = "secs"))
        html("elapsed", sprintf("%d:%02d elapsed", secs %/% 60, secs %% 60))
        invalidateLater(1000, session)
        return()
      }
      job(NULL)
      waiter$hide()
      d <- db_integrity$diagnosis_result(j)
      diag <<- d
      if (d$kind %in% BROKEN && is.null(damaged())) {
        flag(c(db_integrity$verdict(d), head(d$integrity, 5)), show = FALSE)
      }
      showModal(report_modal(d))
    })

    observeEvent(input$cancel, {
      j <- job()
      if (is.null(j)) return()
      job(NULL)
      db_integrity$cancel_diagnosis(j)
      waiter$hide()
      showNotification("Integrity check cancelled.", type = "warning", duration = 5)
      # A damaged database still needs a way out.
      if (!is.null(damaged())) showModal(damaged_modal(damaged()))
    })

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
      if (is.null(d$candidate) || refuse_while_busy("The repair")) return()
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
        tags$p("PhyloTrace then returns to the start screen, where you open the database again."),
        unsaved_note(),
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
      if (is.null(d$candidate) || refuse_while_busy("The repair")) return()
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
