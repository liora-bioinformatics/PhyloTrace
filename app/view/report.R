# app/view/report.R
#
# The report dialog: what goes in, the progress of the run, the finished file.
# Knows nothing about what a report is about; the module that uses it says which
# elements there are and builds the steps (see app/logic/report_analysis.R).
#
# A card shown elsewhere can carry a toggle for its element (`toggle()` of the
# returned list). Toggle and check box share one mark per element, kept in step
# in the page by app/js/report.js.

box::use(
  shiny[
    actionButton,
    div,
    downloadHandler,
    downloadLink,
    icon,
    modalButton,
    modalDialog,
    moduleServer,
    observeEvent,
    outputOptions,
    showModal,
    showNotification,
    span,
    tagAppendAttributes,
    tags,
    withReactiveDomain,
  ],
  utils[browseURL],
)
box::use(
  app / logic / file_browser[file_root],
  app / logic / logging[log_event, or_log],
  app / logic / report[run_steps, write_report],
)

# One row of the dialog: the check box of an element, with its hint.
.element_ui <- function(ns, el, on, extra = NULL) {
  out <- !is.na(el$unavailable)
  div(
    class = "form-check",
    tags$label(
      class = "form-check-label",
      # No id: Shiny would take it for an input, but app/js/report.js reports it.
      tags$input(
        type = "checkbox",
        class = "form-check-input",
        `data-report` = if (!out) ns(el$id),
        `data-report-input` = ns("mark"),
        `data-report-id` = el$id,
        checked = if (on && !out) NA,
        disabled = if (out) NA
      ),
      el$label,
      span(class = "pt-report-hint", if (out) el$unavailable else el$hint)
    ),
    extra
  )
}

#' The button that opens the dialog.
#' @export
button <- function(id, ...) {
  actionButton(
    shiny::NS(id, "open"),
    "Report",
    icon = icon("file-lines"),
    ...
  )
}

#' @param title Title of the dialog.
#' @param elements Function returning the elements as a data frame: `id` (a
#'   plain identifier), `group`, `label`, `hint`, `default` and `unavailable`
#'   (why it cannot be included, or `NA`). `NULL` keeps the dialog shut.
#' @param build Function of the ids chosen and of `input`, returning a list with
#'   `title`, `kind`, `meta` and `steps`, or `NULL` when it failed. It reads
#'   every reactive the steps need: they run outside of reactivity.
#' @param filename Function returning the file name to offer.
#' @param extras Function of `ns` and `input` returning further controls, named
#'   by the element they belong to.
#' @param reset Reactive; a change forgets all marks and ends a run.
#' @return List with `toggle(id)`, the button for the card of an element.
#' @export
server <- function(
  id,
  title,
  elements,
  build,
  filename,
  extras = function(ns, input) list(),
  reset = shiny::reactive(NULL)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Which elements are in, by id. Outside reactivity: a card drawn again shows
    # its toggle as it was, and marking one draws nothing again.
    marks <- new.env(parent = emptyenv())
    marked <- function(id, default = TRUE) {
      if (is.null(marks[[id]])) default else marks[[id]]
    }

    # The run under way, as an object of its own: a cancelled one no longer is
    # the current one and stops at its next step.
    current <- new.env(parent = emptyenv())
    current$run <- NULL
    current$file <- NULL

    discard <- function() {
      if (!is.null(current$file)) {
        unlink(current$file)
        current$file <- NULL
      }
    }
    session$onSessionEnded(function() {
      current$run <- NULL
      discard()
    })

    observeEvent(
      reset(),
      {
        current$run <- NULL
        rm(list = ls(marks), envir = marks)
        show_state("options", forget = ns(""))
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    # What the page needs to show a state of the dialog (app/js/report.js).
    show_state <- function(state, ...) {
      session$sendCustomMessage(
        "pt-report",
        list(dialog = ns("dialog"), state = state, ...)
      )
    }

    observeEvent(input$mark, {
      id <- input$mark$id
      if (is.character(id) && length(id) == 1L && nzchar(id)) {
        assign(id, isTRUE(input$mark$on), envir = marks)
      }
    })

    observeEvent(input$open, {
      els <- elements()
      if (is.null(els)) {
        return()
      }
      more <- extras(ns, input)
      # Belongs to one state of the dialog; the others start hidden.
      part <- function(tag, state) {
        tagAppendAttributes(
          tag,
          `data-show` = state,
          style = if (state != "options") "display: none;"
        )
      }
      showModal(div(
        class = "scroll-modal pt-report-modal",
        modalDialog(
          title = title,
          size = "l",
          easyClose = FALSE,
          div(
            id = ns("dialog"),
            part(
              div(
                lapply(unique(els$group), function(g) {
                  tags$fieldset(
                    tags$legend(g),
                    lapply(which(els$group == g), function(i) {
                      el <- els[i, ]
                      .element_ui(ns, el, marked(el$id, el$default), more[[el$id]])
                    })
                  )
                }),
                div(class = "form-text", "Anyone who gets the file can read all of it.")
              ),
              "options"
            ),
            part(
              div(
                role = "status",
                div(
                  class = "progress",
                  div(class = "progress-bar", role = "progressbar", style = "width: 0;")
                ),
                div(class = "pt-report-label")
              ),
              "running"
            ),
            part(
              div(role = "status", icon("circle-check"), span(class = "pt-report-result")),
              "done"
            )
          ),
          footer = div(
            class = "pt-report-footer",
            part(
              div(
                modalButton("Cancel"),
                actionButton(ns("create"), "Create report", class = "btn-primary")
              ),
              "options"
            ),
            part(div(actionButton(ns("cancel"), "Cancel")), "running"),
            part(
              div(
                # The file lies on the machine R runs on, which on a shared
                # server is not the reader's.
                if (is.na(file_root())) actionButton(ns("view"), "Open"),
                actionButton(ns("save"), "Save again"),
                modalButton("Close")
              ),
              "done"
            ),
            downloadLink(ns("file"), "", class = "d-none")
          )
        )
      ))
    })

    observeEvent(input$create, {
      els <- elements()
      if (is.null(els) || !is.null(current$run)) {
        return()
      }
      wanted <- mapply(marked, els$id, els$default)
      plan <- build(els$id[wanted & is.na(els$unavailable)], input)
      if (is.null(plan)) {
        return()
      }

      run <- new.env()
      current$run <- run
      active <- function() identical(current$run, run) && !session$isClosed()
      started <- Sys.time()

      finish <- function(sections, failed) {
        current$run <- NULL
        path <- tempfile("report_", fileext = ".html")
        written <- tryCatch(
          write_report(path, plan$title, plan$kind, plan$meta, sections),
          error = identity
        )
        if (inherits(written, "error")) {
          unlink(path)
          log_event("APP", "Report could not be written", conditionMessage(written))
          show_state("options")
          showNotification(
            paste("The report could not be written:", conditionMessage(written)),
            type = "error"
          )
          return()
        }
        discard()
        current$file <- path
        size <- file.size(path) / 1024^2
        log_event("APP", "Report created", sprintf(
          "%.1f MB in %.1f s",
          size,
          as.numeric(difftime(Sys.time(), started, units = "secs"))
        ))
        show_state(
          "done",
          label = sprintf("Report created (%.1f MB).", size),
          download = ns("file")
        )
        if (length(failed)) {
          showNotification(
            paste0("Not in the report: ", paste(failed, collapse = ", "), "."),
            type = "warning",
            duration = NULL
          )
        }
      }

      # The steps run from the event loop, which knows no session: notifications
      # would vanish without a word.
      run_steps(
        plan$steps,
        active = active,
        progress = function(value, label) {
          show_state("running", value = value, label = label)
        },
        done = function(sections, failed) {
          withReactiveDomain(session, finish(sections, failed))
        }
      )
    })

    observeEvent(input$cancel, {
      # Clicked while the file was being written: it is done by now.
      if (is.null(current$run)) {
        return()
      }
      current$run <- NULL
      show_state("options")
    })

    observeEvent(input$save, show_state("done", download = ns("file")))

    observeEvent(input$view, {
      opened <- tryCatch(
        {
          browseURL(current$file)
          TRUE
        },
        error = or_log("Opening the report in a browser", FALSE)
      )
      if (!opened) {
        showNotification(
          "No browser could be started. Open the saved file instead.",
          type = "warning"
        )
      }
    })

    output$file <- downloadHandler(
      filename = function() filename(),
      content = function(file) {
        shiny::req(current$file)
        file.copy(current$file, file, overwrite = TRUE)
      },
      contentType = "text/html"
    )
    # It is never visible, and a suspended download link has no address.
    outputOptions(output, "file", suspendWhenHidden = FALSE)

    list(
      toggle = function(id) {
        on <- marked(id)
        tags$button(
          type = "button",
          class = "btn btn-sm btn-light pt-report-toggle pt-no-lock",
          title = "Include in report",
          `aria-label` = "Include in report",
          `aria-pressed` = if (on) "true" else "false",
          `data-report` = ns(id),
          `data-report-input` = ns("mark"),
          `data-report-id` = id,
          icon("file-circle-check"),
          icon("file-circle-xmark")
        )
      }
    )
  })
}
