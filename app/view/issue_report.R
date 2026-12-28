# app/view/issue_report.R
#
# "Report issue / Contact" navbar button and the modal behind it. The modal is
# also opened from the Report button app/js/report-issue.js adds to every error
# notification. The modal opens at once; the screenshot of the page behind it
# arrives a few seconds later (input report_issue_shot) and replaces a spinner.

box::use(
  later[later],
  shiny[
    actionButton, checkboxInput, div, icon, isRunning, modalButton, modalDialog,
    moduleServer, NS, observeEvent, p, reactiveVal, removeModal, renderUI,
    showModal, showNotification, tagList, tags, textAreaInput, textInput,
    uiOutput
  ],
)
box::use(
  app / logic / issue_report[build_report, flush_outbox],
  app / logic / logging[or_log],
  app / logic / urls[PRIVACY],
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  # Bare button: main.R places it inside the navbar-utilities cluster.
  tags$button(
    id = "report-issue",
    type = "button",
    class = "btn btn-default",
    title = "Report issue / Contact",
    `aria-label` = "Report issue or contact support",
    # report-issue.js posts {id, kind, message} to this input, and the
    # screenshot as {id, screenshot} to this input + "_shot"
    `data-report-input` = ns("report_issue"),
    icon("life-ring")
  )
}

# Seconds between retries of reports that could not be sent.
RETRY_EVERY_S <- 300

#' @export
server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    pending <- reactiveVal(NULL) # the open report: {id, kind, message}
    shot <- reactiveVal(NULL) # NULL while capturing, "" if none, else data URL

    # Send reports a previous session could not, once startup has settled, and
    # retry every few minutes after that, so a report queued offline goes out
    # once the connection is back rather than at the next start.
    retry <- function() {
      if (session$isClosed()) return()
      tryCatch(flush_outbox(), error = or_log("Sending waiting issue reports"))
      later(retry, RETRY_EVERY_S)
    }
    # Not in tests: testServer() runs until no timer is left.
    if (isRunning()) {
      later(retry, 10)
    }

    observeEvent(input$report_issue, {
      r <- input$report_issue
      pending(r)
      shot(NULL)
      is_error <- identical(r$kind, "error")
      showModal(modalDialog(
        title = if (is_error) "Report this error" else "Contact PhyloTrace support",
        easyClose = FALSE,
        size = "xl",
        # .info-modal caps the dialog at the viewport and scrolls the body, keeping
        # Send in view; .issue-report-modal widens it for the two columns below.
        class = "info-modal issue-report-modal",
        if (is_error) {
          div(class = "alert alert-danger py-2", r$message)
        },
        div(
          class = "row",
          div(
            class = "col-md-6",
            textAreaInput(
              ns("comment"),
              if (is_error) "What were you doing when this happened?" else "Your message",
              width = "100%",
              rows = 5
            ),
            div(
              class = "allow-free-text",
              textInput(ns("email"), "Your email (optional, for a reply)", width = "100%")
            ),
            checkboxInput(ns("include_logs"), "Include recent logs", TRUE),
            p(
              class = "text-muted mb-0",
              style = "font-size:0.8rem;",
              "Logs (file names and app events; no sequence data, folders or names of typed ",
              "isolates) and the screenshot go to Liora Bioinformatics only when you click Send, ",
              "solely to handle your request. ",
              if (is_error) {
                "The error text above is sent with your report, including any names in it. "
              },
              "Offline, the report is sent at next start. ",
              "Storage, protection and your GDPR rights: see our ",
              tags$a(
                href = PRIVACY, target = "_blank", rel = "noopener noreferrer", "Privacy Policy"
              ),
              "."
            ),
            p(
              class = "text-muted mt-2 mb-0",
              style = "font-size:0.8rem;",
              "Prefer email? Write to ",
              tags$a(href = "mailto:info@phylotrace.com", "info@phylotrace.com", .noWS = "after"),
              "."
            )
          ),
          div(class = "col-md-6", uiOutput(ns("shot_ui")))
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("send"), "Send", class = "btn-primary", icon = icon("paper-plane"))
        )
      ))
    })

    output$shot_ui <- renderUI({
      s <- shot()
      if (is.null(s)) {
        return(div(
          class = "text-muted small my-2",
          icon("spinner", class = "fa-spin"), " Taking screenshot..."
        ))
      }
      if (!nzchar(s)) {
        return(NULL)
      }
      tagList(
        checkboxInput(ns("include_shot"), "Include screenshot", FALSE),
        tags$img(
          src = s,
          style = "display:block;width:100%;border:1px solid var(--bs-border-color);"
        )
      )
    })

    finish <- function(v) {
      r <- pending()
      zip <- build_report(
        kind = r$kind,
        message = r$message,
        comment = v$comment,
        email = v$email,
        screenshot = if (v$include_shot) shot(),
        include_logs = v$include_logs
      )
      if (is.null(zip)) {
        # A warning, not an error: report-issue.js would offer to report this toast.
        showNotification(
          paste(
            "Could not create the report. Please try again or email",
            "info@phylotrace.com."
          ),
          type = "warning",
          duration = 10
        )
      } else {
        # Background upload of the outbox, this report included; a failure
        # stays silent and is retried later.
        flush_outbox()
      }
      pending(NULL)
    }

    observeEvent(input$report_issue_shot, {
      s <- input$report_issue_shot
      if (is.null(pending()) || !identical(s$id, pending()$id)) {
        return()
      }
      shot(s$screenshot)
    })

    observeEvent(input$send, {
      r <- pending()
      req_comment <- trimws(input$comment)
      if (!identical(r$kind, "error") && !nzchar(req_comment)) {
        showNotification("Please write a message first.", type = "warning")
        return()
      }
      v <- list(
        comment = req_comment,
        email = trimws(input$email),
        include_logs = isTRUE(input$include_logs),
        # Opt-in: off by default, and off while the screenshot is not shown yet.
        include_shot = !is.null(shot()) && isTRUE(input$include_shot)
      )
      removeModal()
      showNotification("Thank you - your report is being sent.", type = "message")
      finish(v)
    })
  })
}
