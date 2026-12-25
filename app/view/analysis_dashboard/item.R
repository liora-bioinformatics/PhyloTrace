# app/view/analysis_dashboard/item.R
# Tier 1: a single saved Plot, rendered as a value box with a live thumbnail.
#
# The box is data-driven: it reads its own row from the database (keyed by
# `plot_id`) and re-reads whenever the `analyses` revision advances (app/logic/db_events.R), so
# an overwrite (new thumbnail), rename, or delete elsewhere is reflected here
# without re-instantiating the module. Clicking the thumbnail (or the open
# button) bubbles an "open this plot" request up to the dashboard, which asks
# the Visualization module to restore it.

box::use(
  shiny[
    NS,
    actionButton,
    div,
    icon,
    modalButton,
    modalDialog,
    moduleServer,
    observeEvent,
    outputOptions,
    p,
    reactive,
    reactiveVal,
    removeModal,
    renderUI,
    req,
    showModal,
    showNotification,
    span,
    tagAppendAttributes,
    tagList,
    tags,
    textInput,
    uiOutput,
  ],
  bslib[
    value_box,
  ],
  app / logic / analysis_data[plot_changes],
  app / logic / analysis_store,
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / overview_ui[copies_note],
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("box_container"))
}

.has_thumb <- function(b64) length(b64) == 1 && analysis_store$is_image(b64)

# The plot miniature, or a neutral placeholder when no thumbnail was captured.
.thumb_ui <- function(b64, ns) {
  inner <- if (.has_thumb(b64)) {
    tags$img(
      src = paste0("data:image/png;base64,", b64),
      class = "ad-plot-thumb",
      alt = "plot preview"
    )
  } else {
    div(class = "ad-plot-thumb ad-plot-thumb-empty", icon("image"))
  }

  # Clicking the preview triggers the (visually hidden) open button.
  div(
    class = "ad-plot-thumb-wrap",
    title = "Open in Visualization",
    onclick = sprintf(
      "document.getElementById('%s').click()",
      ns("open_plot")
    ),
    inner
  )
}

#' @export
server <- function(
  id,
  plot_id,
  db_path = shiny::reactive(NULL),
  db_rev = db_events$new_bus(),
  on_open = function(plot_id) NULL,
  analysis_isolates = shiny::reactive(NULL),
  # Checksums of the isolate data (db_store's `state`).
  data_state = shiny::reactive(NULL),
  # TRUE while the Analysis is finalized: the plot can only be opened.
  locked = shiny::reactive(FALSE),
  # Returns the plot's "Include in report" button, or NULL.
  report_toggle = function() NULL,
  session_reset = shiny::reactive(0L)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    is_editing <- reactiveVal(FALSE)

    # This plot's current persisted row; re-read on every change tick.
    plot_row <- reactive({
      db_events$depend(db_rev, "analyses")
      guard_db_read(
        "Loading saved plots",
        analysis_store$get_plot(db_path(), plot_id)
      )
    })

    observeEvent(session_reset(), is_editing(FALSE), ignoreInit = TRUE)

    # What has changed since this plot was drawn: the isolates its Analysis
    # stands for, or the data behind them.
    changes <- reactive({
      plot_changes(plot_row(), analysis_isolates(), data_state)
    })

    # Clicking the thumbnail opens the plot (via the hidden .ad-open-trigger
    # button below) -> bubble the request up to the dashboard.
    observeEvent(input$open_plot, {
      req(plot_id)
      on_open(plot_id)
    })

    # Inline rename: pencil enters edit mode, check commits to the database.
    observeEvent(input$toggle_edit, {
      if (is_editing()) {
        new_name <- input$title_input
        if (!is.null(new_name) && nzchar(new_name)) {
          # Stays in edit mode on failure, so the typed name is not lost.
          renamed <- guard_db(
            "Renaming the plot",
            analysis_store$rename_plot(db_path(), plot_id, new_name)
          )
          if (db_failed(renamed)) {
            return()
          }
          db_events$bump(db_rev, "analyses")
        }
        is_editing(FALSE)
      } else {
        is_editing(TRUE)
      }
    })

    observeEvent(input$trigger_delete_box, {
      row <- plot_row()
      showModal(modalDialog(
        title = "Delete Plot",
        paste0(
          "Are you sure you want to permanently delete '",
          if (is.null(row)) "this plot" else row$name,
          "'?"
        ),
        copies_note(db_path()),
        footer = list(
          actionButton(
            ns("confirm_delete_box"),
            "Delete Plot",
            class = "btn-danger"
          ),
          modalButton("Cancel")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_delete_box, {
      removeModal()
      deleted <- guard_db(
        "Deleting the plot",
        analysis_store$delete_plot(db_path(), plot_id)
      )
      if (db_failed(deleted)) {
        return()
      }
      db_events$bump(db_rev, "analyses")
    })

    output$box_container <- renderUI({
      row <- plot_row()
      # Deleted rows briefly render nothing; the group drops the box on refresh.
      if (is.null(row)) {
        return(NULL)
      }

      header_content <- if (is_editing()) {
        # allow-free-text: a plot name is display text, so it takes spaces and
        # punctuation — it opts out of the identifier charset restriction in
        # app/js/index.js.
        div(
          class = "allow-free-text",
          tagAppendAttributes(
            textInput(
              ns("title_input"),
              label = NULL,
              value = analysis_store$limit_name(row$name),
              width = "100%"
            ),
            maxlength = analysis_store$NAME_MAX_CHARS,
            .cssSelector = "input"
          )
        )
      } else {
        row$name
      }

      btn_icon <- if (is_editing()) icon("check") else icon("pencil")

      div(
        class = "ad-plot-box",
        # Fills the box edge-to-edge; everything else overlays on top of it.
        .thumb_ui(row$thumb_b64, ns),
        div(
          class = "ad-box-actions",
          # A plot without an image cannot be in a report.
          if (.has_thumb(row$thumb_b64)) report_toggle(),
          if (!isTRUE(locked())) tagList(
            actionButton(
              ns("duplicate_plot"),
              label = NULL,
              icon = icon("copy"),
              class = "btn-sm btn-light",
              title = "Duplicate this plot"
            ),
            actionButton(
              ns("toggle_edit"),
              label = NULL,
              icon = btn_icon,
              class = "btn-sm btn-light",
              title = "Rename"
            ),
            actionButton(
              ns("trigger_delete_box"),
              label = NULL,
              icon = icon("trash"),
              class = "btn-sm btn-light",
              title = "Delete"
            )
          )
        ),
        # A card that no longer shows what the database holds says so.
        if (length(changes())) {
          span(
            class = "ad-plot-stale",
            title = paste(
              c("Since this plot was saved:", changes()),
              collapse = "\n"
            ),
            icon("triangle-exclamation"),
            " Data changed"
          )
        },
        div(
          class = "ad-plot-overlay-info",
          div(class = "ad-plot-name", title = row$name, header_content),
          div(
            class = "ad-plot-overlay-meta",
            span(class = "ad-plot-badge", row$plot_type),
            span(class = "ad-box-meta", paste("Saved:", row$created))
          )
        ),
        # Hidden open trigger, clicked by the thumbnail wrapper.
        actionButton(
          ns("open_plot"),
          label = NULL,
          class = "ad-open-trigger"
        )
      )
    })

    # Eager, so the box and its thumbnail are ready before the dashboard tab
    # is first shown; see the matching note in group.R.
    outputOptions(output, "box_container", suspendWhenHidden = FALSE)

    # Duplicate: copies this plot's settings snapshot and thumbnail into a new
    # card in the same Analysis. Purely additive, so no confirmation — but the
    # copy is appended at the end of the row and may be off-screen, hence the
    # notification naming it.
    observeEvent(input$duplicate_plot, {
      req(plot_id)
      new_id <- guard_db(
        "Duplicating the plot",
        analysis_store$duplicate_plot(db_path(), plot_id)
      )
      if (db_failed(new_id)) {
        return()
      }
      if (is.null(new_id)) {
        showNotification("Could not duplicate this plot.", type = "error")
        return()
      }
      db_events$bump(db_rev, "analyses")
      # The copy already exists; failing to read its name back only costs the
      # notification its label.
      copy <- guard_db(
        "Loading the duplicated plot",
        analysis_store$get_plot(db_path(), new_id)
      )
      showNotification(
        paste0(
          "Duplicated as '",
          if (db_failed(copy) || is.null(copy)) "copy" else copy$name,
          "'."
        ),
        type = "message"
      )
    })
  })
}
