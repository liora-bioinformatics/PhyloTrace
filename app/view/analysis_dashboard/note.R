# app/view/analysis_dashboard/note.R
# The notes of one Analysis: Markdown texts kept beside its saved plots, for
# what the plots do not say themselves (question, methods, interpretation).
#
# One module per Analysis rather than one per note: the cards are plain HTML
# that report the clicked note's id, and all share one editor dialog.

box::use(
  rlang[`%||%`],
  shiny[
    actionButton,
    div,
    icon,
    modalButton,
    modalDialog,
    moduleServer,
    NS,
    observeEvent,
    reactive,
    reactiveVal,
    removeModal,
    renderUI,
    showModal,
    showNotification,
    span,
    tabPanel,
    tabsetPanel,
    tagAppendAttributes,
    tagList,
    tags,
    textAreaInput,
    textInput,
    uiOutput,
  ],
)
box::use(
  app / logic / analysis_store,
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / note_markdown[note_html],
  app / logic / overview_ui[copies_note],
  app / logic / sheet_grid[key_hints],
)

# A note longer than this opens in the wide dialog.
.WIDE_FROM <- 2000L

# A dialog that scrolls inside instead of growing past the window.
.note_modal <- function(body, ...) {
  div(
    class = "scroll-modal",
    class = if (nchar(body) > .WIDE_FROM) "modal-wide",
    modalDialog(..., size = "l")
  )
}

#' The "Add Note" button.
#' @export
add_button <- function(id) {
  actionButton(
    NS(id, "add"),
    "Add Note",
    icon = icon("note-sticky"),
    class = "add-box"
  )
}

# The Markdown a note is formatted with, beside the text it is written in.
.markdown_hints <- function() {
  hint <- function(key, what) list(keys = tags$kbd(key), what = what)
  div(
    class = "ad-note-hints",
    div(class = "control-group-label", "Formatting"),
    key_hints(
      list(
        hint("**text**", "Bold"),
        hint("*text*", "Italic"),
        hint("# text", "Heading"),
        hint("- text", "List"),
        hint("[text](https://...)", "Link")
      ),
      note = "Anyone who gets this database file can read its notes."
    )
  )
}

# The tool buttons of a note's card, like those of a plot's (item.R).
.card_actions <- function(id, note_id) {
  button <- function(title, onclick, ...) {
    tags$button(
      type = "button",
      class = "btn btn-default btn-sm btn-light",
      title = title,
      `aria-label` = title,
      onclick = onclick,
      ...
    )
  }
  report <- function(input) {
    sprintf(
      "Shiny.setInputValue('%s', %d, {priority: 'event'})",
      NS(id, input),
      note_id
    )
  }
  tagList(
    button("Duplicate this note", report("duplicate"), icon("copy")),
    # Handled by app/js/note-editor.js.
    button(
      "Rename",
      NULL,
      class = "ad-note-rename-toggle",
      icon("pencil"),
      icon("check")
    ),
    button("Delete", report("delete_card"), icon("trash"))
  )
}

#' One card per note, to be laid out in the Analysis's grid.
#' @param report_toggle Function of a note's id returning its "Include in
#'   report" button, or `NULL`.
#' @export
cards <- function(
  id,
  notes,
  locked = FALSE,
  report_toggle = function(note_id) NULL
) {
  lapply(seq_len(nrow(notes)), function(i) {
    div(
      class = "ad-plot-box ad-note-box",
      div(
        class = "ad-box-actions",
        # Also on a finalized Analysis: it changes nothing in it.
        report_toggle(notes$id[i]),
        if (!locked) .card_actions(id, notes$id[i])
      ),
      # Clipped by the card; the dialog shows all of it.
      div(class = "ad-note-text", note_html(substr(notes$body[i], 1, 2000))),
      div(
        class = "ad-plot-overlay-info",
        div(
          class = "ad-plot-name",
          title = notes$title[i],
          # Stretched over the whole card, so the card opens the note.
          tags$button(
            type = "button",
            class = "ad-note-open stretched-link",
            onclick = sprintf(
              "Shiny.setInputValue('%s', %d, {priority: 'event'})",
              NS(id, "open"),
              notes$id[i]
            ),
            notes$title[i]
          ),
          # Takes the title's place while the note is renamed. No Shiny input:
          # app/js/note-editor.js reports the new title when it is confirmed.
          if (!locked) {
            div(
              class = "allow-free-text",
              tags$input(
                type = "text",
                class = "form-control ad-note-rename",
                value = analysis_store$limit_name(notes$title[i]),
                maxlength = analysis_store$NAME_MAX_CHARS,
                `aria-label` = "Note title",
                `data-input` = NS(id, "rename"),
                `data-note` = notes$id[i]
              )
            )
          }
        ),
        div(
          class = "ad-plot-overlay-meta",
          span(class = "ad-plot-badge", "Note"),
          span(class = "ad-box-meta", paste("Edited:", notes$modified[i]))
        )
      )
    )
  })
}

#' @export
server <- function(
  id,
  analysis_id,
  db_path = shiny::reactive(NULL),
  db_rev = db_events$new_bus(),
  # TRUE while the Analysis is finalized: notes can only be read.
  locked = shiny::reactive(FALSE)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    notes <- reactive({
      db_events$depend(db_rev, "analyses")
      guard_db_read(
        "Loading notes",
        analysis_store$list_notes(db_path(), analysis_id)
      )
    })

    # The note in the dialog: its id, or NULL for one not saved yet.
    editing <- reactiveVal(NULL)

    # An existing note opens for reading, a new one for writing.
    show_editor <- function(title = "", body = "", read_only = locked()) {
      is_new <- is.null(editing())
      if (isTRUE(read_only)) {
        showModal(.note_modal(
          body,
          title = title,
          div(class = "ad-note-preview", note_html(body)),
          footer = modalButton("Close"),
          easyClose = TRUE
        ))
        return()
      }
      showModal(.note_modal(
        body,
        title = if (is_new) "New Note" else "Note",
        # allow-free-text: display text (isExemptFromCharset, app/js/index.js).
        div(
          class = "allow-free-text ad-note-editor",
          tagAppendAttributes(
            textInput(
              ns("title"),
              "Title",
              value = analysis_store$limit_name(title),
              width = "100%",
              placeholder = "Note"
            ),
            maxlength = analysis_store$NAME_MAX_CHARS,
            # Focused by app/js/note-editor.js.
            autofocus = if (is_new) NA,
            .cssSelector = "input"
          ),
          tabsetPanel(
            selected = if (is_new) "Write" else "Read",
            # In a box of its own: an output has none (display: contents).
            tabPanel(
              "Read",
              div(class = "ad-note-preview", uiOutput(ns("preview")))
            ),
            tabPanel(
              "Write",
              textAreaInput(
                ns("body"),
                label = NULL,
                value = body,
                width = "100%",
                rows = 14,
                placeholder = "Text, formatted with Markdown"
              ),
              .markdown_hints()
            )
          )
        ),
        footer = tagList(
          if (!is_new) {
            actionButton(
              ns("delete"),
              "Delete",
              icon = icon("trash"),
              class = "btn-danger me-auto"
            )
          },
          modalButton("Cancel"),
          actionButton(ns("save"), "Save", class = "btn-primary")
        ),
        # A click beside the dialog must not discard what was typed.
        easyClose = FALSE
      ))
    }

    output$preview <- renderUI(note_html(input$body %||% ""))

    observeEvent(input$add, {
      editing(NULL)
      show_editor()
    })

    # The row of a note a card reported; none when it is gone meanwhile.
    note_row <- function(note_id) {
      all <- notes()
      all[all$id == note_id, ]
    }

    observeEvent(input$open, {
      note <- note_row(input$open)
      if (!nrow(note)) {
        return()
      }
      editing(note$id)
      # Saving a note that was only read in part would lose the rest.
      show_editor(note$title, note$body, locked() || note$cut)
    })

    # Stays open when the write fails, so the text is not lost.
    observeEvent(input$save, {
      title <- trimws(input$title %||% "")
      body <- input$body %||% ""
      if (!nzchar(title) && !nzchar(trimws(body))) {
        showNotification("The note is empty.", type = "warning")
        return()
      }
      saved <- guard_db(
        "Saving the note",
        analysis_store$upsert_note(
          db_path(),
          analysis_id,
          editing(),
          if (nzchar(title)) title else "Note",
          body
        )
      )
      if (db_failed(saved)) {
        return()
      }
      # A second press of Save before the dialog closes updates the same note.
      editing(saved)
      removeModal()
      db_events$bump(db_rev, "analyses")
    })

    observeEvent(input$duplicate, {
      if (!nrow(note_row(input$duplicate))) {
        return()
      }
      copy <- guard_db(
        "Duplicating the note",
        analysis_store$duplicate_note(db_path(), input$duplicate)
      )
      if (db_failed(copy)) {
        return()
      }
      db_events$bump(db_rev, "analyses")
      if (!is.null(copy)) {
        showNotification(
          paste0("Duplicated as '", copy, "'."),
          type = "message"
        )
      }
    })

    # The card stays in edit mode on failure, so the typed title is not lost.
    observeEvent(input$rename, {
      title <- trimws(input$rename$title)
      if (!nzchar(title) || !nrow(note_row(input$rename$id))) {
        return()
      }
      renamed <- guard_db(
        "Renaming the note",
        analysis_store$rename_note(db_path(), input$rename$id, title)
      )
      if (!db_failed(renamed)) {
        db_events$bump(db_rev, "analyses")
      }
    })

    confirm_delete <- function(what, cancel) {
      showModal(modalDialog(
        title = "Delete Note",
        paste0("Permanently delete ", what, "? This cannot be undone."),
        copies_note(db_path()),
        footer = tagList(
          cancel,
          actionButton(ns("confirm_delete"), "Delete Note", class = "btn-danger")
        ),
        easyClose = FALSE
      ))
    }

    observeEvent(
      input$delete,
      confirm_delete("this note", actionButton(ns("cancel_delete"), "Cancel"))
    )

    observeEvent(input$delete_card, {
      note <- note_row(input$delete_card)
      if (!nrow(note)) {
        return()
      }
      editing(note$id)
      confirm_delete(paste0("'", note$title, "'"), modalButton("Cancel"))
    })

    # Back to the editor, with whatever had been typed there.
    observeEvent(
      input$cancel_delete,
      show_editor(input$title %||% "", input$body %||% "")
    )

    observeEvent(input$confirm_delete, {
      removeModal()
      deleted <- guard_db(
        "Deleting the note",
        analysis_store$delete_note(db_path(), editing())
      )
      if (db_failed(deleted)) {
        return()
      }
      db_events$bump(db_rev, "analyses")
    })

    notes
  })
}
