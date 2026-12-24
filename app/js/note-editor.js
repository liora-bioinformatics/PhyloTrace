// A dialog's `autofocus` field gets the cursor once the dialog is open;
// Bootstrap focuses the dialog itself just before.
document.addEventListener("shown.bs.modal", function (event) {
  var field = event.target.querySelector("[autofocus]");
  if (field) field.focus();
});

// Renaming a note from its card: the pencil shows a field in place of the
// title, the check (or Enter) reports what was typed, Escape drops it. The
// card is drawn anew once the title is saved, which ends the edit.
function toggleRename(card, save) {
  var field = card.querySelector(".ad-note-rename");
  if (!card.classList.contains("is-renaming")) {
    card.classList.add("is-renaming");
    field.focus();
    field.select();
    return;
  }
  var title = field.value.trim();
  if (save && title && title !== field.defaultValue) {
    Shiny.setInputValue(
      field.dataset.input,
      { id: Number(field.dataset.note), title: title },
      { priority: "event" }
    );
    return;
  }
  field.value = field.defaultValue;
  card.classList.remove("is-renaming");
}

document.addEventListener("click", function (event) {
  var button = event.target.closest(".ad-note-rename-toggle");
  if (button) toggleRename(button.closest(".ad-note-box"), true);
});

document.addEventListener("keydown", function (event) {
  if (!event.target.matches(".ad-note-rename")) return;
  if (event.key !== "Enter" && event.key !== "Escape") return;
  event.preventDefault();
  toggleRename(event.target.closest(".ad-note-box"), event.key === "Enter");
});

// Tab leads from a note's title (app/view/analysis_dashboard/note.R) straight
// to its text, past the Read/Write tabs between them. Shift+Tab still reaches
// those. While the note is being read there is no text field to go to.
document.addEventListener("keydown", function (event) {
  if (event.key !== "Tab" || event.shiftKey) return;
  if (event.target.tagName !== "INPUT") return;
  var editor = event.target.closest(".ad-note-editor");
  var text = editor && editor.querySelector(".tab-pane.active textarea");
  if (!text) return;
  event.preventDefault();
  text.focus();
});
