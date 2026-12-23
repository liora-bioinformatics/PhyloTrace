// A dialog's `autofocus` field gets the cursor once the dialog is open;
// Bootstrap focuses the dialog itself just before.
document.addEventListener("shown.bs.modal", function (event) {
  var field = event.target.querySelector("[autofocus]");
  if (field) field.focus();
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
