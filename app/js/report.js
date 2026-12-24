// The report dialog and the "Include in report" toggles (app/view/report.R).

// The marks set in the page, by data-report: Shiny puts a card back as it was
// last drawn when its place in the page is made anew, see shiny:bound below.
var marks = {};

// An element's toggle on its card and its check box in the dialog carry the
// same data-report: marking one marks the other, and tells the server.
function mark(el, on) {
  marks[el.dataset.report] = on;
  document
    .querySelectorAll('[data-report="' + CSS.escape(el.dataset.report) + '"]')
    .forEach(function (other) {
      if (other.type === "checkbox") other.checked = on;
      else other.setAttribute("aria-pressed", String(on));
    });
  Shiny.setInputValue(
    el.dataset.reportInput,
    { id: el.dataset.reportId, on: on },
    { priority: "event" }
  );
}

document.addEventListener("click", function (event) {
  var toggle = event.target.closest("button[data-report]");
  if (toggle) mark(toggle, toggle.getAttribute("aria-pressed") !== "true");
});

document.addEventListener("change", function (event) {
  if (event.target.matches("input[data-report]")) {
    mark(event.target, event.target.checked);
  }
});

window.jQuery(document).on("shiny:bound", function (event) {
  event.target.querySelectorAll?.("button[data-report]").forEach(function (el) {
    if (el.dataset.report in marks) {
      el.setAttribute("aria-pressed", String(marks[el.dataset.report]));
    }
  });
});

// The dialog shows one of three states: options, running, done.
if (window.Shiny && typeof window.Shiny.addCustomMessageHandler === "function") {
  window.Shiny.addCustomMessageHandler("pt-report", function (msg) {
    if (msg.forget) {
      Object.keys(marks).forEach(function (key) {
        if (key.startsWith(msg.forget)) delete marks[key];
      });
    }
    var dialog = document.getElementById(msg.dialog);
    // Closed meanwhile.
    if (!dialog) return;
    var modal = dialog.closest(".modal");
    modal.querySelectorAll("[data-show]").forEach(function (el) {
      el.style.display = el.dataset.show === msg.state ? "" : "none";
    });
    if (msg.state === "running") {
      var bar = dialog.querySelector(".progress-bar");
      bar.style.width = msg.value + "%";
      bar.setAttribute("aria-valuenow", msg.value);
      dialog.querySelector(".pt-report-label").textContent = msg.label;
    }
    if (msg.state === "done") {
      if (msg.label) dialog.querySelector(".pt-report-result").textContent = msg.label;
      document.getElementById(msg.download).click();
    }
  });
}
