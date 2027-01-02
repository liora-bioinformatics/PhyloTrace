import "./busy-shield";
import "./delayed-busy";
import "./dt-column-sizing";
import "./dt-column-visibility";
import "./dt-filter-exact";
import "./dt-filter-popup";
import "./dt-filter-scope";
import "./dt-grid-patch";
import "./dt-visibility-resync";
import "./file-browser";
import "./layer-drag";
import "./navbar-menu";
import "./note-editor";
import "./plot-reveal";
import "./reconnect";
import "./report";
import "./report-issue";
import "./virtual-select-count-label";
import "./virtual-select-popup-confirm";
import "./virtual-select-popup-refresh";
import "./virtual-select-text";
import "./viz-anim";
import "./viz-plot-zoom";
import "./viz-scale-swatch";
import "./viz-tab-strip";

export { attachColumnWidths } from "./dt-column-widths";
export { attachGridWindow, createAllRows } from "./dt-grid-window";
export { attachRowDrag } from "./dt-row-drag";
export { attachSheet } from "./dt-sheet";

/**
 * Determines whether an input element is exempt from character set sanitization.
 *
 * Exempts search filters, color pickers, and explicit display text containers (.allow-free-text)
 * where spaces, punctuation, or special characters are required.
 */
function isExemptFromCharset(el) {
  return Boolean(
    el.classList.contains("pcr-result") || // Color picker hex value
    el.closest(".pickr") ||                 // Color picker component container
    el.closest(".bs-searchbox") ||          // Bootstrap-select search filter
    el.closest(".vscomp-dropbox") ||        // Virtual-select search filter
    el.closest(".selectize-control") ||     // Selectize input filter
    el.closest(".dropdown-menu") ||         // Generic dropdown search field
    el.closest(".allow-free-text")          // Opt-out wrapper for display text (e.g., plot titles/labels)
  );
}

// Restrict default text inputs to filesystem and SQL-safe characters ([a-zA-Z0-9_-]).
document.addEventListener("input", function (event) {
  var el = event.target;
  var isText = el.tagName === "INPUT" && el.type === "text";
  var isHot = el.classList.contains("handsontableInput");
  if (!(isText || isHot)) return;
  if (isExemptFromCharset(el)) return;

  var regex = /^[a-zA-Z0-9_-]*$/;
  if (!regex.test(el.value)) {
    el.value = el.value.replace(/[^a-zA-Z0-9_-]/g, "");
  }
});

// The colour picker opens outside the dialog it belongs to, and Bootstrap hands
// the focus back to the dialog from anywhere outside it: a hex code could not be
// typed. Caught on the window, ahead of Bootstrap's listener on the document.
window.addEventListener("focusin", function (event) {
  if (event.target.closest && event.target.closest(".pcr-app")) {
    event.stopPropagation();
  }
}, true);

// Fades out and cleans up the initial splash loading screen upon initial Shiny idle.
$(document).one("shiny:idle", function () {
  setTimeout(function () {
    var overlay = document.querySelector(".waiter-overlay");
    if (!overlay) return;
    overlay.style.transition = "opacity 0.4s ease";
    overlay.style.opacity = "0";
    setTimeout(function () { overlay.remove(); }, 400);
  }, 1500);
});