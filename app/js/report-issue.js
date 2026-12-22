// Issue reporting: a Report button on every error notification, plus the
// navbar #report-issue button and any [data-report-issue] button. All open the
// report modal of app/view/issue_report.R at once, via the input named in the
// navbar button's data-report-input, then screenshot the page behind it and
// post that to the same input name + "_shot" while the user writes.
//
// The screenshot uses modern-screenshot (vendored in app/static/js), which has
// the browser itself render the page. html2canvas re-implements CSS layout and
// got this app badly wrong (sidebars stacked under the content, wrong fonts).

function isReportModal(node) {
  return node.classList.contains("modal") || node.classList.contains("modal-backdrop");
}

// Entirely outside the window (e.g. table rows scrolled out of view).
function offScreen(el) {
  if (!el || el.nodeType !== 1) return false;
  var b = el.getBoundingClientRect();
  if (!b.width && !b.height) return false; // display: contents wrappers have no box
  return b.bottom < 0 || b.right < 0 || b.top > window.innerHeight || b.left > window.innerWidth;
}

// What the screenshot copies. Copying every node's styles is the slow part, so
// skip what cannot be seen: the report modal itself, hidden tabs and panels
// (they take no space), and the insides of off-screen elements. The outermost
// off-screen element is kept, empty, so it still takes up its space: dropping
// it, e.g. off-screen table rows, stretches the rows that are left.
function keepInShot(node) {
  if (node.nodeType !== 1) return !offScreen(node.parentElement);
  if (isReportModal(node) || getComputedStyle(node).display === "none") return false;
  return !(offScreen(node) && offScreen(node.parentElement));
}

function sendReport(kind, message) {
  var navBtn = document.getElementById("report-issue");
  if (!navBtn || !window.Shiny) return;
  var inputId = navBtn.getAttribute("data-report-input");
  // Ties the screenshot to this report, should an older capture arrive late.
  var id = Date.now() + "-" + Math.random().toString(36).slice(2);
  Shiny.setInputValue(
    inputId,
    { id: id, kind: kind, message: message || "" },
    { priority: "event" }
  );

  var sent = false;
  var postShot = function (shot) {
    if (sent) return;
    sent = true;
    Shiny.setInputValue(inputId + "_shot", { id: id, screenshot: shot || "" }, { priority: "event" });
  };
  // The modal waits for the screenshot only as long as this.
  setTimeout(function () { postShot(""); }, 15000);

  var capture = function () {
    window.modernScreenshot
      .domToJpeg(document.documentElement, {
        quality: 0.7,
        scale: 1,
        width: window.innerWidth,
        height: window.innerHeight,
        filter: keepInShot
      })
      .then(postShot)
      .catch(function () { postShot(""); });
  };
  var start = function () {
    if (window.modernScreenshot) return capture();
    var s = document.createElement("script");
    s.src = "static/js/modern-screenshot.min.js";
    s.onload = capture;
    s.onerror = function () { postShot(""); };
    document.head.appendChild(s);
  };
  // Capture once the modal is up: the capture keeps the browser busy for a
  // moment, and started earlier it would hold back the modal itself.
  var started = false;
  var go = function () {
    if (started) return;
    started = true;
    setTimeout(start, 50);
  };
  document.addEventListener("shown.bs.modal", go, { once: true });
  setTimeout(go, 1500);
}

function decorate(note) {
  if (note.querySelector(".report-issue-btn")) return;
  var btn = document.createElement("button");
  btn.type = "button";
  btn.className = "btn btn-sm btn-outline-danger report-issue-btn mt-1";
  btn.textContent = "Report";
  note.querySelector(".shiny-notification-content").appendChild(btn);
}

document.addEventListener("click", function (event) {
  // [data-report-issue]: the Contact support button on the Help page.
  if (event.target.closest("#report-issue, [data-report-issue]")) {
    sendReport("inquiry", "");
    return;
  }
  var btn = event.target.closest(".report-issue-btn");
  if (!btn) return;
  var note = btn.closest(".shiny-notification");
  var text = note.querySelector(".shiny-notification-content-text");
  sendReport("error", text ? text.innerText.trim() : "");
});

// The notification panel is created lazily, so watch the whole body, but only
// look at added nodes rather than re-scanning the DOM on every mutation.
// The bundle loads in <head>, before <body> exists: observing earlier throws
// and aborts the rest of the bundle (including the splash-screen fade-out).
document.addEventListener("DOMContentLoaded", function () {
  new MutationObserver(function (mutations) {
    mutations.forEach(function (m) {
      m.addedNodes.forEach(function (n) {
        if (n.nodeType !== 1) return;
        var note = n.classList.contains("shiny-notification-error")
          ? n
          : n.closest && n.closest(".shiny-notification-error");
        if (note && note.querySelector(".shiny-notification-content")) decorate(note);
      });
    });
  }).observe(document.body, { childList: true, subtree: true });
});
