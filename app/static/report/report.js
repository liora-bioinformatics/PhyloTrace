// Runs inside every generated report (app/logic/report.R embeds it). No
// library, and nothing here may fetch anything: the page's policy forbids it.
(function () {
  document.getElementById("rp-print").addEventListener("click", function () {
    window.print();
  });

  // A figure is shown as wide as the page; a click shows it pixel by pixel,
  // scrolled inside its frame.
  document.querySelectorAll(".rp-zoom").forEach(function (button) {
    button.addEventListener("click", function () {
      button.classList.toggle("is-large");
    });
  });

  // Marks the section being read in the contents list: the last one whose
  // heading has passed the upper part of the window.
  var links = Array.from(document.querySelectorAll(".rp-toc a"));
  var sections = links.map(function (a) {
    return document.getElementById(a.getAttribute("href").slice(1));
  });
  var queued = false;
  function mark() {
    queued = false;
    var current = 0;
    sections.forEach(function (s, i) {
      if (s.getBoundingClientRect().top < window.innerHeight * 0.3) current = i;
    });
    // The last one may be too short to ever get that far up.
    var end = document.documentElement;
    if (window.scrollY > 0 && window.innerHeight + window.scrollY >= end.scrollHeight - 2) {
      current = sections.length - 1;
    }
    links.forEach(function (a, i) {
      if (i === current) a.setAttribute("aria-current", "true");
      else a.removeAttribute("aria-current");
    });
  }
  function queue() {
    if (queued) return;
    queued = true;
    requestAnimationFrame(mark);
  }
  window.addEventListener("scroll", queue, { passive: true });
  window.addEventListener("resize", queue);
  mark();
})();
