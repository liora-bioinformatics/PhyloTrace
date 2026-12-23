/**
 * Reload into a new session when the connection drops (PB-86)
 *
 * A Shiny session served by runApp() cannot be resumed once its websocket
 * closes - which happens when the machine sleeps with the app open. The server
 * keeps running for a grace period after its last session ends
 * (end_session() in app/logic/session_restart.R), so as soon as it answers
 * again the page reloads and opens a new session, which reopens the database
 * the old one had open (PB-88, take_open_db()). The next page says what
 * happened. If the server never answers (it stopped or crashed), Shiny's own
 * "disconnected" overlay stays.
 */

var RETRY_MS = 1000;
// Longest wait for one answer: R may be busy, but a request that a standby cut
// off must not end the retries.
var ANSWER_TIMEOUT_MS = 60 * 1000;
var NOTICE_KEY = "phylotrace-reconnected";
var CLOSE_KEY = "phylotrace-connection-closed";

// How the last connection closed, handed to the reloaded page for the log.
var lastClose = null;

// The page is going away on purpose (a restart, closing the window): its
// socket closing is expected and nothing should be reloaded.
var leaving = false;
window.addEventListener("beforeunload", function () { leaving = true; });

// Tries for as long as the page is open. A deadline by the clock would run out
// during the standby itself, and a machine can doze off again right after
// waking; a stopped server costs one refused local request per second.
function reloadWhenServerAnswers() {
  if (leaving) return;
  fetch(location.href, {
    cache: "no-store",
    signal: AbortSignal.timeout(ANSWER_TIMEOUT_MS)
  }).then(
    function (response) {
      if (!response.ok) throw new Error(response.status);
      try {
        sessionStorage.setItem(NOTICE_KEY, "1");
        if (lastClose) sessionStorage.setItem(CLOSE_KEY, lastClose);
        sessionStorage.setItem(
          "phylotrace-theme",
          document.documentElement.dataset.bsTheme || "light"
        );
      } catch (e) {}
      location.reload();
    }
  ).catch(function () {
    setTimeout(reloadWhenServerAnswers, RETRY_MS);
  });
}

// What closed the connection on waking is not known yet (PB-88): the close
// code says whether the browser, the server or the network gave up on it. The
// socket is gone by then, so the reloaded page sends it to the app's log.
$(document).on("shiny:connected", function (event) {
  event.socket.addEventListener("close", function (e) {
    lastClose = new Date().toISOString() + ", code " + e.code +
      (e.reason ? ", " + e.reason : "") + (e.wasClean ? ", clean" : "");
    console.warn("PhyloTrace: connection closed at " + lastClose);
  });
});

$(document).on("shiny:disconnected", function () {
  // Let a deliberate unload that is already under way set `leaving` first.
  setTimeout(reloadWhenServerAnswers, RETRY_MS);
});

// Sent by the server once per session: at its start when there was no
// database to reopen, or once reopening it has loaded it or stopped at damage.
// A reopen that sends the session back to the start screen sends nothing; the
// session after that one does, so the notice is never lost or left over.
Shiny.addCustomMessageHandler("pt-reconnected", function (msg) {
  var reconnected = false;
  var closed = null;
  try {
    reconnected = sessionStorage.getItem(NOTICE_KEY) === "1";
    closed = sessionStorage.getItem(CLOSE_KEY);
    sessionStorage.removeItem(NOTICE_KEY);
    sessionStorage.removeItem(CLOSE_KEY);
  } catch (e) {}
  if (closed) Shiny.setInputValue(msg.input, closed, { priority: "event" });
  if (!reconnected) return;
  Shiny.notifications.show({
    html: msg.reopened
      ? "The connection to PhyloTrace was interrupted (for example by sleep " +
        "or standby), and your database was reopened. Any typing run in " +
        "progress was cancelled; changes that had not been saved were lost."
      : "The connection to PhyloTrace was interrupted (for example by sleep " +
        "or standby), so the app was reloaded. Changes that had not been " +
        "saved were lost.",
    type: "warning",
    duration: null
  });
});
