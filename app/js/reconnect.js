/**
 * Reload into a new session when the connection drops (PB-86)
 *
 * A Shiny session served by runApp() cannot be resumed once its websocket
 * closes - which happens when the machine sleeps with the app open. The server
 * keeps running for a grace period after its last session ends
 * (end_session() in app/logic/session_restart.R), so as soon as it answers
 * again the page reloads and opens a new session, on the start screen. The
 * next page says why. If the server never answers (it stopped or crashed),
 * Shiny's own "disconnected" overlay stays.
 */

var RETRY_MS = 1000;
// Below RESTART_TIMEOUT_S, after which the server stops.
var GIVE_UP_MS = 25 * 1000;
var NOTICE_KEY = "phylotrace-reconnected";

// The page is going away on purpose (a restart, closing the window): its
// socket closing is expected and nothing should be reloaded.
var leaving = false;
window.addEventListener("beforeunload", function () { leaving = true; });

function reloadWhenServerAnswers(deadline) {
  if (leaving) return;
  fetch(location.href, { cache: "no-store" }).then(
    function (response) {
      if (!response.ok) throw new Error(response.status);
      try {
        sessionStorage.setItem(NOTICE_KEY, "1");
        sessionStorage.setItem(
          "phylotrace-theme",
          document.documentElement.dataset.bsTheme || "light"
        );
      } catch (e) {}
      location.reload();
    }
  ).catch(function () {
    if (Date.now() < deadline) {
      setTimeout(function () { reloadWhenServerAnswers(deadline); }, RETRY_MS);
    }
  });
}

$(document).on("shiny:disconnected", function () {
  // Let a deliberate unload that is already under way set `leaving` first.
  setTimeout(function () {
    reloadWhenServerAnswers(Date.now() + GIVE_UP_MS);
  }, RETRY_MS);
});

$(document).one("shiny:connected", function () {
  var reconnected = false;
  try {
    reconnected = sessionStorage.getItem(NOTICE_KEY) === "1";
    sessionStorage.removeItem(NOTICE_KEY);
  } catch (e) {}
  if (!reconnected) return;
  Shiny.notifications.show({
    html: "The connection to PhyloTrace was interrupted (for example by " +
      "sleep or standby), so the app was reloaded. Please reopen your " +
      "database; changes that had not been saved were lost.",
    type: "warning",
    duration: null
  });
});
