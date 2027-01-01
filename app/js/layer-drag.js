/**
 * Reorders the mapping cards of a sidebar list by their dotted grip.
 *
 * Dragging moves the cards live, and the new order is reported once, on
 * release, as the list's ids in its `data-order-input`. The grip is a button,
 * so the arrow keys do the same from the keyboard.
 */

var drag = null;
var refocus = null;

function cards(list) {
  return Array.from(list.querySelectorAll(":scope > [data-layer-id]"));
}

function order(list) {
  return cards(list).map(function (card) {
    return card.dataset.layerId;
  });
}

function report(list) {
  if (!window.Shiny) return;
  Shiny.setInputValue(list.dataset.orderInput, order(list), { priority: "event" });
}

function finish(cancelled) {
  if (!drag) return;
  var done = drag;
  drag = null;
  done.card.classList.remove("is-dragging");
  document.body.classList.remove("layer-dragging");
  // The server redrew the list mid-drag: these cards are no longer the page's.
  if (!done.list.isConnected) return;
  if (cancelled) {
    done.before.forEach(function (card) {
      done.list.appendChild(card);
    });
    return;
  }
  var now = cards(done.list);
  var moved = now.some(function (card, i) {
    return card !== done.before[i];
  });
  if (moved) report(done.list);
}

document.addEventListener("pointerdown", function (event) {
  var grip = event.target.closest && event.target.closest(".tree-layer_grip");
  if (!grip || event.button !== 0 || drag) return;
  event.preventDefault();
  grip.focus();
  var card = grip.closest("[data-layer-id]");
  var list = card.parentElement;
  drag = { card: card, list: list, before: cards(list), pointer: event.pointerId };
  card.classList.add("is-dragging");
  document.body.classList.add("layer-dragging");
});

document.addEventListener("pointermove", function (event) {
  if (!drag || event.pointerId !== drag.pointer) return;
  var all = cards(drag.list);
  var at = all.indexOf(drag.card);
  // The neighbours step over the dragged card, never the other way round:
  // taking the card itself out of the page would end a touch on it.
  for (var i = at - 1; i >= 0; i -= 1) {
    var above = all[i].getBoundingClientRect();
    if (event.clientY > above.top + above.height / 2) break;
    drag.card.after(all[i]);
  }
  for (var j = at + 1; j < all.length; j += 1) {
    var below = all[j].getBoundingClientRect();
    if (event.clientY < below.top + below.height / 2) break;
    drag.card.before(all[j]);
  }
});

document.addEventListener("pointerup", function (event) {
  if (drag && event.pointerId === drag.pointer) finish(false);
});

document.addEventListener("pointercancel", function (event) {
  if (drag && event.pointerId === drag.pointer) finish(true);
});

document.addEventListener("keydown", function (event) {
  if (drag && event.key === "Escape") {
    finish(true);
    return;
  }
  var grip = event.target.closest && event.target.closest(".tree-layer_grip");
  if (!grip || drag || (event.key !== "ArrowUp" && event.key !== "ArrowDown")) return;
  event.preventDefault();
  var card = grip.closest("[data-layer-id]");
  var list = card.parentElement;
  var up = event.key === "ArrowUp";
  var other = up ? card.previousElementSibling : card.nextElementSibling;
  if (!other) return;
  if (up) card.after(other);
  else card.before(other);
  refocus = { input: list.dataset.orderInput, id: card.dataset.layerId };
  report(list);
});

// The server redraws the cards in their new order, which drops the keyboard
// focus: give it back to the grip that was moved.
$(document).on("shiny:value", function () {
  if (!refocus) return;
  setTimeout(function () {
    if (!refocus) return;
    var wanted = refocus;
    document.querySelectorAll("[data-order-input]").forEach(function (list) {
      if (list.dataset.orderInput !== wanted.input || list.contains(document.activeElement)) return;
      cards(list).forEach(function (card) {
        if (card.dataset.layerId !== wanted.id) return;
        card.querySelector(".tree-layer_grip").focus();
        refocus = null;
      });
    });
  }, 0);
});
