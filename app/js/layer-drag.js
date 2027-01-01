/**
 * Reorders the mapping cards of a sidebar list by their dotted grip, with the
 * pointer or with the arrow keys.
 *
 * The cards move in the browser at once. The server is told the order (the
 * ids, in the list's `data-order-input`) only once it has rested for SETTLE_MS
 * or the grip is left, as every new order redraws the plot. Its answer never
 * redraws cards that are already there: that would flicker, take the focus off
 * the grip, and put an older order back under a user who has moved on.
 */

var SETTLE_MS = 600;
var EDGE_PX = 48;            // Zone at the ends of the scroll area that scrolls it
var MAX_SPEED = 0.9;         // Scrolling at the very edge, in px per ms

var drag = null;
var pending = null;          // { list, timer }: moved, not reported yet
var sent = {};               // By input: the order reported, until answered
var sentTimer = null;

function cards(list) {
  return Array.from(list.querySelectorAll(":scope > [data-layer-id]"));
}

function order(list) {
  return cards(list).map(function (card) {
    return card.dataset.layerId;
  });
}

function gripOf(event) {
  return event.target.closest ? event.target.closest(".tree-layer_grip") : null;
}

function flush() {
  if (!pending) return;
  var list = pending.list;
  clearTimeout(pending.timer);
  pending = null;
  if (!window.Shiny) return;
  var ids = order(list);
  sent[list.dataset.orderInput] = ids.join();
  Shiny.setInputValue(list.dataset.orderInput, ids, { priority: "event" });
}

function settle(list) {
  if (pending && pending.list !== list) flush();
  if (pending) clearTimeout(pending.timer);
  pending = { list: list, timer: setTimeout(flush, SETTLE_MS) };
}

function scrollerOf(el) {
  for (var up = el.parentElement; up; up = up.parentElement) {
    if (up.scrollHeight > up.clientHeight &&
        /auto|scroll/.test(getComputedStyle(up).overflowY)) return up;
  }
  return document.scrollingElement;
}

function place() {
  var all = cards(drag.list);
  var at = all.indexOf(drag.card);
  // The neighbours step over the dragged card, never the other way round:
  // taking the card itself out of the page would end a touch on it.
  for (var i = at - 1; i >= 0; i -= 1) {
    var above = all[i].getBoundingClientRect();
    if (drag.y > above.top + above.height / 2) break;
    drag.card.after(all[i]);
  }
  for (var j = at + 1; j < all.length; j += 1) {
    var below = all[j].getBoundingClientRect();
    if (drag.y < below.top + below.height / 2) break;
    drag.card.before(all[j]);
  }
}

// Runs for as long as a card is held: a pointer resting at the edge sends no
// events, but the list has to keep scrolling under it.
function autoScroll(now) {
  if (!drag || !drag.list.isConnected) return;
  var box = drag.scroller.getBoundingClientRect();
  var top = Math.max(box.top, 0);
  var bottom = Math.min(box.bottom, window.innerHeight);
  var over = Math.max(drag.y - (bottom - EDGE_PX), 0) - Math.max(top + EDGE_PX - drag.y, 0);
  var elapsed = Math.min(now - (drag.at || now), 50);
  drag.at = now;
  // Only once the pointer has moved: picking up a card that sits at the edge
  // is not yet asking to scroll.
  if (over && drag.moved) {
    var speed = Math.max(-1, Math.min(1, over / EDGE_PX)) * MAX_SPEED;
    // scrollTop may round fractions away, so the remainder is carried over.
    drag.carry += speed * elapsed;
    var step = Math.trunc(drag.carry);
    drag.carry -= step;
    drag.scroller.scrollTop += step;
  }
  if (drag.moved) place();
  requestAnimationFrame(autoScroll);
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
  var moved = cards(done.list).some(function (card, i) {
    return card !== done.before[i];
  });
  if (moved) settle(done.list);
}

document.addEventListener("pointerdown", function (event) {
  var grip = gripOf(event);
  if (!grip || event.button !== 0 || drag) return;
  event.preventDefault();
  flush();
  grip.focus({ preventScroll: true });
  var card = grip.closest("[data-layer-id]");
  var list = card.parentElement;
  drag = {
    card: card,
    list: list,
    before: cards(list),
    pointer: event.pointerId,
    scroller: scrollerOf(list),
    y: event.clientY,
    from: event.clientY,
    moved: false,
    carry: 0,
  };
  card.classList.add("is-dragging");
  document.body.classList.add("layer-dragging");
  requestAnimationFrame(autoScroll);
});

document.addEventListener("pointermove", function (event) {
  if (!drag || event.pointerId !== drag.pointer) return;
  drag.y = event.clientY;
  if (Math.abs(drag.y - drag.from) > 3) drag.moved = true;
  if (drag.moved) place();
});

document.addEventListener("pointerup", function (event) {
  if (drag && event.pointerId === drag.pointer) finish(false);
});

document.addEventListener("pointercancel", function (event) {
  if (drag && event.pointerId === drag.pointer) finish(true);
});

// A click anywhere on a card picks it for the arrow keys, not only on its grip.
document.addEventListener("click", function (event) {
  if (!event.target.closest || event.target.closest("button, a, input")) return;
  var card = event.target.closest("[data-order-input] > [data-layer-id]");
  var grip = card && card.querySelector(".tree-layer_grip");
  if (grip) grip.focus({ preventScroll: true });
});

document.addEventListener("keydown", function (event) {
  if (drag && event.key === "Escape") {
    finish(true);
    return;
  }
  var grip = gripOf(event);
  if (!grip || (event.key !== "ArrowUp" && event.key !== "ArrowDown")) return;
  event.preventDefault();
  if (drag) return;
  var card = grip.closest("[data-layer-id]");
  var up = event.key === "ArrowUp";
  var other = up ? card.previousElementSibling : card.nextElementSibling;
  if (other && up) card.after(other);
  else if (other) card.before(other);
  card.scrollIntoView({ block: "nearest" });
  // A key held on at the end of the list moves nothing, but is not rest either.
  if (other || pending) settle(card.parentElement);
});

// Leaving the grip is the end of the moving, so whatever is clicked next (an
// export, say) already goes by the new order.
document.addEventListener("focusout", function (event) {
  if (gripOf(event)) flush();
});

$(document).on("shiny:value", function (event) {
  var list = event.target.querySelector &&
    event.target.querySelector(":scope > [data-order-input]");
  if (!list || !event.value) return;
  var input = list.dataset.orderInput;
  var fresh = document.createElement("template");
  fresh.innerHTML = event.value.html || event.value;
  var next = fresh.content.querySelector("[data-order-input]");
  if (!next) return;

  var have = {};
  cards(list).forEach(function (card) {
    have[card.dataset.layerId] = card;
  });
  var wanted = cards(next);
  var same = wanted.length === cards(list).length && wanted.every(function (card) {
    var old = have[card.dataset.layerId];
    return old && old.innerHTML === card.innerHTML;
  });
  if (!same) return;

  event.preventDefault();
  if (sent[input] === order(next).join()) delete sent[input];
  // Still being moved, or the answer to an order that has since changed again.
  if (drag || pending || sent[input]) return;
  // An order of the server's own, such as a restored figure's.
  if (order(next).join() !== order(list).join()) {
    wanted.forEach(function (card) {
      list.appendChild(have[card.dataset.layerId]);
    });
  }
});

// An order the server already had is never answered. Once it has been idle for
// a while nothing is on its way any more.
$(document).on("shiny:busy", function () {
  clearTimeout(sentTimer);
});
$(document).on("shiny:idle", function () {
  clearTimeout(sentTimer);
  sentTimer = setTimeout(function () {
    sent = {};
  }, 1000);
});
