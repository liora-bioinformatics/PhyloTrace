/**
 * Makes a virtual-select popup show its options the moment it opens, with the
 * cursor in its search field.
 *
 * virtual-select is a windowing list: it renders a slice of the options and
 * translates that slice to wherever the scroll position says it belongs. The
 * two are only kept in step by its own scroll handler, so anything that moves
 * the options container without going through that handler — a re-render while
 * the box was scrolled, a body-appended dropbox outliving the input that owned
 * it — leaves the rendered slice parked somewhere outside the viewport. The
 * popup then opens on an empty white box, and the first scroll fixes it, which
 * is exactly what a user sees and cannot explain.
 *
 * Re-measuring and re-rendering on open costs one frame and settles it whatever
 * left it that way. The scroll reset is not incidental: a picker should open at
 * the top of its list, and starting there is also what guarantees the slice and
 * the scroll position agree.
 */

function refresh(instance) {
  if (!instance.$optionsContainer) return;
  instance.$optionsContainer.scrollTop = 0;
  // The popup sizes its window from the viewport rather than from the
  // `optionsCount` prop, so this is also what corrects a box opened at one
  // window height and used at another.
  if (instance.setOptionsContainerHeight) instance.setOptionsContainerHeight(true);
  if (instance.setVisibleOptions) instance.setVisibleOptions();
}

/**
 * Puts the cursor in the popup's search field, so typing searches at once
 * without a click into the field first. virtual-select does this itself for an
 * inline dropbox but skips it for a popup. A select without search has no
 * search input and keeps its own focus handling. preventScroll keeps the page
 * behind the popup where it is.
 */
function focusSearch(instance) {
  var search = instance.$searchInput;
  if (search && typeof search.focus === "function") {
    search.focus({ preventScroll: true });
  }
}

// virtual-select dispatches afterOpen without bubbling, but a capture listener
// on the document still sees it, for every select, including ones renderUI
// creates later. Binding per container instead missed those: the scan ran on
// shiny:value, before their input binding had initialised them.
document.addEventListener(
  "afterOpen",
  function (event) {
    var container = event.target;
    var instance = container && container.virtualSelect;
    if (!instance || !instance.showAsPopup) return;
    // After the frame the popup is laid out in — measuring it before that
    // reads the closed box's height.
    requestAnimationFrame(function () {
      refresh(instance);
      focusSearch(instance);
    });
  },
  true
);
