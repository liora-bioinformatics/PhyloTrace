// The Database Browser menu in the navbar (app/view/database.R). Bootstrap 5.3
// opens a dropdown whenever a tab inside it is shown, so a tab selected from
// the server (on load, on "Reload Database", from Add Isolates' "Set one up")
// would leave the menu hanging open over the page until the next click.
document.addEventListener("shown.bs.tab", function (event) {
  var menu = event.target.closest(".navbar .dropdown-menu");
  if (menu) menu.classList.remove("show");
});

// The menu also opens on hover (main.scss), which would keep it over the newly
// shown tab for as long as the pointer rests on the item just picked. Shut the
// hover rule until the pointer leaves the menu.
document.addEventListener("click", function (event) {
  var item = event.target.closest(".navbar .dropdown-item");
  if (!item) return;
  var dropdown = item.closest(".dropdown");
  // Picked by keyboard: no pointer to wait for, the next hover must open it.
  if (!dropdown.matches(":hover")) return;
  dropdown.classList.add("pt-menu-picked");
  dropdown.addEventListener("mouseleave", function () {
    dropdown.classList.remove("pt-menu-picked");
  }, { once: true });
});
