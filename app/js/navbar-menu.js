// The Database Browser menu in the navbar (app/view/database.R). Bootstrap 5.3
// opens a dropdown whenever a tab inside it is shown, so a tab selected from
// the server (on load, on "Reload Database", from Add Isolates' "Set one up")
// would leave the menu hanging open over the page until the next click.
document.addEventListener("shown.bs.tab", function (event) {
  var menu = event.target.closest(".navbar .dropdown-menu");
  if (menu) menu.classList.remove("show");
});
