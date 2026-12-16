// Return keyboard focus to the visible menu button after a mobile selection.
document.addEventListener("DOMContentLoaded", function () {
  const menu = document.querySelector(".navbar");
  if (!menu) return;
  const toggle = menu.querySelector(".navbar-toggle, .navbar-toggler");
  if (!toggle) return;
  toggle.setAttribute("aria-label", "Toggle navigation");
  menu.addEventListener("click", function (event) {
    if (!event.target.closest(".nav-link") || !toggle.offsetWidth) return;
    if (!menu.querySelector(".navbar-collapse.show")) return;
    toggle.click();
    toggle.focus({ preventScroll: true });
  });
});
