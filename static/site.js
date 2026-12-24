/* Light or dark, remembered on this device. Everything else works without scripts. */
(function () {
  var root = document.documentElement, saved = null;
  try { saved = localStorage.getItem("theme"); } catch (e) {}
  if (saved === "light") root.dataset.theme = "light";
  document.addEventListener("DOMContentLoaded", function () {
    var toggle = document.querySelector("[data-theme-toggle]"), problems = document.getElementById("problems");
    if (toggle) {
      toggle.hidden = false;
      toggle.addEventListener("click", function () {
        var light = root.dataset.theme !== "light";
        if (light) root.dataset.theme = "light"; else delete root.dataset.theme;
        try { localStorage.setItem("theme", light ? "light" : "dark"); } catch (e) {}
      });
    }
    if (problems) problems.focus();
  });
})();
