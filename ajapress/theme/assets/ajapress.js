// ajapress's default theme: the color theme switch, the navigation menu on
// small screens, and copy buttons on code blocks. Pages work without it.

(function () {
  var KEY = "ajapress-theme";
  var root = document.documentElement;

  function saved() {
    try {
      var t = localStorage.getItem(KEY);
      return t === "light" || t === "dark" ? t : "system";
    } catch (e) {
      return "system";
    }
  }

  // "system" removes the attribute, so the CSS follows prefers-color-scheme.
  function apply(choice) {
    if (choice === "system") delete root.dataset.theme;
    else root.dataset.theme = choice;
    document.querySelectorAll("[data-theme-choice]").forEach(function (b) {
      b.setAttribute("aria-pressed", String(b.dataset.themeChoice === choice));
    });
  }

  function choose(choice) {
    try {
      if (choice === "system") localStorage.removeItem(KEY);
      else localStorage.setItem(KEY, choice);
    } catch (e) {}
    apply(choice);
  }

  apply(saved());
  document.querySelectorAll("[data-theme-choice]").forEach(function (b) {
    b.addEventListener("click", function () { choose(b.dataset.themeChoice); });
  });
  // Keep other open tabs in step.
  window.addEventListener("storage", function (e) {
    if (e.key === KEY) apply(saved());
  });

  // The navigation, as a drawer on small screens.
  var menu = document.querySelector(".menu-button");
  function setOpen(open) {
    document.body.classList.toggle("nav-open", open);
    if (menu) menu.setAttribute("aria-expanded", String(open));
  }
  if (menu) {
    menu.addEventListener("click", function () {
      setOpen(!document.body.classList.contains("nav-open"));
    });
  }
  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") setOpen(false);
  });
  document.addEventListener("click", function (e) {
    if (!document.body.classList.contains("nav-open")) return;
    if (!e.target.closest(".sidebar") && !e.target.closest(".menu-button")) setOpen(false);
  });

  // Copy buttons.
  if (navigator.clipboard) {
    document.querySelectorAll(".prose pre").forEach(function (pre) {
      var button = document.createElement("button");
      button.type = "button";
      button.className = "copy-button";
      button.textContent = "Copy";
      button.addEventListener("click", function () {
        var code = pre.querySelector("code");
        navigator.clipboard.writeText((code || pre).innerText).then(function () {
          button.textContent = "Copied";
          setTimeout(function () { button.textContent = "Copy"; }, 1500);
        });
      });
      pre.appendChild(button);
    });
  }
})();
