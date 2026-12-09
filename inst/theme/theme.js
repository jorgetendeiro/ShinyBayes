// Light / dark theme. The choice is kept in a cookie: unlike local storage, it is
// shared by all ports of 127.0.0.1, and the launcher gets a new port each time.
(function () {
  var root = document.documentElement;

  function apply() {
    var saved = document.cookie.match(/(?:^|; )shinybayes-theme=(light|dark)/);
    root.dataset.theme = saved ? saved[1] : "light";
  }
  apply();
  // Pick up a choice made meanwhile in another tab
  window.addEventListener("focus", apply);
  document.addEventListener("visibilitychange", apply);

  document.addEventListener("click", function (event) {
    if (!event.target.closest(".theme-toggle")) return;
    root.dataset.theme = root.dataset.theme === "dark" ? "light" : "dark";
    document.cookie = "shinybayes-theme=" + root.dataset.theme +
      "; max-age=31536000; path=/; SameSite=Lax";
  });
})();
