// "ShinyBayes" at the top of an app opens the launcher in a new tab. As on the
// launcher page, the tab is opened during the click itself (otherwise browsers
// block it as a pop-up) and moves on once R reports the address.
(function () {
  var tabs = {};
  var count = 0;

  document.addEventListener("click", function (event) {
    var link = event.target.closest("a.brand");
    if (!link || link.getAttribute("href") !== "#") return;  // otherwise a normal link
    event.preventDefault();
    if (!window.Shiny || !Shiny.shinyapp || !Shiny.shinyapp.isConnected()) return;

    var tab = window.open("", "_blank");
    if (!tab) {
      alert("Your browser blocked the new tab. Allow pop-ups for this page and try again.");
      return;
    }
    tab.opener = null;
    tab.document.write('<!doctype html><meta charset="utf-8"><title>ShinyBayes</title>' +
                       '<p style="font-family:system-ui,sans-serif">Opening ShinyBayes\u2026</p>');
    tab.document.close();

    count += 1;
    tabs[count] = tab;
    Shiny.setInputValue("shinybayes_home", count, { priority: "event" });
  });

  $(document).one("shiny:connected", function () {
    Shiny.addCustomMessageHandler("shinybayes-home", function (message) {
      var tab = tabs[message.id];
      delete tabs[message.id];
      if (message.error) {
        if (tab) tab.close();
        alert(message.error);
      } else if (tab && !tab.closed) {
        tab.location.replace(message.url);
      }
    });
  });
})();
