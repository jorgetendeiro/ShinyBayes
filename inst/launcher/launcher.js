// Each card opens its app in a new tab. The tab has to be opened during the
// click itself (otherwise browsers block it as a pop-up), so it first shows a
// waiting message and moves to the app once R reports its address.
(function () {
  var tabs = {};
  var count = 0;

  function waiting() {
    var dark = document.documentElement.dataset.theme === "dark";
    return '<!doctype html><meta charset="utf-8"><title>ShinyBayes</title>' +
      '<body style="margin:0;height:100vh;display:grid;place-items:center;' +
      'font-family:system-ui,sans-serif;' +
      (dark ? 'background:#1a1628;color:#f6f1ea">' : 'background:#fbf7f2;color:#2b2438">') +
      '<p>Opening app\u2026</p>';
  }

  function notify(text) {
    var notice = document.querySelector(".notice");
    notice.textContent = text;
    notice.classList.add("is-visible");
  }

  document.addEventListener("click", function (event) {
    var card = event.target.closest(".card");
    if (!card || !window.Shiny || !Shiny.shinyapp || !Shiny.shinyapp.isConnected()) return;

    var tab = window.open("", "_blank");
    if (!tab) {
      notify("Your browser blocked the new tab. Allow pop-ups for this page and try again.");
      return;
    }
    tab.opener = null;
    tab.document.write(waiting());
    tab.document.close();

    count += 1;
    tabs[count] = tab;
    document.querySelector(".notice").classList.remove("is-visible");
    Shiny.setInputValue("open", { app: card.dataset.app, id: count }, { priority: "event" });
  });

  $(document).one("shiny:connected", function () {
    Shiny.addCustomMessageHandler("shinybayes-open", function (message) {
      var tab = tabs[message.id];
      delete tabs[message.id];
      if (message.error) {
        if (tab) tab.close();
        notify(message.error);
      } else if (tab && !tab.closed) {
        tab.location.replace(message.url);
      }
    });
  });

  $(document).on("shiny:disconnected", function () {
    notify("The launcher has stopped. Close this tab and open ShinyBayes again.");
  });
})();
