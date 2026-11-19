// idle.js - ends a visitor's session after a period without activity, so a
// tab left open does not keep the app (and its compute credits) running.
// The page then shows a short message with a button to reconnect.
(function () {
  var IDLE_MINUTES = 15;
  var timer = null, paused = false;

  function showPaused() {
    if (document.getElementById("idle-overlay")) return;
    var box = document.createElement("div");
    box.id = "idle-overlay";
    box.setAttribute("role", "status");
    box.innerHTML =
      '<div class="idle-card"><p>The explorer was paused after ' + IDLE_MINUTES +
      ' minutes without activity.</p><button type="button" class="btn btn-primary">Reconnect</button></div>';
    box.querySelector("button").addEventListener("click", function () { window.location.reload(); });
    document.body.appendChild(box);
  }

  function goIdle() {
    if (paused) return;
    paused = true;
    document.documentElement.classList.add("idle-paused");
    showPaused();
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("idle_timeout", Date.now(), { priority: "event" });
  }

  function reset() {
    if (paused) return;
    clearTimeout(timer);
    timer = setTimeout(goIdle, IDLE_MINUTES * 60 * 1000);
  }

  ["mousemove", "mousedown", "keydown", "scroll", "touchstart", "wheel"].forEach(function (ev) {
    window.addEventListener(ev, reset, { passive: true });
  });
  document.addEventListener("shiny:inputchanged", function (e) {
    if (e.name !== "idle_timeout") reset();
  });
  // when the session ends for this reason, show the friendly message instead of Shiny's grey screen
  document.addEventListener("shiny:disconnected", function () { if (paused) showPaused(); });
  reset();
})();
