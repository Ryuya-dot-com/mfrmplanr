// The page clock keeps advancing while R is inside a native or WebAssembly fit.
$(function () {
  const active = new Map();

  function stop(id) {
    const run = active.get(id);
    if (!run) return;
    clearInterval(run.timer);
    run.panel.hidden = true;
    run.button.removeAttribute("aria-busy");
    active.delete(id);
  }

  document.addEventListener("click", event => {
    const button = event.target.closest("button[data-planner-run]");
    if (!button || button.disabled) return;
    if (active.has(button.id)) {
      event.preventDefault();
      event.stopImmediatePropagation();
      return;
    }
    // Commit debounced edits in the same Shiny input batch as this Run click.
    for (const el of document.querySelectorAll(".shiny-bound-input")) {
      const binding = $(el).data("shiny-input-binding");
      if (!binding?.getRatePolicy(el)) continue;
      const type = binding.getType(el);
      const id = binding.getId(el);
      Shiny.setInputValue(type ? id + ":" + type : id, binding.getValue(el), { priority: "immediate" });
    }
    const panel = document.getElementById(button.id + "_progress");
    const bar = panel.querySelector("progress");
    const detail = panel.querySelector(".progress-detail");
    const time = panel.querySelector(".progress-time");
    const started = performance.now();
    function tick() {
      const seconds = Math.floor((performance.now() - started) / 1000);
      time.textContent = "Elapsed " + Math.floor(seconds / 60) + ":" + String(seconds % 60).padStart(2, "0");
    }
    bar.removeAttribute("value");
    panel.hidden = false;
    detail.textContent = button.dataset.plannerRun === "meta" ? "Preparing studies and fitting models…" : "Preparing ratings and fitting models…";
    button.setAttribute("aria-busy", "true");
    tick();
    active.set(button.id, { panel, button, bar, detail, timer: setInterval(tick, 1000) });
  }, true);

  Shiny.addCustomMessageHandler("planner-progress", message => {
    const run = active.get(message.id);
    if (!run) return;
    if (message.finished) {
      stop(message.id);
      return;
    }
    run.bar.max = message.total;
    run.bar.value = message.completed;
    run.detail.textContent = message.detail + " · " + message.completed + " / " + message.total;
  });
  $(document).on("shiny:disconnected", () => {
    for (const id of active.keys()) stop(id);
  });
});
