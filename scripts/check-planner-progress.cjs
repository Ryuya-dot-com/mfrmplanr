// Check the state seen at the click, the counts delivered by R, and recovery after an error.
const assert = require("node:assert/strict");
const { chromium, webkit } = require("playwright-core");

async function check(engine, url) {
  const browser = await engine.launch(engine === chromium ? { channel: "chrome" } : {});
  try {
    const page = await browser.newPage();
    page.setDefaultTimeout(180000);
    await page.goto(url);
    const app = process.argv.includes("--native") ? page : page.frameLocator("iframe").first();
    await app.locator("#preAuditTable tbody tr").first().waitFor();

    async function run(id) {
      const button = app.locator("#" + id);
      await button.evaluate(el => {
        window.progressTrace = [];
        const bar = document.querySelector("#" + el.id + "_progress progress");
        const observer = new MutationObserver(() => {
          if (bar.hasAttribute("value")) window.progressTrace.push([bar.value, bar.max]);
        });
        observer.observe(bar, { attributes: true, attributeFilter: ["value"] });
        window.progressObserver = observer;
      });
      await button.evaluate(el => {
        el.click();
        const panel = document.getElementById(el.id + "_progress");
        if (panel.hidden || el.getAttribute("aria-busy") !== "true" || !panel.textContent.includes("Elapsed")) {
          throw new Error("Missing immediate feedback");
        }
        el.click(); // Same-frame repeat must not start a second run.
      });
    }
    async function finished(id, total) {
      const panel = app.locator("#" + id + "_progress");
      await panel.waitFor({ state: "hidden" });
      const trace = await panel.evaluate(() => {
        window.progressObserver.disconnect();
        return window.progressTrace;
      });
      assert.ok(trace.some(([n, size]) => n > 0 && n < total && size === total), JSON.stringify(trace));
      assert.ok(trace.some(([n, size]) => n === total && size === total), JSON.stringify(trace));
      assert.ok(trace.every(([n], i) => i === 0 || n >= trace[i - 1][0]), JSON.stringify(trace));
      assert.ok(await app.locator("#" + id).isEnabled());
    }

    await app.locator("#mml_population").selectOption("fixed_normal");
    await app.locator("#mml_fixed_sd").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({ from: 0.7 });
      window.jQuery(el).trigger("change");
    });
    await app.locator("#reps").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({ from: 3 });
      window.jQuery(el).trigger("change");
    });
    await run("run_btn");
    await app.locator("#populationSummary").filter({ hasText: "SD fixed at 0.7" }).waitFor();
    await finished("run_btn", 18);
    for (const method of ["MML", "JML"]) await app.locator('input[name="methods"][value="' + method + '"]').uncheck();
    await run("run_btn");
    await app.locator("#runStatus").filter({ hasText: "Select at least one estimator" }).waitFor();
    await app.locator("#run_btn_progress").waitFor({ state: "hidden" });
    assert.ok(await app.locator("#run_btn").isEnabled());
    assert.ok(!await app.locator("#mml_population").isVisible());

    await app.locator('#tabs a[data-value="Meta-analysis design"]').click();
    await app.locator("#meta_k").fill("4");
    await app.locator("#meta_ipd").fill("3");
    await app.locator("#meta_reps").fill("2");
    await run("meta_run");
    await app.locator("#metaSummary tbody tr").first().waitFor();
    await finished("meta_run", 2);
    console.log(engine.name(), "immediate busy state, real 18/18 and 2/2 counts, error recovery, fixed SD 0.7");
  } finally {
    await browser.close();
  }
}
(async () => {
  for (const engine of [webkit, chromium]) await check(engine, process.argv[2]);
})().catch(e => { console.error(e); process.exitCode = 1; });
