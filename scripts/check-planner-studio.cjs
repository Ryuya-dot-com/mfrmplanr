// Exercise the two browser-only failures against an exported planner.
const assert = require("node:assert/strict");
const { readFile } = require("node:fs/promises");
const { chromium, webkit } = require("playwright-core");

async function checkStudio(browserType, url) {
  const browser = await browserType.launch(browserType === chromium ? { channel: "chrome" } : {});
  try {
    const page = await browser.newPage({ acceptDownloads: true });
    page.setDefaultTimeout(180000);
    await page.goto(url);
    const app = process.argv.includes("--native") ? page : page.frameLocator("iframe").first();
    await app.locator("#preAuditTable tbody tr").first().waitFor();
    await app.locator('#tabs a[data-value="Bayesian Network Studio"]').click();

    async function checkNetwork(alt, tableText) {
      const img = app.getByRole("img", { name: alt, exact: true });
      await img.waitFor();
      assert.ok(await img.evaluate(async el => {
        await el.decode();
        return el.naturalWidth > 0 && el.naturalHeight > 0;
      }));
      await app.locator("#bnQueryTable tbody tr").filter({ hasText: tableText }).first().waitFor();
      return img.getAttribute("src");
    }
    const risk = await checkNetwork("Operational risk network", "TargetPrecisionMet");
    const details = app.locator("#bnPlot details");
    assert.equal(await details.locator("summary").innerText(), "Heuristic prior forecast");
    assert.equal(await details.evaluate(el => el.open), false);
    await details.locator("summary").click();
    await details.locator("li").filter({ hasText: "Candidate:" }).waitFor();
    await app.locator('input[name="bn_view_mode"][value="generator"]').check();
    const generator = await checkNetwork("Psychometric and halo generating network", "Ability");
    assert.notEqual(risk, generator);
    assert.equal(await details.locator("summary").innerText(), "Generating model details");
    assert.equal(await details.evaluate(el => el.open), false);

    await app.locator('#tabs a[data-value="Reproducible R Code"]').click();
    await app.locator("summary").filter({ hasText: "Advanced" }).click();
    await app.locator("#seed").fill("4121");
    await app.locator("summary").filter({ hasText: "Advanced" }).click();
    const code = app.locator("#codeBlock").filter({ hasText: "seed = 4121L" });
    await code.waitFor();
    // Record the displayed script at the click, including any intervening UI updates.
    await code.evaluate(el => {
      document.addEventListener("click", event => {
        if (event.target.closest("#downloadCode")) {
          window.plannerScriptAtClick = document.getElementById(el.id).textContent;
        }
      }, { capture: true, once: true });
    });
    const ready = page.waitForEvent("download");
    await app.locator("#downloadCode").click();
    const download = await ready;
    const expected = await code.evaluate(() => window.plannerScriptAtClick);
    assert.match(expected, /seed = 4121L/);
    assert.match(expected, /%02d/);
    assert.equal(download.suggestedFilename(), "run_mfrmplanr_design.R");
    assert.equal(await readFile(await download.path(), "utf8"), expected + "\n");
    await app.locator('input[name="model"][value="PCM"]').check();
    const step = app.locator("#step_facet");
    await step.selectOption("Rater");
    await code.filter({ hasText: "step_facet = 'Rater'" }).waitFor();
    await app.locator("#ef_sd_1").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({ from: 0.55 });
      window.jQuery(el).trigger("change");
    });
    await code.filter({ hasText: "Criterion = 0.55" }).waitFor();
    assert.equal(await step.inputValue(), "Rater");
    assert.match(await code.innerText(), /step_facet = 'Rater'/);

    await step.selectOption("Criterion");
    await code.filter({ hasText: "step_facet = 'Criterion'" }).waitFor();
    await app.locator("#rem_facet").click();
    await code.filter({ hasText: "criteria <- NULL" }).filter({ hasText: "step_facet = 'Rater'" }).waitFor();
    assert.equal(await step.inputValue(), "Rater");

    await app.locator('input[name="methods"][value="MML"]').uncheck();
    await code.filter({ hasText: "method = c('JML')" }).waitFor();
    await app.locator('input[name="methods"][value="JML"]').uncheck();
    await app.locator("#scriptExport").filter({ hasText: "Select at least one estimator" }).waitFor();
    assert.equal(await app.locator("#downloadCode").count(), 0);
    await app.locator('input[name="methods"][value="MML"]').check();
    await code.filter({ hasText: "method = c('MML')" }).waitFor();
    console.log(browserType.name(), "verified BN images, PCM selection, and R script validation/download");
  } finally {
    await browser.close();
  }
}

async function main() {
  for (const engine of [webkit, chromium]) await checkStudio(engine, process.argv[2]);
}

main().catch(error => { console.error(error); process.exitCode = 1; });
