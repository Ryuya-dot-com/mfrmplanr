// Exercise the exported app and its Wasm dependencies before publishing.
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

async function main() {
  const browser = await chromium.launch({ channel: "chrome" });
  try {
    const page = await browser.newPage();
    page.setDefaultTimeout(180000);
    const errors = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(process.argv[2]);
    const app = page.frameLocator("iframe").first();
    await app.locator("#preDesignPlotly .main-svg").first().waitFor();
    await app.locator("#run_btn").click();
    const rows = app.locator("#summaryKable tbody tr");
    await rows.first().waitFor();
    assert.equal(await app.locator("#tabs li.active").innerText(), "Decision Summary");
    const expected = new Set([30, 60, 90].flatMap(n =>
      ["MML", "JML"].map(method => `P${n}_R6_spiral2 ${method}`)
    ));
    for (const row of await rows.all()) {
      const [plan, method, , usable, r2, , rmse] = await row.locator("td").allInnerTexts();
      assert.ok(expected.delete(`${plan} ${method}`));
      assert.ok(parseFloat(usable) > 0 && parseFloat(r2) >= 0 && parseFloat(r2) <= 1 && parseFloat(rmse) > 0,
        await row.innerText());
      console.log(plan, method, usable, r2, rmse);
    }
    assert.equal(expected.size, 0);
    const firstBanner = await app.locator("#decisionBanner").innerText();
    assert.match(firstBanner, /borderline/i);
    await app.locator("#target_rel").evaluate(input => {
      const slider = window.jQuery(input).data("ionRangeSlider");
      slider.update({ from: 0.95 });
      window.jQuery(input).trigger("change");
    });
    await app.getByText("No candidate met all thresholds.", { exact: true }).waitFor();
    assert.equal(await rows.count(), 6);
    assert.deepEqual(errors, []);
  } finally {
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
