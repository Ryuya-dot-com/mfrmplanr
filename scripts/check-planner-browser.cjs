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
    await app.locator("#report_criterion").check();
    await app.locator("#run_btn").click();
    const rows = app.locator("#summaryKable tbody tr");
    await rows.first().waitFor();
    assert.equal(await app.locator("#tabs li.active").innerText(), "Decision Summary");
    const expected = new Set([30, 60, 90].flatMap(n =>
      ["MML", "JML"].map(method => `P${n}_R6_spiral2 ${method}`)
    ));
    for (const row of await rows.all()) {
      const [plan, method, , usable, r2, , rmse] = await row.locator("td").allInnerTexts();
      const counts = usable.match(/^(\d+)% \((\d+)\/15\)/);
      assert.ok(counts, usable);
      assert.equal(Number(counts[1]), Math.round(100 * Number(counts[2]) / 15));
      assert.match(rmse, /Panel: \d+\/15/);
      assert.ok(expected.delete(`${plan} ${method}`));
      assert.ok(parseFloat(usable) > 0 && parseFloat(r2) >= 0 && parseFloat(r2) <= 1 && parseFloat(rmse) > 0,
        await row.innerText());
      console.log(plan, method, usable, r2, rmse);
    }
    assert.equal(expected.size, 0);
    await app.locator("#criterionIntervals tbody tr").first().waitFor();
    assert.match(await app.locator("#criterionIntervals").innerText(), /Cr01 minus Cr02/);
    const firstBanner = await app.locator("#decisionBanner").innerText();
    assert.match(firstBanner, /borderline/i);
    await app.locator("#target_rel").evaluate(input => {
      const slider = window.jQuery(input).data("ionRangeSlider");
      slider.update({ from: 0.95 });
      window.jQuery(input).trigger("change");
    });
    await app.getByText("No candidate met all thresholds.", { exact: true }).waitFor();
    assert.equal(await rows.count(), 6);
    await app.locator('#tabs a[data-value="Trade-off & mfrmr Diagnostics"]').click();
    await app.locator("#repFitPlotly .main-svg").first().waitFor();
    console.log("Displayed representative fit");
    assert.match(await app.locator("#rep_design option").first().textContent(), /replicate \d+/);
    await app.locator("#raters_per_person").evaluate(input => {
      window.jQuery(input).data("ionRangeSlider").update({ from: 1 });
      window.jQuery(input).trigger("change");
    });
    await app.locator("#workloadPreview").filter({ hasText: "120-360 ratings" }).waitFor();
    await app.locator("#run_btn").click();
    await rows.filter({ hasText: "P30_R6_spiral1" }).first().waitFor();
    console.log("Completed excluded-design run");
    await app.locator('#tabs a[data-value="Trade-off & mfrmr Diagnostics"]').click();
    const exclusion = app.locator("#repDesignUI p");
    await exclusion.waitFor();
    assert.match(await exclusion.innerText(), /No fit was attempted:\s*disconnected/);
    assert.equal(await app.locator("#rep_design").count(), 0);
    console.log("Displayed recorded exclusion reason");
    assert.deepEqual(errors, []);
  } finally {
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
