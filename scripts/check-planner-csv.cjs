// Click the CSV links in a real Shinylive session and parse the saved files.
const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const { readFile } = require("node:fs/promises");
const { chromium, webkit } = require("playwright-core");

async function checkCSV(engine, url) {
  const browser = await engine.launch(engine === chromium ? { channel: "chrome" } : {});
  try {
    const page = await browser.newPage({ acceptDownloads: true });
    page.setDefaultTimeout(180000);
    await page.goto(url);
    const app = page.frameLocator("iframe").first();
    await app.locator("#preAuditTable tbody tr").first().waitFor();

    // Choose a non-default cell as soon as the first design is visible.
    await app.locator('input[name="measurement_reports"][value="bias"]').check();
    await app.locator("#bias_rater").selectOption("r3");
    await app.locator("#bias_criterion").selectOption("Cr02");
    await app.locator("#bias_shift").fill("-0.75");

    async function save(id, expectedName) {
      const ready = page.waitForEvent("download");
      await app.locator("#" + id + "[href]:not(.disabled)").click();
      const file = await ready;
      assert.match(file.suggestedFilename(), expectedName);
      return readFile(await file.path(), "utf8");
    }
    function parseCSV(csv) {
      const parser = "import csv, json, sys; print(json.dumps(list(csv.DictReader(sys.stdin))))";
      return JSON.parse(execFileSync("python3", ["-c", parser], { input: csv, encoding: "utf8" }));
    }
    async function choose(id, name) {
      await app.locator("#" + id + "-selectized").click();
      await app.locator(".selectize-dropdown:visible .option").filter({ hasText: name }).click();
    }

    const plan = "P60_R6_spiral2";
    await choose("preview_design", plan);
    const name = /^mfrmplanr_roster_P60_R6_spiral2\.csv$/;
    const before = await save("downloadPreRoster", name);
    const staleStatus = await app.locator("#downloadPreRoster").evaluate(async button => {
      const url = new URL(button.href);
      url.searchParams.set("plan", "no_longer_available");
      return (await fetch(url)).status;
    });
    assert.equal(staleStatus, 409);
    const roster = parseCSV(before);
    assert.deepEqual(Object.keys(roster[0]), ["Person", "Rater", "Criterion"]);
    assert.equal(roster.length, 480);
    assert.equal(new Set(roster.map(row => row.Person)).size, 60);

    // Keep the export test small. The simulation test exercises the full default run.
    await app.locator("#reps").evaluate(el => window.Shiny.setInputValue(el.id, 3, { priority: "event" }));
    await app.locator('#tabs a[data-value="Reproducible R Code"]').click();
    await app.locator("#codeBlock").filter({ hasText: 'bias_target = list(rater = "r3", criterion = "Cr02", shift = -0.75)' }).waitFor();
    await app.locator("#run_btn").click();
    const rows = app.locator("#summaryKable tbody tr");
    await rows.first().waitFor();
    const screen = await rows.evaluateAll(rr => rr.map(row => [
      row.cells[0].textContent.trim(), row.cells[1].textContent.trim(), parseInt(row.cells[2].textContent, 10)
    ]));
    const summary = parseCSV(await save("downloadCSV", /^mfrmplanr_summary_\d{8}\.csv$/));
    assert.equal(summary.length, 6);
    assert.deepEqual(summary.map(r => [r.BaseDesign, r.Estimator, Number(r.RatingCells)]), screen);
    assert.ok(summary.every(r => Number(r.PlannedReplicates) === 3));
    await app.locator("#biasTable tbody tr").first().waitFor();
    const bias = parseCSV(await save("biasCSV", /^mfrmplanr_bias_comparison\.csv$/));
    const rendered = await app.locator("#biasTable tbody tr").evaluateAll(rows =>
      rows.map(row => Array.from(row.cells, cell => cell.textContent.trim())));
    assert.equal(bias.length, 6);
    assert.equal(rendered.length, bias.length);
    assert.ok(bias.some(row => Number(row.TargetEvaluable) > 0 && Number(row.NullEvaluable) > 0));
    for (const [i, row] of bias.entries()) {
      assert.equal(row.Rater, "r3");
      assert.equal(row.Criterion, "Cr02");
      assert.equal(Number(row.Shift), -0.75);
      assert.equal(Number(row.FamilyCells), 24);
      assert.equal(Number(row.PlannedReplicates), 3);
      assert.equal(rendered[i][0], row.Design);
      assert.equal(rendered[i][4].split(" ")[0], row.TargetDetections + "/" + row.TargetEvaluable);
      assert.equal(rendered[i][5].split(" ")[0], row.NullFalseFlags + "/" + row.NullEvaluable);
    }
    await choose("roster_plan_select", plan);
    assert.equal(await save("downloadPostRoster", name), before);
    console.log(engine.name(), "matched the bias CSV to the displayed screen and saved the summary and roster CSVs");
  } finally {
    await browser.close();
  }
}

(async () => {
  for (const engine of [webkit, chromium]) await checkCSV(engine, process.argv[2]);
})().catch(error => { console.error(error); process.exitCode = 1; });
