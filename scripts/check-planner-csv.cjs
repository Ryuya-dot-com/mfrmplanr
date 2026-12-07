// Exercise downloads from a running planner, including a design edit between click and request.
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
    const app = process.argv.includes("--native") ? page : page.frameLocator("iframe").first();
    page.on("dialog", async dialog => { console.error(dialog.message()); await dialog.dismiss(); });
    await app.locator("#preAuditTable tbody tr").first().waitFor();

    async function save(id, expectedName, encoding = null) {
      const ready = page.waitForEvent("download");
      await app.locator("#" + id + "[href]:not(.disabled)").click();
      const file = await ready;
      assert.match(file.suggestedFilename(), expectedName);
      return readFile(await file.path(), encoding);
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
    const before = await save("downloadPreRoster", name, "utf8");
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

    console.log(engine.name(), "saved the selected preview roster");

    // Keep the export test small. The simulation test exercises the full default run.
    await app.locator("#reps").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({ from: 3 });
      window.jQuery(el).trigger("change");
    });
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
    await choose("roster_plan_select", plan);
    assert.equal(await save("downloadPostRoster", name, "utf8"), before);
    // Changing targets must preserve the chosen roster and export the new decision.
    for (const [id, value] of [["target_rel", 0.95], ["target_rater_rmse", 0.05]]) {
      await app.locator("#" + id).evaluate((el, value) => {
        window.jQuery(el).data("ionRangeSlider").update({ from: value });
        window.jQuery(el).trigger("change");
      }, value);
    }
    await app.getByText("No candidate met all thresholds.", { exact: true }).waitFor();
    const strict = parseCSV(await save("downloadCSV", /^mfrmplanr_summary_\d{8}\.csv$/));
    assert.equal(strict.length, 6);
    assert.ok(strict.every(r => r.Tier === "Shortfall"));
    assert.equal(await app.locator("#roster_plan_select").inputValue(), plan);
    assert.equal(await save("downloadPostRoster", name, "utf8"), before);

    await app.locator('#tabs a[data-value="Trade-off & mfrmr Diagnostics"]').click();
    const png = await save("downloadPlot", /^mfrmplanr_tradeoff_\d{8}\.png$/);
    const size = await app.locator("#downloadPlot").evaluate(async (_, base64) => {
      const image = new Image();
      image.src = "data:image/png;base64," + base64;
      await image.decode();
      return [image.naturalWidth, image.naturalHeight];
    }, png.toString("base64"));
    assert.deepEqual(size, [2280, 1620]);
    console.log(engine.name(), "decoded the 2280 x 1620 PNG");

    await app.locator('#tabs a[data-value="Design Audit & BN Risk"]').click();
    const link = app.locator("#downloadPreRoster");
    const oldURL = await link.getAttribute("href");
    await app.locator("#ef_levels_1").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({ from: 5 });
      window.jQuery(el).trigger("change");
    });
    await app.locator("#preAuditTable tbody tr").filter({ hasText: plan }).filter({ hasText: "600" }).waitFor();
    await app.locator('#downloadPreRoster[href]:not([href="' + oldURL + '"])').waitFor();
    const status = await link.evaluate(async (_, args) => {
      const url = new URL(args.oldURL, document.baseURI);
      url.searchParams.set("plan", args.plan);
      return (await fetch(url)).status;
    }, { oldURL, plan });
    assert.equal(status, 409);
    const edited = parseCSV(await save("downloadPreRoster", name, "utf8"));
    assert.equal(edited.length, 600);
    assert.equal(new Set(edited.map(r => r.Criterion)).size, 5);
    await app.locator('#tabs a[data-value="Meta-analysis design"]').click();
    await app.locator("#meta_k").fill("4");
    await app.locator("#meta_ipd").fill("3");
    await app.locator("#meta_reps").fill("2");
    await app.locator("#meta_run").click();
    await app.locator("#metaSummary tbody tr").first().waitFor();
    assert.equal(await app.locator("#metaSummary tbody tr").count(), 6);
    assert.equal(await app.locator("#metaPaired tbody tr").count(), 2);
    for (const row of await app.locator("#metaSummary tbody tr").all()) {
      const cells = await row.locator("td").allInnerTexts();
      assert.equal(Number(cells[4]), 2);
    }
    const ready = page.waitForEvent("download");
    await app.locator("#metaRDS[href]:not(.disabled)").click();
    const file = await ready;
    assert.equal(file.suggestedFilename(), "meta-design.rds");
    execFileSync("Rscript", ["-e", [
      "x <- readRDS(commandArgs(TRUE)[1L])",
      "stopifnot(x$settings$nsim == 2, x$settings$ipd_studies == 3, nrow(x$settings$design) == 4,",
      "          nrow(x$summary) == 6, nrow(x$paired_summary) == 2, nrow(x$studies) == 8)"
    ].join("\n"), await file.path()]);
    console.log("Compared AD and IPD and read the saved RDS with its settings and study results");
    console.log(engine.name(), "saved all three CSVs, rejected the stale revision, decoded the 300 dpi PNG");
  } finally {
    await browser.close();
  }
}

(async () => {
  for (const engine of [webkit, chromium]) await checkCSV(engine, process.argv[2]);
})().catch(error => { console.error(error); process.exitCode = 1; });
