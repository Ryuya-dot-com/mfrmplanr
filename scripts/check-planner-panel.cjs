// Exercise two-panel sharing, preset state hygiene, CML diagnostics, and panel CSV/script parity.
const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const { chromium, webkit } = require("playwright-core");

async function checkPanel(engine, url) {
  const browser = await engine.launch(engine === chromium ? { channel: "chrome" } : {});
  try {
    const page = await browser.newPage({ acceptDownloads: true });
    page.setDefaultTimeout(180000);
    const errors = [];
    page.on("pageerror", err => errors.push(err.message));
    await page.goto(url);
    const app = process.argv.includes("--native") ? page : page.frameLocator("iframe").first();
    await app.locator("#preAuditTable tbody tr").first().waitFor();

    async function selectPreset(val) {
      await app.locator("#preset").evaluate((el, v) => {
        if (el.selectize) el.selectize.setValue(v);
        else { el.value = v; window.jQuery(el).trigger("change"); }
      }, val);
    }

    await selectPreset("writing");
    await app.locator("#workloadPreview").filter({ hasText: "4-facet design" }).waitFor();
    await selectPreset("panel_cml");
    await app.locator("#workloadPreview").filter({ hasText: "shared k = {3, 17, 31, 45}" }).waitFor();
    assert.equal(await app.locator("#report_panel").isChecked(), true);
    assert.equal(await app.locator('input[name="methods"][value="CML"]').isChecked(), true);
    assert.equal(await app.locator('input[name="methods"][value="MML"]').isChecked(), false);
    await app.locator("#panelScaleHint").filter({ hasText: "1.02 reporting points" }).waitFor();

    // Switching presets must cleanly reset report_panel and methods
    await selectPreset("pilot");
    await app.locator("#workloadPreview").filter({ hasText: "Candidates P = {20, 30, 40}" }).waitFor();
    assert.equal(await app.locator("#report_panel").isChecked(), false);
    assert.equal(await app.locator('input[name="methods"][value="MML"]').isChecked(), true);

    await selectPreset("panel_cml");
    await app.locator("#workloadPreview").filter({ hasText: "shared k = {3, 17, 31, 45}" }).waitFor();
    await app.locator("#cohort_gap").fill("1.0");
    await app.locator('input[name="methods"][value="MML"]').check();
    await app.locator("#reps").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({ from: 3 });
      window.jQuery(el).trigger("change");
    });
    await app.locator("#run_btn").click();
    await app.locator("#summaryKable tbody tr").first().waitFor();
    await app.locator("#populationSummary").filter({ hasText: "Single-population MML pools unequal cohorts" }).waitFor();
    await app.locator("#panelSummary").filter({ hasText: "Two-panel rater severity contrast (three-zone rule)" }).waitFor();
    await app.locator("#panelPlotly .main-svg").first().waitFor();
    assert.match(await app.locator("#panelSummary").innerText(), /~80% equivalence at D = 0; ~\d+ shared scripts for ~80% directional detection at \|D\| = 0\.70/);
    assert.equal(await app.locator("#panelTable tbody tr").count(), 8);

    const readyCsv = page.waitForEvent("download");
    await app.locator("#panelCSV[href]:not(.disabled)").click();
    const dlCsv = await readyCsv;
    assert.equal(dlCsv.suggestedFilename(), "mfrmplanr_panel_contrasts.csv");
    const csvPath = await dlCsv.path();

    await app.locator('#tabs a[data-value="Trade-off & mfrmr Diagnostics"]').click();
    await app.locator("#tradeoffPlotly .main-svg").first().waitFor();
    const xTicks = await app.locator("#tradeoffPlotly .xtick text").allTextContents();
    const shareOrder = [...new Set(xTicks.filter(t => t.includes("share")).map(t => t.trim()))];
    assert.deepEqual(shareOrder, ["P60_R6_share3_m2", "P60_R6_share17_m2", "P60_R6_share31_m2", "P60_R6_share45_m2"]);

    await app.locator('#tabs a[data-value="Reproducible R Code"]').click();
    await app.locator("#codeBlock").filter({ hasText: "topology = 'panel_share'" }).waitFor();
    const readyR = page.waitForEvent("download");
    await app.locator("#downloadCode").click();
    const dlR = await readyR;
    assert.equal(dlR.suggestedFilename(), "run_mfrmplanr_design.R");

    await app.locator("#copyCode").click();
    await app.locator("#copyCode").filter({ hasText: "Copied!" }).waitFor();

    await app.locator("#adempBlock").filter({ hasText: "Completed Monte Carlo simulation report" }).waitFor();
    const readyAdemp = page.waitForEvent("download");
    await app.locator("#downloadAdemp").click();
    const dlAdemp = await readyAdemp;
    assert.equal(dlAdemp.suggestedFilename(), "mfrmplanr_ademp_report.md");
    await app.locator('input[name="ademp_stage"][value="prereg"]').check();
    await app.locator("#adempBlock").filter({ hasText: "Pre-simulation preregistration protocol" }).waitFor();
    const readyPrereg = page.waitForEvent("download");
    await app.locator("#downloadAdemp").click();
    const dlPrereg = await readyPrereg;
    assert.equal(dlPrereg.suggestedFilename(), "mfrmplanr_ademp_preregistration.md");
    await app.locator('input[name="ademp_stage"][value="auto"]').check();

    execFileSync("Rscript", ["-e", [
      "args <- commandArgs(TRUE); csv_p <- read.csv(args[1L], stringsAsFactors = FALSE)",
      "csv_p$JMLVerifiedProvided <- as.integer(csv_p$JMLVerifiedProvided)",
      "env <- new.env(parent = globalenv()); pdf(tempfile(fileext = '.pdf'))",
      "source(args[2L], local = env)",
      "rep_p <- subset(summary(env$simulation, type = 'contrasts', tolerance = 0.30), Contrast == 'Panel_B_minus_A')",
      "stopifnot(nrow(csv_p) == 8L, nrow(rep_p) == 8L, identical(names(csv_p), names(rep_p)))",
      // The fitted continuous quantities can differ slightly across WebAssembly and native BLAS.
      "fitted <- c('Bias', 'RMSE', 'MeanHalfWidth', 'MeanWidth', 'WidthMCSE', 'MedianSE', 'PlanningConstantC')",
      "other <- setdiff(names(rep_p), fitted)",
      "agreement <- all.equal(csv_p[other], rep_p[other], check.attributes = FALSE, tolerance = 1e-12)",
      "if (!isTRUE(agreement)) stop(paste(agreement, collapse = ', '))",
      "for (column in fitted) {",
      "  x <- csv_p[[column]]; y <- rep_p[[column]]",
      "  if (!identical(is.na(x), is.na(y))) stop('Missing values differ in ', column)",
      "  delta <- abs(x[!is.na(x)] - y[!is.na(y)])",
      "  if (any(!is.finite(delta)) || any(delta > sqrt(.Machine$double.eps)))",
      "    stop(sprintf('%s differs by up to %.12g', column, max(delta)))",
      "}"
    ].join("\n"), csvPath, await dlR.path()]);

    // Random rater panel + panel_gap must block script export and simulation until switched back to Fixed:
    await app.locator("summary").filter({ hasText: "Advanced" }).click();
    await app.locator('input[name="rater_panel"][value="random"]').check();
    await app.locator("#scriptExport").filter({ hasText: "Fixed representative panel" }).waitFor();
    assert.equal(await app.locator("#downloadCode").count(), 0);
    await app.locator("#run_btn").click();
    await app.locator("#runStatus").filter({ hasText: "Fixed representative panel" }).waitFor();
    await app.locator('input[name="rater_panel"][value="fixed"]').check();
    await app.locator("#codeBlock").filter({ hasText: "topology = 'panel_share'" }).waitFor();

    assert.deepEqual(errors, []);
    console.log(engine.name(), "verified two-panel CML preset, trade-off ordering, and CSV/script replay");
  } finally {
    await browser.close();
  }
}

(async () => {
  for (const engine of [webkit, chromium]) await checkPanel(engine, process.argv[2]);
})().catch(e => { console.error(e); process.exitCode = 1; });
