// Save the same reports users see, then read the saved simulation and compare.
const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const { chromium, webkit } = require("playwright-core");

async function check(engine, url) {
  const browser = await engine.launch(engine === chromium ? {channel: "chrome"} : {});
  try {
    const page = await browser.newPage({acceptDownloads: true});
    page.setDefaultTimeout(180000);
    await page.goto(url);
    const app = process.argv.includes("--native") ? page : page.frameLocator("iframe").first();
    await app.locator("#preAuditTable tbody tr").first().waitFor();
    const tab = app.locator('#tabs a[data-value="Fair Average & fit"]');
    await tab.click();
    await app.locator("#measurementReports").filter({hasText: "Choose Fair Average"}).waitFor();
    for (const value of ["fair", "fit", "bias"]) await app.locator('input[name="measurement_reports"][value="' + value + '"]').check();
    await app.locator("#bias_rater").selectOption("r3");
    await app.locator("#bias_criterion").selectOption("Cr02");
    await app.locator("#bias_shift").fill("-0.75");
    await app.locator("#reps").evaluate(el => {
      window.jQuery(el).data("ionRangeSlider").update({from: 3});
      window.jQuery(el).trigger("change");
    });
    await app.locator("#run_btn").click();
    await app.locator("#summaryKable tbody tr").first().waitFor();
    await app.locator("#biasSummary").filter({hasText:"r3 × Cr02"}).waitFor();
    await app.locator("#biasTable tbody tr").first().waitFor();
    assert.equal(await app.locator("#biasTable tbody tr").count(), 6);
    const bias = await save("biasCSV", "mfrmplanr_bias_comparison.csv");
    await tab.click();
    const fair = app.locator("#fairTable tbody tr");
    await fair.first().waitFor();
    assert.equal(await fair.count(), 6);
    const d = app.locator("#diagnosticTable tbody tr");
    await d.filter({hasText: "RealSeparation"}).first().waitFor();
    assert.equal(await d.count(), 24);
    await app.locator("#fit_basis").selectOption("posterior");
    await d.filter({hasText: "PostInfit"}).first().waitFor();
    await app.locator("#diagnostic_facet").selectOption("Person");
    await d.filter({hasText: "P60_R6_spiral2 [MML]"}).filter({hasText:"PostInfit"}).filter({hasText:"180/180"}).waitFor();
    async function save(id, name) {
      const ready = page.waitForEvent("download");
      await app.locator("#" + id + "[href]:not(.disabled)").click();
      const file = await ready;
      assert.equal(file.suggestedFilename(), name);
      return file.path();
    }
    const a = await save("fairCSV", "mfrmplanr_fair_average.csv");
    const b = await save("diagnosticCSV", "mfrmplanr_diagnostics.csv");
    await app.locator("#screen_rater").selectOption("r2");
    const screenRows = app.locator("#screenTable tbody tr");
    await screenRows.filter({hasText: "r2"}).first().waitFor();
    assert.equal(await screenRows.count(), 24);
    const screen = await save("screenCSV", "mfrmplanr_rater_screen.csv");
    const sim = await save("measurementRDS", "mfrmplanr_simulation.rds");
    execFileSync("Rscript", ["-e", [
      "paths <- commandArgs(TRUE); a <- read.csv(paths[1]); b <- read.csv(paths[2]); x <- readRDS(paths[3])",
      "stopifnot(nrow(a)==6, nrow(b)==108, nrow(x$settings$reference_plan)==24, all(a$ReferenceCells==24),",
      " all(a$PlannedReplicates==3), any(a$IntervalsProvided>0), all(a$IntervalsCovered<=a$IntervalsProvided),",
      " all(abs(a$ConditionalCoverage - a$IntervalsCovered/a$IntervalsProvided)<1e-12,na.rm=TRUE),",
      " any(is.finite(x$scores$FairEstimate)), any(is.finite(x$diagnostics$measures$FairZ)))",
      "library(mfrmplanr); actual <- read.csv(paths[5]); expected <- summary(x,type='fit_screen',rater='r2',fit_basis='posterior',mnsq_range=list(c(.7,1.3),c(.5,1.5)))",
      "stopifnot(isTRUE(all.equal(actual,expected,check.attributes=FALSE)))",
      "v <- read.csv(paths[4]); stopifnot(nrow(v)==6, all(v$Shift==-.75),all(v$Rater=='r3'),all(v$Criterion=='Cr02'),any(v$TargetEvaluable==3 & v$NullEvaluable==3))",
      "for(j in seq_len(nrow(v))){u<-subset(x$bias_screen,Design==v$Design[j]);stopifnot(v$NullEvaluable[j]==sum(is.finite(u$NullMinHolm)),v$NullFalseFlags[j]==sum(u$NullMinHolm<.05,na.rm=TRUE),v$TargetEvaluable[j]==sum(is.finite(u$TargetHolm)),v$TargetDetections[j]==sum(u$TargetHolm<.05,na.rm=TRUE))}",
      "i <- grepl('MML',b$Design) & b$Metric=='PostInfit' & b$Facet=='Rater'; m <- x$diagnostics$measures",
      "for(j in which(i)){z <- subset(m,Design==b$Design[j] & Facet=='Rater' & InferenceReady & is.finite(PostInfit));",
      " stopifnot(nrow(z)==b$EvaluatedValues[j], sum(z$PostInfit<.7)==b$Below[j],sum(z$PostInfit>1.3)==b$Above[j])}",
      "for(j in seq_len(nrow(a))){r<-subset(x$replicates,Design==a$Design[j]);stopifnot(sum(r$FairIntervalsCovered)==a$IntervalsCovered[j])}"
    ].join("\n"), a, b, sim, bias, screen]);
    await app.locator('#tabs a[data-value="Reproducible R Code"]').click();
    const code = app.locator("#codeBlock");
    await code.filter({hasText:"reference_plan = 'equal_common'"}).waitFor();
    assert.match(await code.innerText(), /bias_target = list\(rater = "r3", criterion = "Cr02", shift = -0.75\)/);
    assert.match(await code.innerText(), /fit_basis = 'posterior'/);
    assert.match(await code.innerText(), /type = 'fit_screen'.*rater = "r2"/);
    console.log(engine.name(), "verified bias, Fair Average and fit summaries against the downloaded RDS");
  } finally { await browser.close(); }
}
(async () => { for (const engine of [webkit, chromium]) await check(engine, process.argv[2]); })()
  .catch(e => { console.error(e); process.exitCode = 1; });
