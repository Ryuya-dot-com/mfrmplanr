# mfrmplanr

- **Launch Standalone Web Planner (Browser / No R Install Needed):** <https://ryuya-dot-com.github.io/mfrmplanr/app/>
- **Package Documentation & Function Reference:** <https://ryuya-dot-com.github.io/mfrmplanr/>

`mfrmplanr` compares ways of assigning examinees to raters **before collecting
scores**. Give `create_candidate_grid()` or `compare_rating_designs()` a set of
proposed assignments and a workload limit. For connected assignments,
`simulate_rating_designs()` evaluates expected examinee scoring error, rater
calibration precision, panel equivalence, and bias-detection power in an ordinal
Many-Facet Rasch Model (MFRM) scenario.

### Start with your planning question

The 0.3.1 development version requires **mfrmr 0.4.7 or later**.
See [installation](#installation) for local builds.

- **Check an existing roster.** Use `compare_rating_designs(list(current = roster))`
  to inspect workload and connectivity. Set the rating budget when creating
  the comparison. Use `summary(plans, type = "budget", reference = "current")`
  for additional assignment constraints across alternatives.
- **Compare new rosters.** Build a grid with `create_candidate_grid()` and inspect
  `$excluded_grid` for requested combinations that could not be built.
  Simulate the feasible options and read workload, `Tier` and `Decision` together.
  The logical `Pass` field checks point targets. A `Borderline` tier indicates
  that the evidence for meeting those targets remains uncertain.
- **Try the interactive planner.** Call `launch_planner()`. The preview and
  exported code use the current controls. A completed run keeps its original
  screening targets and assignments. Changing precision targets reranks
  saved draws without simulating additional designs.

### Fixed pairs in a speaking test

Use `compare_pair_designs(list(current = plan, revised = alternative))`
for an individual task and a conversation with the same partner. See
`?compare_pair_designs` for a complete eight-speaker example. Inspect
`$costs` for rating cells and rater assignments, `$comparisons` for the
number of identifiable differences, and `$rotation` for rater switches
and separation. Supply observed scores by schedule name and declare the
maximum permitted score. One rater listening to both partners counts as
one conversation assignment and can produce several ratings. The audit
does not estimate person scores or select a sample size.

### `mfrmplanr` vs. `mfrmr` (Before vs. After Scoring)

| Stage | Package | What you do |
| --- | --- | --- |
| **Before collecting scores** (Design & sample-size planning) | **`mfrmplanr`** | Generate connected examinee-to-rater rosters, check graph connectivity & dropout risk, simulate sample size / rater overlap / panel equivalence / bias-screen power, and export an assignment `.csv` + ADEMP protocol. |
| **After collecting scores** (Empirical calibration & reporting) | [**`mfrmr`**](https://ryuya-dot-com.github.io/mfrmr/) | Fit MML, CML, or JML calibrations to observed ratings and inspect Wright maps, Fair Averages, Infit/Outfit, rater-by-criterion bias tables, and residual PCA. |

*(For binary 0/1 participant-by-item GLMM sample-size planning without rater facets, see `glmmplanr`.)*

### Do the groups share the same rating plans?

In the development version, keep group membership in a separate roster.
The example below omits one criterion for one rater in group B.

```r
roster <- data.frame(Person = 1:4, Group = c("A", "A", "B", "B"))
cells <- expand.grid(Person = 1:4, Rater = c("R1", "R2"),
                     Criterion = c("Content", "Style"))
gap <- with(cells, Person > 2 & Rater == "R1" & Criterion == "Style")
plans <- compare_rating_designs(list(partial = cells[!gap, ], full = cells))
audit <- audit_group_overlap(plans, roster, reference = "A", focal = "B")
audit$by_rater
audit$shared
```

Both raters share two people in each group under both designs. In the
partial design no one has the same complete plan as a person in the other
group, even for R2. In the full design everyone has a counterpart. For
Mantel-Haenszel comparisons, check the realized plans, totals and score
variation after scoring. Assignments alone cannot establish test availability.

### Planning with calibrated scripts

If each panel rates different scripts, externally calibrated scripts on a
common logit scale can still support a comparison of panel severity. In this
binary example each rater scores four scripts. Two per rater have known ability.

```r
roster <- data.frame(Person = letters[1:8], Rater = rep(c("A", "B"), each = 4))
plan <- compare_rating_designs(
  list(two_panels = roster),
  person_anchors = c(a = 0, b = 0, e = 0, f = 0),
  rater_contrasts = list(B_minus_A = c(A = -1, B = 1))
)
plan$audits$two_panels$benchmarks
sim <- simulate_rating_designs(plan, thresholds = 0, rater_severity = c(A = 0, B = 0),
                               nsim = 100, seed = 42)
summary(sim, type = "contrasts")
suggest_bridge_assignments(plan, n_add = 1, criterion = "contrast_optimal")
```

Here a finite contrast requires each rater to award both scores on their two
benchmarks. Its probability is 1/4 under the specified generating model.
The audit can establish a structural link before scoring. The simulation
estimates interval availability and coverage over repeated scoring. The R
simulation uses ordinary JML and treats the supplied abilities as known.
Use unique script IDs if each response has its own logit.

### How many scripts must the second rater read?

In this development example, all three alternatives add 100 ratings.
Only two fit a second rater's limit of 60 scripts. Run the audit without
a pilot to see which constraints are violated.

```r
library(mfrmplanr)
criteria <- c("Content", "Accuracy", "Language", "Organization")
initial <- expand.grid(Person = 1:100, Rater = "R01", Criterion = criteria)
extend <- function(n, k) rbind(initial, expand.grid(
  Person = seq_len(n), Rater = "R04", Criterion = criteria[seq_len(k)]))
offers <- compare_rating_designs(list(initial = initial, one = extend(100, 1),
  two = extend(50, 2), four = extend(25, 4)), budget = 500)
audit <- summary(offers, type = "budget", reference = "initial",
                 rater_capacity = c(R04 = 60), required_criteria = "Content")
audit[c("Design", "Feasible", "Reason", "AddedRatings", "AddedReadings")]
```

To count separate scripts for each task, include a Task column and set
`script_facets = "Task"`. When a compatible mfrmr pilot is available,
pass `fit`, `theta` and `theta_weights` to the budget summary. Read the
predicted gains alongside `Feasible`. A higher net reduction may come
with more errors in one direction.

When `person_anchors` identifies fixed reference work, compare
`AddedBenchmarkRatings` with `AddedFreeRatings`. Both use staff time.
`SharedBenchmarkScripts` counts fixed scripts read by multiple raters.
Compare `ComponentsWithBenchmarks` with `Components` to see which plans
rely on an external scale. Check the named contrast in the benchmark
audit before comparing panels.

### How well did a pilot select an allocation?

In a simulation, record choices before evaluating each feasible plan
under the generating model. Use a separate comparison for each budget.
Here a pilot can select two criteria for 50 people, four for 25, or
skip extra rating. The third pilot could not support a decision.

```r
library(mfrmplanr)
decisions <- cbind(pilot = c("two", "skip", NA), fixed = rep("four", 3))
truth <- cbind(two = c(.03, -.02, .02), four = c(.01, -.01, .03), skip = 0)
rownames(decisions) <- rownames(truth) <- paste0("trial", 1:3)
evaluation <- evaluate_rating_choices(decisions, truth, loss_threshold = .001)
evaluation$summary
evaluation$paired
```

Enter error reductions as probabilities across the whole group. A loss
of .001 means one more expected error per 1,000 people than the best
feasible choice. Paired comparisons use trials where both rules decided.
See `?evaluate_rating_choices` for denominators and uncertainty.

### Which additional rater reduces classification errors more?

This development example requires an mfrmr build with `additional_plan`,
`calibration_reps` and `calibration_seed` in `classification_table()`.
Every script keeps its first four ratings. Choose the two possible second
raters before examining their predicted gains. The example sets the pass
cut at zero and uses a standard normal target population.

```r
library(mfrmplanr)
d <- mfrmr::load_mfrmr_data("example_core")
pilot <- mfrmr::fit_mfrm(d, "Person", c("Rater", "Criterion"), "Score", method = "MML")
cells <- d[c("Person", "Rater", "Criterion")]
plans <- compare_rating_designs(list(
  initial = subset(cells, Rater == "R01"),
  A = subset(cells, Rater %in% c("R01", "R02")),
  B = subset(cells, Rater %in% c("R01", "R04"))
))
th <- seq(-4.975, 4.975, by = 0.05)
result <- summary(plans, type = "additional", reference = "initial", fit = pilot,
                  theta = th, theta_weights = dnorm(th), pair = c("A", "B"),
                  calibration_reps = 199L, calibration_seed = 41L)
result$plans
result$contrast
```

Positive `Difference` favors A. Multiply by 100 for percentage points.
Inspect `ErrorReduction` for both plans as either could increase errors.
The warning flags possible undercoverage of the exploratory limits.
Only pilot refits usable for both plans contribute to the paired limits.
The fractions below zero describe simulated refits. They cannot establish
which plan is best after searching many candidates. Set `calibration_reps`
to zero for a quick comparison of point estimates.

### Would a single missing script change the decision?

Use a build of mfrmr that supports `leave_one_out` in `mfrm_contrasts()`.
The following small example assumes one script per person and a tolerance
of ±0.30 logit. It demonstrates the workflow with five replications.

```r
library(mfrmplanr)
d <- expand.grid(Person = 1:24, Rater = c("A", "B"), Criterion = c("x", "y"))
plan <- compare_rating_designs(list(full = d))
sim <- simulate_rating_designs(plan, thresholds = c(-1, 0, 1),
  rater_severity = c(A = -.3, B = .3), criterion_difficulty = c(x = -.1, y = .1),
  rater_contrasts = list(B_minus_A = c(A = -1, B = 1)), method = "CML",
  leave_one_out = "shared", seed = 284, nsim = 5)
summary(sim, type = "influence", tolerance = .30)
summary(sim, type = "contrasts", tolerance = .30)
```

Check how often **every** deletion could be evaluated (`Complete`).
`StableConclusive` counts replications with the same conclusive decision
throughout, while `StableHold` counts persistent uncertainty. Read these
alongside interval coverage and the direction of the signal.
`AnyChanged` counts confirmed changes even when other checks failed.
With more shared scripts there are more chances to detect a change.
Inspect `sim$influence` for each omitted person and reason.

### Quick Start in 3 Steps

To explore interactively without writing R code, open the [Standalone Web Planner](https://ryuya-dot-com.github.io/mfrmplanr/app/) or run `mfrmplanr::launch_planner()` and click one of the **Quick Start by Goal** cards at the top of the screen.

From the R console, every planning study follows the same 3-step workflow:

```r
library(mfrmplanr)

# 1. Propose & audit candidate rosters (no model fitting required)
comparison <- create_candidate_grid(
  n_examinees = c(30L, 60L),
  n_raters = 6L,
  criteria = sprintf("Cr%02d", 1:4),
  topology = "spiral",
  raters_per_examinee = 2L
)
summary(comparison)
predict_design_risk(comparison)

# 2. Simulate ordinal ratings & rank plans against precision targets (uses mfrmr)
params <- make_planning_parameters(
  comparison, n_cat = 5L, rater_sd = 0.40,
  facet_sds = c(Criterion = 0.30), seed = 2026L
)
simulation <- simulate_rating_designs(
  comparison,
  thresholds = params$thresholds,
  rater_severity = params$rater_severity,
  criterion_difficulty = params$criterion_difficulty,
  rating_min = params$rating_min,
  method = c("MML", "JML_jeffreys"),
  nsim = 20L,
  seed = 2026L
)
targets <- list(min_usable_rate = 0.90, min_person_r2 = 0.80, max_rater_rmse = 0.30)
ranking <- do.call(summary, c(list(object = simulation, type = "ranking"), targets))
ranking[c("BaseDesign", "RatingCells", "Pass", "Tier", "Decision")]

# 3. Use the same targets in the completed report.
plot(simulation, metric = "person", x_axis = "rating_cells")
cat(format_ademp_report(simulation, targets = targets))

# Inspect the covariance and score predictions from a single fitted replicate.
fit <- fit_design_replicate(simulation, simulation$conditions$Design[1], 1L)
vcov(fit, facet = "Rater")
head(predict(fit, type = "response"))
```

### Choose a Workflow & Estimator by Question

| What you want to plan | Topology | Recommended `method` | Key R functions | `launch_planner()` shortcut |
| --- | --- | --- | --- | --- |
| **1. Examinee score reliability & rater workload** (*How many scripts and raters per script do we need?*) | `"spiral"` or `"balanced"` | `"MML"` + `"JML_jeffreys"` | `create_candidate_grid()` -> `simulate_rating_designs()` -> `summary(sim, type = "ranking")` | **1. Sample Size & Rater Load** card |
| **2. Two-panel or Human-AI severity equivalence** (*How many shared scripts `k` keep two panels within +/- 0.30 logits, even if cohorts differ?*) | `"panel_share"` (`anchor_examinees = k`) | `"CML"` (cohort-free rater contrast; add `"MML"` to compare) | `make_planning_parameters(..., panel_gap, cohort_gap)` -> `summary(sim, type = "contrasts", tolerance = 0.30)` -> `plot(sim, type = "contrasts")` | **2. Two-Panel / Human-AI Link** card |
| **3. Rater-by-criterion bias review** (*If one rater is extra harsh on Accuracy, how often will our review flag it?*) | `"spiral"` with `criteria` | `"MML"` or `"JML_jeffreys"` | `simulate_rating_designs(..., bias_target = list(rater = "r3", criterion = "Cr02", shift = -0.5))` -> `summary(sim, type = "bias")` | **3. Rater x Criterion Bias** card ([worked example below](#plan-a-rater-by-criterion-bias-screen)) |
| **4. Rater dropout, fatigue drift & halo stress test** (*Will our link survive missing raters or halo correlation?*) | `"spiral"` vs. `"anchor"` | `"MML"` + `"JML_jeffreys"` (`se_type = "cluster_adjusted"`, `halo_remedy = "bundle_sum"`, or `halo_remedy = "testlet_mml"`) | `bn_generating_model()` -> `simulate_rating_designs()` / `audit_scoring_progress()` | **4. Rater Dropout & Stress Test** card |
| **5. Large candidate grids, unequal rater caps & 3+ panels** (*Screen 50+ designs in milliseconds or link $K \ge 3$ panels*) | `optimize_rating_design()` / `create_multi_panel_design()` | `"CML"` or `"MML"` | `screen_candidate_designs()` -> `simulate_rating_designs(..., screen_top_k = 3)` | `Design Audit` -> **Analytical Fisher Screen** |
| **6. Task generalizability & downstream intervention power** (*Task $\times$ rater budget for Treatment vs. Control or Pre/Post*) | Spiral / multi-task | `"MML"` (`population_formula = ~ Group`) | `project_incomplete_dstudy()` + `plan_intervention_power()` | R API (`?plan_intervention_power`) |
| **7. Rater discrimination (GMFRM), centrality, cut-shifts & session drift** (*Daily anchor count & RSM vs. Rater-PCM vs. GMFRM*) | Multi-wave / spiral | `"MML"` (`fit_mfrm` GPCM / `fit_mfrm_drift`) | `simulate_rater_effects()` + `simulate_drift_design()` | R API ([daily drift solver guide](#choose-a-daily-drift-solver)) |
| **8. Multi-study criterion meta-analysis** (*Individual ratings vs. study-level summaries across studies*) | Per-study spiral | Paired conditional IPD vs. aggregate JML | `simulate_meta_design(studies, ipd_studies = ...)` | **Criterion Meta-Analysis** tab |

**Which estimator (`method`) should I pick?**

* **`"MML"` (Marginal Maximum Likelihood):** Default choice for **examinee score precision (`Person r^2`, Fair Average)** when examinees come from one common ability distribution (or when testing sensitivity to cohort shifts).
* **`"CML"` (Conditional Maximum Likelihood):** Best choice for **two-panel equivalence and cross-panel linking** when Panel A and Panel B may score examinee cohorts with different average ability — conditions out person ability so cohort differences do not bias rater contrasts.
* **`"JML_jeffreys"` / `"JML"` (Joint Maximum Likelihood):** Useful for **person-distribution-free rater and criterion calibration** (`"JML_jeffreys"` keeps perfect/zero extreme scores finite via Jeffreys bias reduction; unpenalized `"JML"` mirrors classic exclusion of extreme scores).

### Choose a daily drift solver

For `simulate_drift_design()`, start with the default EM fit
(`eb_method = "em_laplace"`, `maxit = 60L`). If few planned simulations yield
a trajectory, repeat the same design and seed with `maxit = 300L`.
Compare `DriftEvaluated` with `PlannedReplicates` before interpreting detection
rates. To check sensitivity to the estimation method, try `"full_laplace"` on
the same data. Its additional optimization can change both estimates and flags.

Across 4,000 new simulated rosters, Brent with interval expansion and SQUAREM
matched the reference EM flags for a shared drift variance. Both were faster
in nine of ten designs. EM was faster when all six raters shifted abruptly by
three logits. With rater-specific variances, the engine's existing EM was
faster on all six designs examined (2,400 of the same rosters).
The current planner accepts the two `eb_method` settings above. For the tested
designs, numerical tolerances, drift-detection results and a worked comparison
on the same roster, see `?drift_solver_guide`.

### Installation

The 0.3.1 development version requires `mfrmr` **0.4.7 or later** and
`lpSolve`, including for assignment audits. Use matching local sources
while the engine is in development. Install the engine first in the same
R library. A source install of the engine needs a C++17 toolchain.

```sh
R CMD INSTALL /path/to/mfrmr_0.4.7.tar.gz
R CMD INSTALL /path/to/mfrmplanr_0.3.1.tar.gz
```

For the interactive planner, also install `shiny`, `ggplot2`, `plotly`,
`knitr` and `Matrix`. The hosted app and the tagged 0.3.0 package can
differ from this checkout.

Published-parameter reproduction scripts (Yamashita & Mizumoto, 2026; Xiao, Patz,
& Wilson, 2026) are bundled in `system.file("examples/published-sparse-bias-and-hybrid.R", package = "mfrmplanr")`.

The planner uses an exact 95% binomial interval for usability across all planned
replications. With 15 usable fits out of 15, the lower limit is 78.2%, so a
90% usability target remains borderline. Change the decision sliders to rerank
a completed run. When a rater RMSE target is selected, the same availability
requirement applies to the entire rater panel. A low RMSE in the handful of
replications retaining every rater cannot qualify a design. The table reports
both counts over all planned runs. A roster is recommended only for a
confirmed passing plan within the specified workload limits.

## Can the assignment identify changes in individual raters?

With a development build exporting `mfrmr::mfrm_change_design()`, compare the planned assignment and a missed session before collecting grades. The named target definition also goes to `mfrmr::mfrm_change_estimates()` after calibration. For separate criterion calibrations, pass the appropriate roster for each criterion.

```r
design <- mfrmr::mfrm_change_design(roster, "TeacherID", "RecordingID", "Visit",
                                    c("Before", "After"))
audit_change_design(design, list(planned = rep(TRUE, nrow(roster)),
    one_absence = !(roster$TeacherID == "J1" & roster$Visit == "After")))
```

The audit distinguishes missing target levels from unlinked contrasts. An estimable contrast may still have a wide interval or no finite estimate after scoring.

## Plan a rater-by-criterion bias screen

Imagine that six raters will score a speaking test. Each student submits one
recording. Two raters listen to it and each gives four marks on a 1–5 scale.
Before collecting the recordings, the team has a question. **If one rater is
unusually strict on Accuracy, how often would our review actually pick it up?** A
rater who is generally strict can still use Accuracy in line with their usual
standard. Here the concern is an *extra* drop specific to that criterion.

We can try the review on simulated scores where we know what happened. First,
give one rater that extra strictness on Accuracy and count how often the review
flags that particular rater and criterion. Then generate scores with everyone's
usual strictness and count how often **any** of the 24 rater–criterion
combinations gets flagged. The first count measures detection. The second
measures false alarms for the team reviewing the whole panel.

| Students | Total marks | Recordings scored by the selected rater | Target flagged with a shift | Any false alarm with no shift |
| ---: | ---: | ---: | ---: | ---: |
| 120 | 960 | 40 | 79 of 400 trials (19.8%) | 0 of 400 |
| 240 | 1,920 | 80 | 304 of 400 trials (76.0%) | 1 of 400 |

With 120 students, the review missed the planted shift **321 times in 400
trials**. An empty list of flags would offer little reassurance. With 240,
the review missed it 96 times. The larger plan requires each rater to listen
to 80 recordings instead of 40. Giving four marks to one
recording still gives that rater only one opportunity to judge its Accuracy.
These numbers describe this panel, this size of shift and this review rule.
For a new test, change the shift to one that would justify reviewing recordings
and compare assignments the team can afford.

The companion analysis uses previously scored synthetic data to ask the same
question after collection. The planning example specifies a new panel and a
hypothetical shift, chosen independently of the estimated gap in that analysis.
[Read the Accuracy example in mfrmr](https://ryuya-dot-com.github.io/mfrmr/articles/mfrmr-assessment.html#did-one-rater-score-accuracy-unusually-low)

<details>
<summary>Measurement assumptions, uncertainty and reproducible R code</summary>

Here the roster labels are `r3` and `Cr02`. We call the second criterion
Accuracy in the example. The six raters form a fixed panel and pairs
rotate in a connected spiral. One ability is drawn from a standard normal
population per student. There are four shared thresholds (RSM) and complete
ratings. In the shifted condition, 0.75 logit of severity is added only to the
target cell. At fixed ability this multiplies the odds of each category
relative to the one below by exp(−0.75), about 0.47. The corresponding change
in expected rubric points depends on the starting score probabilities.

Both conditions fit an additive model by marginal maximum likelihood (MML),
estimating the population mean and SD. Both use the same abilities, response
draws and roster within a replicate. All 24 scheduled cells form one family
of two-sided local tests with Holm adjustment at 5%. **Detection** counts a
flag at the specified cell under the shift. **Familywise error** counts any
flag under the complete null. A flag is two-sided, so this detection count
does not require a separate check of the estimated direction. Choosing the
target in advance still leaves 24 tests when the team reviews all 24 cells.

All 400 trials per design gave a complete family in each condition. The exact
95% binomial Monte Carlo intervals for detection were 16.0–24.0% and
71.5–80.1%. For familywise error they were 0–0.92% and 0.006–1.38%.
Zero observed false alarms is compatible with a small positive rate. These
intervals quantify simulation uncertainty for each design under the stated
assumptions. Designs share random draws, so uncertainty for their *difference*
requires paired replicate outcomes. If some fits cannot be evaluated,
compare `TargetEvaluable` and `NullEvaluable` with `PlannedReplicates`.
`DetectedPerPlanned` answers how often the design delivered a target flag
across **all** trials.

```r
library(mfrmplanr)
designs <- create_candidate_grid(
  n_examinees = c(120L, 240L), n_raters = 6L, criteria = sprintf("Cr%02d", 1:4),
  topology = "spiral", raters_per_examinee = 2L
)
p <- make_planning_parameters(designs, n_cat = 5L, seed = 20261203L)
simulation <- simulate_rating_designs(
  designs, thresholds = p$thresholds, rater_severity = p$rater_severity,
  criterion_difficulty = p$criterion_difficulty, rating_min = p$rating_min,
  model = "RSM", method = "MML", mml_population = "estimate",
  bias_target = list(rater = "r3", criterion = "Cr02", shift = 0.75),
  nsim = 400L, seed = 20261203L, threads = 2L
)
screen <- summary(simulation, type = "bias")
screen[c("Design", "TargetPersons", "TargetEvaluable", "TargetDetections",
         "NullEvaluable", "NullFalseFlags", "PlannedReplicates")]
```

The recorded run used mfrmplanr 0.2.0 and mfrmr 0.4.0. The paired outcomes are available in
`simulation$bias_screen` and as a [CSV of the 800 simulated trials](https://ryuya-dot-com.github.io/mfrmplanr/examples/accuracy-screen-trials.csv).
To re-count detections and false alarms, count finite `TargetHolm` and
`NullMinHolm` values below 0.05 within each design. To explore what happens when each test
is read without multiplicity adjustment, use
`summary(simulation, type = "bias", adjustment = "none")`.

</details>

In the planner, under **Additional results**, choose **Rater by criterion
bias**, select your target, and enter a severity shift (positive means
harsher). **Decision Summary** shows the detection and false-alarm counts
over evaluable trials alongside the number planned. Download **Bias
comparison (.csv)** for the exact Monte Carlo intervals and rates per planned trial.
If the main simulation includes Bayesian network effects, the two screening
conditions omit the subskill, halo and workload offsets to preserve the
additive null.

## Create an assignment from workload constraints

```r
library(mfrmplanr)
criteria <- c("Content", "Organization", "Language")
plan <- create_rating_design(120, 30, criteria,
                             raters_per_examinee = 2,
                             max_essays_per_rater = 8, budget = 720)
comparison <- compare_rating_designs(list(planned = plan))
summary(comparison)
```

This assigns every essay to two distinct raters, with all three criteria scored
by each assigned rater: 240 essay assignments and 720 rating cells. All 30 raters
receive eight essays and the examinee--rater graph is connected. With ten
raters, the same requirement needs 24 essays per rater; a limit of 12 is rejected.
`budget` counts rating cells, not monetary cost.

The generator produces a deterministic, balanced feasible layout. It does not
choose the statistically best layout or guarantee robustness to absent raters.
It does not handle self-rating exclusions or scheduling restrictions. Use
`simulate_rating_designs()` with the resulting comparison and explicit model
parameters to evaluate scoring error and calibration readiness. The returned
assignment is a plain data frame that can be exported with `write.csv()`.

## Example planning question

For 120 essays, compare recruiting 30 or 10 raters under two separate
workload constraints. One assignment means one rater scores an essay on
every rubric criterion. Counts below are before adding common benchmark
essays or allowing for missing ratings.

| Constraint | 30 raters | 10 raters |
| --- | --- | --- |
| Two raters per essay | 8 essays per rater | 24 essays per rater |
| At most 12 essays per rater | Up to 3 raters per essay | Up to 1 rater per essay |

The example below compares two 30-rater layouts with the same 240 essay
assignments. In the cycle, raters share essays with the next rater. In fixed
pairs, each pair rates its own group. It also checks the two 10-rater layouts
above, using three rubric criteria and a limit of 12 essays per rater.

```r
library(mfrmplanr)

essays <- sprintf("E%03d", 1:120)
criteria <- c("Content", "Organization", "Language")
assignment <- function(n, layout) {
  first <- (seq_along(essays) - 1L) %% n + 1L
  second <- switch(layout,
    cycle = first %% n + 1L,
    pairs = first + ifelse(first %% 2L == 1L, 1L, -1L),
    single = integer(0)
  )
  pairs <- data.frame(Person = rep(essays, if (length(second)) 2L else 1L),
                      Rater = sprintf("R%02d", c(first, second)))
  merge(pairs, data.frame(Criterion = criteria), by = NULL)
}

comparison <- compare_rating_designs(list(
  cycle_30 = assignment(30, "cycle"),
  pairs_30 = assignment(30, "pairs"),
  cycle_10 = assignment(10, "cycle"),
  single_10 = assignment(10, "single")
), budget = 720, max_essays_per_rater = 12)

summary(comparison)
comparison$audits$pairs_30$raters
```

`cycle_30` satisfies the limits and links all 30 raters. `pairs_30` has the
same workload and 15 disconnected groups. `cycle_10` links the panel but
requires 24 essays per rater. `single_10` fits the workload limit and leaves
the ten raters in separate groups. The chosen table, such as
`comparison$designs$cycle_30`, can be passed as `expected_design` to
`mfrmr::mfrm_analysis()` to audit the collected ratings. Read the coverage
table in `summary(analysis)$planned_coverage`.

To compare scoring error under a four-category rubric, supply a fixed severity
for every rater and a difficulty for every criterion. The effects below are
hypothetical and should be varied or informed by related data for an actual
planning decision.

```r
set.seed(40)
simulation <- simulate_rating_designs(
  comparison,
  thresholds = c(-1, 0, 1),
  rater_severity = setNames(rep(seq(-0.6, 0.6, length.out = 10), 3),
                            sprintf("R%02d", 1:30)),
  criterion_difficulty = c(Content = -0.25, Organization = 0, Language = 0.25),
  nsim = 30L
)
simulation$summary
simulation$paired_person_rmse
```

Use `batch_size` to limit fitted objects and realized missing-data tables retained together,
and `threads` to parallelize independent replications. The full generated
score matrix is still held in memory; batching does not make generation
streaming. Complete replications reuse the planned design and connectivity audit.
Changing batch size preserves the draws for a fixed seed.

Inspect planned, attempted, and usable counts before comparing RMSE.
Disconnected assignments in this example appear as unattempted. The 10-rater cycle can be
simulated for comparison even though it exceeds the specified workload.
Accuracy summaries use purpose-specific denominators and include Monte Carlo
standard errors. `Usable` and `PersonRMSE` still require every person to have a
finite score. `PartialPersonRMSE` describes only finite person scores after the
readiness and category-support checks, with `PersonsEvaluated` showing how many
contribute. It is not a substitute for full-population accuracy. Rater RMSE can
remain available when person scores are incomplete, provided all panel severity
estimates pass the same checks and are finite. `PersonStatus` and `RaterStatus`
explain the separate outcomes. `PersonEvaluationRate` includes all planned
person scores in its denominator; it measures availability for evaluation, not
precision attainment. Read these counts before comparing conditional errors.
The example above assumes independent ratings given one ability per examinee,
common thresholds, and a complete rubric per assignment. Optional partial
rubrics and missingness are described below.

## Related planning analyses

With a compatible mfrmr build, pass `by = "Rater"` and
`type = "level_information"` to `plot_design_information()` to see how
much each rater contributes at the cut. Use `type = "ccc"` with the same
facet to compare category use. Contributions reflect both assignment
frequency and measurement precision. A theoretical curve uses mean
exposure per person. When supplying `fit`, this plot shows the first
planned person's assignment.

For a calibrated pilot, use `mfrmr::compute_information(rating_plan = ...)`
to compare conditional information and SEM around a specified ability
range, using each examinee's assigned contexts. Report the distribution
across examinees when their assignments differ. Category probability curves
help specify pilot-based scenarios for category use and discrimination.
Recruitment from a future rater population requires scenarios that vary the
panel's severities. The current simulation conditions on the supplied panel.
G-Study and D-Study give a parallel view of G and Phi on the observed score
scale under the declared design and can be run with `mfrmr`.

## Evidence for sample-size planning

Sample size is a design question: specify whose precision matters, the number
of distinct performances each rater scores, ratings per performance, and the
overlap connecting rater groups. Counting criterion scores as independent
performances can overstate the information available when ratings share a
common impression or task effect.

Relevant research addresses different parts of this question:

- [Schroeders and Gnambs (2025), IRT sample-size planning](https://doi.org/10.1177/25152459251314798)
  organizes simulation planning around the generating model, test design and
  missingness, analysis model and target parameters, and Monte Carlo setup.
  It provides a planning framework rather than a universal sample-size rule.
- [DeMars, Shapovalov and Hathcoat (2025), rater assignments](https://www.jamntnu.net/issues_vol26-1_abstracts.html)
  reports small precision differences between connected layouts, including
  an advantage for repeated links with fewer partners in its double-scoring
  study. More distinct rater-pair links need not imply smaller standard errors.
  Graph robustness and parameter precision require separate evaluation.
- [Wind, Jones and Grajeda (2023), sparse designs and G-theory/MFRM](https://doi.org/10.1177/01466216231182148)
  finds that the approaches provide different information about rater effects.
  Planning for dependable scores should not substitute for evaluating the
  ability to identify problematic raters.
- [Linacre (1994), calibration stability](https://rasch.org/rmt/rmt74m.htm)
  relates Rasch calibration precision to sample size and targeting. These
  approximate guidelines do not establish a minimum panel size for sparse
  many-facet designs or models with estimated discrimination.
- [Wind and Jones (2018), sparse assessment networks](https://doi.org/10.1177/0013164417703733)
  studies linking-set size, fit and location. The authors report greater
  sensitivity of rater estimates to reduced linking-set size than examinee
  or task estimates. Connectivity alone is therefore not a precision target.
- [Uto (2021), performance-test linking](https://doi.org/10.3758/s13428-020-01498-x)
  varies common raters and tasks, sample sizes, distributions and missingness.
  Its linking results concern connections between tests; common performances
  within one test are a related but distinct planning problem.
- [Uto and Ueno (2020), generalized many-facet models](https://doi.org/10.1007/s41237-020-00115-7)
  evaluates recovery of task and rater discrimination as well as location
  parameters. Section 7.2 uses Bayesian estimation and ten replications per
  condition; it does not validate minimum sample sizes for JML or MML.
- [Lee (2005), ESL speaking assessment](https://www.ets.org/Media/Research/pdf/RM-04-07.pdf)
  uses univariate and multivariate G-theory to compare tasks and ratings per
  response. Its equal-rating-budget comparisons favor additional tasks in
  that setting, not a universal reduction in raters.

For planning, distinguish ability scoring error, severity-contrast precision,
discrimination recovery, and G/Phi under an explicit generalization universe.
Discrimination recovery and integrated G/Phi simulation are outside the supported scope.
Pilot estimates are uncertain: compare plausible parameter scenarios rather
than treating one fitted panel as known. Specify acceptable precision before
choosing a design and retain unsuccessful calibrations in the denominator.

### Worked examples with published parameters

| Source and location | What the example reproduces |
| --- | --- |
| [O’Grady (2023), p. 6, Table 1](https://doi.org/10.1016/j.rmal.2023.100048) | The L2 English speaking estimates for fluency, accuracy and complexity give a 0.97-logit difficulty contrast between complexity and fluency. The script uses the three centered estimates in a new two-replicate planning example. Its assignment, thresholds, ability distribution and equal rater severities are explicit assumptions. |
| [Jin & Eckes (2022), pp. 232–236, Eq. 3 and Tables 2–5](https://doi.org/10.1080/15366367.2021.1972654) | One published simulation condition with 500 examinees, 25 fixed simulated raters and four criteria. The script uses the authors’ rounded severity and centrality inputs to compare the correlation between centrality and observed-score SD with the Table 5 mean of −0.88. |
| [Eckes & Jin (2022), pp. 91 and 101, Eq. 2 and Table 5b](https://ptam-journal.com/wp-content/uploads/2025/01/PTAM__1-2022_5_kor.pdf) | The TestDaF **writing** estimates yield adjacent-category log-odds contrasts for syntactic elements versus correctness. The halo class constrains these contrasts to zero. Class membership and the planner’s continuous person-by-rater halo SD are different quantities. |
| [Yamashita & Mizumoto (2026), pp. 9, 11 and 14, Tables 6–8 and 11](https://doi.org/10.1016/j.rmal.2026.100400) | Compares the published Facets (JMLE) and TAM (MML) dispersion ratios on the Bond and Fox (2015, Ch. 8) 50-writer spiral dataset, then evaluates JML scale expansion, Jeffreys/CML usability, and Holm-adjusted power for Rater 2’s 0.71-logit bias on Task 6 across candidate sample sizes. Rescaled shared thresholds and larger sample sizes are explicit planning assumptions. |
| [Xiao, Patz & Wilson (2026), pp. 4, 8–9 and 15, Section 2.2 and Table 5](https://doi.org/10.1111/bmsp.70034) | Uses the Section 2.2 four-category thresholds (−1.5, 0, 1.5) and Table 5 operational severities on `Word.04b_OE` (three human raters vs. ChatGPT-4o, +0.24-logit ML–human gap) to audit three-zone equivalence (±0.30 logits) and export an ADEMP report. Item difficulties, spiral human assignment and the tolerance band are explicit planning assumptions. |

Run the three installed examples offline. The centrality example uses a new seed sequence for 100 replicates of the raw-score statistic. The criterion and hybrid/bias examples treat the published point estimates as fixed inputs (set `options(mfrmplanr.example_nsim = 100L)` before sourcing the third script for a full 100-replicate Monte Carlo run).

```r
source(system.file("examples", "published-centrality.R", package = "mfrmplanr", mustWork = TRUE))
source(system.file("examples", "published-criterion-contrasts.R", package = "mfrmplanr", mustWork = TRUE))
source(system.file("examples", "published-sparse-bias-and-hybrid.R", package = "mfrmplanr", mustWork = TRUE))
```

The simulator supports RSM and criterion-specific PCM with JML, MML, CML,
and Jeffreys-penalized JML calibration. Use `method` to select calibration;
`person_score` selects EAP or WLE for MML. CML uses WLE, while the joint
methods retain their own scores. The effective score method is recorded.
These scoring differences, especially EAP shrinkage, matter when comparing
RMSE; a lower RMSE is not by itself evidence of a better calibration method.

For MML planning, distinguish the generating distribution (`ability_mean`,
`ability_sd`) from the fitted population. Set `mml_population = "estimate"`
to estimate its mean and SD in each replication. The default
`"fixed_standard_normal"` preserves the original calculation and is appropriate
only when that fitted assumption is intended. Changing `ability_sd` does not
change the fitted distribution automatically. Facet/step centering can also
move the true mean away from zero on the fitted scale.

For a sensitivity analysis, keep the same candidate grid, generating parameters
and explicit seed. Refit with `mml_population = "fixed_normal", mml_fixed_sd = 0.7`
for a narrow zero-mean distribution, then change the SD to 1.4. Use
`"estimate_mean"` with the same assumed SD to free the mean, `"estimate_sd"`
to free only the SD at mean zero, or `"estimate"` to free both. The planner UI
initially estimates both. Its results and R script retain the selected settings.
Compare all-person RMSE on matched replications and report how many returned
usable scores under each assumption.

Inspect `PopulationMode`, `TruthPopulationMean`, `TruthPopulationSD` and
`FixedPopulationMatchesTruth` in the summary. The replication table additionally
retains `PopulationMean` and `PopulationSD`. A false match flag describes a
known simulation assumption mismatch; an estimated distribution can still
be unstable or misspecified. Neither flag replaces convergence or readiness.

For PCM, supply `model = "PCM"` and a named `thresholds` list, for example
`list(Content = c(-1, 0, 1), Organization = c(-0.5, 0, 0.5),
Language = c(-1.5, 0, 1.5))`. Every criterion must use the same number of
categories. Support is checked separately for each criterion. Recovery
compares ability truth on the fitted facet/step location scale, with the
known adjustment recorded as `TruthLocationShift`. Failed fits remain in
the attempted denominator. For reproducible method comparisons, reset the
same seed and reuse exactly the same comparison and generating parameters.

Panel effects remain fixed and ratings conditionally independent. Severity
contrast intervals are supported as described
below. Integrated G/D-Study simulation is not yet implemented; cited findings
are not performance guarantees for this implementation.

## Explicit capacity probes

The script `scripts/stress-rating-designs.R` belongs to the GitHub source
repository and is excluded from the package archive and routine package checks.
Run it from a repository checkout, using an R library containing `mfrmr` 0.3.2
or later and the current `mfrmplanr` installation:

```sh
Rscript scripts/stress-rating-designs.R large /path/to/results
Rscript scripts/stress-rating-designs.R facets /path/to/results
```

The first probe uses 5,000 examinees, 800 raters and seven criterion levels,
with two or four raters per examinee (70,000 or 140,000 rating cells).
The second tests `mfrmr` directly with 10, 60 and 255 total facets, counting
Person as one facet. It uses 512 examinees and 4,096 ratings; all other
facets have two levels. These are separate capacity questions. The current
planning API still compares Person/Rater/Criterion assignments.

The script saves inputs, session details, elapsed time, warnings, errors and
estimation results. Each condition is run once, so results establish neither
coverage nor reliable performance across scenarios. The large designs have
different workloads and are not an equal-budget comparison. FACETS lists
255 facets as its maximum and 60 as tested in its
[64-bit size-limit documentation](https://www.winsteps.com/facetman64/sizelimits.htm).
These probes do not benchmark FACETS or establish a universal mfrmr limit.

## Visualize sparse assignments

```r
plot(comparison, type = "assignment", design = "planned", order = "component")
plot(comparison, type = "shared", design = "planned")
plot(comparison, type = "workload", design = "planned")
```

Plots use `theme_bw()` and return editable ggplot objects. Titles, subtitles
and captions are omitted by default. For example, use
`p <- plot(comparison, type = "assignment", design = "planned")` and
`p + ggplot2::labs(title = "Rating assignments", caption = "First session")`.
For an interactive widget, use `plotly::layout(w, title = "Rating assignments")`.
When no raters share an examinee, the matrix retains its axes and a message
explains the empty result. Assignment
markers distinguish complete and partial rubrics. Shared counts count each
examinee once per rater pair, irrespective of criterion count. Off-diagonal
blanks mean zero shared examinees; the diagonal is omitted. Workload bars count
assigned examinees, with a dashed limit when specified. Notes are available as
`attr(p, "mfrmplanr_notes")`. Input ordering preserves positions across designs
and includes all candidate rater IDs; component ordering groups only the selected
panel. Increase image size or suppress axis labels for large panels. Connectivity
alone does not guarantee precision or robustness to missing ratings.

## Connect scoring plans to Fair Average

The actual assignment and the reference scoring plan serve different purposes.
After collecting ratings, use the latter to put all persons under the same
hypothetical conditions on the original rubric scale:

```r
ratings <- mfrmr::load_mfrmr_data("example_core")
fit <- mfrmr::fit_mfrm(ratings, person = "Person",
                      facets = c("Rater", "Criterion"), score = "Score")
reference <- unique(ratings[c("Rater", "Criterion")])
reference$Weight <- 1
fair <- mfrmr::fair_average_table(fit, reference_plan = reference, fair_se = TRUE)
fair$reference_scores
confint(fair)
```

Compare assignments using the same reference cells and weights. Every reference
level must be known to both fitted models. For 30-rater versus 10-rater panels,
their respective full panels are not a common reference: shared calibrated
raters or a separate common calibration are needed. A new neutral rater is not
automatically supported. Calibration origins and constraints must also match
the intended comparison.

These intervals hold calibration parameters and reference weights fixed, and
do not capture all uncertainty from a new calibration sample. EAP scores are
plug-in transformations, not posterior means of transformed scores.

For planning, pass a common reference to the simulator:

```r
plan <- create_rating_design(40, 4, c("A", "B", "C"))
comparison <- compare_rating_designs(list(planned = plan))
reference <- expand.grid(Rater = paste0("r", 1:4), Criterion = c("A", "B", "C"))
set.seed(42)
simulation <- simulate_rating_designs(
  comparison, thresholds = c(-1, 0, 1),
  rater_severity = c(r1 = -.6, r2 = -.2, r3 = .2, r4 = .6),
  criterion_difficulty = c(A = -.3, B = 0, C = .3),
  nsim = 3, mml_population = "estimate", reference_plan = reference,
  rater_contrasts = list(r1_minus_r4 = c(r1 = 1, r4 = -1))
)
simulation$summary
plot(simulation)                       # person RMSE by design
plot(simulation, type = "availability") # provided scores / all planned scores
```

Three replications illustrate the API, not a basis for recommending a design.
The true reference score is computed from the generating parameters, independently
of fitted values. Full-person Fair Average RMSE and bias, partial-person RMSE,
evaluated counts, and paired candidate differences are reported separately.
The default plot shows person RMSE by assignment. Use a separate availability
plot to inspect missing or unusable results. Precision bars represent
approximately 95% Monte Carlo intervals; they are not individual-score
confidence intervals. No design is selected without a user-defined objective.

```r
p <- plot(simulation, metric = "fair")
ggplot2::ggsave("planning-precision.png", p, width = 6, height = 4, dpi = 150)
```

Use `type = "error"` for the compact RMSE plot or, with multiple candidates,
`type = "difference"` for paired differences. Their bars show one Monte Carlo
SE, not individual-score uncertainty. Negative paired differences indicate
lower error than the first candidate. The common-plan expected score is not
necessarily identical to FACETS Fair(M).
Inspect the contributing counts and Monte Carlo standard errors in `summary`.
This estimates error in an expected score, not future observed-score error.
Use `summary(simulation, type = "fair_average")` for coverage of the common-plan
expected score by intervals conditional on the fitted calibration. Retained
scores support cut-score error evaluation below. A small original-scale
RMSE near the rubric endpoints does not imply small latent-scale error.

### Reproducing a simulation comparison

`simulation$conditions` records design sizes, calibration/scoring methods and
the fixed-panel generating assumptions. `simulation$provenance` records the
RNG states, draw-order version and R/package versions; save the complete result
with `saveRDS()`. Candidate and row reordering, batch size and worker count
preserve draws for the same initial RNG state and union of cells. In the
sequential `seed = NULL` mode, adding cells or splitting replications does not
have that guarantee.
Replicate numbers identify pairs only within one simulation result. See
`help("simulate_rating_designs")` for replay instructions and limits.

For extendable or split simulations, supply an explicit `seed`. For example,
use `nsim = 20, seed = 71, replicate_ids = 21:40` to compute replications
21–40 from the same experiment. Earlier replications are not refitted.
With unchanged Person/Rater/Criterion ID sets and generating parameters, adding
candidates or rating cells preserves the original candidate's draws. Save
`randomization` together with `settings`; equal seeds and replication numbers
alone do not establish that different runs can be compared as paired data.
The `seed = NULL` restrictions above apply to the original sequential mode.

### Reading performance by evaluation target

```r
summary(simulation)                         # existing overview
summary(simulation, type = "targets")       # RMSE and its actual denominators
summary(simulation, type = "conditions")    # design sizes and fitting methods
summary(simulation, type = "specification") # generation, estimation and targets
```

The target table separates all-person recovery, available-person recovery,
rater-panel recovery and, when requested, Fair Average. `AvailableEstimates`
includes eligible scores in partially scored replications;
`ContributingEstimates` counts only scores in replications included in that
row's mean RMSE. Thus low error among a selected subset does not imply that
all planned examinees can be scored. MCSE is computed across replications.

Specifications preserve actual parameter values and assignments. Design and
replication labels are local to an object; equal labels in two saved files do
not prove equal conditions. Compare specifications and randomization metadata
before interpreting a cross-run comparison.

### Currently supported simulation combinations

| Generating and fitted model | Calibration | Person scoring | Population calibration |
| --- | --- | --- | --- |
| RSM or PCM | MML | EAP (auto), WLE | Fixed standard normal or estimated normal mean/SD |
| RSM or PCM | JML | Joint estimates (auto only) | Not applicable |
| RSM or PCM | JML_jeffreys | Penalized joint estimates (auto only) | Not applicable |
| RSM or PCM | CML | WLE (auto or WLE) | Not applicable |

Generation uses normal abilities with specified mean/SD, fixed rater/criterion
parameters and conditionally independent ordinal ratings. PCM supports one
step vector per criterion with the same number of categories. Currently the
same response model generates and fits the data; the MML population assumption
may differ from the generating population. Connected, complete-rubric plans
are the default. Use `allow_partial = TRUE` for partial rubrics; known rater
anchors can support disconnected plans. Missing declared step categories block recovery evaluation,
even when the engine reports readiness.

Supplying a common reference plan evaluates Fair Average point recovery and
interval coverage for the specified panel of raters.

### Evaluating rater severity intervals

Supply `rater_contrasts = list(a_minus_b = c(a = 1, b = -1))` to
`simulate_rating_designs()` to evaluate a prespecified severity difference.
Each named rater must occur in every candidate. Use
`summary(simulation, type = "contrasts")` for interval availability,
coverage among provided intervals, and provided-and-covered rates among all
planned replications. `simulation$contrast_intervals` retains individual
results and non-provision reasons. Normal Wald intervals use the full model
covariance, including covariance between raters. They are marginal intervals;
small simulations verify functionality, not nominal coverage guarantees.

Use `plot(simulation, type = "coverage", contrast = "a_minus_b")` to compare
the number of intervals returned per planned run, coverage among returned
intervals, and coverage across all planned runs. Each panel prints the counts.
When no interval is returned, conditional coverage appears as `0/0`. The bars
show 95% Wilson intervals for Monte Carlo uncertainty, and the dashed line
marks the nominal contrast interval level in the conditional panel.
Use `language = "ja"` for Japanese coverage plot labels or `interactive = TRUE`
for a Plotly widget.

To investigate undercoverage, inspect `AboveTruth` and `BelowTruth` in
`summary(simulation, type = "contrasts")`. These count intervals lying wholly
on either side of their generating contrast. On the same diagnostic subset,
`DiagnosticBias` measures the mean signed error and `SEToErrorSD` compares
the root mean squared reported SE with the empirical SD of those errors.
`DiagnosticReplicates` gives the number contributing to this comparison.

With an mfrmr engine exporting `mfrm_contrasts()`, ordinary JML checks each requested contrast on the
ratings retained in that replication. The following example compares the mean
severity of two panels and a difference within the first panel. The table counts
each outcome over all planned replications.

```r
plan <- create_rating_design(40, 4, c("A", "B", "C"))
simulation <- simulate_rating_designs(
  compare_rating_designs(list(plan = plan)), thresholds = c(-1, 0, 1),
  rater_severity = c(r1 = -.6, r2 = -.2, r3 = .2, r4 = .6),
  criterion_difficulty = c(A = -.3, B = 0, C = .3),
  nsim = 3, seed = 42, method = "JML",
  rater_contrasts = list(between = c(r1 = -.5, r2 = -.5, r3 = .5, r4 = .5),
                         within = c(r1 = 1, r2 = -1)))
with(simulation$contrast_intervals, table(Contrast, Status))
```

With separate panels, the between-panel difference can be unidentified while
the within-panel interval is available. Even when a person is scored by both
panels, the observed scores can yield no finite estimate of the difference.
`SharedPersons` counts people scored by at least one level on each side.
`JMLInformativeSharedPersons` counts those with non-extreme total scores.
One person may contribute several performances. The planner still requires
all declared step categories for interval evaluation. Ordinary MML, CML
and JML with model-based standard errors use the engine's decision for
each contrast. An MML difference supported only by population assumptions
is flagged and withheld. Check `LinkBasis` and `Status` in `contrast_intervals`.

For fixed-budget two-panel designs that reallocate `k` double- or multi-marked
examinees across panels without adding total workload, pass
`topology = "panel_share"` and candidate link counts in `anchor_examinees` to
`create_candidate_grid()`, and pass `tolerance` (e.g., `0.30` logits) to
`summary(simulation, type = "contrasts", tolerance = 0.30)` for three-zone
directional review, practical equivalence, hold, and Type S rates.

### Change cut scores without refitting

Set `keep_scores = TRUE` when simulating, then compare any desired thresholds:

```r
summary(simulation, type = "decisions", cuts = c(-0.5, 0, 0.5))
summary(simulation, type = "decisions", cuts = c(2, 2.5), scale = "fair")
```

The Fair Average example requires a common reference plan. Person cuts use the
generating logit origin across candidates. `inclusive = TRUE` includes ties;
`FALSE` excludes them. Numerical ties use `8 * .Machine$double.eps` times the
maximum of one and the absolute score/cut; `tolerance = 0` requests exact
comparisons. This numerical tolerance is not an operational pass margin.
Unavailable scores remain unclassified. Inspect evaluation rates alongside
accuracy and false-positive/false-negative rates. Saving scores is optional
because its memory cost grows with persons, replications and candidate designs.

### Inspect ability bands and borderline decisions

```r
# Fixed bands of true generating ability
summary(simulation, type = "decisions", cuts = 0,
        stratify = "truth", breaks = c(-1, 0, 1))

# Bands of true ability minus each cut
summary(simulation, type = "decisions", cuts = c(0, 0.5),
        stratify = "distance", breaks = c(-0.25, 0.25))
```

The latter isolates the interval [-0.25, 0.25) around each cut, with both tails
retained. These are user-chosen bands, not recommended decision margins.
Membership uses truth, not estimates; missing estimates remain in their
planned band. Boundaries use the documented numerical tie rule and ties enter
the upper band. Empty bands and unknown truth remain explicit. Inspect
`ReplicatesWithEvaluated` alongside MCSE, especially for sparse tail bands.
As with other post-hoc cuts, this requires `keep_scores = TRUE`.

### Recovery targets and missingness

- `summary(simulation, type = "precision", targets = c(0.25, 0.5),
  metric = "person_error")` compares absolute error tolerances; `fair_error`
  and `contrast_width` use rating units and total contrast-interval width.
  Availability and conditional attainment have separate denominators.
- `cell_missing = 0.2` and `rater_dropout = 0.1` apply independent loss after
  rating generation. Both require an explicit seed. Planned denominators remain
  fixed; realized cell/person/rater counts are retained per replication.
- `allow_partial = TRUE` enables incomplete planned rubrics.
- `rater_anchors` fixes every rater to known true severity in RSM/PCM, including
  otherwise disconnected plans. This does not model calibration uncertainty.
Version 0.1.0 supports RSM and PCM; GMFRM simulation is not available.

These options extend simulation scope, not evidence for a universally optimal
assignment or minimum sample size. Compare candidates under explicit equal-cost
or increasing-cost designs, and retain failures in availability summaries.

### Retain reliability and fit diagnostics

For residual PCA, pass `residual_pca = "facet"` or `"both"` to
`simulate_rating_designs()`, then run `summary(sim, type = "residual_pca")`.
The denominator includes every planned replication. Compare `Computed` with
`FullPanel` and `ReadyFullPanel` when raters drop out. Inspect
`sim$diagnostics$residual_pca` for the actual levels, first eigenvalue and
reasons a fit or PCA needs review. The default skips PCA.

Set `keep_diagnostics = TRUE` in `simulate_rating_designs()` to retain
`simulation$diagnostics$reliability` and `simulation$diagnostics$measures`.
The first contains Model/Real reliability and separation, Real strata and
valid-level counts. The second contains person/rater/criterion estimates,
SEs, observation counts, Infit/Outfit MnSq and ZSTD. Thresholds can be applied
to these stored values later without refitting. Missing values remain missing;
`Status = "computed"` is not a model-fit or numerical-readiness endorsement.

In the planner, enable either report under **Additional results**, run the
simulation, and open **Fair Average & fit**. The Fair Average option weights
the distinct rater-by-context cells shared by all candidate rosters equally.
The result includes conditional interval availability and coverage on the
original rubric scale. Use an explicit weighted reference plan in R for a
different target. Download the summaries as CSV or the full result as RDS;
the latter includes the reference cells, person scores and retained level
statistics for the requested reports. Level diagnostics also retain observed
and expected averages and the engine's Fair(M) and Fair(Z) by level. These
use different reference conditions from the common-plan person scores.

```r
# When simulating, specify reference_plan = "equal_common", keep_diagnostics = TRUE
summary(simulation, type = "fair_average")
summary(simulation, type = "diagnostics", fit_basis = "plugin")
summary(simulation, type = "diagnostics", fit_basis = "posterior")
rates <- summary(simulation, type = "fit_screen", rater = "r1",
                 mnsq_range = list(c(.7, 1.3), c(.5, 1.5)))
subset(rates, Metric == "Either" & Direction == "outside")
```

For each assignment, compare `Flagged / Evaluable` for the selected rater
with the chance of a flag anywhere in the panel. `FlaggedPerPlanned` keeps
every planned replication in the denominator. A known crossing counts even
if another rater is missing. Ruling out a crossing requires complete
relevant statistics. The fitted basis and number of raters can change both rates.

Inspect `InferenceReady`, `FitStatus` and finite-value counts separately.
Rater separation reliability describes severity differences, not agreement.
EAP reliability uses a different variance decomposition from non-EAP scoring.
Fit thresholds are not automatically calibrated tests: use matched null and
contamination simulations to assess false flags and detection for the intended
scoring method and assignment. A modeled severity difference alone is not misfit.

### Compare precision, workload and availability

```r
# One target per plot; budget series must have distinct planned rating counts.
plot(simulation, metric = "person", x_axis = "rating_cells", target = 0.5)
plot(simulation, metric = "fair", x_axis = "rating_cells")

# Equal-workload assignments: retain design names on the horizontal axis.
plot(simulation, metric = "contrast_width", x_axis = "design")
plot(simulation, type = "availability", metric = "fair")

# Include eligible partial-score runs, for example with extreme scores in JML.
plot(simulation, metric = "person_available")
plot(simulation, metric = "fair_available")
```

The 0.5-logit line is an illustrative user choice, not a recommended standard.
Precision bars describe Monte Carlo uncertainty (approximately 95%), not
person confidence intervals. Nonnegative error/width bars stop at zero.
Read availability alongside conditional error. The available-person metrics
average each replication's RMSE over its eligible subset; changing membership
means they cannot establish full-population accuracy. The default person/fair
metrics continue to require complete score sets.
Only simulated candidate points are drawn. `p$data` preserves counts and
`attr(p, "mfrmplanr_notes")` gives interpretation notes. The default `plot()`
shows person precision; use `type = "overview"` to request a report table.
The overview shows counts and denominators in the cells. Its plot notes include
the simulation settings and paired comparisons. The overview reports person
RMSE when no Fair Average reference plan is stored. On Fair Average error and
difference plots, bars span one Monte Carlo SE on either side of the estimate.
Overview/error/difference reject `metric`, `x_axis`, `target` and `contrast`.
Additional `summary()` arguments require the appropriate `type = "decisions"`
or `type = "precision"`; accidentally omitted types are errors.
Ratio MCSE is unavailable when fewer than two replications have a positive
denominator for that particular rate, even if many other replications were planned.
Retained score status `not_observed` and rater status `unobserved_raters`
distinguish missing observations from nonfinite estimates.
Diagnostic thresholds and confidence-interval
coverage still require validation for the intended method and design.

## Planning a common criterion contrast

For a single assessment, pass a named list such as
`criterion_contrasts = list(A_minus_B = c(A = 1, B = -1))` to
`simulate_rating_designs()`. Positive values indicate that A is harder.
`summary(sim, type = "contrasts")` reports how often intervals are available
and cover the generating contrast, including the denominator of all planned
replicates. Use `summary(sim, type = "precision", metric = "contrast_half_width",
targets = 0.2)` for an interval of total width at most 0.4 logits. With a
subskill or halo generator, the target remains the specified structural
difficulty contrast under that scenario.

For independent studies using one common task and two paired criteria, each
row below specifies one study. The fourth study has three raters per response.

```r
studies <- data.frame(persons = c(24, 32, 48, 64), raters = c(4, 4, 6, 6),
                     raters_per_response = c(2, 2, 2, 3))
plan <- simulate_meta_design(studies, ipd_studies = 3, nsim = 20, seed = 4121)
plan$summary
plan$paired_summary
```

Compare `AD_subset` with `AD_all` to see how retrieving only some studies
affects the result. Compare `IPD_subset` with `AD_subset` to evaluate the two
analyses on the same studies. Both use the same priors. AD uses unpenalized
mfrmr JML with a model SE, and IPD uses the paired conditional likelihood
with known shared steps. The study mean, between-study SD, and shrunken
individual study contrasts have separate outputs. Study count, persons per
study, rater pool, scoring depth and IPD availability can be varied separately.
