# mfrmplanr 0.3.1

* Requires mfrmr 0.4.7 or later and lpSolve. The engine is required at load time.
* Interactive plots keep their mappings for editing in R. Rendering omits
  already evaluated R formulas from the browser data, preventing JSON
  warnings in the planner and exported HTML widgets.
* Interactive Bayesian networks show node labels, generating weights and
  risk forecasts as text. Static plots retain their boxed labels.
* Interactive D-study frontiers retain target and allocation labels from
  the static plot. Diagnostic labels are preserved in the same way.
* MML plug-in and posterior fit statistics are saved separately. Older results
  are unchanged. Rerun affected MML diagnostics from the original ratings if
  both columns contained posterior values.
* Ordinary model-based contrasts now use the engine's individual decisions
  for MML and CML as well as JML. A supported within-panel difference can
  have an interval even when a between-panel difference is withheld.
* `compare_pair_designs()` audits fixed-pair speaking schedules and observed
  records. It separates rater workload from rating counts.
* Analytical selection accepts `screen_targets`. The planner applies the same
  design selection and Fair Average thresholds to execution and reporting.
  Direct preregistration now defaults to a standard normal MML population.
* Assignment constraints follow IDs. A constrained fallback searches for
  connected assignments when the initial margins fail. Grid exclusions,
  observed rubric coverage and the consequences of losing each rater are visible.
* Intervention plans distinguish requested and realized counts. Two-group
  Monte Carlo results include method-specific denominators and reasons for
  unavailable tests. Paired projections support analytical calculations only.

# mfrmplanr 0.3.0.9010

* New random-testlet simulations verify quadrature in both batch and
  individual fits. This can increase runtime. Representative refits use
  the saved setting. Earlier simulations retain their original unchecked
  setting and require a new run to obtain checked results.

* `audit_group_overlap()` compares the complete rating plans of two
  groups, counts distinct people and planned ratings for each rater,
  and reports how many people each pair of raters shares by group.
  It uses the roster and assignments alone.

# mfrmplanr 0.3.0.9009

* `evaluate_rating_choices()` measures how many errors a selection rule
  could have avoided in simulated trials. It reports losses on a common
  set of feasible plans, paired differences and Monte Carlo errors.
  Deliberately skipping extra ratings and withholding a decision are
  counted separately when a zero-gain option is supplied.

# mfrmplanr 0.3.0.9008

* Budget summaries with `person_anchors` split additional ratings between
  fixed benchmarks and free persons. They also show how many shared scripts
  are fixed and how many observed components have benchmarks.

# mfrmplanr 0.3.0.9007

* Use `summary(plans, type = "budget", reference = "initial")` to
  compare total and additional ratings and script readings. Check
  individual rater capacities, prohibited assignments, required criteria,
  shared scripts and connectivity together. A compatible pilot fit adds
  expected reductions by error direction and per 100 added ratings.

# mfrmplanr 0.3.0.9006

* Use `pair = c("A", "B")` in an additional-rating summary to compare
  error reductions at equal added rating counts. The difference is A
  minus B. With a compatible mfrmr build, `calibration_reps` and
  `calibration_seed` replay common pilot refits for each assignment.
  Results include per-plan and paired counts, standard errors, exploratory
  percentile limits and reasons for unavailable draws. Existing point
  summaries keep their data-frame format.

# mfrmplanr 0.3.0.9005

* For additional ratings, `summary()` accepts `severity_shift` with a
  compatible mfrmr build. Compare stricter or more lenient operational
  ratings under the same pilot scoring rules, with separate reductions
  in overclassification and underclassification.

* With a compatible mfrmr build, existing additional-rating comparisons
  accept `theta_weights = "fitted"` to use the pilot MML population and
  `shared_fraction` to vary dependence between the initial and additional
  totals. An explicit fraction is recorded in the result.

* Shared-examinee plots with no overlap and representative testlet plots
  now follow the same default as other figures. Titles, subtitles and
  captions are optional. Use `ggplot2::labs()` to supply your own text
  and `attr(p, "mfrmplanr_notes")` to inspect the notes. A message
  explains when no two raters share an examinee. Network legends now
  accept a heading via `p + ggplot2::labs(colour = "Node group")`.

* With a compatible mfrmr build, `summary(plans, type = "additional")`
  forecasts how many decisions would change, improve or worsen if
  specified ratings were added to an existing plan. It accounts for
  different assignments across examinees and excludes benchmark scripts.

* With a compatible mfrmr build, `plot_design_information()` accepts
  `by = "Rater"` or another planned facet to display information
  contributions or category probabilities by level.

* With a compatible mfrmr build, `simulate_rating_designs()` can now omit
  each shared person or each observed person in turn. Use
  `summary(sim, type = "influence", tolerance = .30)` to distinguish changed
  decisions, stable decisions, persistent holds and unresolved checks.

* The contrast summary, plot and ADEMP report accept asymmetric practical
  tolerances. They classify supplied intervals with the mfrmr decision rule
  and retain fixed, unavailable or invalid intervals in the hold count.

* `audit_change_design()` checks whether individual changes, group means
  and differences in change are identified before scoring. Row selections
  allow dropout scenarios while preserving the planned contrasts.

# mfrmplanr 0.3.0.9004

* Fixed-script simulations and contrast-specific JML checks also work with the
  mfrmr development branch based on release 0.4.0. The original 0.4.0 release
  continues to support ordinary planning with whole-fit readiness.

# mfrmplanr 0.3.0.9003

* Contrast summaries count intervals lying wholly above and below the
  generating truth. They compare bias, empirical error SD and root mean
  squared model SE on the same set of provided intervals, including
  simulations where the generating contrast varies by replication.

# mfrmplanr 0.3.0.9002

* Contrast coverage plots show provision, conditional coverage, and coverage
  over all planned runs with counts and pointwise Wilson Monte Carlo intervals.
  Static and interactive versions support English and Japanese labels.
  Unknown coverage outcomes in saved results propagate to coverage summaries.
* The three-zone contrast plot now labels the requested interval level when
  it differs from 95%.

# mfrmplanr 0.3.0.9001

* The English `?drift_solver_guide` documents solver choices and the
  denominators for daily drift flags. The previous help topic still resolves.
  Drift simulations support zero drifting raters and report the number of
  rosters contributing to each rate. Rosters with unavailable flags for a
  target do not contribute to its rate. Invalid anchor counts and counts of
  drifting raters are rejected.
* Shared-examinee plots retain the rater axes when no scripts are shared,
  including interactive plots.

# mfrmplanr 0.3.0.9000

* Named `person_anchors` in candidate rosters describe externally calibrated
  scripts. Assignment audits show component and panel exposure and identify
  individual benchmarks supporting a rater contrast. Ordinary JML planning
  generates and fits those abilities at their supplied values. Progress audits
  use the benchmarks observed so far, and top-up suggestions compare a shared
  script with an additional benchmark under the same rater capacity. Person
  recovery summaries exclude supplied abilities.

# mfrmplanr 0.3.0

* `simulate_drift_design()` accepts `maxit` and `eb_method` for each dynamic
  drift fit and records both in the settings and summary table. The defaults
  remain 60 outer EM iterations and `"em_laplace"`. The Japanese decision guide
  (`?drift_solver_guide_ja`) reports solver agreement, runtime and the limits
  of drift detection across 4,000 new simulated scoring rosters.

* Corrected panel-link power, single-task simulation, minimum sample sizes,
  criterion alignment and incomplete composites in D-studies. Analytical
  anchor screening, reporting-scale contrasts, representative refits and
  ADEMP interval descriptions now follow the fitted design. Daily anchors
  share the wave roster and extra ratings are reported separately in progress audits.

* Added fixed-budget cross-panel sharing (`topology = "panel_share"`) to
  `create_rating_design()` and `create_candidate_grid()`, reallocating `k`
  double- or multi-marked examinees across two rater panels without increasing
  total ratings (with upfront panel-size feasibility checks, component-merging
  cyclic connectivity, and realized overlap verification), alongside two-panel
  contrast and candidate-consistent cohort-shift support in
  `make_planning_parameters()`, per-person `ability_mean` vectors in
  `simulate_rating_designs()`, directed SCC and anchor-aware CML contrast
  identifiability checks, three-zone equivalence/review summaries
  (`summary(..., type = "contrasts", tolerance = ...)`), and `CML` plus
  fixed-panel two-panel severity contrast planning in `launch_planner()` and the
  browser app.

* Added `format_ademp_report()` to export standardized ADEMP simulation
  preregistration protocols (from `mfrmplanr_designs` prior to execution) and
  completed Monte Carlo study reports (from `mfrmplanr_simulation`), alongside
  `plot(sim, type = "contrasts")` for three-zone decision-rate and interval
  visualizations, two-panel boundary and bridge-examinee overlays in
  `plot.mfrmplanr_designs()`, active-setting sidebar badges plus one-click
  script/ADEMP Markdown copy and download in `launch_planner()`, and
  `inst/examples/published-sparse-bias-and-hybrid.R` reproducing published
  MFRM parameters from Yamashita & Mizumoto (2026) and Xiao, Patz, & Wilson
  (2026).

* Added analytical expected-information screening (`screen_candidate_designs()`
  and `simulate_rating_designs(..., screen_top_k = ...)`), margin-preserving
  2-edge swap sparse network optimization (`optimize_rating_design()`),
  `K >= 3` multi-panel linking (`create_multi_panel_design()`), and mid-window
  sequential connectivity auditing plus greedy bridge recommendations
  (`audit_scoring_progress()`, `suggest_bridge_assignments()`).

* Added estimation-side local-dependence remedies and reporting-scale decision
  criteria: within-performance halo ICC / Kish design-effect estimation
  (`estimate_halo_design_effect()`), `se_type = c("model", "sandwich",
  "cluster_adjusted")`, super-item criterion bundling
  (`halo_remedy = "bundle_sum"`), and 1-stage / 2-stage hierarchical
  random-testlet MML quadrature (`halo_remedy = "testlet_mml"`, `testlet_facets`,
  and `bn_generating_model(..., task_sd)` paired with `mfrmr` >= 0.4.1
  `fit_mfrm_testlet()` / `mfrm_testlet_batch_fit()`) in
  `simulate_rating_designs()` and `launch_planner()`, reporting-point
  contrast summaries (`summary(..., type = "contrasts", scale = "reporting")`),
  and Fair-Average coverage / cut-accuracy thresholds in
  `summary(..., type = "ranking")`. Recognizes per-replicate `fit$error` solver
  diagnostics returned by `mfrmr` (>= 0.4.1) `mfrm_batch_fit()`.

* Added prospective incomplete-design univariate and multivariate D-Study
  projections (`project_incomplete_dstudy()`), downstream two-group and
  pre-post intervention power planning (`plan_intervention_power()`, including
  one-stage MML latent-regression vs. two-stage score comparisons), and extended
  rater-effect / session-drift planners (`make_rater_slopes()`,
  `make_centrality_thresholds()`, `simulate_rater_effects()`, and
  `simulate_drift_design()` wrapping `mfrmr::fit_mfrm(..., model = "GPCM")` and
  `mfrmr::fit_mfrm_drift()`).

* Added newcomer onboarding guidance to `launch_planner()` (collapsible 3-step
  workflow banner with `mfrmplanr` vs. `mfrmr` scope note, four 1-click goal
  cards including a dedicated `"bias_screen"` preset, a plain-English glossary,
  and a live next-step action prompt) and expanded the top of `README.md` with a
  3-step R quick-start and a question-to-workflow/estimator decision table.

* Cohort-mixture simulations now distinguish marginal candidate examinee SD
  (`TruthPopulationSD`) from within-person generating SD (`TruthWithinPersonSD`),
  `summary(..., type = "specification")` records `population_sd` for fixed-SD MML
  modes, and `fit_design_replicate()` aligns named `ability_mean` vectors and
  preserves `local_bias` tables when `bias_target` is set.

* Improved multi-core throughput and reduced peak memory across simulation
  engines: `simulate_rating_designs(..., threads > 1)` now distributes full
  replication chunks (including MML quadrature refinement, result formatting,
  residual PCA diagnostics, Fair Average tables, and paired bias screens) across
  worker processes while preserving bit-identical output, omits dense logical
  observation masks and per-replicate design-table copies when no missingness is
  configured, replaces per-replicate `merge()` and row-wise `data.frame` writes
  with indexed matrix/column operations, and batches study calibrations in
  `simulate_meta_design()` while replacing 3D posterior arrays in
  `meta_posterior()` with 2D `study x tau` reductions.

* Optional residual PCA retains per-replication levels, the first eigenvalue and
  fit status. Summaries count computed, full-roster and ready full-roster PCAs
  over all planned replications.
* Rater-owned PCM recovery uses severity plus mean step on the fitted origin.
  Random-panel contrast truths follow the generated replication even when
  one estimation method is skipped. Contrast tables identify legacy JML
  intervals. Sequential replay checks for an unrestorable normal RNG.

* With mfrmr 0.4.1 or later, ordinary JML simulations evaluate each requested
  rater or criterion contrast on the observed ratings. A disconnected design
  can supply a within-panel interval. Replication rows retain the reason for
  withholding other comparisons and the number of people shared by the two sides.

* Reanalyse retained diagnostics across MnSq ranges. The planner and CSV show how often a named rater or any rater was flagged, with evaluable and planned replication counts.

* Paired rater-by-criterion bias screens construct shifted response matrices
  one fit batch at a time, using the same replicate-specific scores and missingness.

* Simulated ordinal ratings use column-wise category weights for common and
  cell-specific steps, reducing temporary allocations during score generation.

* Select one rater-by-criterion severity shift to compare target detection and
  familywise false flags across assignments. The planner uses an English table
  with complete-screen denominators and a CSV export.
* Planner figures use `theme_bw()` and English labels. Titles, subtitles and
  captions are omitted by default. Overview and network details are available
  in `attr(p, "mfrmplanr_notes")` and the network studio offers expandable notes.
* The planner reports common-reference Fair Average error and interval coverage, facet separation, and plug-in or MML posterior-integrated Infit/Outfit with evaluated and planned denominators.

* Compare generating ability means and SDs with fitted MML normal populations using a fixed or estimated mean and SD. The planner shows elapsed time and processed calibration counts during fitting, and replication counts during meta-analysis.

* The planner preserves the selected PCM step facet when unrelated settings change and requires an estimator before generating an R script.
* Assignment CSV downloads use the design and revision selected at the click. Summary CSV, trade-off PNG and meta-analysis RDS files can be saved from the browser.
* The web planner renders both Bayesian Network Studio views in WebKit and saves the displayed R script directly in the browser.
* Plan criterion contrasts with signed weights, model-covariance Wald intervals, coverage, and full- or half-width targets.
* `simulate_meta_design()` compares all-study and subset JML aggregate estimates with a paired, known-step one-stage conditional analysis of the same IPD subset.

# mfrmplanr 0.2.0

* Design recommendations now use exact 95% usability intervals and all-person recovery. Changing a decision target updates the saved results and plots. Exported scripts select only confirmed passing plans.
* Operational risk uses each candidate's rater loads, shares random draws across estimators, and counts observed panel events once. Posterior precision and readiness are estimator-specific. The interactive planner checks assignment size before allocation.

* Design ranking now checks full-panel rater availability, all-person availability,
  and supplied workload limits. Fully anchored rater targets are marked inapplicable.
  Diagnostic plots replay attempted replications, including historical missingness rules.
* Independent cell missingness combines with queue-related fatigue. Risk queries
  use the actual workload of an assignment. Empirical updates retain prior batches,
  count shared panel draws once, and distinguish identifiable historical rater losses.

* Upgraded estimation and diagnostic integration to `mfrmr (>= 0.4.0)`:
  * Added MML population modes `"fixed_standard_normal"` (`population_sd = 1`),
    `"estimate"` (joint mean and SD estimation), and `"estimate_mean"` (estimated
    mean with fixed unit SD).
  * Enabled partial rater anchoring (`rater_anchors` naming a subset of raters)
    to link disconnected rater panels and evaluate free-rater recovery on the
    anchored origin.
  * Added algebraic connectivity (`FiedlerValue`) and optional inter-panel
    effective resistance (`rater_panels`) to `compare_rating_designs()`.
  * Added conditional Fair Average interval coverage (`MeanFairCoverage`) via
    `mfrmr::fair_average_table(..., fair_se = TRUE)`.
* Generalized core assignment planning and simulation from 3 facets to arbitrary
  `K >= 2` facets (`criteria = NULL` for holistic 2-facet designs; `extra_facets`
  and `facet_effects` for 4+ facets such as `Task` and `Occasion`; custom PCM
  `step_facet`).
* Added `create_candidate_grid()` supporting sample-size sweeps (`allow_varying_people = TRUE`)
  and `"spiral"`, `"balanced"`, `"anchor"` (shared anchor examinees), and
  `"crossed"` topologies, plus multi-estimator side-by-side simulation
  (`method = c("MML", "JML", ...)`), `PersonR2`, `ScaleRatio`, and
  `summary(..., type = "ranking")`.
* Added `mfrmr` visualization wrappers (`plot_design_information()`,
  `fit_design_replicate()`, `plot_representative_fit()`) delegating theoretical
  information/CCC curves, Wright maps, pathway plots, sensitivity analyses, and
  D-Study frontiers directly to `mfrmr`, with shared Okabe-Ito/Viridis/Monochrome
  palettes and `interactive = TRUE` Plotly support across all `plot()` methods.
* Added base-R Bayesian network (DAG) planning modules:
  * `bn_generating_model()` and `implied_bn_correlation()` for subskill DAG
    dependencies, examinee-rater halo impressions, and workload-induced drift/noise.
  * `bn_operational_risk()`, `predict_design_risk()`, `query_bn_risk()`, and
    `fit_bn_from_simulation()` for exact discrete CPT inference over workload,
    dropout, connectivity loss, step support, and calibration readiness cascades.
* Bundled the unified interactive Shiny planner in `inst/shiny/planner` with
  `launch_planner()`, generating standalone `library(mfrmplanr)` R scripts.

# mfrmplanr 0.1.0

* Candidate assignments can be compared using reproducible rating simulations
  with planned and evaluated denominators kept separate.
* Optional retained scores support user-defined cuts, true-score bands and
  absolute-error targets without refitting. Numerical ties use an explicit
  tolerance; missing estimates remain unclassified.
* Prespecified rater severity contrasts report interval availability, width
  and conditional coverage using the full parameter covariance matrix.
* Simulations support independent cell loss, rater dropout, partial rubrics
  and known calibration of every rater.
* RSM and PCM simulations are supported. GMFRM simulation is not available.
* Optional diagnostic retention preserves separation, reliability, strata and
  level-specific Infit/Outfit/ZSTD with planned levels, valid counts and
  numerical-readiness states.
* Simulation plots default to person precision, with separate precision and
  availability views for person scores, Fair Average, rater severity and
  severity contrast intervals.
