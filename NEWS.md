# mfrmplanr 0.2.0

* Plan a rater-by-criterion bias screen in R or the web planner. Compare target detection and familywise false alarms under the same assignment and download the comparison as CSV.

* The web planner downloads assignment rosters and the decision summary as CSV files. Roster filenames follow the exported design when the available plans change.
* The web planner renders both Bayesian Network Studio views in WebKit and saves the displayed R script directly in the browser.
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
