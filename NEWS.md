# mfrmplanr 0.1.0

* Candidate assignments can be compared using reproducible rating simulations
  with planned and evaluated denominators kept separate.
* Optional retained scores support user-defined cuts, true-score bands and
  absolute-error targets without refitting. Numerical ties use an explicit
  tolerance; missing estimates remain unclassified.
* Prespecified rater severity contrasts report interval availability, width
  and conditional coverage using the full parameter covariance matrix.
* Simulations support independent cell loss, rater dropout, partial rubrics
  and known calibration of every rater. Calibration uncertainty and partial
  anchoring are not modeled.
* RSM and PCM simulations are supported. GMFRM simulation is not available.

* Optional diagnostic retention preserves separation, reliability, strata and
  level-specific Infit/Outfit/ZSTD with planned levels, valid counts and
  numerical-readiness states. No automatic diagnostic flag threshold is imposed.

* Simulation plots default to person precision. Separate precision and
  availability views support person scores, Fair Average, rater severity and
  severity contrast intervals, with optional workload axes and user targets.
  Precision bars show Monte Carlo uncertainty; no optimal plan is inferred.
  Available-person metrics include partial-score replications with explicit
  denominators. A report table is available as type = "overview".
* Ratio MCSE requires at least two replications with positive denominators.
  Summary and plot methods reject arguments that do not apply to the selected
  view. Unobserved planned levels are distinguished from nonfinite estimates.
* Balanced assignment construction joins disconnected components in one pass.
  Complete simulations reuse the design audit, and realized missing-data
  tables are constructed within each fitting batch. Exclusion statuses and
  plot labels distinguish `incomplete_rubric` when `rater_anchors` links an
  otherwise disconnected design, and report both causes when both apply.
