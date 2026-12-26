\name{simulate_rating_designs}
\alias{simulate_rating_designs}
\title{Simulate and Refit Ordinal Ratings Under Candidate Assignments}
\description{
Compares examinee scoring error and the proportion of usable calibrations
under a rating scale or partial credit model and an explicit rater panel.
}
\usage{
simulate_rating_designs(comparison, thresholds, rater_severity,
                        criterion_difficulty = NULL, nsim = 100L, ability_sd = 1,
                        rating_min = 0L, batch_size = 10L, threads = 1L,
                        model = c("RSM", "PCM"),
                        method = c("MML", "JML", "CML", "JML_jeffreys"),
                        person_score = c("auto", "EAP", "WLE"),
                        mml_population = c("fixed_standard_normal", "estimate",
                                           "estimate_mean", "fixed_normal",
                                           "estimate_sd"),
                        ability_mean = 0, reference_plan = NULL,
                        seed = NULL, replicate_ids = seq_len(nsim),
                        rater_contrasts = NULL, interval_level = 0.95,
                        keep_scores = FALSE, cell_missing = 0, rater_dropout = 0,
                        allow_partial = FALSE, rater_anchors = NULL,
                        keep_diagnostics = FALSE,
                        facet_effects = NULL, step_facet = NULL,
                        bn_model = NULL, bn_risk = NULL,
                        rater_panel = c("fixed", "random"), criterion_contrasts = NULL,
                        mml_fixed_sd = NULL, progress = NULL, bias_target = NULL,
                        residual_pca = c("none", "facet", "overall", "both"),
                        se_type = c("model", "sandwich", "cluster_adjusted"),
                        halo_remedy = c("none", "bundle_sum", "testlet_mml"),
                        testlet_facets = NULL,
                        screen_top_k = NULL,
                        leave_one_out = c("none", "shared", "person"),
                        screen_targets = NULL)
}
\arguments{
  \item{bias_target}{Optional list with character IDs \code{rater} and \code{criterion}
  and a nonzero signed \code{shift} in logits (positive increases severity).
  The pair must occur in a candidate roster. Requests a matched additive null
  and a single-cell shifted experiment. Both arms share persons, rater severities,
  response uniforms, assignment and realized missingness. These two arms omit
  BN subskill, halo and drift effects so the null has no planted interaction.
  Main simulation outcomes retain the selected generating model.}
  \item{rater_panel}{Whether \code{rater_severity} defines one fixed panel across
  replications (\code{"fixed"}, default) or a population from which a fresh
  normal rater panel is drawn on every replication (\code{"random"}, requiring
  an explicit \code{seed}; \code{rater_severity} may also be a positive scalar SD).}
  \item{facet_effects}{Optional named list of named numeric vectors specifying
  fixed effects for context facets in two- or multi-facet designs.}
  \item{step_facet}{Optional facet name whose levels own separate step vectors
  under \code{model = "PCM"}.}
  \item{bn_model}{Optional \code{\link{bn_generating_model}} object introducing
  subskill DAG dependencies, rater halo effects, or workload drift.}
  \item{bn_risk}{Optional \code{\link{bn_operational_risk}} object generating
  workload-dependent rater dropout and fatigue cell missingness. For a
  surviving rater with a queue-specific fatigue loss probability q, a cell is
  retained with probability (1 - cell_missing)(1 - q). A cell_missing value
  of one removes every cell. Whole-rater dropout uses the larger of the
  specified baseline and the workload-specific dropout rate.}
  \item{cell_missing, rater_dropout}{Probabilities in [0,1] for independent cell
  loss and whole-rater dropout per replication. Require explicit seed. Missingness
  uses separate substreams and preserves the original generated ratings.}
  \item{allow_partial}{Allow incomplete planned rubrics when TRUE. Default FALSE.
  Realized missingness can produce partial rubrics regardless of this option.}
  \item{rater_anchors}{Optional known locations of one or more planned raters.
  For rater-owned PCM steps the locations are generating severities plus
  their mean steps, up to one common anchor origin. Other models require the
  specified generating severities. At least one nonzero-weight rater in each
  requested rater contrast must be free.}

  \item{keep_diagnostics}{Retain facet-level reliability and level-specific fit
  diagnostics in the diagnostics component. Default FALSE. Tables preserve
  planned levels and unavailable values; no fitted models are retained.}
  \item{residual_pca}{Optional residual PCA for each fitted replication.
  Choose \code{"facet"} for individual non-person facets, \code{"overall"}
  for joint facet levels, or \code{"both"}. The default \code{"none"} skips
  PCA. Requesting PCA also retains diagnostics. See
  \code{\link{summary.mfrmplanr_simulation}} for counts and denominators.}
  \item{se_type}{Covariance basis for facet/contrast and Fair Average intervals:
  \code{"model"} (default naive model covariance), \code{"sandwich"} (finite-cluster
  CR1 person-clustered sandwich covariance; requires \code{method = "MML"}), or
  \code{"cluster_adjusted"} (inflates intervals using the empirical within-performance
  halo Kish design effect across all estimators).}
  \item{halo_remedy}{Estimation-side structural remedy for within-performance halo
  and nested local dependence: \code{"none"} (default), \code{"bundle_sum"}
  (collapses \code{Criterion} within each performance into a polytomous sum score
  before calibration and rescales Fair Average back onto the per-criterion rubric
  scale), or \code{"testlet_mml"} (fits a 1-stage or 2-stage hierarchical
  random-testlet MML model via \code{mfrmr::mfrm_testlet_batch_fit()} in
  \pkg{mfrmr} >= 0.4.7 to recover unattenuated facet contrasts, examinee EAP
  intervals, and nested testlet variances).}
  \item{testlet_facets}{Optional character vector of length 1 (for example
  \code{"Rater"} or \code{"Task"}) or length 2 (for example
  \code{c("Task", "Rater")} for two-stage \code{Person -> Task -> Task:Rater}
  dependence) used when \code{halo_remedy = "testlet_mml"}. Defaults to
  \code{c(task_facet, "Rater")} when \code{bn_model} specifies a positive
  \code{task_sd}, and \code{"Rater"} otherwise.}
  \item{leave_one_out}{By default no extra fits. With supplied rater or
  criterion contrasts, use \code{"shared"} to remove each person observed
  on both sides of the contrast in turn. Use \code{"person"} for all
  observed persons. All ratings of that person are removed together.
  Requires a version of \pkg{mfrmr} supporting this option, ordinary JML,
  CML or MML, model SEs and \code{halo_remedy = "none"}.}
  \item{screen_targets}{Named list passed to \code{screen_candidate_designs()}
  when \code{screen_top_k} is set. Allowed entries are \code{min_usable_rate},
  \code{min_person_r2}, \code{max_person_rmse}, \code{max_rater_rmse} and
  \code{contrast_tolerance}. Inspect \code{analytical_screen$candidates},
  \code{selected_designs} and \code{settings} for the original roster and selection.}
  \item{screen_top_k}{Optional positive integer running
  \code{\link{screen_candidate_designs}} across all candidates first and executing
  Monte Carlo calibrations only on the top \code{screen_top_k} ranked designs
  (storing the full analytical table in \code{$analytical_screen}).}
  \item{keep_scores}{Retain person-level truth, estimates and evaluation states
  for post-hoc cut-score comparisons. Default FALSE avoids storage proportional
  to persons times replications times designs. Person estimates are shifted
  back to the generating ability origin for common-cut comparisons. Fair scores
  are retained only when a common reference plan is requested.}

  \item{criterion_contrasts}{Optional named contrasts of Criterion locations. Supply signed zero-sum weights named by level, and unique contrast names across facets. PCM truth includes the mean generating step for each step owner.}
  \item{rater_contrasts}{Optional named list of named numeric weight vectors,
  for example \code{list(a_minus_b = c(a = 1, b = -1))}. Weights must sum to
  zero (relative tolerance 1e-10), not all be zero, and refer to raters in
  every candidate. Enables model-covariance normal Wald interval evaluation.}
  \item{interval_level}{Confidence level strictly between zero and one.}

  \item{seed}{Optional nonnegative integer seed for independent L'Ecuyer-CMRG
  replication streams. This mode restores the caller's RNG state. The default
  NULL retains the sequential random stream controlled by \code{set.seed()}.}
  \item{replicate_ids}{Distinct positive integer replication numbers, length
  \code{nsim}. Nondefault numbers require an explicit \code{seed}. Use these
  to rerun or split specified replications without fitting earlier ones.
  Stream advancement takes time proportional to the largest requested ID.}

  \item{reference_plan}{Optional common data frame of unique non-person facet combinations and positive finite \code{Weight} values (default
  equal weights). Every level must occur in every candidate. Weights are
  normalized and stored in \code{settings}. Alternatively use \code{"equal_common"}
  to weight each distinct non-person combination observed in every candidate equally.
  The intersection must contain at least one combination. Enables Fair Average recovery.}
  \item{mml_population}{Fitted normal ability distribution for MML. The R API
  defaults to \code{"fixed_standard_normal"} (mean 0, SD 1). With
  \code{"estimate"}, estimate both mean and SD. With \code{"estimate_mean"},
  estimate the mean and fix the SD. With \code{"estimate_sd"}, fix the mean
  at zero and estimate the SD. With \code{"fixed_normal"}, fix the mean at
  zero and the SD at the specified value. These restrictions refer to the
  fitted scale. Explicit population settings require MML among the methods.}
  \item{mml_fixed_sd}{Optional positive finite SD in logits for
  \code{"estimate_mean"} or \code{"fixed_normal"}. The default in these modes
  is 1. Independent of the generating \code{ability_sd}.}
  \item{progress}{Optional function of \code{completed}, \code{total} and
  \code{detail}, called at candidate/estimator and batch boundaries.
  Counts processed planned calibrations including design exclusions.}
  \item{ability_mean}{Finite scalar mean of the generating normal ability
  distribution, or a named finite numeric vector with one generating mean per
  planned \code{Person} (for nonequivalent batch or cohort intakes), before
  facet/step location adjustment. Does not set the fitted MML mean.}
  \item{model}{Generating and fitted model: RSM or criterion-specific PCM.}
  \item{method}{Calibration method passed to \code{mfrmr::mfrm_batch_fit()}.}
  \item{person_score}{For MML, auto selects EAP; WLE may be selected explicitly.
  CML uses WLE (auto or WLE). JML and Jeffreys-penalized JML require auto and
  retain their corresponding joint estimates. Unsupported combinations are errors.}
  \item{batch_size}{Maximum number of replications per fitting call.
  Complete designs reuse the planned table and connectivity audit. A paired bias
  screen builds its shifted response table for the current batch. Fits from
  the primary, null and shifted analyses can coexist for that batch. The
  generated score and observation matrices can still span all replications. Changing
  this value preserves the generated draws for a fixed seed.}
  \item{threads}{Positive number of C++ workers passed to
  \code{mfrmr::mfrm_batch_fit()}. Default one. The engine applies its CRAN
  core limit. This parallelizes replications, not one large calibration.}

  \item{comparison}{Result of \code{compare_rating_designs()}.}
  \item{thresholds}{Finite common adjacent-category thresholds in logit units,
  in step order. A vector of length three defines four categories. Thresholds
  may be disordered. For PCM, a named list with one vector per criterion,
  all of the same length. Step means need not be zero; they contribute to
  criterion location and to the truth location adjustment described below.}
  \item{rater_severity}{Named numeric vector with one fixed severity per
  planned rater across all designs. Higher values imply lower ratings.}
  \item{criterion_difficulty}{Named numeric vector with one fixed difficulty
  per planned criterion. Higher values imply lower ratings.}
  \item{nsim}{Number of planned replications per candidate.}
  \item{ability_sd}{Population standard deviation of simulated examinee
  abilities in logits. This controls generation, not the fitted population SD.}
  \item{rating_min}{Lowest integer score. The other category labels are
  consecutive integers.}
}
\details{
When a comparison supplies \code{person_anchors}, the default estimator is
ordinary JML. Both RSM and PCM generate scores at the supplied logits and fit the
observed scripts at those same values, including in representative refits.
Person recovery, cut-score decisions and precision denominators count only
free persons. \code{keep_scores = TRUE} labels known inputs with
\code{FixedAbility}. Contrast summaries retain every planned replicate,
including unidentified contrasts and contrasts without finite maximum
likelihood estimates. If only one of two disjoint panels receives benchmarks,
their mean severity difference can remain unidentified. Even if both panels
receive a benchmark, all-maximum or all-minimum ratings on the sole benchmark
supporting one panel can prevent a finite contrast estimate. When no interval
is returned, its width and conditional coverage are undefined. Count that
replication in the denominator for provision and for provision with coverage.
Interval coverage conditions on the supplied calibration.
When both person and rater values are supplied, their origins must agree
after centering the other facets and steps. If losing levels breaks this
condition, the replicate records \code{incompatible_observed_anchor_origins}.
Analytical screening and its \code{screen_top_k} shortcut assume free
abilities. Use the assignment audit and direct simulation with fixed scripts.

  The default fixed MML distribution is deliberately retained for reproducibility.
  It need not match the generating distribution: the generating mean on the
  fitted scale is \code{ability_mean - TruthLocationShift}. Nonzero facet or
  step means can change this even when \code{ability_mean = 0}.
  \code{PopulationMode}, \code{TruthPopulationMean}, \code{TruthPopulationSD}
  (marginal SD across candidate examinees, including between-cohort mean dispersion),
  \code{TruthWithinPersonSD} (within-person \code{ability_sd}),
  and \code{FixedPopulationMatchesTruth} describe this distinction in both
  summaries and replication tables. The match flag uses tolerance 1e-10 and
  is \code{NA} for estimated or inapplicable population models, not a test of fit.
  \code{PopulationMean} and \code{PopulationSD} in replication tables record
  the fitted values, including returned values from non-ready fits; interpret
  them alongside convergence and readiness. They are \code{NA} for non-MML,
  unattempted or failed fits. Estimating a population can itself be unstable
  near zero variance or with little information; it does not guarantee readiness.

  New testlet MML runs request quadrature verification. The replicate
  columns \code{QuadratureVerified} and \code{QuadratureStable} record the
  engine checks. Representative refits use the saved setting and preserve
  the unchecked setting of earlier runs. Re-run the simulation to obtain
  checked results. This may increase runtime.
  MML uses the engine's default quadrature. This function does not independently
  verify stability across quadrature settings; engine readiness alone does not
  establish integration accuracy or nominal interval coverage. Restricting models
  to RSM and PCM does not remove this numerical limitation.

  Per-replication results retain convergence, the engine-reported iteration
  count, inference readiness and exclusion reasons. Standard batch fits use
  the requested replication IDs and record errors independently. For a failed
  fit, \code{FailedStage} reports input, estimation or a general fit error.
  Failed and unattempted
  replications remain visible. Recovery is evaluated separately for persons
  and raters after the common readiness and category-support checks.

  The adjacent-category logit for step \eqn{k} is examinee ability minus
  rater severity, criterion difficulty, and threshold \eqn{k} (specific to the criterion for PCM). Rater and
  criterion effects are held fixed. Each replication draws new normally
  distributed examinee abilities. Ratings are conditionally independent, and
  shared rating cells use common random draws. Workload-dependent drift, dropout and fatigue use the assignments and queue positions of each candidate, so shared cells can have different scores or retention under these options. Set the R
  random seed before calling this function for a reproducible comparison.

  By default connected designs with complete rubrics are attempted.
  Use allow_partial for incomplete planned rubrics. Known rater anchors can
  link disconnected designs. Ordinary JML, MML and CML with model-based
  standard errors and the original rating scale attempt unlinked designs
  when a rater or criterion contrast is requested,
  to evaluate comparisons within connected components. Budget checks
  are available from \code{comparison} and do not stop a simulation. Fits
  use \code{mfrmr::mfrm_batch_fit()} from mfrmr 0.4.7 or later, with
  the requested calibration and scoring methods. Generating values are not passed to the estimator except for explicitly
  supplied known rater anchors.

  A replication is usable when the engine reports inference readiness, each
  declared category occurs for each step owner (globally for RSM, separately
  for each observed step owner for PCM), and every examinee has a finite score estimate.
  \code{MissingCategories} counts globally absent categories;
  \code{MissingStepCategories} sums absent owner-category combinations.
  This full-support policy is stricter than engine inference readiness.
  Fitting errors remain attempted and unusable, with status \code{fit_error}.
  A failed batch is retried one replication at a time to isolate failures.

  Examinee RMSE compares the selected scores with generated abilities minus
  \code{TruthLocationShift}: for an unanchored panel, the unweighted mean severity of the candidate
  panel, plus mean criterion difficulty, plus the mean of owner step means.
  This expresses truth on the engine's zero-sum facet and step scale; estimates
  are not aligned to truth using a fitted shift or rescaling. \code{ScoreMethod}
  records the effective scoring method. EAP shrinkage and joint or WLE scoring
  have different error properties: RMSE alone does not rank calibration methods. Rater RMSE uses errors in severity relative to the panel's mean,
  so its comparison set varies with the panel. Rater RMSE is unavailable for
  a single-rater panel. Rater recovery requires all panel estimates to be
  finite, but does not require every person score to be finite. It never
  silently drops raters and redefines the panel. Accuracy measures are
  conditional on their respective evaluation criteria. Results describe the supplied scenario with a single latent
  ability and full category support. They do not establish a universal
  minimum sample size.
}
\section{Reproducibility and saved conditions}{
With an explicit \code{seed}, replication IDs select independent
L'Ecuyer-CMRG streams. Ability uses the first substream; each rater/criterion
combination uses a distinct subsequent substream, with persons in radix order.
This preserves existing draws when adding rating cells or candidates, increasing
\code{nsim}, changing batch/workers, or selecting replications in separate
calls, provided the Person, Rater and Criterion ID sets and generating
parameters are unchanged. Adding or removing IDs changes the stream mapping;
this is not a guarantee for changing panel membership or sample sizes.

\code{randomization} records the seed, generator version, ID sets, requested
replication IDs and their stream states. Together with \code{settings}, this
allows checking whether separate runs share generation conditions. Equal
replication numbers or seeds alone are insufficient. No automatic pooling or
cross-run paired comparison is performed. Different generating parameters
may share underlying random numbers but do not represent the same generated
data. The caller's RNG kind and state are restored, including on generation
errors. Both explicit and sequential simulation reject Box-Muller because its cached
normal variate is not stored in \code{.Random.seed}; select Inversion before
calling. Only requested rating cells are retained, although uniforms for the
full person roster are drawn within each used rater/criterion block.

The following sequential-mode restrictions apply when \code{seed = NULL}.

Results include a \code{conditions} table keyed by \code{Design}, containing
planned counts, minimum and maximum raters per essay, generating and fitted
models, scoring and population methods, and fixed-panel/missingness
assumptions. With stochastic loss, the conditions table leaves
\code{ObservedRatingCells} as NA; actual observed counts are recorded for
each replication in \code{replicates}. \code{DroppedRaters} records simulated whole-rater dropout separately from individual rating loss. Assignment source
is recorded as supplied design: a construction algorithm is not inferred
from a candidate's name. The actual assignments remain in \code{comparison}.

With identical initial RNG state, settings and union of rating cells, candidate
order, input-row order, batch size and worker count preserve generated draws.
Numerical estimates may differ at floating-point precision across environments.
IDs are ordered using radix ordering. The first candidate remains the reference
for paired differences; reordering candidates therefore changes that reference.
Adding a candidate that adds new cells, changing \code{nsim}, or splitting
replications across separate calls is not currently guaranteed to preserve
existing draws. Replicate numbers are local to the returned object: never join
separate runs as paired observations solely by their replicate numbers.

\code{provenance} records R and package versions, platform, RNG kind, initial
RNG state and state after generation, and draw-order version. The initial state
can be restored with \code{assign(".Random.seed", x$provenance$rng_initial,
envir = .GlobalEnv)} before replaying the same settings in a compatible R
environment. States are \code{NULL} when no design was attempted. Sequential simulation advances the user's random stream; explicit-seed
simulation restores it. Explicit-seed states are in \code{randomization};
its RNG kind describes generation, while \code{provenance$rng_kind} records
the caller environment. \code{schema_version = 1L} identifies this
metadata layout; older results without this field remain legacy results, not
reconstructed records of RNG provenance. All settings and metadata survive
\code{saveRDS()} and \code{readRDS()}. The canonical draw order changes the
realizations obtained from seeds used with earlier development versions.
}
\section{Purpose-specific denominators}{
  \code{Usable} and \code{PersonRMSE} retain the all-person requirement.
  \code{PartialPersonRMSE} uses only finite person scores after the common
  engine-readiness and full-step-support checks. Its target subset can differ
  between replications or designs; it must not be interpreted as full-population
  accuracy. When every score is available, the two RMSEs agree.
  \code{PersonsFinite} and \code{RatersFinite} describe returned finite
  estimates even when inference is blocked. They are \code{NA} for failed or
  unattempted fits. \code{PersonsEvaluated} and \code{RatersEvaluated} count
  estimates actually contributing to recovery, and are zero when blocked.
  \code{RaterUsable} identifies replications contributing to rater RMSE.

  \code{PersonStatus} distinguishes \code{all_scores}, \code{partial_scores},
  and \code{no_finite_scores}; \code{RaterStatus} distinguishes
  \code{all_raters}, \code{single_rater}, \code{unobserved_raters}, and
  \code{nonfinite_rater_estimates}. Shared blocking states are
  \code{not_attempted}, \code{fit_error}, \code{inference_not_ready}, and
  \code{missing_step_categories}. Engine reasons remain in \code{Reason}.

  Summary \code{PersonReplicates}, \code{PartialPersonReplicates}, and
  \code{RaterReplicates} are the respective finite-RMSE denominators.
  \code{MeanPartialPersonRMSE} is the mean of replication-level partial RMSEs,
  not a pooled person-level RMSE; \code{PartialPersonMCSE} uses those
  replications. \code{PersonEvaluationRate} is evaluated person scores divided
  by all planned person scores across all replications, including unattempted
  designs. \code{PlannedPersonScores}, \code{AttemptedPersonScores}, and
  \code{EvaluatedPersonScores} expose these counts. This is availability for
  recovery evaluation, not attainment of a precision target. Scores within a
  replication are dependent; no binomial interval across person scores is
  reported. \code{PlannedRaterEstimates} and \code{EvaluatedRaterEstimates}
  give corresponding rater counts. \code{RaterUsableRate} uses attempted
  replications as its denominator and is \code{NA} when none were attempted.
}
\section{Realized designs}{
Planned rosters and assignments remain in comparison. Replication rows report
ObservedRatingCells, ObservedPersons, ObservedRaters and ObservedComponents.
Independent cell loss and rater dropout are applied after rating generation,
without replacing lost ratings or enlarging the budget. Empty realized designs
are unattempted. The same contrast-specific rule applies when missingness
disconnects a planned design. Every replication remains in the planned denominator.
Missing person/rater estimates are matched back to the planned roster.
Retained scores use Status (and FairStatus) = "not_observed" for people
with no remaining ratings, separately from "nonfinite_score" for observed
people with nonfinite estimates after the evaluation gates pass.
RaterStatus = "unobserved_raters" identifies an incomplete observed panel
when the evaluation gates pass; it does not diagnose numerical divergence.
Reason distinguishes "unobserved_persons" from "nonfinite_person_scores".
Location shifts use observed rater and criterion levels in each replication;
summary TruthPopulationMean/FixedPopulationMatchesTruth are NA if they vary.
This models independent missingness, not score-dependent missingness.

With active rater anchors, free raters are compared on the anchored origin.
For rater-owned PCM steps, rater recovery and its scale ratio use generating
severity plus the mean step of each rater. The anchor offset is the difference
between that location and the supplied anchor. It also shifts the person origin.
A fully anchored panel has no free rater RMSE. Anchor uncertainty,
group anchoring and estimated calibration reuse are not modeled here.

GMFRM simulation is not available.
}
\section{Rater and criterion contrast intervals}{
Optional signed contrasts estimate a weighted sum of rater severity or criterion
difficulty parameters in logits. Criterion contrasts use the Criterion covariance
matrix. A positive A-minus-B difficulty contrast means A is harder. For
criterion-specific PCM ladders, the centered location includes the mean
generating step for that criterion. Under subskill or halo scenarios, comparisons
are against the generating structural contrast. Zero-sum weights remove the arbitrary panel location origin.
The true contrast uses generating severities; positive a-minus-b indicates
that rater a is more severe. Ordinary JML, MML and CML with model-based
standard errors and no halo remedy use \code{mfrm_contrasts()} at the
requested confidence level. The other covariance paths use \code{vcov()}.
Variance is
\eqn{c^T V c}, including off-diagonal covariance, and limits use a normal
quantile. These are marginal, unadjusted intervals, not simultaneous intervals
or sandwich intervals. The approximation depends on calibration method and
information; nominal confidence does not guarantee finite-sample coverage.

For deletion analysis, each replication with a usable baseline interval
uses the same simulated ratings to refit after each selected omission.
The optional \code{influence} table records per-omission estimates, changes
relative to baseline, usability, status and loss of direct overlap. A
simulation with no eligible omissions has no deletion rows. The planner
checks that the baseline estimate and SE match the engine, applies the
same step support policy, and checks two-way links for CML rater contrasts.
Inspect \code{summary(x, type = "influence", tolerance = .30)} to include
failed replications in the denominator. Cost increases with the number
of persons omitted, contrasts on separate facets and replications.

\code{contrast_intervals} retains every design/replication/contrast, truth,
estimate, SE, limits, level, attempted/provided status, coverage and reason.
The planner checks step support before using contrast-specific readiness.
\code{unidentified_contrast} indicates an undetermined contrast on the fitted
scale. \code{no_finite_contrast_mle} indicates a likelihood boundary.
\code{contrast_invariant_covariance_unverified} withholds an interval when
another parameter diverges and the covariance for this contrast is unverified.
\code{unobserved_contrast_level} records the loss of a required level.
\code{SharedPersons} counts observed people common to the positive and
negative sides. \code{JMLInformativeSharedPersons} counts the non-extreme
people among them. These counts are NA when the audit is unavailable.
For MML, inspect \code{WithinPersonSupport}, \code{ComparedPersons} and
\code{LinkBasis}. An interval relying solely on population assumptions is
withheld. The contrast summary counts these rows in \code{PopulationLinked}.
A within-panel interval does not establish a common scale for all scores.
Failed or unattempted fits and missing or
invalid covariance do not yield replacement intervals; Covered remains NA.
Nonpositive contrast variance is rejected, not converted to a zero-width CI.

\code{summary(x, type = "contrasts")} reports planned, attempted, provided and
covered counts. ProvisionRate divides provided by all planned replications;
ConditionalCoverage divides covered by provided; ProvidedAndCoveredRate divides
covered by all planned replications. Without provided intervals conditional
coverage and mean width are NA, while the all-planned rates are zero. MCSEs
for these proportions use their respective Bernoulli denominators. Plug-in
MCSE is zero at observed proportions zero or one, which does not establish
certainty. WidthMCSE uses contributing replications and is NA for fewer than two.

Pass \code{tolerance} to the contrast summary as a nonnegative half-width
or a pair of lower and upper limits containing zero, in the requested scale.
An eligible interval inside the closed band is equivalent; intervals strictly
above or below prompt review. Intervals crossing a boundary, unavailable
intervals and fixed contrasts count as hold in the all-planned denominator.
The level is the one used when the intervals were computed. This summary
also works on saved simulations when the fitting package is unavailable.
}
\section{Fair Average recovery}{
With a reference plan, the true expected original-scale score is the weighted
mean of category expectations under the generating parameters and original
ability values. The same plan is used for every person and candidate. Estimated
scores come from \code{mfrmr::fair_average_table()}, conditional on each primary
person estimate. EAP yields a plug-in score, not the posterior mean of a
transformed score. This evaluates expected ratings, not future observed ratings.

\code{FairRMSE} and \code{FairBias} require all planned persons to have finite
Fair Average estimates after the common readiness and step-support checks.
\code{PartialFairRMSE} evaluates only finite scores; \code{FairEvaluated}
records their count. \code{FairStatus} distinguishes \code{all_scores},
\code{partial_scores}, \code{no_finite_scores}, \code{not_attempted},
\code{fit_error}, \code{inference_not_ready}, \code{missing_step_categories},
and \code{fair_error}; \code{FairReason} retains scoring error messages.
Fair scoring errors do not erase latent-scale results.

The summary reports \code{FairReplicates}, \code{MeanFairRMSE},
\code{FairMCSE}, and \code{MeanFairBias} for full-score replications, plus
\code{PartialFairReplicates}, \code{MeanPartialFairRMSE}, and
\code{PartialFairMCSE} for replications with any evaluated scores. These
are means of replication statistics, not pooled person-level errors.
\code{FairEvaluatedScores} counts evaluated person scores;
\code{FairEvaluationRate} divides by all planned person scores.
\code{FairCompleteRate} divides full-score replications by all planned
replications, including unattempted designs. Availability is not precision
attainment. \code{paired_fair_rmse} compares candidates against the first
on jointly complete replications, retaining the matched count and MCSE.
These fields are provided only when a reference plan is requested (the paired
table is \code{NULL} otherwise or with one candidate).

The conditional interval maps the person interval onto the reference score scale
with calibrated facet and step parameters held fixed. The summary of type
\code{"fair_average"} reports interval availability, coverage among provided
intervals, and covered intervals divided by all planned person scores.
For BN generation the reference truth uses the baseline ability and facet
parameters with context-specific subskill, halo and queue offsets set to zero. With \code{keep_scores = TRUE},
cut-score performance can be evaluated afterward using \code{summary(x, type = "decisions", cuts = ...)}. The common plan
may cover only a subset of criteria or raters; the target then refers to that
subset. Identical IDs denote identical generating parameters across designs;
the result does not generalize to independently recruited panels. Fair Average
RMSE can be small near score-scale endpoints despite substantial latent-scale
error. Inspect both scales and availability before choosing a design.
}
\value{
  An object of class \code{mfrmplanr_simulation}, a list containing \code{summary}, \code{paired_person_rmse},
  \code{replicates}, \code{settings}, \code{comparison}, and
  \code{specification}. The latter separates actual generation, estimation,
  evaluation and assignment settings; use \code{summary(x, type = "specification")}
  to inspect it. The summary
  reports the planned and attempted counts, convergence, readiness, full
  category use, and usable counts. \code{UsableLower} and \code{UsableUpper}
  are exact 95\% binomial intervals for the usable proportion among attempts.
  The summary also reports the mean of replication-level RMSEs and its
  Monte Carlo standard error, plus the number contributing to rater RMSE.
  \code{paired_person_rmse} gives each candidate's difference in mean
  examinee RMSE from the first candidate on jointly usable replications, with
  the matched count and standard error. It is \code{NULL} for one candidate.
  Rates or means without a denominator and standard errors with fewer than
  two contributing replications are \code{NA}.
}
\seealso{\code{\link{compare_rating_designs}},
\code{\link{summary.mfrmplanr_simulation}}}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.7") {
  plan <- expand.grid(Person = paste0("e", 1:30), Rater = c("r1", "r2"),
                      Criterion = c("Content", "Delivery"))
  comparison <- compare_rating_designs(list(full = plan))
  set.seed(13)
  simulation <- simulate_rating_designs(
    comparison, thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.4, r2 = 0.4),
    criterion_difficulty = c(Content = -0.2, Delivery = 0.2), nsim = 4
  )
  simulation$summary
}
}

\section{Retained diagnostics}{
With keep_diagnostics = TRUE, diagnostics$measures stores estimates, SEs,
observed counts and averages, expected averages, Fair(M) and Fair(Z) from the fit, plug-in and available posterior-integrated Infit/Outfit MnSq and ZSTD for planned persons, raters and
criteria. diagnostics$reliability stores model/real reliability and separation,
real strata, calculation basis and valid-level counts. ReportedN preserves
mfrmr's reported count; ModelValidLevels/RealValidLevels count finite estimates
with finite positive corresponding SEs. PlannedLevels includes missing levels.
Status = computed means extraction succeeded, not that every statistic is
finite or that the model fits. InferenceReady and FitStatus remain separate.
Unattempted or failed fits retain planned rows with NA values. Diagnostics may
be available for fits that are not inference-ready; inspect both states before
interpretation. No universal flag threshold is imposed. Retained values allow
thresholds to be changed after simulation; missing values are not non-flags.
Rater separation reliability measures distinguishable severity differences,
not agreement. EAP and non-EAP reliability have different calculation bases.
These tables describe diagnostics, not validated detection power. Memory grows
with replications times planned person/rater/criterion levels.
}
