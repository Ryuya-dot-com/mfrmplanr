\name{summary.mfrmplanr_simulation}
\alias{summary.mfrmplanr_simulation}
\alias{print.mfrmplanr_simulation}
\title{Extract Simulation Conditions and Target-Specific Performance}
\description{Separates all-person, available-person, rater-panel and optional
Fair Average evaluation, with explicit denominators.}
\usage{
\method{summary}{mfrmplanr_simulation}(object,
    type = c("overview", "targets", "conditions", "specification",
             "contrasts", "decisions", "precision", "ranking", "fair_average",
             "diagnostics", "bias", "fit_screen", "residual_pca", "influence"), ...)
\method{print}{mfrmplanr_simulation}(x, ..., row.names = FALSE)
}
\arguments{
\item{object, x}{A result from \code{simulate_rating_designs()}.}
\item{type}{Overview returns the existing wide summary; targets returns one
row per design and evaluation target; conditions returns design conditions;
specification returns the structured generation, estimation, evaluation and
assignment settings. Contrasts summarizes optional severity interval performance;
decisions summarizes cut decisions, precision summarizes user-specified precision
goals. Fair average reports common-reference score recovery and conditional
interval coverage. Diagnostics summarizes retained separation and level fit.
Fit screen reports replication events for any rater and optionally one named rater.
Residual PCA summarizes availability over all planned replications.
Influence summarizes optional deletion checks by design and contrast.}
\item{...}{Additional arguments. Passed to data-frame printing by print;
for decisions: cuts, scale, inclusive, tolerance, by_replicate, stratify and breaks, described below.
For influence, use \code{tolerance} for a symmetric half-width or a pair of
limits containing zero in logits and \code{by_replicate = TRUE} for individual
replications. These options use stored intervals and do not trigger refits.
For contrasts: optional nonnegative \code{tolerance} appending three-zone directional signal, equivalence, hold, and Type S counts and rates, and \code{scale = c("logit", "reporting")} mapping the estimate, interval endpoints and truth through the same monotone expected-score difference at symmetric shifts about zero. The reference uses centered steps, equally weighted PCM step-owner curves and a centered normal ability distribution with the generating SD. The reporting-scale SE uses the derivative at the estimated contrast.
For precision: targets, metric and tolerance, described below.
For ranking: \code{min_usable_rate} (default 0.90), \code{min_person_r2},
\code{max_person_rmse}, \code{max_rater_rmse}, \code{max_fair_rmse},
\code{min_fair_coverage}, \code{cut}, \code{cut_scale = c("fair", "person")},
and \code{min_cut_accuracy}.
Use NULL to omit a threshold. For diagnostics: \code{fit_basis} is
\code{"plugin"} (default) or \code{"posterior"} for MML; \code{mnsq_range}
is a pair of screening limits (default 0.70 and 1.30) or a list of pairs.
Fit screen uses the same arguments and accepts a planned rater ID in \code{rater}. Old results without
posterior statistics keep those entries unavailable. For bias:
\code{adjustment} is \code{"holm"} (default) or \code{"none"}.}
\item{row.names}{Whether print displays row names.}
}
\details{
With \code{type = "influence"}, Planned includes every scheduled replication.
BaselineProvided counts usable original intervals. NoUnits counts usable
baselines without eligible omissions. Omissions and Comparable count
individual deletions. Complete counts replications with at least one
omission and all intervals comparable. MeanMaxAbsChange averages the
largest absolute logit shift within each complete replication.
AnyUnavailable counts replications with an unusable deletion interval.
LostDirectOverlap counts replications losing all directly shared persons
after at least one deletion. Model assumptions may still support an interval.

When a tolerance is supplied, AnyChanged counts replications with a
confirmed change among equivalence, review in either direction and hold,
even if other deletions failed. Stable requires complete checks with no
change. StableHold counts decisions that always remain on hold.
StableConclusive counts the remaining stable decisions, which may be
incorrect. Unresolved counts the rest, including missing baselines, no
eligible units, or incomplete checks without a confirmed change.
The three counts AnyChanged, Stable and Unresolved sum to Planned.
Rates use Planned as the denominator. Compare the number of deletions
as well as the rates. More deletions give more opportunities to detect
a change. With \code{by_replicate = TRUE}, AnyChanged is missing for
unresolved cases and MaxAbsChange uses the available comparable checks.

\code{person_all} requires every planned person to have a usable score;
\code{person_available} evaluates the finite subset after the same readiness
and category-support gates. \code{rater_panel} requires all panel raters and
uses severity errors centered within that panel. \code{fair_all} and
\code{fair_available} apply corresponding policies to common-reference
expected ratings. The available-person targets may change membership across
replications and must not be treated as full-population performance.

\code{PlannedReplicates} includes failures and unattempted replications;
\code{AttemptedReplicates} counts fitting attempts. \code{EvaluatedReplicates}
counts finite target RMSEs. \code{PlannedEstimates} sums planned persons or
raters over all replications. \code{AvailableEstimates} counts estimates
eligible for recovery evaluation, including estimates from partially evaluated
replications. \code{ContributingEstimates} counts only those in replications
contributing to this row's RMSE. For example, a partially scored replication
adds available estimates to both person rows, but contributes only to
\code{person_available}. Availability is not a precision target.

\code{MeanRMSE} is the mean of replication RMSEs, not pooled individual squared
errors. \code{MCSE} uses independent contributing replications, not individuals;
it is NA for fewer than two replications. Both are NA without contributing
replications. Scale is logit for latent scores/severity and rating for Fair
Average. No confidence-interval coverage or cut-score accuracy is inferred.

Each returned object's keys are local: Design identifies assignments and
Design plus Replicate identifies a replication. Target adds the evaluation
policy. Identical labels across separate objects do not establish equal
conditions or paired draws. Compare the actual specification, randomization
metadata and software versions. Specification deliberately excludes seed,
replication selection and execution batching: equal specifications alone do
not establish pairing. Same generating conditions do not imply the same
fitted location origin when candidate rater panels differ.

Older results can expose the overview and target summary when their stored
columns suffice. Missing structured conditions/specification or denominator
columns cause an explicit error rather than reconstructing unrecorded facts.
}
\section{Target cell detection and familywise error}{
Supply \code{bias_target = list(rater = "r1", criterion = "A", shift = 0.5)}
to simulate a local severity change. \code{summary(x, type = "bias")} uses
the two-sided local cell tests from the fitted model (the local table in
\code{mfrmr::estimate_bias()}) at 0.05.
For each design and estimator the family is all distinct scheduled
rater-by-criterion cells. Detection counts rejections for the named cell
under the shifted data. Familywise error counts null replications with
any rejection. Both require an inference-ready fit, full step-category
support and finite tests for the entire planned family. Detection also
requires the target to occur in the candidate. Rates and exact 95 percent
Monte Carlo intervals use evaluable replications. Counts over all planned
replications report the probability of obtaining an evaluable event.
No evaluable replications yield a missing conditional rate. Counts, raw and
adjusted p-values for the target or minimum across the family, and failure
reasons are retained per replication in \code{x$bias_screen}.
}
\section{Fair Average, separation and fit}{
Request \code{reference_plan} and/or \code{keep_diagnostics = TRUE} during
simulation. For Fair Average, RMSE and bias summarize replications where
every planned person has a score. Interval availability and coverage count
person-replications. Conditional coverage uses provided intervals as its
denominator; provided-and-covered uses every planned score. Mean interval
width is in rubric points and averages over all provided intervals.
For separation, each finite facet statistic from an inference-ready fit
contributes one value per replication. For Infit/Outfit, the mean first
averages finite level statistics within a replication. MCSE uses the variation
between contributing replication means. Below/above counts use strict limits
and count individual finite level statistics; their sum divided by evaluated
values is the outside rate. MCSEs for interval rates and the outside rate use
replication-level numerator and denominator counts. Planned denominators include excluded replications
and unavailable levels. These descriptive summaries do not alter the ranking.
}
\section{Residual PCA availability}{
When simulation requested residual PCA, \code{summary(x, type = "residual_pca")}
reports \code{Planned}, \code{Computed}, the count computed with all levels of
the planned facet or joint assignment (\code{FullPanel}), and the subset with
a ready fit (\code{ReadyFullPanel}). Each rate uses all planned replications.
The replication rows in \code{x$diagnostics$residual_pca} retain the first
eigenvalue, actual column labels in the list column \code{Levels}, fit readiness,
and failure reasons. The overall grouping has an empty facet name.
These counts measure availability. They do not estimate the power of a dimensionality test.
}
\section{Interpreting contrast intervals}{
\code{IntervalBasis} identifies ordinary JML target-specific checks, legacy
ordinary JML covariance-only intervals, or the model covariance used by another
estimator. Historical \code{Provided}, coverage and width summaries describe
what the engine returned. \code{JMLVerifiedProvided} counts provided intervals
for target-specific JML only. It is missing when this check was unavailable.
Contrast precision summaries also report the basis.
If a provided interval has an unknown coverage outcome, the covered count
and both coverage rates for that design and contrast are missing.

\code{AboveTruth} and \code{BelowTruth} count provided intervals lying
entirely above or below the generating contrast. Equality at an endpoint
counts as coverage. Both counts are zero when no intervals were provided
and missing when a provided interval lacks an endpoint, truth or coverage outcome.
\code{DiagnosticReplicates} counts provided intervals with finite estimates,
truths and nonnegative finite SEs. On this common subset, \code{DiagnosticBias}
is mean estimate minus replication-specific truth, \code{ErrorSD} is the sample
SD of those errors, and \code{RMSSE} is the square root of the mean squared SE.
\code{SEToErrorSD} divides RMSSE by ErrorSD. Values below one indicate that
the reported SEs understate the observed spread of the errors in that subset.
The ratio is missing for fewer than two usable runs or zero error spread.
These Monte Carlo diagnostics require a known generating contrast.
}
\section{How often does a rater cross a fit limit?}{
With \code{keep_diagnostics = TRUE}, \code{type = "fit_screen"} evaluates
each replication for a selected rater and for any rater in the planned panel.
Each band includes its endpoints. Infit and Outfit are evaluated separately
and together (\code{Metric = "Either"}), below, above, and on either side.
One observed crossing establishes the event. Establishing its absence
requires all relevant statistics to be available on the requested basis
from a ready fit. An unevaluable event remains in \code{Planned}.
\code{ConditionalRate} and its replication-level Monte Carlo SE use
\code{Evaluable}; \code{FlaggedPerPlanned} uses all planned replications.
For a named rater outside a candidate roster, \code{TargetScheduled} is false
and its rates are missing. The event unit is one replication.
A flag rate describes the supplied generating scenario. Interpreting an
any-rater rate as a false-flag probability requires a specified null scenario.
}
\section{Design ranking}{
Ranking uses all planned replications as the denominator of \code{UsableRate}
and its two-sided exact 95\% binomial interval (\code{UsableLower}, \code{UsableUpper}).
The overview reports the corresponding interval among attempted fits.
With a requested rater RMSE target, the same minimum also applies to
\code{RaterReplicates / PlannedReplicates}. The ranking reports this proportion
and its exact interval as \code{RaterPlannedRate}, \code{RaterPlannedLower}
and \code{RaterPlannedUpper}. Only replications returning the full-panel
RMSE contribute to the conditional mean. Person squared correlation and Fair
RMSE targets likewise use their own finite replicate counts (\code{PersonR2Replicates}
and \code{FairReplicates}) and exact availability intervals. For an entirely anchored panel
there is no free severity to recover. A rater-only precision decision is
\code{"Not applicable"}; with additional targets the decision uses those
remaining targets. Exceeding a specified rating budget or per-rater load
limit disqualifies a design from recommendation.
Person squared correlations use only replications with scores for every planned person.
If none are available, a requested person correlation target fails.
\code{Pass} is a logical indicator for meeting point targets. Use \code{Tier == "Pass"}
for a recommendation: it also requires at least 15 planned replications and
clearance of each requested target by its interval. Precision intervals are
pointwise Monte Carlo intervals (mean plus or minus 1.96 MCSE).
}
\section{Changing decision thresholds}{
Run simulation with \code{keep_scores = TRUE}, then use
\code{summary(x, type = "decisions", cuts = c(0, 0.5), scale = "person")}.
Cuts can be any distinct finite numeric values and can be changed after
saving/reloading without refitting. Scale is person (generating ability logits,
with the candidate's fitted origin shift undone) or fair (common-reference
expected rating). Fair requires a reference plan during simulation. Observed
future ratings and posterior probabilities of passing are not evaluated.

Use \code{inclusive = TRUE} (default) to count ties as passing; FALSE counts
ties as failing. A value x ties a cut c if
\eqn{|x-c| \leq tolerance\,\max(1,|x|,|c|)}.
The default tolerance is \code{8 * .Machine$double.eps}; zero gives exact
floating-point comparisons. The same rule applies independently to truth and
estimates. This handles differences such as 0.1+0.2 versus 0.3 without rounding
all scores. Tolerance is a numerical tie rule, not a measurement error band,
optimization tolerance or substantive relaxation of the pass standard.
TruthTies and EstimateTies expose affected counts. Missing/nonfinite or
ineligible scores are unclassified, never silently treated as failures.

\code{by_replicate = TRUE} returns confusion counts per design/replication/cut.
Otherwise counts are pooled across replications: Accuracy uses evaluated pairs,
FalsePositiveRate uses evaluated true negatives (FP+TN), FalseNegativeRate uses
evaluated true positives (FN+TP). EvaluationRate uses all planned scores;
EvaluatedAndCorrectRate counts correct evaluated classifications over all
planned scores, retaining non-evaluation in the denominator. Rates with zero
denominators are NA. These describe classification against generated truth,
not a recommended operational cut. MCSE uses a replication-level delta method
for each ratio, preserving dependence among persons. MCSE is NA when fewer
than two independent replications have a positive denominator for that ratio.
Zero-denominator replications remain in the delta-method calculation when
MCSE is estimable. Empirical zero MCSE does not establish certainty.
The full returned tables retain cuts, scale, inclusion policy and tolerance.
}
\section{Ability bands and distance from a cut}{
For decisions, \code{stratify = "truth"} groups by the true score on the selected
scale, while \code{stratify = "distance"} groups by true score minus the cut.
The default \code{stratify = "none"} gives the whole-population summary.
Supply strictly increasing finite interior \code{breaks}, for example
\code{c(-0.25, 0.25)} with distance to inspect the neighborhood of a cut.
Tails extending to negative and positive infinity are added automatically.
Breaks are not estimated or recommended by the package.

Groups use true values, never estimated scores. Each finite value belongs to
one left-closed, right-open interval; ties to an interior boundary use the same
numerical tolerance as cut comparisons and enter the upper band. Thus the
central interval in this example is [-0.25, 0.25), subject to that numerical
tie rule. \code{inclusive} changes pass/fail ties, not band membership.
Bounds in the result are on the true-score scale for truth stratification and
on the true-minus-cut scale for distance stratification. Changing the cut can
change distance strata even when the underlying data stay the same.

Every band is retained in every replication, including empty bands.
Unclassifiable nonfinite truth is retained as \code{unknown_truth}, with NA
bounds. A missing estimate does not remove a person from the true-score band.
Counts partition the unstratified counts for the same design and cut, but rates
must be recomputed from counts rather than added or averaged across bands.
Empty bands have zero counts and NA rates. \code{Replicates} counts all planned
replications; \code{ReplicatesWithPlanned} and \code{ReplicatesWithEvaluated}
show how many contain planned or evaluated scores in the band. MCSE uses the
same replication-level ratio calculation, including empty replications;
precision is uncertain when few replications contribute.
}
\section{User-defined recovery targets}{
Use summary(x, type = "precision", targets = c(0.25, 0.5),
metric = "person_error") for absolute error targets on the generating logit
scale; metric = "fair_error" uses common-reference rating units. Both require
keep_scores. Metric "contrast_half_width" uses half the interval width. Metric "contrast_width" evaluates total facet-contrast interval
width and requires requested facet contrasts. Targets must be nonnegative;
attainment includes equality using the numeric tolerance rule (default
8 times machine epsilon). ConditionalRate divides attained by available;
AvailableAndMetRate divides by all planned scores/intervals, retaining failures.
MCSEs use replication-level ratios. An error tolerance is not an estimated SE,
interval coverage or an automatically recommended clinical/educational standard.
No universal target is supplied.
}
\value{Summary returns a data frame, except specification returns a list.
Print returns the original object invisibly. No model is refitted.}
\seealso{\code{\link{simulate_rating_designs}}}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0") {
  design <- create_rating_design(24, 3, c("A", "B"))
  sim <- simulate_rating_designs(
    compare_rating_designs(list(planned = design)),
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.3, r2 = 0, r3 = 0.3),
    criterion_difficulty = c(A = -0.2, B = 0.2),
    nsim = 2, seed = 89, keep_scores = TRUE, keep_diagnostics = TRUE)
  summary(sim, type = "targets")  # Read the evaluation denominators first.
  summary(sim, type = "decisions", cuts = 0)
  summary(sim, type = "precision", targets = 0.5)
  screen <- summary(sim, type = "fit_screen", rater = "r1",
                    mnsq_range = list(c(.7, 1.3), c(.5, 1.5)))
  subset(screen, Metric == "Either" & Direction == "outside")
  # Two replications demonstrate the API, not adequate planning precision.
}
}
