\name{compare_rating_designs}
\alias{compare_rating_designs}
\alias{print.mfrmplanr_designs}
\alias{summary.mfrmplanr_designs}
\title{Compare Planned Rating Assignments Across Two or More Facets}
\description{
Checks scoring workload, examinee overlap, connected components, and algebraic
connectivity (Fiedler value) before scores are collected.
}
\usage{
compare_rating_designs(designs, budget = NULL,
                       max_essays_per_rater = NULL,
                       allow_varying_people = FALSE,
                       network = TRUE,
                       rater_panels = NULL, person_anchors = NULL,
                       rater_contrasts = NULL)

\method{summary}{mfrmplanr_designs}(object, ...,
    type = c("overview", "additional", "budget"), reference = NULL,
    fit = NULL, cut_scores = 0, theta = NULL, theta_weights = NULL,
    shared_fraction = 0, severity_shift = 0, pair = NULL,
    calibration_reps = 0L, calibration_seed = NULL,
    rater_capacity = NULL, allowed_raters = NULL,
    required_criteria = NULL, script_facets = NULL,
    min_shared = 0L, require_connected = FALSE)

\method{print}{mfrmplanr_designs}(x, ..., row.names = FALSE)
}
\arguments{
  \item{designs}{Named list of data frames with one row per planned rating cell,
  columns \code{Person} and \code{Rater}, and zero or more shared context-facet
  columns (such as \code{Criterion}, \code{Task}, \code{Occasion}).}
  \item{budget}{Optional upper limit on planned rating cells (rows).}
  \item{max_essays_per_rater}{Optional upper limit on distinct essays assigned
  to an individual rater.}
  \item{allow_varying_people}{Allow candidate designs to cover different
  examinee cohorts (for example, sample-size sweeps \code{P = 30, 60, 90})?}
  \item{network}{Compute the bipartite Laplacian Fiedler value measuring
  algebraic connectivity?}
  \item{rater_panels}{Optional named character vector mapping rater IDs to panel
  labels to compute effective resistance between rater panels via \pkg{mfrmr}.}
  \item{person_anchors}{Named finite logits on a common external scale, keyed by
  \code{Person} ID. Use script IDs when different responses by one examinee have
  different calibrated abilities. Each ID must occur in at least one candidate.}
  \item{rater_contrasts}{Named list of named zero-sum rater weight vectors.
  Simulation inherits these targets. For a benchmark audit, panel labels alone
  request pairwise differences between equally weighted panel means. When all
  candidates contain the same raters, simulation inherits these panel targets.}
  \item{type}{The usual assignment overview, \code{"additional"} for
  gains from adding ratings, or \code{"budget"} for workload and
  feasibility with optional point forecasts.}
  \item{reference}{Initial design name for additional ratings or a budget audit.}
  \item{fit}{A common, calibrated RSM or PCM pilot fit with all planned
  facet levels. Requires a version of \pkg{mfrmr} whose
  \code{classification_table()} accepts \code{additional_plan}.}
  \item{cut_scores}{Strictly increasing true and operational ability cuts
  in logits for the weighted likelihood (WLE) decisions.}
  \item{theta, theta_weights}{Ability grid and nonnegative population
  weights with positive total mass. Alternatively, use
  \code{theta_weights = "fitted"} to average over the MML pilot
  population. Then \code{theta} is optional. Its automatic grid
  and pilot weights come from \code{mfrmr::classification_table()}.}
  \item{shared_fraction}{Assumed fraction, between zero and one, sharing a
  conditional quantile across the original and additional totals. The
  default is conditional independence. This option and fitted weights
  require a version of mfrmr supporting \code{shared_fraction}.}
  \item{severity_shift}{Assumed change in operational severity from the
  pilot in logits. Positive values imply stricter ratings. Supply one
  unnamed number for both blocks or specify \code{initial} and/or
  \code{additional} by name. Missing blocks use zero. Explicit use
  requires mfrmr support for this argument.}
  \item{pair}{Optional character vector of two expansion names in
  first-minus-second order. Only these expansions are evaluated.
  Both must add the same number of rating cells, counting benchmarks.}
  \item{calibration_reps}{Number of simulated pilot data sets. Zero
  requests point estimates only. Positive values require a version of
  \pkg{mfrmr} supporting pilot resampling in \code{classification_table()}.
  Use a ready MML fit without empirical Bayes adjustment.}
  \item{calibration_seed}{Nonnegative integer seed for the shared pilot
  draws. A supplied seed preserves the caller's random state. With
  resampling and no seed, one seed is drawn and returned for replay.
  Box-Muller normal generation is unsupported for replay.}
  \item{rater_capacity}{For a budget audit, nonnegative whole numbers
  named by rater ID. Each limits that rater's total distinct scripts.
  Omitted raters have no individual cap. The original
  \code{max_essays_per_rater} still limits distinct people per rater.}
  \item{allowed_raters}{For a budget audit, a logical matrix with one
  named row per person and one named column per rater across all plans.
  A false entry prohibits the pair, including in the initial plan.}
  \item{required_criteria}{Criterion IDs required for every observed
  combination of person, rater and other context facets in each complete
  candidate, including retained ratings. Optional for budget audits.}
  \item{script_facets}{Context columns other than Criterion identifying
  distinct scripts within each person for the budget audit, for example
  \code{"Task"}. The default counts one script per person.}
  \item{min_shared}{Minimum number of scripts assigned to two or more
  distinct raters in each budget candidate.}
  \item{require_connected}{Require a connected person--rater graph for
  budget feasibility? This graph links raters via people across tasks.}
  \item{object, x}{Result of \code{compare_rating_designs()}.}
  \item{...}{Arguments passed to data-frame printing by \code{print()}.}
  \item{row.names}{Whether to print row names.}
}
\value{
  An object of class \code{mfrmplanr_designs} containing \code{overview},
  \code{designs}, \code{audits}, and declared facet names.
  With \code{type = "budget"}, the summary returns one row per design,
  including the reference. \code{Feasible} and \code{Reason} report
  all specified constraints. \code{TotalRatings} and \code{AddedRatings}
  count rating cells. \code{TotalReadings} and \code{AddedReadings}
  count distinct script--rater assignments and their increase. Both
  measures include fixed benchmarks. The table includes peak workload,
  shared scripts, components, forbidden pairs, missing required cells
  and counts of free people and those receiving additional ratings.

  With \code{person_anchors}, \code{BenchmarkRatings} counts all ratings
  of fixed people or reference scripts. \code{AddedBenchmarkRatings} and
  \code{AddedFreeRatings} partition the added cost. \code{SharedBenchmarkScripts}
  counts the fixed subset of \code{SharedScripts} using the same
  \code{script_facets}. \code{ComponentsWithBenchmarks} counts observed
  person--rater components containing a fixed person. Separate components
  can each have benchmarks on a common scale. This leaves the observed
  connectivity requirement unchanged. Inspect the benchmark contrast
  audit for the specific comparison of interest.

  A budget audit with a pilot fit adds expected corrections and new
  errors, overall and directional reductions, and
  \code{FewerErrorsPer100Ratings}, equal to 100 times the net number of
  expected corrections divided by all added ratings. This efficiency
  is missing at zero added cost. With one cut, \code{OverReduction} and
  \code{UnderReduction} measure reductions in false passes and false
  failures as proportions of all free people. Multiply by \code{Persons}
  for expected counts.

  With \code{type = "additional"}, the summary returns the number of free
  people, those receiving extra ratings, additional rating cells, people
  with unavailable comparisons and expected counts of changes, corrected
  errors and new errors. \code{ErrorReduction} is expected corrections
  minus new errors divided by all free people, including those whose
  plan is unchanged. A negative value indicates an increase in error.
  If a required comparison is unavailable the expected counts and
  reduction are missing. When explicitly supplied, \code{SharedFraction}
  records the assumption used for every comparison. Supplying
  \code{severity_shift}, including zero, adds \code{InitialSeverityShift},
  \code{AdditionalSeverityShift}, \code{OverReduction} and
  \code{UnderReduction}. The last two give reductions in overclassification
  and underclassification across all free people and sum to
  \code{ErrorReduction}. A negative component indicates more errors
  in that direction.

  Supplying \code{pair} or requesting positive \code{calibration_reps}
  returns a list. The point estimates above are in \code{plans}, with
  \code{Status} and \code{TotalAdditionalRatings} including benchmarks.
  The usual \code{AdditionalRatings} counts only ratings of free people.
  For a pair, \code{contrast} reports the first plan's reduction minus
  the second's in probability units. Positive \code{Difference} favors
  the first. Multiply by 100 for percentage points. Examine both plans
  as error may increase under both.

  With resampling, \code{replicates} contains one table per plan, and
  \code{paired} contains differences by pilot replicate for a pair.
  \code{calibration_seed} and \code{rng_kind} record the random settings.
  Unrequested components are \code{NULL}. The summary tables give
  \code{Requested}, \code{Attempted}, \code{Converged}, \code{Ready} and
  \code{Usable} counts across all required assignments. They also give
  the sample standard deviation (\code{BootstrapSE}, at least two usable
  draws), exploratory \code{Lower95} and \code{Upper95} limits, sign
  counts and a \code{Reason} for unavailable results or cautions.
  \code{FractionWorse} counts increases over the initial error rate as
  a fraction of usable plan draws. \code{FractionNegative} is the
  fraction of usable paired draws favoring the second plan. Ties remain
  in each denominator. These frequencies do not give posterior probabilities.
}
\details{
For a budget audit, candidates must retain the reference people and
ratings. The original \code{budget} caps total rating cells including
the initial plan. Adding a criterion to an existing script--rater
assignment increases the cell count without increasing the reading
count. These counts do not specify time or money. Use a common unit of
work when comparing efficiency. The reference is flagged by
\code{IsReference}. A plan adding only benchmark ratings has zero gain.

Without a fit the budget audit runs independently of \pkg{mfrmr}.
With a fit, provide the same population inputs as for additional ratings
and use an engine supporting \code{severity_shift} for directional results.
Predictions include infeasible candidates to show the cost of a constraint.
Check feasibility and prediction availability separately. The table
does not select a winner. For paired refits, specify a pair in an
additional-rating summary.

For \code{type = "additional"}, all evaluated designs must contain the same people,
and each alternative must retain every reference rating and add at least
one rating for a free person. Fixed benchmark scripts are excluded.
The forecast averages over the actual assignments with a common ability
distribution. It assumes fixed calibration, assignment independent of
ability and responses, and independent ratings within each block
conditional on ability. The two totals are also conditionally independent
by default. Increasing \code{shared_fraction} couples their quantiles
without changing either marginal distribution. The fraction describes
a sensitivity scenario and is not estimated from peer assignments.
Each severity shift is common to all ratings in its block across the
plans. It changes response probabilities while preserving the pilot
scoring rules. This scenario does not estimate changes in severity.
Use fitted weights only if the pilot represents the target population.
For targeted follow-up after observing scores, use the initial-score
probabilities from \code{mfrmr::classification_table()} directly.

Resampling replays the same simulated pilot data and MML refits for each
distinct assignment within each evaluated plan. Computation grows with
the number of such assignments. Scoring decisions, target population
weights (including fitted weights), allocation and sensitivity assumptions
stay fixed. This quantifies pilot calibration uncertainty only. People
without additional ratings contribute zero. A missing assignment makes
that plan's draw unavailable. Paired differences use matching replicate
IDs with usable results in both plans. Individual summaries retain draws
that are usable in only one plan.

The limits use the 2.5 and 97.5 percentiles of the corresponding draws
(\code{quantile} type 6) with at least 39 usable refits. Tail estimates
can be coarse even at that minimum. A warning accompanies resampling
because coverage can fall below 95 percent. Specify the pair before
seeing the results. The limits do not account for choosing the best
plan after screening multiple candidates.

With fixed abilities, \code{audits[[i]]$benchmarks} counts distinct scripts by
component and panel. A contrast is \code{GraphEstimable} when its rater weights
sum to zero within each component lacking a benchmark. \code{CriticalIDs} lists
the individual scripts whose release to free estimation would break this
condition. Shared-person components and Fiedler values describe the observed
assignment edges. The structural test uses the person--rater graph only.
Confounding with other facets, extreme scores and finite-sample precision
require a separate check using the intended model.
In the overview, \code{EssayAssignments} counts distinct \code{Person} and
\code{Rater} combinations. \code{SharedEssays} counts persons assigned to at
least two raters. Multiple criterion scores from one rater count once for that
person. With several tasks or occasions, two raters can share a person while
scoring different performances. To check sharing of an individual performance,
compare its assigned raters within the person, task and occasion that identify it.

\code{Components} counts the groups connected through shared persons.
The \code{raters} table in each design's audit gives group membership and
workloads. A single connected group can still rely on very few assignments
linking its parts. Use the allocation and the intended measurement model when
evaluating precision.
}
\seealso{\code{\link{create_rating_design}}, \code{\link{simulate_rating_designs}}}
\examples{
linked <- expand.grid(Person = c("e1", "e2"), Rater = c("r1", "r2"),
                      Criterion = c("Content", "Delivery"))
split <- linked[c(1, 4, 5, 8), ]
comparison <- compare_rating_designs(list(linked = linked, split = split),
                                     budget = 8, max_essays_per_rater = 2)
summary(comparison)

initial <- expand.grid(Person = 1:4, Rater = "r1", Criterion = c("A", "B"))
more <- transform(initial, Rater = "r2")
offers <- compare_rating_designs(list(
  initial = initial, one = rbind(initial, subset(more, Criterion == "A")),
  two = rbind(initial, subset(more, Person <= 2))), budget = 12)
summary(offers, type = "budget", reference = "initial",
        rater_capacity = c(r2 = 2), required_criteria = "A")

if (requireNamespace("mfrmr", quietly = TRUE) &&
    "classification_table" \%in\% getNamespaceExports("mfrmr") &&
    "additional_plan" \%in\% names(formals(mfrmr::classification_table))) {
  d <- mfrmr::load_mfrmr_data("example_core")
  pilot <- mfrmr::fit_mfrm(d, "Person", c("Rater", "Criterion"), "Score", method = "MML")
  cells <- d[c("Person", "Rater", "Criterion")]
  candidates <- compare_rating_designs(list(
    first = subset(cells, Rater == "R01"),
    A = subset(cells, Rater \%in\% c("R01", "R02")),
    B = subset(cells, Rater \%in\% c("R01", "R04"))
  ))
  th <- seq(-4.975, 4.975, by = 0.05)
  summary(candidates, type = "additional", reference = "first", fit = pilot,
          cut_scores = 0, theta = th, theta_weights = stats::dnorm(th))
  comparison_ab <- summary(candidates, type = "additional", reference = "first",
      fit = pilot, theta = th, theta_weights = stats::dnorm(th), pair = c("A", "B"))
  comparison_ab$contrast
  \donttest{
  if ("calibration_reps" \%in\% names(formals(mfrmr::classification_table))) {
    # Expect a warning about exploratory coverage. Positive differences favor A.
    res <- summary(candidates, type = "additional", reference = "first",
        fit = pilot, theta = th, theta_weights = stats::dnorm(th),
        pair = c("A", "B"), calibration_reps = 199L, calibration_seed = 41L)
    print(res$plans)
    print(res$contrast)
  }
  # Recompute the forecasts under two changes to the planning assumptions.
  if ("shared_fraction" \%in\% names(formals(mfrmr::classification_table)))
    summary(candidates, type = "additional", reference = "first", fit = pilot,
            theta_weights = "fitted", shared_fraction = 0.5)
  if ("severity_shift" \%in\% names(formals(mfrmr::classification_table)))
    summary(candidates, type = "budget", reference = "first", fit = pilot,
            theta_weights = "fitted", severity_shift = c(additional = -0.4))
  }
}
comparison$audits$split$raters
}
