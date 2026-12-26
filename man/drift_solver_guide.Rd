\name{drift_solver_guide}
\alias{drift_solver_guide}
\alias{drift_solver_guide_ja}
\title{Choosing a solver and interpreting flags for daily rater drift}
\description{
Can a scoring plan detect a rater who becomes more severe after the first day?
Use \code{\link{simulate_drift_design}()} to simulate the planned scoring
rosters before data collection. The model estimates a severity for each rater
on each day and a common variance for daily changes. Daily anchors are scripts
scored in every wave. Their abilities are estimated. For known script abilities
in ordinary JML planning, see \code{\link{compare_rating_designs}()}.
}
\section{Choosing the fit settings}{
\describe{
  \item{Reproducing a plan or running it for the first time}{
  Start with \code{eb_method = "em_laplace"} and \code{maxit = 60L}.
  Compare \code{DriftEvaluated} with \code{PlannedReplicates}. An EM fit
  that reaches its iteration limit can leave a roster without a trajectory.}
  \item{Few rosters yield a trajectory}{
  Keep the roster design, order of daily anchor conditions, replication count,
  seed and package versions fixed. Repeat with \code{maxit = 300L}. In a
  study of 150 rosters this raised the trajectory count from 28 to 149.
  \code{maxit} limits the outer iterations per fit (5 to 300). \code{nsim}
  specifies how many rosters to generate per anchor condition.}
  \item{Checking sensitivity to the fit method}{
  On the same rosters, try \code{eb_method = "full_laplace"}. It follows EM
  with direct BFGS optimization of the Laplace objective. The extra work may
  recover some fits or change the estimates and flags. Compare the number
  of usable trajectories, trajectory error and detection rates.}
}
}
\section{Evidence on alternative numerical solvers}{
The planner accepts the two \code{eb_method} values above. Separate
validation studies compared ordinary EM with Brent root finding and SQUAREM
acceleration of the same estimating equations. One study used four days,
24 new examinees per day, six raters, two raters per script and three criteria.
With 0, 4 or 8 daily anchors and 1,000 rosters per condition, both alternatives
returned all trajectories and matched the reference EM rater and daily flags.
Median paired times were 16 to 23 percent of EM time on arm64 macOS.

For one shared variance, Brent uses base R and requires a sign change across
the bracket. The initial search covered daily increment standard deviations
of about 0.018 to 1 logit. When the endpoints did not bracket a root, the
validation procedure expanded the interval according to the signs, then
checked the residual of the original equation. SQUAREM uses successive EM
updates and an additional R package. It can update several variances together.
Its solution was checked against the original EM convergence criterion.

A further study used 400 rosters in each of ten designs, with three criteria,
five rating categories, two to six days, and four to ten raters. In the
common-variance model both alternatives returned all 4,000 trajectories.
Severity, standard error, variance and log posterior agreed within prespecified
tolerances. All rater and daily flags matched reference EM. Zero disagreements
in 400 rosters gives an upper two-sided exact 95 percent limit of 0.92 percent
for the disagreement probability in that condition. The 255 reference EM fits
that reached 300 iterations were continued from their last iterates.
\describe{
  \item{Sparse scoring}{
  In nine designs median times relative to ordinary EM were 0.08 to 0.58 for
  Brent and 0.10 to 0.67 for SQUAREM. With four days, ten raters, 16 new
  examinees per day, two raters per script and no daily anchors, ordinary EM
  returned 150 of 400 trajectories within 300 iterations. Each alternative
  returned all 400.}
  \item{Large abrupt changes}{
  On day three of four, three raters shifted up and three shifted down by
  three logits. Brent needed one bracket expansion on all 400 rosters.
  Median time was 1.58 times EM time for Brent and 1.11 times for SQUAREM.}
  \item{Rater-specific variance}{
  \code{mfrmr::fit_mfrm_drift()} supports \code{drift_mode = "markov_hetero"}.
  In six designs using the same 2,400 rosters, vector SQUAREM agreed with the
  original engine on the numerical criteria and all flags. It took 1.36 to
  1.77 times as long as the engine's curvature-based EM updates. The Brent
  comparison addressed a single common variance.}
}
Timing ratios describe arm64 macOS. The simulated cohorts had a stable
ability distribution across days.
}
\section{Reading detection and false-flag rates}{
The default rule flags a rater if, on at least one later day, the absolute
estimated change from day one reaches both 0.30 logits and twice its change
standard error. \code{DriftEvaluated / PlannedReplicates} gives trajectory
availability. \code{DriftDetectionRate} averages, over contributing rosters,
the proportion of genuinely changed raters flagged on each roster.
\code{StableRaterFalseFlagRate} applies the same calculation to raters below
the change criterion. Report these rates with their respective roster counts,
\code{DriftDetectionEvaluated} and \code{StableFalseFlagEvaluated}.

A positive true change in absolute value exactly at the threshold qualifies.
With a zero threshold, a rater whose severity stays constant still belongs
to the stable group. Set \code{drifting_raters = 0L} for a stable-panel control.
If nobody truly changes enough, detection has no denominator. If everyone
changes enough, the false-flag rate has no denominator. If a required rater
flag is unavailable, that roster cannot contribute to the corresponding rate.
Each rate is \code{NA} when its contributing count is zero. A rate of zero
with a positive count means that the evaluated raters received no flags.

In the 3,000-roster study, detection rates for 0, 4 and 8 anchors were
2.5, 7.5 and 13.1 percent. In each condition, 931 rosters contained at least
one rater who reached the true change threshold. Increasing the number of
daily anchor scripts also increases the rating workload. Match total ratings
to isolate the effect of allocation.

In the four-day, ten-rater, two-ratings-per-script design, both alternatives
returned all 400 trajectories, yet detection was zero on the 366 rosters with
at least one true change reaching 0.30 logits. In a four-day, six-rater design
with two abrupt changes of opposite sign and magnitude 1.2 logits, detection
was 95.5 percent and the stable-rater false-flag rate was 1.56 percent over
400 rosters.

In a four-day design with two raters at each daily increment standard
deviation of 0.06, 0.25 and 0.55 logits, median rater-specific estimates were
0.116, 0.136 and 0.263 logits. The 95 percent intervals for changes from day
one covered the truth in 6,380 of 7,200 cases (88.6 percent). For a short
scoring window, evaluate detection at the intended change size and check
interval coverage before using individual rater flags.
}
\examples{
# A two-day pilot illustrates the denominator for trajectory error.
# A single roster cannot establish a detection rate.
pilot <- simulate_drift_design(n_waves = 2L, examinees_per_wave = 8L,
                               n_raters = 3L, daily_anchors = 2L,
                               n_criteria = 2L, nsim = 1L, seed = 2208001L)
s <- pilot$summary
s[c("PlannedReplicates", "DriftEvaluated", "TrajectoryRMSE_Drift")]
stopifnot(s$PlannedReplicates == 1L,
          (s$DriftEvaluated == 0L) == is.na(s$TrajectoryRMSE_Drift))

# Compare three solver settings on the same four-day roster.
\donttest{
if (requireNamespace("mfrmr", quietly = TRUE)) {
  same_roster <- function(limit, method) {
    x <- simulate_drift_design(daily_anchors = 4L, nsim = 1L, seed = 2208001L,
                               maxit = limit, eb_method = method)
    x$summary[c("DriftEBMethod", "DriftMaxIterations", "DriftEvaluated",
                "PlannedReplicates", "TrajectoryRMSE_Drift")]
  }
  rbind(same_roster(60L, "em_laplace"), same_roster(300L, "em_laplace"),
        same_roster(60L, "full_laplace"))
}
}
}
\seealso{\code{\link{simulate_drift_design}()}}
\keyword{models}
