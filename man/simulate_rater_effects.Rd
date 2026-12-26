\name{simulate_rater_effects}
\alias{simulate_rater_effects}
\alias{simulate_drift_design}
\alias{make_rater_slopes}
\alias{make_centrality_thresholds}
\alias{print.mfrmplanr_rater_effects}
\alias{print.mfrmplanr_drift_simulation}
\title{Plan Extended Rater-Effect Models (GMFRM, Centrality, Cut Shifts, and Session Drift)}
\description{
\code{make_rater_slopes()} and \code{make_centrality_thresholds()} construct exact-SD
geometric-mean-one GMFRM discrimination slopes and Rater-PCM interior-category centrality
thresholds. \code{simulate_rater_effects()} compares fitting RSM, Rater-PCM, and GMFRM
on paired simulated datasets with rater slope heterogeneity, centrality, or cut-boundary
shifts. \code{simulate_drift_design()} plans multi-wave scoring sessions with daily
anchor scripts, comparing static MFRM against dynamic Markov Empirical-Bayes drift MFRM
(\code{mfrmr::fit_mfrm_drift()}).
}
\usage{
make_rater_slopes(raters, slope_sd = 0.25)

make_centrality_thresholds(raters, base_thresholds, centrality_sd = 0.35)

simulate_rater_effects(comparison,
                       n_cat = 5L,
                       rating_min = 1L,
                       ability_sd = 1.0,
                       rater_sd = 0.40,
                       criterion_sd = 0.30,
                       rater_slope_sd = 0.0,
                       centrality_sd = 0.0,
                       cut_shift = NULL,
                       cut = 0.0,
                       borderline_band = 0.40,
                       fit_models = c("RSM", "PCM_Rater", "GMFRM"),
                       method = "MML",
                       slope_prior_sd = 0.50,
                       nsim = 10L,
                       seed = 2026L)

simulate_drift_design(n_waves = 4L,
                      examinees_per_wave = 24L,
                      n_raters = 6L,
                      raters_per_examinee = 2L,
                      daily_anchors = c(0L, 4L, 8L),
                      n_criteria = 3L,
                      n_cat = 5L,
                      rating_min = 1L,
                      ability_sd = 1.0,
                      rater_sd = 0.35,
                      drift_mode = c("ar1", "linear", "shock"),
                      drift_sd = 0.25,
                      drift_rho = 0.85,
                      drifting_raters = 2L,
                      drift_threshold = 0.30,
                      nsim = 5L,
                      seed = 2026L,
                      maxit = 60L,
                      eb_method = c("em_laplace", "full_laplace"))

\method{print}{mfrmplanr_rater_effects}(x, digits = 3L, ...)

\method{print}{mfrmplanr_drift_simulation}(x, digits = 3L, ...)
}
\arguments{
  \item{raters}{Character vector of rater IDs.}
  \item{slope_sd}{Log-normal SD of rater discrimination slopes.}
  \item{base_thresholds}{Numeric vector of centered baseline step thresholds.}
  \item{centrality_sd}{SD of rater-specific interior-threshold expansion parameters.}
  \item{comparison}{An \code{"mfrmplanr_designs"} object or design \code{data.frame}.}
  \item{n_cat, rating_min, ability_sd, rater_sd, criterion_sd}{Scale and facet generating parameters.}
  \item{rater_slope_sd}{Generating log-slope SD for GMFRM discrimination heterogeneity.}
  \item{cut_shift}{Optional list \code{list(cut = ..., shift = ..., bandwidth = ...)} specifying localized boundary distortion.}
  \item{cut, borderline_band}{Latent passing threshold and half-width defining borderline examinees.}
  \item{fit_models}{Subset of \code{c("RSM", "PCM_Rater", "GMFRM")} to fit to each dataset.}
  \item{method}{Calibration estimator (\code{"MML"} or \code{"JML"}).}
  \item{slope_prior_sd}{Optional log-normal prior SD stabilizing GMFRM slopes.}
  \item{n_waves, examinees_per_wave, n_raters, raters_per_examinee, daily_anchors, n_criteria}{Wave and daily benchmark structure for session drift planning.}
  \item{drift_mode, drift_sd, drift_rho}{Generating settings for temporal rater drift.}
  \item{drifting_raters}{Number of raters assigned the generating drift process,
  from zero (a stable panel) to \code{n_raters}.}
  \item{drift_threshold}{Nonnegative minimum absolute change from day one in
  logits. A positive change in magnitude at the threshold qualifies.}
  \item{nsim, seed}{Number of simulated replications and integer seed.}
  \item{maxit}{Maximum outer EM iterations for each dynamic drift fit (5 to 300,
  default 60). Fits can stop earlier when they converge.}
  \item{eb_method}{Empirical Bayes method for the dynamic drift fit.
  \code{"em_laplace"} uses EM. \code{"full_laplace"} follows the EM phase with
  direct BFGS optimization of the Laplace objective, with its own iteration limit.}
  \item{x}{Printed result object.}
  \item{digits}{Decimal digits to print.}
  \item{...}{Unused additional arguments.}
}
\value{
\code{make_rater_slopes()} returns a named numeric vector; \code{make_centrality_thresholds()}
returns a named list of threshold vectors; \code{simulate_rater_effects()} returns an
\code{"mfrmplanr_rater_effects"} object; \code{simulate_drift_design()} returns an
\code{"mfrmplanr_drift_simulation"} object. Its \code{summary} gives the planned
replication count and counts of finite static and drift trajectory estimates.
\code{DriftDetectionEvaluated} and \code{StableFalseFlagEvaluated} count the rosters
contributing to detection and false-flag rates. A zero denominator yields \code{NA}.
Each row records \code{DriftMaxIterations} and \code{DriftEBMethod} so exported
tables retain the fit settings. These are also stored as \code{settings$maxit}
and \code{settings$eb_method}.
}
\section{Choosing a daily drift solver}{
For a first run or to reproduce an earlier plan, use the default
\code{eb_method = "em_laplace"} and \code{maxit = 60L}. Inspect
\code{DriftEvaluated} alongside \code{PlannedReplicates}. If few simulations
yield trajectories, keep the design, order of anchor conditions, seed and
\code{nsim} fixed and increase \code{maxit} to 300. This gives slow fits more
time with the same estimator. On 150 four-wave rosters, raising the limit
increased the number of available trajectories from 28 to 149.

Use \code{"full_laplace"} for a sensitivity analysis on the same rosters.
Its additional optimization can recover a fit when EM reaches its limit.
It adds computational work and can yield different estimates and flags.
Report each method's availability alongside its detection and false-flag rates.

Brent and SQUAREM were evaluated as alternative numerical solvers. The two
available \code{eb_method} settings are described above. For a single drift variance shared
by all raters, Brent uses a one-dimensional root search available in base R.
A fixed search interval can miss the root when drift is strong. SQUAREM uses
an additional R package to accelerate EM without a preset root interval.
In 3,000 simulated four-wave rosters, both matched the reference EM flags
and took about 16 to 23 percent of its time (median paired ratios on arm64
macOS). In 20 additional rosters with large abrupt shifts, fixed-interval
Brent returned zero fits, reverting to EM recovered all 20, and SQUAREM
returned all 20 directly.
With eight daily anchors both solvers returned all 1,000 trajectories, yet
the mean detection rate was 13.1 percent across the 931 rosters that contained
at least one rater whose true change reached 0.30 logits.

A further 4,000 rosters covered ten specific designs with two, four or six
waves and four, six or ten raters. In the common-variance model both solvers
returned all trajectories, matched all reference flags and met the numerical
tolerances. The reference EM required a restart after 300 iterations on 255
rosters. Across nine designs the median time ratios to EM were 0.08 to 0.58
for Brent and 0.10 to 0.67 for SQUAREM. In the tenth design, three raters
shifted up and three shifted down by three logits at wave three. Brent needed
one interval expansion on all 400 rosters and took 1.58 times as long as EM.
SQUAREM took 1.11 times as long.

For rater-specific drift variances, \code{mfrmr::fit_mfrm_drift()} with
\code{drift_mode = "markov_hetero"} supports jointly estimating the rater
parameters. On a subset of 2,400 rosters covering six designs, vector SQUAREM
matched the original engine's estimates within tolerance and all its flags.
The original engine already uses curvature in its updates and was faster in
all six designs (SQUAREM took 1.36 to 1.77 times as long on arm64 macOS).
The planner uses the common-variance model. Recovery of small changes
depends on the roster. With ten raters and two ratings per examinee, both
solvers returned all 400 fits, yet no true drift was flagged on the 366
rosters with at least one true change of 0.30 logits or more.
See \link{drift_solver_guide} for the decision guide, boundary cases and worked example.
}
\examples{
make_rater_slopes(paste0("r", 1:4), slope_sd = 0.25)
make_centrality_thresholds(paste0("r", 1:4), c(-1.2, -0.4, 0.4, 1.2), centrality_sd = 0.30)
# Allow up to 300 EM iterations for the four-day design.
\donttest{
if (requireNamespace("mfrmr", quietly = TRUE)) {
  plan <- simulate_drift_design(daily_anchors = 4L, nsim = 1L,
                                maxit = 300L, eb_method = "em_laplace")
  plan$summary[c("DailyAnchors", "PlannedReplicates", "DriftEvaluated",
                 "DriftMaxIterations", "DriftEBMethod")]
}
}
}
