\name{project_incomplete_dstudy}
\alias{project_incomplete_dstudy}
\alias{plan_intervention_power}
\alias{print.mfrmplanr_intervention_power}
\title{Prospective Incomplete-Design Multivariate D-Studies and Intervention Power}
\description{
\code{project_incomplete_dstudy()} projects univariate or multivariate composite
Generalizability (\code{G}) and Dependability (\code{Phi}) coefficients across
balanced or incomplete (spiral, anchor, multi-panel) candidate rosters, separating
raw observed-score error from MFRM-calibrated linking error and task-specificity ceilings.
\code{plan_intervention_power()} plans sample sizes, task counts, rater depth, and
cross-panel bridges for downstream two-group or paired pre-post comparisons.
}
\usage{
project_incomplete_dstudy(comparison,
                          var_person = 1.0,
                          var_task = 0.10,
                          var_rater = 0.20,
                          var_person_task = 0.30,
                          var_person_rater = 0.15,
                          var_task_rater = 0.05,
                          var_residual = 0.40,
                          task_col = "Task",
                          criterion_col = "Criterion",
                          weights = NULL)

plan_intervention_power(n_per_group = c(30L, 60L, 120L),
                        effect_size = 0.50,
                        design_type = c("two_group", "paired_pre_post"),
                        n_raters = 6L,
                        raters_per_examinee = 2L,
                        n_tasks = 1L,
                        n_criteria = 4L,
                        n_cat = 5L,
                        ability_sd = 1.0,
                        pre_post_cor = 0.70,
                        sd_person_task = 0.0,
                        sd_person_rater = 0.0,
                        sd_rater = 0.40,
                        panel_confounded = FALSE,
                        bridge_examinees = 0L,
                        alpha = 0.05,
                        target_power = 0.80,
                        nsim = 0L,
                        seed = 2026L)

\method{print}{mfrmplanr_intervention_power}(x, digits = 3L, ...)
}
\arguments{
  \item{comparison}{An \code{"mfrmplanr_designs"} object or single design \code{data.frame}.}
  \item{var_person, var_task, var_rater, var_person_task, var_person_rater, var_task_rater, var_residual}{Nonnegative scalar variance components, per-criterion vectors, or \code{C x C} criterion covariance matrices. Named inputs are aligned by criterion ID.}
  \item{task_col, criterion_col}{Column names identifying Task and Criterion facets when present.}
  \item{weights}{Optional numeric vector of composite criterion weights.}
  \item{n_per_group}{Integer vector of examinee counts per group (or total paired examinees for \code{"paired_pre_post"}).}
  \item{effect_size}{True standardized intervention effect size (Cohen's \eqn{d} in true \code{ability_sd} units).}
  \item{design_type}{Study comparison structure (\code{"two_group"} or \code{"paired_pre_post"}).}
  \item{n_raters, raters_per_examinee, n_tasks, n_criteria, n_cat}{Assessment structure counts.}
  \item{ability_sd, pre_post_cor, sd_person_task, sd_person_rater, sd_rater}{Generating SDs and pre-post latent correlation.}
  \item{panel_confounded}{Logical; \code{TRUE} when groups or waves are scored by distinct rater panels linked only through \code{bridge_examinees}.}
  \item{bridge_examinees}{Integer vector of cross-panel shared examinee counts when \code{panel_confounded = TRUE}.}
  \item{alpha, target_power}{Two-sided significance level and target statistical power.}
  \item{nsim, seed}{Optional Monte Carlo replication count (\code{0L} for instant analytical calculation) and integer seed. Positive replication counts require two independent groups.}
  \item{x}{An \code{"mfrmplanr_intervention_power"} object.}
  \item{digits}{Decimal digits to print.}
  \item{...}{Unused additional arguments.}
}
\value{
\code{project_incomplete_dstudy()} returns a \code{data.frame} of class \code{"mfrmplanr_dstudy"}. \code{MissingCompositePersons} counts examinees without at least one nonzero-weight criterion. For these designs error projections and reliability coefficients are withheld.
\code{plan_intervention_power()} returns an \code{"mfrmplanr_intervention_power"} object
containing analytical variance decompositions, power, minimum required \code{NPerGroup} under the same two-sided noncentral t calculation and panel allocation rule,
and optional Monte Carlo comparisons of two-stage EAP/FairM tests vs. one-stage MML latent regression. Analytical power approximates a latent group contrast under the specified variance decomposition. The two-stage tests on estimated scores have their own simulated rejection rates.
RequestedBridgeExaminees and RequestedRaters record inputs. BridgeExaminees
and Raters describe the current allocation, and BridgeAtRequiredN uses the
required sample size. The \code{monte_carlo_runs} table retains each method,
condition, replicate, p-value and status. \code{monte_carlo_counts} gives
planned, attempted, converged, ready, testable and rejected counts. Conditional
power uses testable runs. RejectedPerPlanned includes all scheduled draws.
The settings include the seed used for the complete grid.
}
\examples{
grid <- create_candidate_grid(
  n_examinees = 40L, n_raters = 6L, criteria = c("Cr01", "Cr02"),
  extra_facets = list(Task = c("T01", "T02")), topology = "spiral"
)
project_incomplete_dstudy(grid, var_person_task = 0.35)
plan_intervention_power(n_per_group = c(40L, 80L), effect_size = 0.5,
                        n_tasks = c(1L, 2L), sd_person_task = 0.4)
}
