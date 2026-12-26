\name{screen_candidate_designs}
\alias{screen_candidate_designs}
\alias{print.mfrmplanr_screen}
\alias{summary.mfrmplanr_screen}
\alias{estimate_halo_design_effect}
\title{Analytical Expected-Information Design Screening and Halo Design-Effect Estimation}
\description{
\code{screen_candidate_designs()} computes fast expected Fisher and Schur-complement
conditional/marginal information approximations across candidate rating assignments,
predicting examinee reliability, rater RMSE, extreme-score usability, panel contrast SEs,
three-zone equivalence probabilities, and local bias-detection power prior to running
Monte Carlo calibrations. \code{estimate_halo_design_effect()} estimates the within-performance
halo correlation and Kish design effect from observed or simulated multi-criterion ratings.
}
\usage{
screen_candidate_designs(comparison,
                         params = NULL,
                         thresholds = NULL,
                         rater_severity = NULL,
                         criterion_difficulty = NULL,
                         facet_effects = NULL,
                         step_facet = NULL,
                         ability_mean = NULL,
                         ability_sd = 1,
                         rating_min = NULL,
                         model = NULL,
                         method = c("MML", "CML", "JML_jeffreys", "JML"),
                         rater_anchors = NULL,
                         rater_contrasts = NULL,
                         criterion_contrasts = NULL,
                         contrast_tolerance = NULL,
                         bias_target = NULL,
                         interval_level = 0.95,
                         quad_points = 21L,
                         min_usable_rate = 0.90,
                         min_person_r2 = NULL,
                         max_person_rmse = NULL,
                         max_rater_rmse = NULL,
                         top_k = NULL)

\method{print}{mfrmplanr_screen}(x, digits = 3L, ...)

\method{summary}{mfrmplanr_screen}(object, ...)

estimate_halo_design_effect(design, scores, context_col = "Criterion")
}
\arguments{
  \item{comparison}{An \code{"mfrmplanr_designs"} object from \code{\link{compare_rating_designs}}
  or \code{\link{create_candidate_grid}}.}
  \item{params}{Optional parameter bundle from \code{\link{make_planning_parameters}}.}
  \item{thresholds, rater_severity, criterion_difficulty, facet_effects, step_facet, ability_mean, ability_sd, rating_min, model}{Generating parameters matching \code{\link{simulate_rating_designs}}; default to entries of \code{params} when supplied.}
  \item{method}{Character vector of estimators (\code{"MML"}, \code{"CML"}, \code{"JML_jeffreys"}, \code{"JML"}).}
  \item{rater_anchors, rater_contrasts, criterion_contrasts, bias_target, interval_level}{Optional anchor, contrast, and bias-target specifications.}
  \item{contrast_tolerance}{Optional nonnegative equivalence margin in logits for analytical three-zone probabilities.}
  \item{quad_points}{Number of Gauss-Hermite quadrature nodes (default \code{21L}).}
  \item{min_usable_rate, min_person_r2, max_person_rmse, max_rater_rmse}{Optional screening thresholds.}
  \item{top_k}{Optional integer retaining the top \code{top_k} base designs in \code{$filtered_comparison}.}
  \item{x, object}{An \code{"mfrmplanr_screen"} object.}
  \item{digits}{Number of decimal digits to print.}
  \item{...}{Unused additional arguments.}
  \item{design}{Data frame containing \code{Person}, \code{Rater}, and \code{context_col}.}
  \item{scores}{Numeric vector of observed or simulated ratings aligned with \code{design}.}
  \item{context_col}{Name of the multi-criterion column within each performance (default \code{"Criterion"}).}
}
\details{
Contrast support is checked with normalized weights after profiling out
person effects, also for MML. The original weight units determine the
standard error. Population assumptions alone do not qualify a comparison.
}
\value{
\code{screen_candidate_designs()} returns an object of class \code{"mfrmplanr_screen"}
containing \code{table}, \code{selected_designs}, \code{filtered_comparison}, and \code{settings}.
\code{estimate_halo_design_effect()} returns a list with \code{n_criteria}, \code{var_error},
\code{var_halo}, \code{halo_icc}, and \code{deff}.
}
\examples{
grid <- create_candidate_grid(
  n_examinees = c(30L, 60L), n_raters = 6L,
  criteria = c("Cr01", "Cr02", "Cr03"),
  topology = "spiral", raters_per_examinee = 2L
)
pr <- make_planning_parameters(grid, n_cat = 5L, seed = 2026L)
screen_candidate_designs(grid, params = pr, min_person_r2 = 0.80, top_k = 1L)
}
