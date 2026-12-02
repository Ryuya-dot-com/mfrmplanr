\name{launch_planner}
\alias{launch_planner}
\alias{make_planning_parameters}
\title{Launch the Interactive Planner and Construct Exact-SD Planning Parameters}
\description{
\code{launch_planner()} opens the bundled Shiny application uniting multi-facet
candidate grid building, algebraic connectivity and Bayesian network operational
risk forecasts, \pkg{mfrmr} theoretical and diagnostic visualizations, Monte Carlo
estimator comparisons with \eqn{\pm 1.96} MCSE intervals, assignment roster CSV
exports, and self-contained \pkg{mfrmplanr} R script generation.

\code{make_planning_parameters()} generates centered normal-quantile rater and
context-facet effect vectors normalized to the exact requested sample standard
deviations, alongside RSM or PCM step thresholds.
}
\usage{
launch_planner(...)

make_planning_parameters(comparison, n_cat = 5L, model = c("RSM", "PCM"),
                         step_facet = NULL, rater_sd = 0.40,
                         facet_sds = NULL, step_span = 2.4,
                         rating_min = 1L, seed = 2026L)
}
\arguments{
\item{...}{Arguments passed to \code{shiny::runApp()} (such as
\code{launch.browser}, \code{port}, or \code{host}).}
\item{comparison}{An \code{mfrmplanr_designs} object.}
\item{n_cat}{Number of ordered rating categories (integer \eqn{\ge 2}).}
\item{model}{Rating scale (\code{"RSM"}) or partial credit (\code{"PCM"}) model.}
\item{step_facet}{Optional facet name owning separate step thresholds under PCM.}
\item{rater_sd}{Exact sample standard deviation (logits) of generated rater severities.}
\item{facet_sds}{Optional named numeric vector of exact sample standard
deviations (logits) for context facets.}
\item{step_span}{Logit span from lowest to highest base step threshold.}
\item{rating_min}{Lowest integer score category.}
\item{seed}{Integer seed used only when jittering PCM step thresholds.}
}
\value{
\code{launch_planner()} returns the result of \code{shiny::runApp()}.
\code{make_planning_parameters()} returns a named list containing
\code{thresholds}, \code{rater_severity}, \code{criterion_difficulty},
\code{facet_effects}, \code{step_facet}, and \code{rating_min}.
}
\seealso{\code{\link{create_candidate_grid}}, \code{\link{simulate_rating_designs}}}
\examples{
grid <- create_candidate_grid(c(30, 60), 6, c("Content", "Language"))
params <- make_planning_parameters(grid, n_cat = 5, rater_sd = 0.40,
                                   facet_sds = c(Criterion = 0.25))
sd(params$rater_severity)  # 0.40
if (interactive()) {
  launch_planner()
}
}
