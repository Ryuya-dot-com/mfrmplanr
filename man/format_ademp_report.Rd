\name{format_ademp_report}
\alias{format_ademp_report}
\alias{print.mfrmplanr_ademp}
\title{Format an ADEMP Preregistration Protocol or Simulation Study Report}
\description{
Generates a structured Markdown document following the ADEMP simulation-study
standard (Aims, Data-generating mechanisms, Estimands, Methods, and Performance
measures) either before running Monte Carlo replications (preregistration
protocol from \code{mfrmplanr_designs}) or after simulation completes (empirical
report from \code{mfrmplanr_simulation}).
}
\usage{
format_ademp_report(x, params = NULL, methods = "MML",
                    model = c("RSM", "PCM"), mml_population = "fixed_standard_normal",
                    mml_fixed_sd = NULL, ability_mean = 0, ability_sd = 1,
                    rater_panel = c("fixed", "random"), nsim = 100L,
                    seed = NULL, bn_model = NULL, bn_risk = NULL,
                    cell_missing = 0, rater_dropout = 0, rater_anchors = NULL,
                    rater_contrasts = NULL, criterion_contrasts = NULL,
                    panel_tolerance = NULL, reference_plan = NULL,
                    bias_target = NULL, residual_pca = "none",
                    targets = list(min_usable_rate = 0.90, min_person_r2 = 0.80,
                                   max_person_rmse = NULL, max_rater_rmse = 0.20,
                                   max_fair_rmse = NULL),
                    title = NULL)

\method{print}{mfrmplanr_ademp}(x, ...)
}
\arguments{
\item{x}{An \code{mfrmplanr_designs} comparison object (pre-simulation
preregistration mode) or an \code{mfrmplanr_simulation} result (completed
simulation report mode).}
\item{params}{Optional planning parameter bundle from
\code{\link{make_planning_parameters}} used in pre-simulation mode.}
\item{methods, model, mml_population, mml_fixed_sd, ability_mean, ability_sd, rater_panel, nsim, seed, bn_model, bn_risk, cell_missing, rater_dropout, rater_anchors, rater_contrasts, criterion_contrasts, reference_plan, bias_target, residual_pca}{Planned
simulation settings used when \code{x} is an \code{mfrmplanr_designs} object.
Ignored when \code{x} is an \code{mfrmplanr_simulation} object, which reads its
stored specification and provenance directly.}
\item{panel_tolerance}{Optional nonnegative tolerance or pair of lower and upper limits containing zero in
logits passed to \code{summary(x, type = "contrasts", tolerance = ...)}.}
\item{targets}{Named list of ranking thresholds (\code{min_usable_rate},
\code{min_person_r2}, \code{max_person_rmse}, \code{max_rater_rmse},
\code{max_fair_rmse}). If omitted for a completed interactive run, the
original ranking targets are read from the saved settings. Explicit changes
are labelled as a revised ranking.}
\item{title}{Optional custom Markdown heading.}
\item{...}{Unused.}
}
\value{
A character scalar of class \code{"mfrmplanr_ademp"} containing GitHub/OSF-ready
Markdown text suitable for \code{writeLines()}.
}
\references{
Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation studies
to evaluate statistical methods. \emph{Statistics in Medicine}, 38(11),
2074--2102. \doi{10.1002/sim.8086}

Siepe, B. S., Bartoš, F., Morris, T. P., Boulesteix, A.-L., Heck, D. W., &
Pawel, S. (2024). Simulation studies for methodological research in psychology:
A standardized template for planning, preregistration, and reporting.
\emph{Psychological Methods}. \doi{10.1037/met0000695}

Schroeders, U., & Gnambs, T. (2025). Sample-size planning in item response
theory: A tutorial. \emph{Advances in Methods and Practices in Psychological
Science}. \doi{10.1177/25152459251314798}
}
\seealso{\code{\link{compare_rating_designs}}, \code{\link{simulate_rating_designs}},
\code{\link{summary.mfrmplanr_simulation}}}
\examples{
grid <- create_candidate_grid(c(30, 60), 6, c("Content", "Language"))
params <- make_planning_parameters(grid, n_cat = 5)
protocol <- format_ademp_report(grid, params = params, methods = c("MML", "CML"),
                                nsim = 50, seed = 2026)
cat(substr(protocol, 1, 400), "\n")
}
