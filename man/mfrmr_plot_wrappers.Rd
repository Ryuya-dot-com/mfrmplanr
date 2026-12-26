\name{plot_design_information}
\alias{plot_design_information}
\alias{fit_design_replicate}
\alias{plot_representative_fit}
\title{Wrapper Visualizations Delegating to mfrmr}
\description{
Computes and plots theoretical test information, conditional standard errors,
and category probability curves for a planned assignment, or replays a simulated
replicate to render Wright maps, pathway plots, sensitivity curves, and D-Study
frontiers directly via \pkg{mfrmr}.
}
\usage{
plot_design_information(comparison, design = NULL, fit = NULL,
                        thresholds = NULL, rater_severity = NULL,
                        criterion_difficulty = NULL, facet_effects = NULL,
                        model = c("RSM", "PCM"), step_facet = NULL,
                        rating_min = 0L,
                        type = c("information", "ccc", "level_information"),
                        theta_range = c(-4, 4), theta_points = 201L,
                        palette = c("okabe_ito", "viridis", "monochrome"),
                        base_size = 11, interactive = FALSE, ..., by = NULL)

fit_design_replicate(simulation, design = NULL, replicate = 1L)

plot_representative_fit(x, design = NULL, replicate = 1L,
                        type = c("wright", "pathway", "raters", "steps",
                                 "category_curves", "persons", "person_fit",
                                 "residual_qq", "qc", "fit_sensitivity",
                                 "cut_sensitivity", "dstudy_frontier"),
                        d_study_grid = NULL,
                        palette = c("okabe_ito", "viridis", "monochrome"),
                        base_size = 11, interactive = FALSE, ...)
}
\arguments{
\item{comparison}{Result of \code{compare_rating_designs()}.}
\item{design}{Candidate design name.}
\item{fit}{Optional pilot \code{mfrm_fit} calibration.}
\item{thresholds, rater_severity, criterion_difficulty, facet_effects, model, step_facet, rating_min}{Planning parameters used to construct an exact theoretical calibration when \code{fit} is omitted.}
\item{type}{Plot view passed to \pkg{mfrmr}.}
\item{by}{Optional facet name such as \code{"Rater"} or \code{"Criterion"}.
Requires a version of \pkg{mfrmr} supporting \code{compute_information(by = ...)}.
With \code{type = "level_information"}, show each level's contribution.
With \code{"ccc"}, show its exposure-weighted category probabilities.
The theoretical design uses average exposure per person. A pilot fit uses
the first planned person's assignment.}
\item{theta_range, theta_points}{Ability grid passed to \code{mfrmr::compute_information()}.}
\item{simulation}{Result of \code{simulate_rating_designs()}.}
\item{replicate}{Recorded integer replicate ID to replay. An excluded design or replication with no attempted calibration reports its original exclusion reason.}
\item{x}{An \code{mfrmplanr_simulation} or fitted \code{mfrm_fit} or \code{mfrm_testlet} object.}
\item{d_study_grid}{Optional allocation grid when \code{type = "dstudy_frontier"}.}
\item{palette, base_size, interactive}{Visual theme and optional \pkg{plotly} conversion.}
\item{...}{Additional arguments forwarded to \pkg{mfrmr}'s \code{plot()} method.}
}
\value{
\code{fit_design_replicate()} replays the original calibration, including complete criterion bundles, testlet population constraints and the preceding score columns used for a batch warm start. It returns an \code{mfrm_fit} or, for hierarchical MML, an \code{mfrm_testlet}. Testlet plots support \code{"wright"} and \code{"persons"}.
\code{plot_design_information()} and \code{plot_representative_fit()} return a
\pkg{ggplot2} object or, when \code{interactive = TRUE}, a \pkg{plotly} widget.
Titles, subtitles and captions are omitted by default. Read the notes
with \code{attr(p, "mfrmplanr_notes")}. Add your own labels with
\code{p + ggplot2::labs(title = "Study 1", caption = "First session")}
or edit an interactive widget with \code{plotly::layout()}.
Rendering keeps the original widget editable in R. The browser receives
the plotted values and hover labels with evaluated R formulas omitted.
Save the widget with \code{saveRDS()} to resume editing in R.
For D-study frontiers, the widget retains the targets and allocation
labels supplied by the installed engine. A label at the first rating
count meeting a target describes a projection for the evaluated plans.
It does not guarantee the same precision with a future sample.
}
\seealso{\code{\link{compare_rating_designs}}, \code{\link{simulate_rating_designs}}}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.7" &&
    requireNamespace("ggplot2", quietly = TRUE)) {
  d <- create_rating_design(24, 3, c("A", "B"))
  comp <- compare_rating_designs(list(planned = d))
  p <- plot_design_information(comp, thresholds = c(-1, 0, 1),
                               rater_severity = c(r1 = -0.3, r2 = 0, r3 = 0.3),
                               criterion_difficulty = c(A = -0.2, B = 0.2))
  print(p)
}
}
