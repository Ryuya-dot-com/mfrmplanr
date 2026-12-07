\name{plot.mfrmplanr_simulation}
\alias{plot.mfrmplanr_simulation}
\title{Compare Scoring Precision and Availability Across Assignment Plans}
\description{Shows evaluated candidate points for one performance target at a
time, separating conditional precision from availability across all planned scores.}
\usage{
\method{plot}{mfrmplanr_simulation}(x, y = NULL,
  type = c("precision", "availability", "overview", "error", "difference", "contrasts"),
  metric = c("person", "fair", "rater", "contrast_width", "contrast_half_width",
             "person_available", "fair_available",
             "person_r2", "scale_ratio"),
  x_axis = c("design", "rating_cells"), target = NULL, contrast = NULL,
  tolerance = NULL,
  palette = c("okabe_ito", "viridis", "monochrome"),
  base_size = 11, interactive = FALSE, ...)
}
\arguments{
\item{x}{Result from \code{simulate_rating_designs()}.}
\item{type}{Precision, availability, overview report table, Fair Average error,
paired Fair Average difference, or three-zone facet contrast summary
(\code{"contrasts"}).}
\item{metric}{Evaluation metric for precision/availability plots: person RMSE,
Fair Average RMSE, rater severity RMSE, facet contrast interval width or half-width, available-subset
person/Fair RMSE, true-score squared correlation (\code{"person_r2"}), or
structural facet scale ratio (\code{"scale_ratio"}).}
\item{x_axis}{Design labels or planned rating-cell counts.}
\item{target}{Optional horizontal reference line in the plotted units.}
\item{contrast}{Name of one stored facet contrast when
using full or half interval width or \code{type = "contrasts"}.}
\item{tolerance}{Optional nonnegative practical-equivalence tolerance in logits
for \code{type = "contrasts"} (defaults to \code{0.30}).}
\item{palette}{Color-vision-safe palette (\code{"okabe_ito"}, \code{"viridis"},
or \code{"monochrome"}).}
\item{base_size}{Base font size for ggplot theme.}
\item{interactive}{Return an interactive \pkg{plotly} widget when \code{TRUE}.}
\item{y, ...}{Unused; additional arguments are rejected.}
}
\value{An editable \pkg{ggplot2} object (or \pkg{plotly} widget when
\code{interactive = TRUE}) with plotted values in \code{data} and notes in
\code{attr(p, "mfrmplanr_notes")}.}
\details{Figures omit titles, subtitles and captions by default. Add them to
a static plot with \code{p + ggplot2::labs(title = "Assignment comparison")}.
The overview notes include simulation settings and paired comparisons.
For Fair Average error and difference plots, bars extend one Monte Carlo SE
on either side of the estimate.}
\seealso{\code{\link{simulate_rating_designs}}, \code{\link{plot_representative_fit}}}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0" &&
    requireNamespace("ggplot2", quietly = TRUE)) {
  design <- create_rating_design(24, 3, c("A", "B"))
  sim <- simulate_rating_designs(
    compare_rating_designs(list(planned = design)),
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.3, r2 = 0, r3 = 0.3),
    criterion_difficulty = c(A = -0.2, B = 0.2), nsim = 2, seed = 89)
  print(plot(sim))
}
}
