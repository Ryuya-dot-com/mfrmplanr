\name{plot.mfrmplanr_designs}
\alias{plot.mfrmplanr_designs}
\title{Visualize Planned Assignments, Shared Examinees, and Rater Workloads}
\description{Displays planned assignments, shared examinees, or rater workloads
from a rating-design comparison using color-vision-safe palettes and optional
interactive Plotly output.}
\usage{
\method{plot}{mfrmplanr_designs}(x, y = NULL,
  type = c("assignment", "shared", "workload"),
  design = names(x$designs)[1L], order = c("input", "component"),
  palette = c("okabe_ito", "viridis", "monochrome"),
  base_size = 11, interactive = FALSE, ...)
}
\arguments{
\item{x}{Result of \code{compare_rating_designs()}.}
\item{y, ...}{Unused. Additional arguments are rejected.}
\item{type}{Assignment dots, a shared-examinee matrix, or workload bars.}
\item{design}{One design name in \code{x}.}
\item{order}{\code{"input"} retains input ordering across candidates;
\code{"component"} groups the selected design's IDs by connected component.}
\item{palette}{Color-vision-safe palette matching \pkg{mfrmr} (\code{"okabe_ito"},
\code{"viridis"}, or \code{"monochrome"}).}
\item{base_size}{Base font size passed to \code{ggplot2::theme_bw()}.}
\item{interactive}{Return an interactive \pkg{plotly} widget when \code{TRUE}.}
}
\value{A \pkg{ggplot2} object (or \pkg{plotly} htmlwidget when
\code{interactive = TRUE}) with interpretation notes in
\code{attr(p, "mfrmplanr_notes")}. For two-panel topologies
(\code{"panel_share"} or \code{"anchor"}) or designs with two \code{rater_panels},
dashed panel boundaries and cross-panel bridge examinees are highlighted.}
\details{
The shared-examinee matrix counts examinees scored by each distinct pair of
raters. When no pairs share an examinee, the plot retains the rater IDs on
both axes. A message and \code{attr(p, "mfrmplanr_notes")} explain the
empty result. A single rater has no pair to compare.
Scripts with fixed abilities can link a contrast even when its raters share no
examinees; see the benchmark audit in \code{\link{compare_rating_designs}()}.

Plots omit titles, subtitles and captions by default.
On a static plot, use \code{ggplot2::labs()} to change the axis titles,
legend titles or caption for the intended audience. To translate tick or
legend entries, set labels on the corresponding scales and keep the original
IDs as the data values. Use a font with glyphs for the chosen language when
exporting. For an interactive plot, customize the static plot before
conversion with \code{plotly::ggplotly()}, or edit the widget layout.
}
\seealso{\code{\link{compare_rating_designs}}, \code{\link{plot_design_information}}}
\examples{
if (requireNamespace("ggplot2", quietly = TRUE)) {
  d <- create_rating_design(12, 4, c("Content", "Language"))
  comparison <- compare_rating_designs(list(planned = d), max_essays_per_rater = 6)
  p <- plot(comparison, order = "component")
  attr(p, "mfrmplanr_notes")
  print(p + ggplot2::labs(title = "Assignments", caption = "First session",
                          x = "Scorer", y = "Script"))
}
}
