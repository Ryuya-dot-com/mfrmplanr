\name{plot.mfrmplanr_designs}
\alias{plot.mfrmplanr_designs}
\title{Visualize Planned Assignments and Shared Examinees}
\description{Displays planned assignments, shared examinees, or rater workloads
from a rating-design comparison without fitting a measurement model.}
\usage{
\method{plot}{mfrmplanr_designs}(x, y = NULL,
  type = c("assignment", "shared", "workload"),
  design = names(x$designs)[1L], order = c("input", "component"), ...)
}
\arguments{
\item{x}{Result of \code{compare_rating_designs()}.}
\item{y, ...}{Unused. Additional arguments are rejected.}
\item{type}{Assignment dots, a shared-examinee matrix, or workload bars.}
\item{design}{One design name. Only that design is plotted.}
\item{order}{\code{"input"} retains first-design examinee order and the union
of rater IDs in input order, for comparison across candidates.
\code{"component"} groups the selected design's observed IDs by connected
component; positions can then differ between candidates.}
}
\value{A \pkg{ggplot2} object. Its \code{data} contains plotted values and
\code{attr(p, "mfrmplanr_notes")} contains interpretation notes. Titles and
notes are not drawn automatically. Use standard ggplot additions to customize.}
\details{
Assignment dots represent distinct examinee--rater pairs. Complete and partial
rubrics have different colours and shapes. A partial rubric lacks at least one
criterion present elsewhere in the design. Blank cells are unassigned.
Shared-examinee counts exclude repeated criteria and diagonal cells; off-diagonal
blanks represent zero shared examinees. Both halves of the symmetric matrix are
shown. Shared examinees need not have matching criteria for both raters.
Workloads count distinct examinees, including partial rubrics. A dashed line
shows the workload limit if supplied to the comparison.

Input ordering includes IDs belonging only to other candidate panels; empty
columns for those IDs do not indicate unassigned members of the selected panel.
Large designs may require a larger output image or suppressed axis labels.
Assignment plots retain only observed pairs rather than constructing a dense
examinee-by-rater table. Shared matrices enumerate rater pairs per examinee and
can be expensive when many raters score every examinee.
Connectivity and shared counts do not establish measurement precision,
identifiability, or robustness to missing ratings.
}
\seealso{\code{\link{compare_rating_designs}}, \code{\link{create_rating_design}}}
\examples{
if (requireNamespace("ggplot2", quietly = TRUE)) {
  d <- create_rating_design(12, 4, c("Content", "Language"))
  comparison <- compare_rating_designs(list(planned = d), max_essays_per_rater = 6)
  p <- plot(comparison, order = "component")
  print(p)
  attr(p, "mfrmplanr_notes")
}
}
