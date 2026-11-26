\name{plot.mfrmplanr_simulation}
\alias{plot.mfrmplanr_simulation}
\title{Compare Scoring Precision and Availability Across Assignment Plans}
\description{Shows evaluated candidate points for one performance target at a
time. Separates conditional precision from availability across all planned scores.}
\usage{
\method{plot}{mfrmplanr_simulation}(x, y = NULL,
  type = c("precision", "availability", "overview", "error", "difference"),
  metric = c("person", "fair", "rater", "contrast_width",
             "person_available", "fair_available"),
  x_axis = c("design", "rating_cells"), target = NULL, contrast = NULL, ...)
}
\arguments{
\item{x}{Result from \code{simulate_rating_designs()}.}
\item{type}{Default precision plots mean replication-level RMSE or contrast
interval width. Availability plots the proportion of planned scores/intervals
provided for evaluation. Overview, error and difference provide the
report-table, Fair Average RMSE and paired Fair Average difference views.}
\item{metric}{Person scores, common-reference Fair Average, rater severity,
or severity contrast interval width. Applies to precision/availability only.
Fair requires a reference plan; contrast_width requires requested contrasts.
Person and fair use complete score sets per replication; person_available
and fair_available use the available subset, including partial-score runs.}
\item{x_axis}{Design labels for equal-workload or otherwise distinct plans;
rating_cells for planned workload. Duplicate workload values require design
labels so different assignments are not overlapped.}
\item{target}{Optional finite nonnegative horizontal reference line in the
plotted units; availability accepts values from 0 to 1. No universal target
is supplied. Applies to precision/availability only.}
\item{contrast}{Name of one stored severity contrast. May be omitted when
exactly one is stored; only used with metric = "contrast_width".}
\item{y, ...}{Unused; additional arguments are rejected.}
}
\details{
The default plot is person-score precision.
Use x_axis = "rating_cells" for workload series, and x_axis = "design"
for equal-workload comparisons. Only the evaluated candidate points are drawn;
no interpolation, optimum or minimum sample size is inferred. More workload
can accompany a different assignment topology, so a series is not necessarily
a controlled effect of workload alone.

Precision with person/fair uses complete score sets; rater requires complete
panels within each contributing replication. Use person_available or
fair_available to include partially scored replications, for example when
JML has nonfinite extreme-score estimates. These targets average
replication-level RMSEs over available persons. Their membership may change
across replications and candidates, so they do not estimate full-population
performance. The all-person default and its denominators are unchanged.
Contrast width uses provided intervals. Candidate
contributing subsets can differ. Error bars are approximate 95 percent Monte
Carlo intervals: mean plus/minus 1.96 MCSE. They quantify simulation error,
not uncertainty in an individual score or a model parameter. MCSE is NA when
fewer than two replications contribute, and then no bar is drawn. Displayed
lower limits for nonnegative metrics are truncated at zero. Missing
precision is labeled Unavailable at the baseline, not plotted as zero.

Availability counts all planned scores or intervals in the denominator,
including failed and unattempted replications. Person/FA availability includes
usable scores in partially evaluated replications. Rater availability requires
the whole panel to be evaluated, consistently with the target summary.
A zero is a genuine observed absence of usable results. No confidence bars
are drawn for availability. Availability and precision must be read together;
neither numerical readiness nor interval provision guarantees calibrated coverage.

The plotted data retain planned/evaluated replication counts, available/planned
estimate counts, workload, MCSE and availability. Inspect p$data and
attr(p, "mfrmplanr_notes") for these counts and interpretation notes. Titles
and captions are not added by default to the precision/availability views;
the returned ggplot is editable. A dashed line represents only the user's
specified target, not a recommended standard.

Overview requests a report table with workload, availability and complete-score
RMSE (Fair Average when a reference plan is present, otherwise person scores).
Error and difference require common-reference Fair Average; their bars remain
plus/minus one MCSE. Difference uses jointly complete replications and negative
values mean lower RMSE than the first candidate. Overview, error and difference
reject explicitly supplied metric, x_axis, target and contrast arguments.
Difference limits are not truncated at zero. The common-reference expected score is not necessarily
identical to FACETS Fair(M). Optional ggplot2 is required.
}
\value{An editable ggplot object with plotted values and denominators in
\code{data}; interpretation notes in \code{attr(p, "mfrmplanr_notes")}.}
\seealso{\code{\link{simulate_rating_designs}},
\code{\link{summary.mfrmplanr_simulation}}}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.3.2" &&
    requireNamespace("ggplot2", quietly = TRUE)) {
  design <- create_rating_design(24, 3, c("A", "B"))
  sim <- simulate_rating_designs(
    compare_rating_designs(list(planned = design)),
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.3, r2 = 0, r3 = 0.3),
    criterion_difficulty = c(A = -0.2, B = 0.2), nsim = 2, seed = 89)
  print(plot(sim))
  print(plot(sim, type = "availability"))
  print(plot(sim, metric = "person_available"))
  # Two replications demonstrate the API, not adequate planning precision.
}
}
