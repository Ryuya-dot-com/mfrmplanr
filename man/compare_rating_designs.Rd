\name{compare_rating_designs}
\alias{compare_rating_designs}
\alias{print.mfrmplanr_designs}
\alias{summary.mfrmplanr_designs}
\title{Compare Planned Rating Assignments}
\description{
Checks scoring workload and whether raters are linked through shared
examinees before scores are collected.
}
\usage{
compare_rating_designs(designs, budget = NULL, max_essays_per_rater = NULL)

\method{summary}{mfrmplanr_designs}(object, ...)

\method{print}{mfrmplanr_designs}(x, ..., row.names = FALSE)
}
\arguments{
  \item{designs}{Named list of data frames with one row per planned rating cell
  and columns \code{Person}, \code{Rater}, and \code{Criterion}. Each person
  represents one essay or performance. The designs must cover the same
  persons and criteria and may use different rater panels.}
  \item{budget}{Optional upper limit on planned rating cells (rows).}
  \item{max_essays_per_rater}{Optional upper limit on distinct essays assigned
  to an individual rater.}
  \item{object, x}{Result of \code{compare_rating_designs()}.}
  \item{...}{Arguments passed to printing a data frame for \code{print()}.
  Unused by \code{summary()}.}
  \item{row.names}{Whether to print row names.}
}
\details{
  One essay assignment is a distinct \code{Person}--\code{Rater} pair.
  A shared essay has two or more planned raters. An incomplete assignment
  has fewer than the full set of criteria.

  The components are those of a bipartite graph with persons and raters as
  vertices and essay assignments as edges. Raters in separate components
  have no shared-examinee path. Using the same rubric in separate components
  does not create a path. A single component indicates a structural link
  under the planned assignments. Strength of that link and the precision of
  a particular calibration still depend on the allocation and the scores.
  Only IDs present in the submitted rows can enter the audit.
}
\value{
  An object of class \code{mfrmplanr_designs}. Its \code{overview} gives one
  row per design with workload, overlap, component counts and limit checks.
  Checks for an unspecified limit are \code{NA}. \code{audits} provides a
  named list of per-design \code{raters} and \code{examinees} tables with
  matching component labels. \code{designs} contains the three ID columns
  converted to trimmed character vectors, in the original row order. These
  tables can be passed as \code{expected_design} to
  \code{mfrmr::mfrm_analysis()} when the ratings have been collected.
  \code{summary()} returns the overview data frame.
}
\seealso{\code{\link{simulate_rating_designs}}}
\examples{
linked <- expand.grid(Person = c("e1", "e2"), Rater = c("r1", "r2"),
                      Criterion = c("Content", "Delivery"))
split <- linked[c(1, 4, 5, 8), ]
comparison <- compare_rating_designs(list(linked = linked, split = split),
                                     budget = 8, max_essays_per_rater = 2)
summary(comparison)
comparison$audits$split$raters
}
