\name{create_rating_design}
\alias{create_rating_design}
\title{Create a Balanced Rating Assignment}
\description{
Creates a complete-rubric assignment from panel sizes and workload constraints,
with optional connectivity through shared examinees.
}
\usage{
create_rating_design(n_examinees, n_raters, criteria,
                     raters_per_examinee = 2L,
                     max_essays_per_rater = NULL,
                     budget = NULL, connected = TRUE)
}
\arguments{
\item{n_examinees, n_raters}{Positive whole numbers. Every requested examinee
and rater must receive an assignment. One examinee represents one essay or performance.}
\item{criteria}{Unique nonblank character IDs for the rubric criteria.}
\item{raters_per_examinee}{Positive whole number of distinct raters per examinee.}
\item{max_essays_per_rater}{Optional nonnegative whole-number limit on distinct
examinees assigned to each rater.}
\item{budget}{Optional nonnegative whole-number limit on rating cells, not money.}
\item{connected}{Require a connected bipartite examinee--rater graph? If
\code{FALSE}, connectivity is not enforced and may still occur.}
}
\details{
For \eqn{P} examinees, \eqn{R} raters, \eqn{C} criteria, and \eqn{k} raters per
examinee, the design has \eqn{Pk} essay assignments and \eqn{PkC} rating cells.
Each assigned rater scores all criteria. Workloads differ by at most one essay;
the maximum is \eqn{\lceil Pk/R \rceil}. All raters are used, so \eqn{Pk \ge R}
is required. Connected designs additionally require \eqn{P(k-1) \ge R-1}.
Infeasible requests produce an error instead of silently changing panel sizes,
workloads, or connectivity requirements.

Construction is deterministic: cyclic allocation balances workloads, then
edge swaps join separate components while preserving each person's number of
raters and each rater's workload. This is a feasible assignment, not an
optimization of precision or robustness to missing ratings. Connectivity alone
does not guarantee identification of every model parameter or usable inference.
The function does not model scheduling, self-rating exclusions, group
restrictions, or different numbers of criteria across assignments. Rater IDs
are allocation slots; assigning real people to them is a separate decision.
}
\value{
A data frame with character columns \code{Person}, \code{Rater}, and
\code{Criterion}, and one row per rating cell. Person IDs are \code{p1},
\code{p2}, etc.; rater IDs are \code{r1}, \code{r2}, etc. Pass named lists of
these tables to \code{compare_rating_designs()}, then use
\code{simulate_rating_designs()} to evaluate explicit measurement scenarios.
}
\seealso{\code{\link{compare_rating_designs}}, \code{\link{simulate_rating_designs}}}
\examples{
criteria <- c("Content", "Organization", "Language")
thirty <- create_rating_design(120, 30, criteria,
                              max_essays_per_rater = 8, budget = 720)
ten <- create_rating_design(120, 10, criteria,
                           max_essays_per_rater = 24, budget = 720)
summary(compare_rating_designs(list(thirty = thirty, ten = ten)))
}
