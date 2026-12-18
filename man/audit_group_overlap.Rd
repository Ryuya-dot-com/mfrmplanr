\name{audit_group_overlap}
\alias{audit_group_overlap}
\title{Check whether two groups share rating plans before scoring}
\usage{
audit_group_overlap(designs, person_groups, reference, focal)
}
\arguments{
  \item{designs}{A result from \code{\link{compare_rating_designs}}.
  Supply assignment facets only when creating the designs. Keep scores
  and group membership outside the design tables.}
  \item{person_groups}{A data frame with one row per \code{Person} and a
  \code{Group} column. Every person in every design must have a group.
  Extra roster members are allowed. IDs and labels are trimmed and must
  be nonmissing and nonblank.}
  \item{reference, focal}{Two distinct labels present in the roster.
  Only these groups enter counts. Other groups may be present.}
}
\description{
Count planned rating cells and distinct people per rater and group.
Identify people whose full plan occurs in the other group. Count people
shared by each pair of raters within each group. No scores are required.
}
\details{
A person's plan is the set of all assigned combinations of rater and
context facets, including criteria, tasks or occasions if supplied.
A counterpart is any person in the other group with exactly the same
set. Each person counts once per rater even if several counterparts exist.
A shared plan can cover only part of the roster.

In contrast, two raters share a person if both rate that ID, even on
different criteria. A connected design can lack common plans. Counts
refer to the supplied assignments. Use a separate group for benchmark
scripts outside the two populations. Fixed abilities do not change this
descriptive audit.

For Mantel-Haenszel screening that matches on the full plan and total,
the counterpart counts bound the number of people who could match
\emph{if the assignments are realized unchanged}. After omissions,
recompute the audit on the retained cells. Equal totals and variation
within shared strata still require scores. The audit does not estimate
a group effect, test availability, power or the best assignment.
}
\value{
A list of two data frames.
\describe{
  \item{\code{by_rater}}{One row per design and rater present in that design.
  \code{PersonsRef} and \code{PersonsFocal} count distinct IDs.
  \code{ObsRef} and \code{ObsFocal} count planned ratings.
  \code{WithCounterpartRef} and \code{WithCounterpartFocal} count people
  with a counterpart. \code{SharedPlans} counts distinct plans present in
  both groups for that rater. \code{Status} distinguishes
  \code{neither_group}, \code{one_group_only}, \code{no_common_plan},
  \code{some_have_counterpart} and \code{all_have_counterpart}.
  The last status means every assigned person in the selected groups has
  a counterpart. Group sizes can differ. \code{NextCheck} suggests what
  to inspect.}
  \item{\code{shared}}{One row per design, selected group and unordered
  rater pair with at least one shared person. \code{SharedPersons}
  counts distinct IDs. Pairs with zero shared people are omitted.}
}
}
\examples{
roster <- data.frame(Person = 1:4, Group = c("A", "A", "B", "B"))
cells <- expand.grid(Person = 1:4, Rater = c("R1", "R2"),
                     Criterion = c("Content", "Style"))
gap <- with(cells, Person > 2 & Rater == "R1" & Criterion == "Style")
plans <- compare_rating_designs(list(partial = cells[!gap, ], full = cells))
audit <- audit_group_overlap(plans, roster, reference = "A", focal = "B")
audit$by_rater
audit$shared
}
\seealso{\code{\link{audit_scoring_progress}}, \code{\link{compare_rating_designs}}}
