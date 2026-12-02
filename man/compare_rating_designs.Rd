\name{compare_rating_designs}
\alias{compare_rating_designs}
\alias{print.mfrmplanr_designs}
\alias{summary.mfrmplanr_designs}
\title{Compare Planned Rating Assignments Across Two or More Facets}
\description{
Checks scoring workload, examinee overlap, connected components, and algebraic
connectivity (Fiedler value) before scores are collected.
}
\usage{
compare_rating_designs(designs, budget = NULL,
                       max_essays_per_rater = NULL,
                       allow_varying_people = FALSE,
                       network = TRUE,
                       rater_panels = NULL)

\method{summary}{mfrmplanr_designs}(object, ...)

\method{print}{mfrmplanr_designs}(x, ..., row.names = FALSE)
}
\arguments{
  \item{designs}{Named list of data frames with one row per planned rating cell,
  columns \code{Person} and \code{Rater}, and zero or more shared context-facet
  columns (such as \code{Criterion}, \code{Task}, \code{Occasion}).}
  \item{budget}{Optional upper limit on planned rating cells (rows).}
  \item{max_essays_per_rater}{Optional upper limit on distinct essays assigned
  to an individual rater.}
  \item{allow_varying_people}{Allow candidate designs to cover different
  examinee cohorts (for example, sample-size sweeps \code{P = 30, 60, 90})?}
  \item{network}{Compute the bipartite Laplacian Fiedler value measuring
  algebraic connectivity?}
  \item{rater_panels}{Optional named character vector mapping rater IDs to panel
  labels to compute effective resistance between rater panels via \pkg{mfrmr}.}
  \item{object, x}{Result of \code{compare_rating_designs()}.}
  \item{...}{Arguments passed to data-frame printing by \code{print()}.}
  \item{row.names}{Whether to print row names.}
}
\value{
  An object of class \code{mfrmplanr_designs} containing \code{overview},
  \code{designs}, \code{audits}, and declared facet names.
}
\seealso{\code{\link{create_rating_design}}, \code{\link{simulate_rating_designs}}}
\examples{
linked <- expand.grid(Person = c("e1", "e2"), Rater = c("r1", "r2"),
                      Criterion = c("Content", "Delivery"))
split <- linked[c(1, 4, 5, 8), ]
comparison <- compare_rating_designs(list(linked = linked, split = split),
                                     budget = 8, max_essays_per_rater = 2)
summary(comparison)
}
