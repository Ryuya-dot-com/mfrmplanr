\name{create_rating_design}
\alias{create_rating_design}
\alias{create_candidate_grid}
\title{Create Balanced, Spiral, Anchor, or Multi-Facet Rating Assignments}
\description{
Creates complete-rubric scoring assignments across two or more facets from panel
sizes, rater-linking topologies, and workload constraints, or expands candidate
sample-size and linking grids for side-by-side comparison.
}
\usage{
create_rating_design(n_examinees, n_raters, criteria = NULL,
                     raters_per_examinee = 2L,
                     max_essays_per_rater = NULL,
                     budget = NULL, connected = TRUE,
                     extra_facets = NULL,
                     topology = c("balanced", "spiral", "anchor",
                                  "panel_share", "crossed"),
                     anchor_examinees = NULL)

create_candidate_grid(n_examinees, n_raters, criteria = NULL,
                      extra_facets = NULL,
                      topology = c("spiral", "balanced", "anchor",
                                   "panel_share", "crossed"),
                      raters_per_examinee = 2L,
                      anchor_examinees = 6L,
                      budget = NULL,
                      max_essays_per_rater = NULL,
                      connected = NULL,
                      network = TRUE,
                      rater_panels = NULL, person_anchors = NULL,
                      rater_contrasts = NULL)
}
\arguments{
\item{n_examinees, n_raters}{Positive whole numbers (scalar for
\code{create_rating_design()}; integer vector allowed for
\code{create_candidate_grid()}).}
\item{criteria}{Optional unique nonblank character IDs for rubric criteria.
Leave \code{NULL} for a holistic 2-facet (\code{Person} by \code{Rater}) design
or when specifying custom facets in \code{extra_facets}.}
\item{raters_per_examinee}{Positive whole number(s) of distinct raters per examinee.}
\item{max_essays_per_rater}{Optional nonnegative whole-number limit on distinct
examinees assigned to each rater.}
\item{budget}{Optional nonnegative whole-number limit on rating cells.}
\item{connected}{Require a connected bipartite examinee--rater graph? In
\code{create_candidate_grid()}, \code{NULL} infers feasibility per candidate.}
\item{extra_facets}{Optional named list of character ID vectors defining
additional context facets (for example, \code{list(Task = c("T1", "T2"),
Occasion = c("O1", "O2"))}).}
\item{topology}{Rater-linking layout: degree-balanced forest joining
(\code{"balanced"}), cyclic spiral rotation (\code{"spiral"}), two rater panels
bridged by common examinees scored by every rater (\code{"anchor"}), two rater
panels reallocating \code{anchor_examinees} double- or multi-marked examinees
across panels at a fixed per-examinee rating budget (\code{"panel_share"}), or
fully crossed (\code{"crossed"}).}
\item{anchor_examinees}{Nonnegative whole number(s) of shared cross-panel
examinees when \code{topology} is \code{"anchor"} or \code{"panel_share"}.}
\item{network, rater_panels, person_anchors, rater_contrasts}{Passed to \code{compare_rating_designs()} by
\code{create_candidate_grid()}.}
}
\value{
\code{create_rating_design()} returns a data frame with \code{Person},
\code{Rater}, and any declared context facet columns.
\code{create_candidate_grid()} returns an \code{mfrmplanr_designs} comparison
object ready for \code{summary()}, \code{plot()}, \code{predict_design_risk()},
and \code{simulate_rating_designs()}. A mixed grid reports skipped combinations
in \code{excluded_grid} with the requested counts and reason. If every
candidate fails, construction stops. Requested counts are never silently
reduced to fit the total number of raters or examinees.
}
\seealso{\code{\link{compare_rating_designs}}, \code{\link{simulate_rating_designs}}}
\examples{
criteria <- c("Content", "Organization", "Language")
thirty <- create_rating_design(120, 30, criteria,
                               max_essays_per_rater = 8, budget = 720)
grid <- create_candidate_grid(c(30, 60), 6, criteria,
                              topology = "spiral", raters_per_examinee = 2)
summary(grid)
}
