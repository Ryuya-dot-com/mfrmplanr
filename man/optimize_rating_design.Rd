\name{optimize_rating_design}
\alias{optimize_rating_design}
\alias{create_multi_panel_design}
\alias{audit_scoring_progress}
\alias{suggest_bridge_assignments}
\alias{print.mfrmplanr_multi_panel}
\alias{print.mfrmplanr_progress_audit}
\title{Optimize Sparse Networks, Link Three or More Panels, and Monitor Live Scoring}
\description{
\code{optimize_rating_design()} searches margin-preserving 2-edge swaps to minimize
average rater covariance trace (A-optimality), targeted contrast variance, or Fiedler
fragility under unequal rater capacities and cell restrictions.
\code{create_multi_panel_design()} links \eqn{K \ge 2} rater panels via ring, chain,
hub, or complete-block topologies. \code{audit_scoring_progress()} and
\code{suggest_bridge_assignments()} monitor realized mid-window connectivity,
articulation raters, and greedy top-up bridge assignments.
}
\usage{
optimize_rating_design(n_examinees,
                       n_raters,
                       raters_per_examinee = 2L,
                       rater_capacity = NULL,
                       criteria = NULL,
                       extra_facets = NULL,
                       allowed_raters = NULL,
                       criterion = c("A_optimal", "fiedler",
                                     "contrast_optimal", "D_optimal"),
                       contrast_weights = NULL,
                       max_swaps = 1500L,
                       seed = NULL)

create_multi_panel_design(panel_examinees,
                          panel_raters,
                          n_panels = NULL,
                          raters_per_examinee = 2L,
                          bridge_examinees = 4L,
                          link_topology = c("ring", "chain", "hub", "complete"),
                          hub_panel = 1L,
                          criteria = NULL,
                          extra_facets = NULL,
                          panel_ability_means = NULL)

audit_scoring_progress(planned_design,
                       observed_data,
                       score_col = "Score",
                       rater_panels = NULL,
                       contrast_weights = NULL, person_anchors = NULL)

suggest_bridge_assignments(planned_design,
                           observed_data = NULL,
                           n_add = 4L,
                           score_col = "Score",
                           rater_capacity = NULL,
                           criterion = c("A_optimal", "contrast_optimal", "fiedler"),
                           contrast_weights = NULL, person_anchors = NULL)

\method{print}{mfrmplanr_multi_panel}(x, ...)

\method{print}{mfrmplanr_progress_audit}(x, digits = 3L, ...)
}
\arguments{
  \item{n_examinees, n_raters}{Positive integers giving examinee and rater counts.}
  \item{raters_per_examinee}{Scalar or per-examinee integer vector of rater counts.}
  \item{rater_capacity}{Upper limits on distinct examinees per rater. Named vectors must cover
  every ID exactly once. Unnamed vectors follow r1 through the last rater for
  optimization and first appearance in the plan for bridge recommendations.}
  \item{criteria, extra_facets}{Optional criterion character vector and named list of additional facets.}
  \item{allowed_raters}{Optional logical \code{n_examinees x n_raters} matrix of permitted pairs.
  Named dimensions are matched to all person or rater IDs. Unnamed dimensions
  follow numeric suffix order starting at p1 and r1.}
  \item{criterion}{Optimality criterion for Laplacian design search or greedy bridge selection.}
  \item{person_anchors}{Known script abilities, named by planned Person ID.
  A single candidate comparison supplies its stored values by default.}
  \item{contrast_weights}{Optional named zero-sum rater weight vector or list of vectors.}
  \item{max_swaps}{Number of 2-edge swap iterations (default \code{1500L}).}
  \item{seed}{Optional integer random seed.}
  \item{panel_examinees, panel_raters, n_panels}{Per-panel examinee counts, rater counts, and number of panels.}
  \item{bridge_examinees}{Number of cross-panel shared examinees per inter-panel link.}
  \item{link_topology}{Inter-panel graph topology (\code{"ring"}, \code{"chain"}, \code{"hub"}, \code{"complete"}).}
  \item{hub_panel}{Reference/hub panel index between 1 and \code{n_panels}.}
  \item{panel_ability_means}{Optional numeric vector of cohort ability means per panel.}
  \item{planned_design}{Planned design data frame or \code{"mfrmplanr_multi_panel"} object.}
  \item{observed_data}{Currently collected rating rows (or full table with \code{NA} in \code{score_col}).}
  \item{score_col}{Column name holding numeric scores in \code{observed_data}.}
  \item{rater_panels}{Optional named vector mapping rater IDs to panel labels.}
  \item{n_add}{Number of additional bridge assignments to recommend.}
  \item{x}{Printed object.}
  \item{digits}{Decimal places for printed tables.}
  \item{...}{Unused additional arguments.}
}
\value{
\code{optimize_rating_design()} returns an assignment \code{data.frame} with optimization
metadata in \code{attr(, "optimization")}. \code{create_multi_panel_design()} returns an
\code{"mfrmplanr_multi_panel"} object. \code{audit_scoring_progress()} returns an
\code{"mfrmplanr_progress_audit"} object. Completed assignments count planned examinee-rater pairs with an observed rating. Additional pairs among the planned examinees and raters count toward connectivity and are reported separately. \code{suggest_bridge_assignments()} returns
a list with \code{recommendations}, \code{augmented_design}, \code{before}, and \code{after}.
}
\details{
If greedy margins fail, a binary assignment model with network flow
searches for a connected allocation within capacity and eligibility limits.
Only proven infeasibility is reported as such. Swap optimization is heuristic.

Progress counts a pair once it has any recorded rating. CompletedCells counts
distinct planned cells matched on all assignment columns and is missing when
context columns are absent. ObservedRows and score means include additional
ratings by known participants. Unknown IDs and nonnumeric scores are rejected.
ComponentsAfterRemoval and NewlyUnassigned describe each rater's removal from
the observed network, excluding isolated examinees from the component count.

With fixed scripts, the progress audit profiles out only free person effects
when computing relative contrast standard errors. Each distinct script--rater
pair has unit information. A rating of a fixed script contributes directly
to the rater diagonal. Additional assignments may use an as-yet unscored
benchmark. Contrast optimization first reduces projection of the target onto
unidentified directions, then minimizes the largest target variance.
A-optimality first reduces the dimension of unidentified rater locations,
then minimizes their mean model variance. Fiedler optimization continues to
use shared-script connectivity. The returned \code{benchmark_variance}
reports the unit-information variance (maximum for multiple targets, mean
rater variance in the absence of targets) when estimable. The connectedness,
Fiedler and mean-rater-variance fields describe the shared-script graph.
These design measures have no ordinal score or threshold information.
}
\examples{
opt <- optimize_rating_design(24L, 6L, raters_per_examinee = 2L,
                              rater_capacity = c(6L, 6L, 8L, 8L, 10L, 10L), seed = 42L)
mp <- create_multi_panel_design(panel_examinees = 20L, panel_raters = 3L,
                                n_panels = 3L, bridge_examinees = 4L, link_topology = "ring")
mp
}
