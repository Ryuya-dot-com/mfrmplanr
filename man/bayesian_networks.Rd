\name{bn_generating_model}
\alias{bn_generating_model}
\alias{implied_bn_correlation}
\alias{bn_operational_risk}
\alias{predict_design_risk}
\alias{query_bn_risk}
\alias{fit_bn_from_simulation}
\alias{as_bnlearn}
\alias{print.mfrmplanr_bn_generator}
\alias{summary.mfrmplanr_bn_generator}
\alias{plot.mfrmplanr_bn_generator}
\alias{print.mfrmplanr_bn_risk}
\alias{plot.mfrmplanr_bn_risk}
\alias{print.mfrmplanr_bn_query}
\title{Bayesian Network Models for Psychometric Generation and Operational Risk}
\description{
Constructs directed acyclic graph (DAG) models for rating-design planning:
(1) psychometric generating networks with subskill dependencies, rater halo
effects, and workload drift, and (2) discrete conditional probability networks
for operational dropout, connectivity loss, and calibration readiness cascades.
}
\usage{
bn_generating_model(facet = "Criterion", edges = NULL, residual_sd = NULL,
                    halo_sd = 0, workload_drift = 0, fatigue_noise_sd = 0,
                    workload_reference = 10, task_sd = 0,
                    task_facet = "Task")

implied_bn_correlation(bn_model, ability_sd = 1)

bn_operational_risk(dropout_rates = c(low = 0.02, moderate = 0.08, high = 0.22),
                    cell_loss_rates = c(low = 0.01, moderate = 0.05, high = 0.15),
                    workload_limit = 20, custom_cpts = NULL)

predict_design_risk(comparison, bn_risk = bn_operational_risk(),
                    workload_limit = NULL, target_cells_per_rater = 24)

query_bn_risk(bn_risk, evidence = list(), comparison = NULL, design = NULL)

fit_bn_from_simulation(simulation, bn_risk = bn_operational_risk(),
                       prior_strength = 2, target_person_rmse = 0.35,
                       min_person_r2 = NULL, max_rater_rmse = NULL)

as_bnlearn(x)

\method{summary}{mfrmplanr_bn_generator}(object, ability_sd = 1, ...)
\method{print}{mfrmplanr_bn_generator}(x, ...)
\method{plot}{mfrmplanr_bn_generator}(x, y = NULL,
  palette = c("okabe_ito", "viridis", "monochrome"),
  base_size = 11, interactive = FALSE, ...)

\method{print}{mfrmplanr_bn_risk}(x, ...)
\method{plot}{mfrmplanr_bn_risk}(x, y = NULL, evidence = list(),
  comparison = NULL, design = NULL,
  palette = c("okabe_ito", "viridis", "monochrome"),
  base_size = 11, interactive = FALSE, ...)

\method{print}{mfrmplanr_bn_query}(x, row.names = FALSE, ...)
}
\arguments{
\item{facet}{Context facet column governed by the subskill DAG.}
\item{edges}{Data frame of directed edges with \code{from}, \code{to}, and
\code{weight} columns.}
\item{residual_sd}{Nonnegative residual standard deviation(s) for subskill nodes.}
\item{halo_sd}{Standard deviation of shared examinee--rater (or examinee--task--rater when \code{task_sd > 0}) halo impressions.}
\item{task_sd, task_facet}{Optional nonnegative standard deviation and context facet column name (default \code{"Task"}) for examinee--task prompt/essay random effects in two-stage hierarchical local dependence (\code{Person -> Task -> Task:Rater}).}
\item{workload_drift, fatigue_noise_sd, workload_reference}{Parameters governing
cumulative rater severity drift and observation noise.}
\item{bn_model, object}{An \code{mfrmplanr_bn_generator} object.}
\item{ability_sd}{Generating examinee ability SD.}
\item{dropout_rates, cell_loss_rates}{Workload-indexed probabilities of rater
dropout and concentrated cell missingness.}
\item{workload_limit}{Reference number of assigned examinees per rater for determining low, moderate and high workload. This is separate from a design feasibility budget.}
\item{custom_cpts}{Optional named list overriding node conditional probability tables. Each conditional column must contain finite probabilities summing to one. Supplied state labels must follow the network order. A custom RaterDropout table specifies panel-event probabilities for inference. Simulation draws individual rater events using dropout_rates.}
\item{comparison}{An \code{mfrmplanr_designs} object.}
\item{bn_risk}{An \code{mfrmplanr_bn_risk} object.}
\item{target_cells_per_rater}{Reference rating count per rater for sample support.}
\item{evidence}{Named list of observed discrete node states for exact Bayes conditioning.}
\item{design}{Optional candidate design name in \code{comparison}.}
\item{simulation}{Result of \code{simulate_rating_designs()}.}
\item{prior_strength}{Dirichlet equivalent sample size for empirical CPT updating.}
\item{target_person_rmse}{Person RMSE threshold defining \code{TargetPrecisionMet = "met"}
when \code{min_person_r2} and \code{max_rater_rmse} are omitted.}
\item{min_person_r2, max_rater_rmse}{Optional decision thresholds aligning
\code{TargetPrecisionMet} directly with user reliability and rater-RMSE goals.}
\item{x}{Bayesian network object or query result.}
\item{y, ...}{Unused plotting/printing arguments.}
\item{palette, base_size, interactive}{Plot styling and optional \pkg{plotly} output.}
\item{row.names}{Whether to display row names.}
}
\details{
For a supplied design the RaterDropout event means at least one assigned rater
drops out. With independent rater probabilities \eqn{p_r} from their actual
workloads, the prior is \eqn{1-\prod_r(1-p_r)}. Without a design the default
prior uses one reference rater. An observed rater with all cells lost through
cell missingness does not count as a whole-rater dropout. The remaining default
conditional tables are heuristic priors.
A selected assignment fixes the workload state using its maximum assigned
examinees per rater. To explore another workload, change the assignment or
condition the network without a selected design.
Empirical updates count observed operational events once per candidate and
replication. Unknown states and unknown parents do not contribute to that
conditional table. The panel forecast uses dropout counts from matching
workload profiles. Multi-method results additionally condition calibration and
precision on the Estimator node. Use \code{evidence = list(Estimator = "MML")}
to inspect one method. Without estimator evidence, a base design averages over
methods. By default fitting uses the generating risk model when one was supplied.
Within a replication, candidates with the same rater IDs and the same
per-rater dropout thresholds share one dropout observation per matching
conditioning state or panel profile. Partially overlapping panels can still
be dependent. For older simulations without recorded dropout counts, the
dropout table is updated only when the saved generating mechanism identifies
the cause. Other observable nodes still contribute.
Supply a fitted network to accumulate counts from independent batches with
the same targets, anchors (for rater targets), and prior strength. The
posterior retains the original prior and past cell counts. Seeded batches
must have disjoint replicate IDs for any reused seed. An empty update leaves
a fitted network intact. A rater-only target for an entirely fixed panel
has no precision outcome. The forecast and query report \code{NA} for
that target. For joint person and rater goals, the person goal remains
applicable.
}
\value{
\code{bn_generating_model()} returns an \code{mfrmplanr_bn_generator} object;
\code{bn_operational_risk()} and \code{fit_bn_from_simulation()} return an
\code{mfrmplanr_bn_risk} object; \code{predict_design_risk()} returns a data
frame of candidate readiness probabilities; \code{query_bn_risk()} returns an
\code{mfrmplanr_bn_query} posterior summary.
Interactive plots label the generating network's nodes and edge weights.
For a risk network each node shows its most probable state and rounded
probability. Use \code{query_bn_risk()} to inspect all state probabilities.
Network plots store generating conditions or the forecast basis and supplied
evidence in \code{attr(p, "mfrmplanr_notes")}. Add an optional title or
caption to a static plot with \code{ggplot2::labs()}. The legend keys
have no heading by default. To supply one, use
\code{p + ggplot2::labs(colour = "Node group")}.
}
\examples{
edges <- data.frame(
  from = c("Ability", "Content", "Content"),
  to = c("Content", "Organization", "Language"),
  weight = c(1.0, 0.7, 0.5)
)
bn_gen <- bn_generating_model("Criterion", edges = edges, halo_sd = 0.3)
implied_bn_correlation(bn_gen)$same_rater_correlation

comp <- create_candidate_grid(c(30, 60), 6, c("Content", "Organization", "Language"))
predict_design_risk(comp)
query_bn_risk(bn_operational_risk(), evidence = list(CalibrationReady = "not_ready"))
}
