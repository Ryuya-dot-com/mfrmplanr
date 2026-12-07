\name{simulate_meta_design}
\alias{simulate_meta_design}
\title{Plan a meta-analysis of a common signed criterion contrast}
\usage{
simulate_meta_design(studies, nsim = 100L, ipd_studies = nrow(studies),
  selection = c("random", "effect_related"), mu = 0.4, tau = 0.3,
  steps = c(-1, 0, 1), rater_sd = 0.4, prior_sd = c(1, 0.5),
  level = 0.95, target_half_width = 0.2, seed = 1L,
  spacing = 0.04, limits = c(3.2, 2.4, 6.4), progress = NULL)
}
\arguments{
\item{studies}{One row per independent study. Positive integer columns
\code{persons}, \code{raters} and \code{raters_per_response} specify its cyclic
assignment. Every assigned rater scores A and B on the same performance.}
\item{progress}{Optional function of completed replications, total replications and a description. Called after each replication.}
\item{nsim}{Number of independent meta-analysis replications.}
\item{ipd_studies}{Number of studies providing both scores, between 2 and the total study count.}
\item{selection}{Random retrieval or selection with a factor of exp(1) greater
sampling weight per SD of the true study contrast, without replacement.}
\item{mu,tau}{Generating mean and between-study SD of the A minus B difficulty contrast, in logits.}
\item{steps}{Known, common adjacent-category steps in logits. Categories start at zero.}
\item{rater_sd}{Generating SD of independent normally distributed rater severities.}
\item{prior_sd}{Scales of the zero-mean normal prior on the population mean and
the half-normal prior on the between-study SD, in that order.}
\item{level}{Probability content of equal-tailed posterior credible intervals.}
\item{target_half_width}{Precision goal for the interval on the population mean, in logits.}
\item{seed}{Integer seed. Each replicate has its own L'Ecuyer stream.}
\item{spacing,limits}{Grid spacing and bounds for absolute population mean, upper
between-study SD and absolute study contrast. Smaller spacing checks resolution;
larger bounds check truncation. The origin is included for all three axes.}
}
\description{Compares two-stage JML aggregate-data (AD) inference with a
one-stage conditional individual-participant-data (IPD) analysis for a
paired two-criterion rating scale model, on a single common task.}
\details{Each study draws new people (standard normal abilities), raters, and a
normal study contrast. A positive contrast means A is harder than B. The AD
calibration uses ordinary unpenalized mfrmr JML, fixed shared steps on a centered
ladder, extreme-person exclusion and the model covariance of A minus B.
The second stage integrates the normal approximation for the reported contrast.

The IPD likelihood conditions on each person-by-rater pair's score sum. This
eliminates additive ability and rater severity. Both methods integrate over the
same normal distribution for study contrasts and use the same priors. Estimates
of the population mean and SD are posterior means. A half-normal prior has no
point mass at zero, so an equal-tailed interval for heterogeneity excludes zero
even when the generating SD is zero. Estimates for individual studies are
posterior means with partial pooling. Interpretation assumes a common rubric,
invariant steps, unit discrimination and conditional independence of paired
ratings given the generating effects. Selection related to true effects
changes the composition of the retrieved sample.

A method is withheld if a selected study lacks the required information or
the chosen integration grid fails its boundary or resolution checks. These
checks flag numerical problems; compare a finer and wider grid for a new
design. Model failures stay in all-replication denominators. A single
replication supplies no between-replication Monte Carlo standard error.}
\value{A list. \code{summary} reports provision, coverage conditional on provision
and across all attempts, bias, RMSE and width for the population mean and SD.
The half-width goal applies to the mean. \code{replicates} contains intervals
and status for AD on all studies, AD on IPD providers and IPD on those same
providers. \code{paired} and \code{paired_summary} compare selection and method
differences within replicate. \code{studies} records retrieval, raw JML and
shrunk study estimates and the paired-score sufficient statistics.
\code{settings} records the design, generator, priors, grid and software version.}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE)) {
  studies <- data.frame(persons = c(24, 32, 40, 48), raters = 4L,
                       raters_per_response = 2L)
  plan <- simulate_meta_design(studies, nsim = 2L, ipd_studies = 3L)
  plan$paired_summary
}
}
