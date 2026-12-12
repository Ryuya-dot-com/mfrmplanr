\name{evaluate_rating_choices}
\alias{evaluate_rating_choices}
\title{Evaluate rating plans chosen in a simulation}
\description{
Compare decisions made from pilot information with the best feasible plan
under each trial's generating conditions. Supply decisions made before
looking at the evaluation outcomes.
}
\usage{
evaluate_rating_choices(choices, truth, loss_threshold, reasons = NULL)
}
\arguments{
\item{choices}{Character matrix with one row per trial and one column per
selection rule. Entries are plan names or \code{NA} for withheld decisions.}
\item{truth}{Numeric matrix with the same trial names in any order. Columns
are the feasible plans. Each entry is the true probability of error before
additional rating minus that after applying the plan, in \eqn{[-1,1]}.
All entries must be finite. Both matrices need unique, nonempty row and column names.}
\item{loss_threshold}{A number in \eqn{[0,2]} on the probability scale.
For example, 0.001 corresponds to one additional expected error per 1,000
decisions relative to the best feasible plan.}
\item{reasons}{Optional character matrix aligned exactly with \code{choices}.
Supply text only for missing decisions. Missing or empty explanations for
withheld decisions are recorded as \code{"unspecified"}.}
}
\details{
Use the same target population, error definition and feasible options for
all rules in each comparison. Run separate comparisons for different sets
of feasible plans. Include the gain of zero for people who receive no extra
ratings in the population average. Evaluate the actual scoring rule set
by each pilot using the generating model or independent evaluation data.
With estimated evaluation gains the largest gain can be optimistic.

To allow a deliberate decision to skip additional rating, include a named
zero column in \code{truth} and use that name in \code{choices}. Omit
the column if every plan must use the budget. A withheld decision contributes
to the trial count and has missing gain and loss.

Loss is the largest gain in that trial minus the selected gain. A loss
strictly above \code{loss_threshold} is counted as large. A negative gain
means more errors than before. A plan can have zero loss and still increase
errors when all feasible plans are harmful.
}
\value{
A list with four components.
\describe{
\item{summary}{Counts and decision rate by rule, mean gain, mean loss,
the empirical 95th percentile of loss (quantile type 1), and counts and
rates of large losses and negative gains. Gain and loss summaries use
selected trials only, including deliberate skips.}
\item{paired}{Counts for both rules selecting, either alone, or neither,
the mean difference in loss (first minus second) on common selected trials
and its Monte Carlo standard error. \code{NULL} for one rule.}
\item{trials}{Trial, rule, choice, withholding reason, best gain, selected
gain and loss for every trial and rule.}
\item{loss_threshold}{The supplied threshold.}
}
Monte Carlo standard errors use the sample standard deviation of the
corresponding values, indicators or paired differences divided by the
square root of their count. They assume independent trials and are
missing for fewer than two observations. An empty denominator gives
a missing mean, rate or percentile.
}
\seealso{\code{\link{compare_rating_designs}}}
\examples{
# Pilots choose between two allocations and no extra rating.
decisions <- cbind(pilot = c("two", "skip", NA), fixed = rep("four", 3))
truth <- cbind(two = c(.03, -.02, .02), four = c(.01, -.01, .03), skip = 0)
rownames(decisions) <- rownames(truth) <- paste0("trial", 1:3)
result <- evaluate_rating_choices(decisions, truth, loss_threshold = .001)
result$summary
result$paired
result$trials
}
