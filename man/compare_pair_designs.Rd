\name{compare_pair_designs}
\alias{compare_pair_designs}
\title{Compare Fixed-Pair Speaking Schedules and Recorded Ratings}
\description{
Count rating cells and rater assignments separately and check which
individual, conversation, pair and rater differences are identifiable.
}
\usage{
compare_pair_designs(plans, observed = NULL, rating_min = 0L, rating_max = NULL,
                     budget = NULL, rater_capacity = NULL)
}
\arguments{
\item{plans}{Uniquely named list of schedules. Each row declares
\code{RatingID}, \code{Person}, \code{Group}, \code{Activity},
\code{Task}, \code{Criterion} and \code{Rater}. Each person belongs to
one group of two. Label the tasks \code{individual} and \code{shared}
and use distinct criterion IDs for each task. Optional logical
\code{Expected} marks scheduled rows (TRUE) and planned gaps (FALSE).}
\item{observed}{Optional named list of actual ratings for any subset of
the plans. Include the schedule identifiers and numeric \code{Score}.
The actual rater may differ from the assigned rater.}
\item{rating_min, rating_max}{Permitted integer scores. Declare the upper
bound whenever observed ratings are supplied. The lower bound defaults to
zero. For a rubric from 1 to 3, specify \code{rating_min = 1, rating_max = 3}
even if some categories do not occur in the observed ratings.}
\item{budget}{Optional limit on the number of scheduled rating cells.}
\item{rater_capacity}{Optional nonnegative whole-number limits on assignments,
named for every rater across all plans, including substitutes.}
}
\details{
Each assignment is a distinct rater and individual speaker or a distinct
rater and conversation pair, across criteria. A rater assessing both
partners in one conversation has one assignment. These counts assume
one individual activity per speaker and one conversation per pair.
\code{mfrmr::check_mfrm_connectivity()} matches records by rating ID and
checks the schedule and observations separately. Structural identification
does not guarantee finite estimates. Inspect separation and the review
messages before interpreting a comparison. This audit neither estimates
abilities nor ranks schedules.
}
\value{
A list with planned counts and limits in \code{costs}, rater-specific
\code{workload}, identification counts in \code{comparisons} and rater
switches and separation in \code{rotation}. Unchecked limits are missing.
The original \code{plans} and individual engine \code{audits} are retained.
Inspect \code{audits[[1]]$records} for missing rows, blank scores,
reassignments and planned gaps, and \code{audits[[1]]$review} for follow-up.
}
\examples{
person <- rep(1:8, each = 2)
pair <- ceiling(person / 2)
talk <- rep(c(FALSE, TRUE), 8)
plan <- data.frame(
  RatingID = sprintf("B\%02d", 1:16), Person = person, Group = pair,
  Activity = ifelse(talk, paste0("Talk", pair), paste0("Solo", person)),
  Task = c("individual", "shared"), Criterion = c("S", "G"),
  Rater = ifelse(talk, pair \%\% 4 + 1, pair)
)
split <- plan
change <- !talk & person \%\% 2 == 0
split$Rater[change] <- pair[change] \%\% 4 + 1
plans <- list(same = plan, split = split)
x <- compare_pair_designs(plans, budget = 16L)
x$costs
x$comparisons
ratings <- transform(split, Score = 1:16 \%\% 3)[-1, ]
y <- compare_pair_designs(plans, list(split = ratings), rating_max = 2L)
y$audits$split$records[1, ]
}
