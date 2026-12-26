library(mfrmplanr)
person <- rep(1:8, each = 2)
pair <- ceiling(person / 2)
talk <- rep(c(FALSE, TRUE), 8)
make_plan <- function(split) {
  data.frame(RatingID = sprintf("B%02d", 1:16), Person = person, Group = pair,
             Activity = ifelse(talk, paste0("Pair", pair), paste0("Solo", person)),
             Task = c("individual", "shared"), Criterion = c("S", "G"),
             Rater = ifelse(talk | (split & person %% 2 == 0), pair %% 4 + 1, pair))
}
plans <- list(same = make_plan(FALSE), split = make_plan(TRUE))
x <- compare_pair_designs(plans, budget = 15L, rater_capacity = c("4"=3, "3"=3, "2"=2, "1"=3))
stopifnot(all(x$costs$RatingCells == 16), all(x$costs$Assignments == 12),
          all(x$costs$Conversations == 4), all(x$costs$Persons == 8),
          !any(x$costs$WithinBudget), !any(x$costs$WithinCapacity),
          identical(x$plans, plans), all(x$workload$WithinCapacity == (x$workload$Rater != "2")),
          all(x$comparisons$Identifiable[x$comparisons$Target == "Pair"] == c(0, 6)),
          all(x$comparisons$Identifiable[x$comparisons$Target == "Rater"] == c(0, 6)),
          inherits(try(compare_rating_designs(plans), silent = TRUE), "try-error"))
plans$split$Expected <- seq_len(16) != 2
actual <- transform(plans$split, Score = seq_len(16) %% 3)
actual$Rater[1] <- 5
actual$Score[7] <- NA
actual <- actual[16:1, ][-c(14,15), ]
x <- compare_pair_designs(plans, list(split = actual), rating_max = 2, budget = 15)
# The reference engine requires explicit bounds for observed ratings.
# The planner's documented default is 0, even if that category is absent.
direct <- mfrmr::check_mfrm_connectivity(actual, pair_plan = plans$split,
                                          rating_min = 0L, rating_max = 2)
stopifnot(identical(x$audits$split, direct), identical(x$costs$WithinBudget, c(FALSE, TRUE)),
          x$costs$Reassigned[2] == 1, x$costs$MissingRecords[2] == 1, x$costs$MissingScores[2] == 1,
          x$costs$PlannedGaps[2] == 1, x$costs$Rated[2] == 13,
          sum(x$workload$RatingCells[x$workload$Stage == "Observed"]) == 13,
          nrow(x$rotation) == 3, nrow(x$comparisons) == 12,
          inherits(try(compare_pair_designs(plans, list(typo = actual), rating_max = 2), silent = TRUE), "try-error"),
          inherits(try(compare_pair_designs(plans, list(split = actual)), silent = TRUE), "try-error"))

shifted <- transform(actual, Score = Score + 1L)
one_based <- compare_pair_designs(plans, list(split = shifted), rating_min = 1L, rating_max = 3L)
stopifnot(identical(one_based$audits$split,
                    mfrmr::check_mfrm_connectivity(shifted, pair_plan = plans$split,
                                                   rating_min = 1L, rating_max = 3L)),
          identical(one_based$costs$Rated, x$costs$Rated),
          identical(one_based$workload$RatingCells, x$workload$RatingCells))
