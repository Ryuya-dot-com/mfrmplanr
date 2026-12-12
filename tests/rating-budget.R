library(mfrmplanr)

initial <- expand.grid(Person = 1:4, Rater = "R01", Criterion = c("Content", "Accuracy"),
                       stringsAsFactors = FALSE)
added <- transform(initial, Rater = "R04")
designs <- list(all = rbind(initial, added[1:4, ]), initial = initial,
                half = rbind(initial, subset(added, Person <= 2)),
                fixed = rbind(initial, subset(added, Person == 1)), same = initial)
plans <- compare_rating_designs(designs, budget = 12, network = FALSE, person_anchors = c("1" = 0))
budget <- function(x = plans, ...) summary(x, type = "budget", reference = "initial", ...)
allowed <- matrix(TRUE, 4, 2, dimnames = list(4:1, c("R04", "R01")))
allowed["4", "R04"] <- FALSE
tab <- budget(rater_capacity = c(R04 = 2), required_criteria = c("Content", "Accuracy"),
              allowed_raters = allowed, min_shared = 2L, require_connected = TRUE)
stopifnot(identical(tab$Design, names(designs)), identical(which(tab$Feasible), 3L),
          identical(tab$AddedRatings, c(4L, 0L, 4L, 2L, 0L)),
          identical(tab$AddedBenchmarkRatings, c(1L, 0L, 2L, 2L, 0L)),
          all(tab$AddedBenchmarkRatings + tab$AddedFreeRatings == tab$AddedRatings),
          all(tab$BenchmarkRatings == 2L + tab$AddedBenchmarkRatings),
          all(tab$SharedBenchmarkScripts == c(1, 0, 1, 1, 0)),
          all(tab$ComponentsWithBenchmarks == 1),
          identical(tab$TotalRatings, c(12L, 8L, 12L, 10L, 8L)),
          identical(tab$AddedReadings, c(4L, 0L, 2L, 1L, 0L)),
          all(tab$TotalReadings == tab$AddedReadings + 4L),
          all(tab$SharedScripts == tab$AddedReadings), all(tab$Persons == 3),
          all(tab$AdditionalPersons == c(3L, 0L, 1L, 0L, 0L)),
          all(tab$ForbiddenPairs == c(1, 0, 0, 0, 0)), tab$MissingRequiredRatings[1] == 4,
          grepl("R04", tab$Reason[1]), grepl("prohibited", tab$Reason[1]),
          grepl("required criteria", tab$Reason[1]), tab$Reason[3] == "",
          all(budget()$Feasible), !any(budget(min_shared = 5)$Feasible),
          !any(budget(compare_rating_designs(designs, budget = 7, network = FALSE))$Feasible))
bad <- function(...) inherits(try(budget(...), silent = TRUE), "try-error")
stopifnot(bad(rater_capacity = 1), bad(rater_capacity = c(R01 = 0.5)),
          bad(rater_capacity = c(R01 = 2, R01 = 3)), bad(rater_capacity = c(no = 1)),
          bad(allowed_raters = unname(allowed)), bad(allowed_raters = !is.na(allowed[-1L, ])),
          bad(allowed_raters = replace(allowed, 1, NA)), bad(required_criteria = "typo"),
          bad(script_facets = "Criterion"), bad(min_shared = -1), bad(require_connected = NA),
          bad(pair = c("all", "half")), bad(calibration_reps = 39L), bad(theta_weights = "fitted"),
          bad(compare_rating_designs(list(initial = initial, dropped = initial[-1, ]))),
          inherits(try(summary(plans, min_shared = 1), silent = TRUE), "try-error"))

# Multiple scripts per person. Adding a criterion to an existing assignment
# changes the rating count without adding a distinct script-rater pair.
d <- data.frame(Person = c(1, 1, 2), Rater = c("x", "x", "y"),
                Task = c("a", "b", "a"), Criterion = c("u", "v", "u"))
s <- rbind(d, transform(d[1, ], Criterion = "v"), transform(d[1, ], Rater = "y"))
tasks <- compare_rating_designs(list(initial = d, expand = s), network = FALSE,
                                max_essays_per_rater = 2)
w <- budget(tasks, script_facets = "Task", required_criteria = "v",
            rater_capacity = c(x = 1), require_connected = TRUE)
stopifnot(all(w$TotalReadings == c(3, 4)), w$AddedReadings[2] == 1,
          w$AddedRatings[2] == 2, all(w$MissingRequiredRatings == 2),
          all(w$SharedScripts == c(0, 1)), all(w$Components == c(2, 1)),
          grepl("disconnected", w$Reason[1]), !grepl("disconnected", w$Reason[2]),
          all(grepl("capacity", w$Reason)), all(budget(tasks)$Feasible))
stopifnot(is.null(w$BenchmarkRatings))
fixed_tasks <- compare_rating_designs(list(initial = d, expand = s), network = FALSE,
                                      person_anchors = c("1" = 0, "2" = .5))
v <- budget(fixed_tasks, script_facets = "Task", require_connected = TRUE)
stopifnot(all(v$ComponentsWithBenchmarks == c(2, 1)), identical(v$Feasible, c(FALSE, TRUE)),
          all(v$SharedBenchmarkScripts == c(0, 1)), all(v$AddedFreeRatings == 0),
          all(v$BenchmarkRatings == v$TotalRatings), all(v$Persons == 0))

if (requireNamespace("mfrmr", quietly = TRUE) &&
    "classification_table" %in% getNamespaceExports("mfrmr") &&
    "severity_shift" %in% names(formals(mfrmr::classification_table))) {
  d <- mfrmr::load_mfrmr_data("example_core")
  f <- mfrmr::fit_mfrm(d, "Person", c("Rater", "Criterion"), "Score", method = "MML")
  th <- c(-1, 0, 1)
  wt <- c(1, 2, 1)
  pred <- budget(fit = f, theta = th, theta_weights = wt, rater_capacity = c(R04 = 2))
  one <- mfrmr::classification_table(f, initial[c(1, 5), 2:3], additional_plan = added[c(1, 5), 2:3],
                                     theta = th, theta_weights = wt)$additional$marginal
  stopifnot(!pred$Feasible[1], is.finite(pred$ErrorReduction[1]), pred$Feasible[3],
            all(pred$ErrorReduction[c(2, 4, 5)] == 0),
            all(is.na(pred$FewerErrorsPer100Ratings[c(2, 5)])), pred$FewerErrorsPer100Ratings[4] == 0,
            abs(pred$ExpectedCorrections[3] - one$Corrected) < 1e-12,
            abs(pred$ExpectedNewErrors[3] - one$Worsened) < 1e-12,
            abs(pred$ErrorReduction[3] - one$ErrorReduction / 3) < 1e-12,
            abs(pred$FewerErrorsPer100Ratings[3] - 100 * one$ErrorReduction / 4) < 1e-12,
            abs(pred$OverReduction[3] - (one$OverBefore - one$OverAfter) / 3) < 1e-12,
            all(abs(pred$OverReduction + pred$UnderReduction - pred$ErrorReduction) < 1e-12))
  zero <- compare_rating_designs(designs[c("initial", "same", "fixed")],
                                 network = FALSE, person_anchors = c("1" = 0))
  stopifnot(all(budget(zero, fit = f, theta = th, theta_weights = wt)$ErrorReduction == 0))
}
