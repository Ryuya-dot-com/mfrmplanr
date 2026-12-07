library(mfrmplanr)
if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  grid <- function(n) create_candidate_grid(n, 6, sprintf("Cr%02d", 1:4), topology = "spiral")
  g <- grid(c(24, 30))
  risk <- bn_operational_risk(rep(.20, 3), rep(0, 3))
  run <- function(g, ids, methods = "MML", ...) {
    p <- make_planning_parameters(g)
    simulate_rating_designs(g, p$thresholds, p$rater_severity, p$criterion_difficulty,
      method = methods, rating_min = p$rating_min, seed = 2026L, replicate_ids = ids, nsim = length(ids), ...)
  }
  # Only the 90-person candidate exceeds the per-rater workload limit.
  # Adding it must leave the 30-person candidate's 240 observations available.
  workload_risk <- bn_operational_risk(c(0, 0, 1), c(0, 0, 0), workload_limit = 20)
  solo <- run(grid(30), 1L, bn_risk = workload_risk)$replicates
  together <- run(grid(c(30, 90)), 1L, bn_risk = workload_risk)$replicates
  stopifnot(solo$ObservedRatingCells == 240L,
            together$ObservedRatingCells[together$Design == solo$Design] == 240L,
            together$ObservedRatingCells[together$Design != solo$Design] == 0L)
  sim <- run(g, 1:20, c("MML", "JML"), bn_risk = risk)
  f <- fit_bn_from_simulation(sim, prior_strength = 5, min_person_r2 = .8, max_rater_rmse = .2)
  subset_runs <- function(ids) {
    x <- sim
    x$replicates <- x$replicates[x$replicates$Replicate %in% ids, ]
    x
  }
  fst <- fit_bn_from_simulation(subset_runs(1:7), prior_strength = 5, min_person_r2 = .8, max_rater_rmse = .2)
  merged <- fit_bn_from_simulation(subset_runs(8:20), fst)
  stopifnot(f$n_observations == 40L, sum(f$empirical_counts$RaterDropout) == 20L,
    sum(unlist(f$panel_dropout_counts)) == 20L,
    identical(f$empirical_counts, merged$empirical_counts), identical(f$cpts, merged$cpts),
    identical(f$panel_dropout_counts, merged$panel_dropout_counts), f$n_observations == merged$n_observations)
  one_method <- subset_runs(1:7)
  one_method$replicates <- subset(one_method$replicates, Estimator == "MML")
  pooled <- sim
  pooled$replicates <- rbind(one_method$replicates, subset_runs(8:20)$replicates)
  from_single <- fit_bn_from_simulation(subset_runs(8:20), fit_bn_from_simulation(one_method))
  all_at_once <- fit_bn_from_simulation(pooled)
  stopifnot(isTRUE(all.equal(from_single$cpts, all_at_once$cpts)),
    isTRUE(all.equal(from_single$empirical_counts, all_at_once$empirical_counts)))
  empty <- sim
  empty$replicates$ObservedRatingCells <- NA_integer_
  stopifnot(identical(f, fit_bn_from_simulation(empty, f)),
    !fit_bn_from_simulation(empty)$fitted)
  stopifnot(inherits(try(fit_bn_from_simulation(subset_runs(6:8), fst), silent = TRUE), "try-error"))
  # Holding conditional precision constant must not hide a rarely evaluated panel.
  scarce <- sim
  scarce$summary$MeanPersonR2 <- .90
  scarce$summary$PersonR2MCSE <- scarce$summary$RaterMCSE <- 0
  scarce$summary$MeanRaterRMSE <- .07
  scarce$summary$Usable <- scarce$summary$Planned
  scarce$summary$RaterReplicates <- 4L
  r <- summary(scarce, type = "ranking", max_rater_rmse = .20)
  stopifnot(all(r$Tier == "Shortfall"), all(r$RaterPlannedRate == .2),
    all(abs(r$RaterPlannedLower - qbeta(.025, 4, 17)) < 1e-12))
  scarce$replicates$PersonR2[scarce$replicates$Replicate > 4] <- NA_real_
  scarce$replicates$FairRMSE <- ifelse(scarce$replicates$Replicate <= 4L, .1, NA_real_)
  scarce$summary$MeanFairRMSE <- .1
  scarce$summary$FairMCSE <- 0
  r <- summary(scarce, type = "ranking", min_person_r2 = .5, max_fair_rmse = .2)
  stopifnot(all(r$Tier == "Shortfall"), all(r$PersonR2Replicates <= 4), all(r$FairReplicates == 4))
  # Equal-sized disjoint panels use independent rater uniforms.
  panels <- list(a = g$designs[[1]], b = g$designs[[1]])
  panels$b$Rater <- paste0("other", panels$b$Rater)
  disjoint <- run(compare_rating_designs(panels), 1:5, bn_risk = risk)
  stopifnot(sum(fit_bn_from_simulation(disjoint)$empirical_counts$RaterDropout) == 10L)
  historical <- sim
  historical$replicates$DroppedRaters <- NULL
  stopifnot(identical(fit_bn_from_simulation(historical)$empirical_counts$RaterDropout, f$empirical_counts$RaterDropout))
  historical$settings$cell_missing <- .2
  stopifnot(sum(fit_bn_from_simulation(historical)$empirical_counts$RaterDropout) == 0L)
  # Completely fixed within A, with one free rater in B.
  panels <- list(a = g$designs[[1]], b = g$designs[[1]])
  panels$b$Rater[panels$b$Rater == "r6"] <- "extra"
  compared <- compare_rating_designs(panels)
  p <- make_planning_parameters(compared)
  anchors <- p$rater_severity[unique(panels$a$Rater)]
  anchored <- run(compared, 1:3, rater_anchors = anchors)
  ranked <- summary(anchored, type = "ranking", max_rater_rmse = .2)
  combined <- summary(anchored, type = "ranking", max_rater_rmse = .2, min_person_r2 = 0)
  bn <- fit_bn_from_simulation(anchored, max_rater_rmse = .2)
  mixed <- predict_design_risk(compared, bn)
  stopifnot(ranked$Tier[ranked$Design == "a"] == "Not applicable",
    !ranked$RaterTargetApplicable[ranked$Design == "a"], ranked$RaterTargetApplicable[ranked$Design == "b"],
    combined$Tier[combined$Design == "a"] == "Borderline", is.na(mixed$P_TargetPrecisionMet[1]),
    is.finite(mixed$P_TargetPrecisionMet[2]), sum(bn$empirical_counts$TargetPrecisionMet) == 3L,
    all(is.na(query_bn_risk(bn, comparison = compared, design = "a")$marginals$TargetPrecisionMet)))
  planned <- run(grid(24), 2:3)
  stopifnot(inherits(try(fit_design_replicate(planned, replicate = 2.1), silent = TRUE), "try-error"),
    inherits(fit_design_replicate(planned, replicate = 2L), "mfrm_fit"))
  lost <- run(grid(24), 2:3, bn_risk = risk, cell_missing = 1)
  r <- lost$replicates
  msg <- tryCatch(fit_design_replicate(lost, replicate = 2L), error = conditionMessage)
  stopifnot(grepl("Rater RMSE unavailable", summary(lost, type = "ranking", max_rater_rmse = .2)$Decision))
  stopifnot(all(r$ObservedRatingCells == 0), !any(r$Attempted), grepl(r$Status[1], msg, fixed = TRUE))
  limits <- compare_rating_designs(list(a = g$designs[[1]]), budget = 10, max_essays_per_rater = 1)
  ranked <- summary(run(limits, 1:2), type = "ranking")
  stopifnot(ranked$Tier == "Shortfall", grepl("budget", ranked$Decision), grepl("workload", ranked$Decision))
  q <- query_bn_risk(risk, comparison = g)
  stopifnot(abs(q$marginals$WorkloadPressure["low"] - 1) < 1e-12,
    inherits(try(query_bn_risk(risk, list(WorkloadPressure = "high"), g), silent = TRUE), "try-error"),
    abs(query_bn_risk(risk, list(WorkloadPressure = "high"))$marginals$WorkloadPressure["high"] - 1) < 1e-12)
}
