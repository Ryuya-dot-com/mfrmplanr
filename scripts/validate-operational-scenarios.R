# Run with an installed candidate: Rscript scripts/validate-operational-scenarios.R OUTPUT_DIR
library(mfrmplanr)
args <- commandArgs(TRUE)
stopifnot(length(args) >= 1L)
verify <- "--verify" %in% args
args <- setdiff(args, "--verify")
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
criteria <- sprintf("Cr%02d", 1:4)
designs <- list(
  crossed = create_candidate_grid(60, 6, criteria, topology = "crossed")$designs[[1L]],
  spiral = create_candidate_grid(60, 6, criteria, topology = "spiral", raters_per_examinee = 2)$designs[[1L]]
)
comparison <- compare_rating_designs(designs)
params <- make_planning_parameters(comparison)
anchors <- params$rater_severity
risk <- bn_operational_risk()
scenarios <- list(
  complete = list(),
  cell_only = list(cell_missing = .20),
  dropout = list(rater_dropout = .40),
  workload = list(bn_risk = risk),
  combined = list(cell_missing = .20, bn_risk = risk),
  partial_anchor = list(cell_missing = .20, bn_risk = risk, rater_anchors = anchors[1:2]),
  fixed_panel = list(rater_anchors = anchors),
  random_panel_pcm = list(model = "PCM", step_facet = "Criterion", rater_panel = "random",
    thresholds = stats::setNames(lapply(seq_along(criteria), function(j)
      params$thresholds + (j - 2.5) * .12), criteria), cell_missing = .20),
  total_cell_loss = list(cell_missing = 1, bn_risk = risk)
)
base_args <- list(comparison = comparison, thresholds = params$thresholds,
  rater_severity = anchors, criterion_difficulty = params$criterion_difficulty,
  rating_min = params$rating_min, nsim = 200L, seed = 2026L,
  method = c("MML", "JML"), mml_population = "estimate", threads = 2L)
# Analytical expectations use the assigned roster. Average within replication
# before computing MCSE: cells from a dropped rater disappear together.
check_losses <- function(sim, scenario) {
  st <- sim$settings
  risk <- st$bn_risk$params
  do.call(rbind, lapply(names(designs), function(name) {
    d <- designs[[name]]
    loads <- table(unique(d[c("Person", "Rater")])$Rater)
    drop <- rep(st$rater_dropout, length(loads))
    fatigue <- numeric(length(loads))
    if (!is.null(risk)) {
      level <- 1L + (loads > .65 * risk$workload_limit) + (loads > risk$workload_limit)
      drop <- pmax(drop, risk$dropout_rates[level])
      fatigue <- risk$cell_loss_rates[level]
    }
    expected_retained <- vapply(seq_along(loads), function(j) {
      n <- loads[j]
      position <- if (n == 1L) .5 else (seq_len(n) - 1) / (n - 1)
      (1 - drop[j]) * (1 - st$cell_missing) * mean(1 - pmin(.95, fatigue[j] * (.5 + position)))
    }, numeric(1))
    r <- subset(sim$replicates, BaseDesign == name & Estimator == "MML")
    events <- list(cell_loss = 1 - r$ObservedRatingCells / nrow(d), panel_dropout = as.numeric(r$DroppedRaters > 0))
    expected <- c(1 - weighted.mean(expected_retained, loads), 1 - prod(1 - drop))
    obs <- vapply(events, mean, numeric(1))
    se <- vapply(events, sd, numeric(1)) / sqrt(nrow(r))
    stopifnot(all(abs(obs - expected) <= 4.5 * se + 1e-12))
    data.frame(Scenario = scenario, Design = name, Event = names(events),
      Replications = nrow(r), Expected = expected, Observed = obs, MCSE = se, row.names = NULL)
  }))
}

rankings <- losses <- list()
selected <- if (length(args) > 1L) args[-1L] else names(scenarios)
stopifnot(all(selected %in% names(scenarios)))
for (s in selected) {
  file <- file.path(out, paste0(s, ".rds"))
  if (!file.exists(file)) {
    message("Simulating ", s)
    sim <- do.call(simulate_rating_designs, utils::modifyList(base_args, scenarios[[s]]))
    tmp <- tempfile(pattern = paste0(s, "-"), tmpdir = out)
    saveRDS(sim, tmp)
    stopifnot(file.rename(tmp, file))
  } else sim <- readRDS(file)
  runs <- sim$replicates
  if (verify) {
    ids <- c(1L, 200L)
    replay_args <- utils::modifyList(base_args, scenarios[[s]])
    replay_args$nsim <- length(ids)
    replay_args$replicate_ids <- ids
    replay <- do.call(simulate_rating_designs, replay_args)$replicates
    saved <- runs[runs$Replicate %in% ids, ]
    rownames(replay) <- rownames(saved) <- NULL
    stopifnot(isTRUE(all.equal(replay, saved, tolerance = 1e-12)))
    message(s, ": ", nrow(replay), " saved rows matched the installed candidate.")
  }
  stopifnot(nrow(runs) == 800L, all(table(runs$Design) == 200L),
    !anyDuplicated(runs[c("Design", "Replicate")]))
  r <- summary(sim, type = "ranking", min_usable_rate = .90, min_person_r2 = .80, max_rater_rmse = .20)
  ov <- sim$summary[match(r$Design, sim$summary$Design), ]
  r$Scenario <- s
  r$Attempted <- ov$Attempted
  r$Converged <- ov$Converged
  rater_only <- summary(sim, type = "ranking", max_rater_rmse = .20)
  r$RaterOnlyTier <- rater_only$Tier[match(r$Design, rater_only$Design)]
  rankings[[s]] <- r
  losses[[s]] <- check_losses(sim, s)
}
result <- do.call(rbind, rankings)
if (setequal(selected, names(scenarios))) {
  utils::write.csv(result, file.path(out, "ranking.csv"), row.names = FALSE)
  utils::write.csv(do.call(rbind, losses), file.path(out, "losses.csv"), row.names = FALSE)
}
stopifnot(all(result$Tier[result$Scenario %in% c("dropout", "workload", "combined", "total_cell_loss")] == "Shortfall"),
  all(result$RaterOnlyTier[result$Scenario == "fixed_panel"] == "Not applicable"),
  all(result$Attempted[result$Scenario == "total_cell_loss"] == 0L))
