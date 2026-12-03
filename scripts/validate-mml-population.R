# Rscript scripts/validate-mml-population.R OUTPUT_DIR
library(mfrmplanr)
out <- commandArgs(TRUE)
stopifnot(length(out) == 1L)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
grid <- create_candidate_grid(60L, 6L, sprintf("Cr%02d", 1:4), topology = "spiral")
parameters <- make_planning_parameters(grid, n_cat = 5L)
truths <- list(standard = c(0, 1), shifted_wide = c(.5, 1.4))
hypotheses <- data.frame(
  Mode = c("fixed_standard_normal", "fixed_normal", "estimate_mean", "estimate_mean", "estimate_sd", "estimate"),
  FixedSD = c(NA, .7, .7, 1.4, NA, NA)
)
nsim <- 200L
seed <- 20261203L
all_rows <- list()
for (scenario in names(truths)) {
  truth <- truths[[scenario]]
  for (i in seq_len(nrow(hypotheses))) {
    spec <- hypotheses[i, ]
    sim <- simulate_rating_designs(grid, thresholds = parameters$thresholds,
      rater_severity = parameters$rater_severity, criterion_difficulty = parameters$criterion_difficulty,
      rating_min = parameters$rating_min, model = "RSM", method = "MML", person_score = "EAP",
      ability_mean = truth[1], ability_sd = truth[2], mml_population = spec$Mode,
      mml_fixed_sd = if (is.finite(spec$FixedSD)) spec$FixedSD, nsim = nsim,
      seed = seed, threads = 1L)
    r <- sim$replicates
    if (i == 1L) streams <- sim$randomization
    stopifnot(identical(streams, sim$randomization), identical(r$Replicate, seq_len(nsim)))
    all_rows[[length(all_rows) + 1L]] <- data.frame(Scenario = scenario, Setting = i, Seed = seed,
      r[c("Replicate", "PopulationMode", "TruthPopulationMean", "TruthPopulationSD",
          "AssumedPopulationSD", "Attempted", "Converged", "Usable", "Status", "PopulationMean",
          "PopulationSD", "PersonRMSE", "RaterRMSE", "ScaleRatio")])
  }
}
runs <- do.call(rbind, all_rows)
mean_finite <- function(x) if (any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_
rows <- lapply(all_rows, function(x) {
  ref <- runs[runs$Scenario == x$Scenario[1L] & runs$PopulationMode == "estimate", ]
  stopifnot(identical(x$Replicate, ref$Replicate))
  diff <- x$PersonRMSE - ref$PersonRMSE
  finite <- diff[is.finite(diff)]
  data.frame(Scenario = x$Scenario[1L], Mode = x$PopulationMode[1L], AssumedSD = x$AssumedPopulationSD[1L],
    Planned = nrow(x), Attempted = sum(x$Attempted), Converged = sum(x$Converged, na.rm = TRUE),
    Usable = sum(x$Usable), Paired = length(finite), MeanPersonRMSE = mean_finite(x$PersonRMSE),
    MeanRaterRMSE = mean_finite(x$RaterRMSE), MeanScaleRatio = mean_finite(x$ScaleRatio),
    PairedRMSEDifferenceVsEstimated = mean_finite(finite), PairedMCSE = sd(finite) / sqrt(length(finite)))
})
write.csv(runs, file.path(out, "replicates.csv"), row.names = FALSE)
write.csv(do.call(rbind, rows), file.path(out, "summary.csv"), row.names = FALSE)
