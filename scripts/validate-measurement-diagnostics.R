# Rscript scripts/validate-measurement-diagnostics.R OUTPUT_DIR PRIOR_REPLICATES_CSV
library(mfrmplanr)
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
dir.create(args[1L], showWarnings = FALSE, recursive = TRUE)
previous <- read.csv(args[2L])
grid <- create_candidate_grid(60L, 6L, sprintf("Cr%02d", 1:4), topology = "spiral")
p <- make_planning_parameters(grid, n_cat = 5L)
modes <- c("fixed_normal", "estimate")
runs <- lapply(modes, function(mode) {
  x <- simulate_rating_designs(grid, p$thresholds, p$rater_severity, p$criterion_difficulty,
    nsim = 100L, seed = 20261203L, rating_min = p$rating_min, person_score = "EAP", method = "MML",
    ability_mean = .5, ability_sd = 1.4, mml_population = mode,
    mml_fixed_sd = if (mode == "fixed_normal") .7, reference_plan = "equal_common",
    keep_diagnostics = TRUE, threads = 1L)
  r <- x$replicates
  ref <- subset(previous, Scenario == "shifted_wide" & PopulationMode == mode)
  ref <- ref[match(r$Replicate, ref$Replicate), ]
  stopifnot(nrow(r) == 100L, !anyDuplicated(r$Replicate), nrow(x$settings$reference_plan) == 24L,
            all(ref$Seed == x$settings$seed), isTRUE(all.equal(r$PersonRMSE, ref$PersonRMSE)),
            isTRUE(all.equal(r$RaterRMSE, ref$RaterRMSE)))
  saveRDS(x, file.path(args[1L], paste0(mode, ".rds")))
  message(mode, " complete")
  x
})
stopifnot(identical(runs[[1L]]$randomization, runs[[2L]]$randomization))
bind_modes <- function(fun) do.call(rbind, Map(function(x, mode) data.frame(Mode = mode, fun(x)),
                                              runs, modes))
fair <- bind_modes(function(x) summary(x, type = "fair_average"))
diagnostics <- bind_modes(function(x) {
  plugin <- summary(x, type = "diagnostics")
  post <- summary(x, type = "diagnostics", fit_basis = "posterior")
  rbind(plugin, post[post$Metric %in% c("PostInfit", "PostOutfit"), ])
})
rep_metrics <- bind_modes(function(x) {
  r <- x$replicates
  rel <- x$diagnostics$reliability
  m <- x$diagnostics$measures
  sel <- function(facet) {
    z <- rel[rel$Facet == facet, ]
    z$RealSeparation[!z$InferenceReady %in% TRUE] <- NA_real_
    z$RealSeparation[match(r$Replicate, z$Replicate)]
  }
  raters <- m[m$Facet == "Rater" & m$InferenceReady %in% TRUE & is.finite(m$Infit), ]
  infit <- tapply(raters$Infit, raters$Replicate, mean)
  data.frame(r[c("Replicate", "Usable", "FairRMSE", "FairCoverage", "FairIntervalsEvaluated", "FairIntervalsCovered")],
    PersonRealSeparation = sel("Person"), RaterRealSeparation = sel("Rater"),
    RaterInfit = as.numeric(infit[as.character(r$Replicate)]))
})
paired <- do.call(rbind, lapply(c("FairRMSE","FairCoverage","PersonRealSeparation","RaterRealSeparation","RaterInfit"), function(metric) {
  a <- rep_metrics[rep_metrics$Mode == modes[1L], ]
  b <- rep_metrics[rep_metrics$Mode == modes[2L], ]
  stopifnot(identical(a$Replicate, b$Replicate))
  diff <- a[[metric]] - b[[metric]]
  diff <- diff[is.finite(diff)]
  data.frame(Metric = metric, PlannedPairs = nrow(a), FinitePairs = length(diff),
             FixedMinusEstimated = mean(diff), PairedMCSE = sd(diff) / sqrt(length(diff)))
}))
for (name in c("fair", "diagnostics", "rep_metrics", "paired"))
  write.csv(get(name), file.path(args[1L], paste0(name, ".csv")), row.names = FALSE)
