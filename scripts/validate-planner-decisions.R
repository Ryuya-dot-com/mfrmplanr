# Run against the installed candidate: Rscript scripts/validate-planner-decisions.R fits|dropout OUTPUT_DIR
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L, args[1L] %in% c("fits", "dropout"))
library(mfrmplanr)
out <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
if (args[1L] == "fits") {
  grid <- create_candidate_grid(c(30, 60, 90), 6, sprintf("Cr%02d", 1:4),
                                topology = "spiral", raters_per_examinee = 2)
  params <- make_planning_parameters(grid)
  # Preserve each replicate, including failures, for exact reaggregation.
  batches <- lapply(seq_len(10), function(b) {
    file <- file.path(out, sprintf("fits-%02d.rds", b))
    if (file.exists(file)) return(readRDS(file))
    ids <- (b - 1L) * 100L + seq_len(100L)
    sim <- simulate_rating_designs(grid, params$thresholds, params$rater_severity,
      params$criterion_difficulty, nsim = length(ids), replicate_ids = ids,
      seed = 2026L, rating_min = params$rating_min, method = c("MML", "JML"),
      mml_population = "estimate", threads = 2L)
    saveRDS(sim$replicates, file)
    message("Finished replications ", min(ids), " to ", max(ids))
    sim$replicates
  })
  reps <- do.call(rbind, batches)
  rows <- split(reps, reps$Design)
  stopifnot(all(vapply(rows, function(x) identical(sort(x$Replicate), seq_len(1000L)), logical(1))))
  s <- do.call(rbind, lapply(rows, function(x) {
    summary <- mfrmplanr:::summarize_rating_simulation(x)
    summary$BaseDesign <- x$BaseDesign[1L]
    summary$Estimator <- x$Estimator[1L]
    summary
  }))
  comp <- grid
  comp$overview <- grid$overview[match(s$BaseDesign, grid$overview$Design), ]
  comp$overview$Design <- s$Design
  combined <- structure(list(summary = s, replicates = reps, comparison = comp), class = "mfrmplanr_simulation")
  result <- summary(combined, type = "ranking", min_person_r2 = .80, max_rater_rmse = .20)
  result$Attempted <- s$Attempted[match(result$Design, s$Design)]
  result$Usable <- s$Usable[match(result$Design, s$Design)]
  write.csv(result, file.path(out, "ranking.csv"), row.names = FALSE)
  print(result[c("Design", "Attempted", "Usable", "UsableLower", "MeanPersonR2", "MeanRaterRMSE", "Tier")])
} else {
  # Generation only. The independent oracle uses the actual assignments and
  # 1 - product(1 - p_r). Up to 0.00224 MCSE per 50,000-replication condition.
  g <- create_candidate_grid(c(6, 13, 24), 6, topology = "spiral", raters_per_examinee = 2)
  cells <- unique(do.call(rbind, unname(g$designs)))
  cells <- cells[order(cells$Person, cells$Rater, method = "radix"), ]
  key <- function(d) paste(d$Person, d$Rater)
  indices <- lapply(g$designs, function(d) match(key(d), key(cells)))
  people <- sort(unique(cells$Person), method = "radix")
  raters <- sort(unique(cells$Rater), method = "radix")
  results <- lapply(list(constant = c(.2, .2, .2), workload = c(.02, .08, .22)), function(rates) {
    model <- bn_operational_risk(rates, c(0, 0, 0), workload_limit = 6)
    theory <- vapply(g$designs, function(d) {
      load <- table(unique(d[c("Person", "Rater")])$Rater)
      1 - prod(1 - rates[1L + (load > 3.9) + (load > 6)])
    }, numeric(1))
    forecast <- predict_design_risk(g, model)$P_RaterDropout
    stopifnot(max(abs(forecast - theory)) < 1e-12)
    counts <- integer(length(indices))
    for (b in seq_len(25L)) {
      draws <- mfrmplanr:::simulation_stream_draws(cells, people, raters, ids = seq_len(2000L),
        seed = 30000L + b, ability_mean = 0, ability_sd = 1, severity = numeric(nrow(cells)),
        steps = rbind(.shared = 0), rating_min = 0L, bn_risk = model, candidate_rows = indices)
      for (j in seq_along(indices)) {
        any_loss <- colSums(!draws$candidate_observed[[j]]) > 0
        stopifnot(all(any_loss == (draws$dropped[j, ] > 0)))
        counts[j] <- counts[j] + sum(any_loss)
      }
    }
    rate <- counts / 50000
    se <- sqrt(theory * (1 - theory) / 50000)
    stopifnot(all(abs(rate - theory) < 4.5 * se))
    data.frame(Design = names(indices), PerRaterRate = paste(rates, collapse = "/"),
               Planned = 50000L, AnyDropped = counts, Observed = rate,
               Theory = theory, Forecast = forecast, MCSE = se)
  })
  result <- do.call(rbind, results)
  write.csv(result, file.path(out, "dropout.csv"), row.names = FALSE)
  print(result)
}
