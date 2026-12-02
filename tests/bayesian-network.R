library(mfrmplanr)

# 1. Use Case A: Psychometric & Halo Generating DAG
# Reject cycles
cyclic <- data.frame(from = c("A", "B"), to = c("B", "A"), weight = c(0.5, 0.5))
stopifnot(inherits(try(bn_generating_model("Criterion", edges = cyclic), silent = TRUE), "try-error"))

edges <- data.frame(
  from   = c("Ability", "Content", "Content", "Organization"),
  to     = c("Content", "Organization", "Language", "Language"),
  weight = c(1.0, 0.70, 0.40, 0.35)
)
bn_gen <- bn_generating_model(
  facet = "Criterion",
  edges = edges,
  residual_sd = c(Content = 0.20, Organization = 0.30, Language = 0.25),
  halo_sd = 0.40,
  workload_drift = 0.15,
  fatigue_noise_sd = 0.10
)
imp <- implied_bn_correlation(bn_gen, ability_sd = 1.2)
stopifnot(isSymmetric(imp$covariance),
          all(diag(imp$correlation) == 1),
          abs((imp$same_rater_covariance["Content", "Language"] -
               imp$covariance["Content", "Language"]) - 0.40^2) < 1e-12)

# Verify empirical correlation of drawn subskills matches analytical implied covariance
cells_probe <- expand.grid(
  Person = sprintf("p%04d", 1:4000),
  Rater = c("r1", "r2"),
  Criterion = c("Content", "Organization", "Language"),
  stringsAsFactors = FALSE
)
set.seed(701)
base_ab <- rnorm(4000, 0, 1.2)
dr <- mfrmplanr:::draw_bn_generating_offsets(
  bn_gen, cells_probe, sprintf("p%04d", 1:4000), c("r1", "r2"), base_ab
)
emp_cov <- cov(dr$latent_nodes)
stopifnot(max(abs(emp_cov - imp$covariance)) < 0.08)

# 2. Use Case B: Operational Failure-Cascade Discrete BN & Exact Bayes Inference
bn_rsk <- bn_operational_risk()
q_base <- query_bn_risk(bn_rsk)
# Probability distributions for every node must sum to 1
for (nd in names(q_base$marginals)) {
  stopifnot(abs(sum(q_base$marginals[[nd]]) - 1) < 1e-12)
}

# Verify exact Bayes' theorem: P(RealizedConnected = disconnected | CalibrationReady = not_ready)
q_fail <- query_bn_risk(bn_rsk, evidence = list(CalibrationReady = "not_ready"))
q_disc <- query_bn_risk(bn_rsk, evidence = list(RealizedConnected = "disconnected"))
p_disc_prior <- unname(q_base$marginals$RealizedConnected["disconnected"])
p_fail_prior <- unname(q_base$marginals$CalibrationReady["not_ready"])
p_fail_given_disc <- unname(q_disc$marginals$CalibrationReady["not_ready"])
bayes_exact <- (p_fail_given_disc * p_disc_prior) / p_fail_prior
stopifnot(abs(unname(q_fail$marginals$RealizedConnected["disconnected"]) - bayes_exact) < 1e-12)

# Pre-simulation risk comparison distinguishes disconnected, fragile, and robust plans
d_disc <- create_rating_design(30, 4, c("Content", "Organization", "Language"), 1, connected = FALSE)
d_rob  <- create_rating_design(60, 4, c("Content", "Organization", "Language"), 3, connected = TRUE)
comp_r <- compare_rating_designs(list(disconnected = d_disc, robust = d_rob), allow_varying_people = TRUE)
pred <- predict_design_risk(comp_r, bn_rsk)
stopifnot(pred$P_Connected[1L] == 0,
          pred$P_CalibrationReady[1L] == 0,
          pred$P_CalibrationReady[2L] > 0.80,
          all(pred$Basis == "heuristic_prior"))

if (requireNamespace("ggplot2", quietly = TRUE)) {
  pg <- plot(bn_gen)
  pr <- plot(bn_rsk, evidence = list(CalibrationReady = "not_ready"))
  stopifnot(inherits(pg, "ggplot"), inherits(pr, "ggplot"))
  ggplot2::ggplot_build(pg)
  ggplot2::ggplot_build(pr)
}

if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0") {
  d_sim <- create_rating_design(36, 4, c("Content", "Organization", "Language"), 2)
  comp_s <- compare_rating_designs(list(plan = d_sim), max_essays_per_rater = 12)
  sim_bn <- simulate_rating_designs(
    comp_s,
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.4, r2 = -0.1, r3 = 0.1, r4 = 0.4),
    criterion_difficulty = c(Content = -0.2, Organization = 0, Language = 0.2),
    nsim = 4L, seed = 702L,
    bn_model = bn_gen,
    bn_risk = bn_rsk
  )
  stopifnot(nrow(sim_bn$replicates) == 4L,
            identical(sim_bn$conditions$GeneratingModel, "RSM+BN"),
            identical(sim_bn$conditions$Missingness, "bn_operational_cascade"))

  bn_post <- fit_bn_from_simulation(sim_bn, bn_rsk, min_person_r2 = 0.70, max_rater_rmse = 0.35)
  stopifnot(isTRUE(bn_post$fitted), bn_post$n_observations == 4L,
            all(predict_design_risk(comp_s, bn_post)$Basis == "empirical_posterior"))
  q_post <- query_bn_risk(bn_post)
  for (nd in names(q_post$marginals)) {
    stopifnot(abs(sum(q_post$marginals[[nd]]) - 1) < 1e-12)
  }
}
