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
  pr <- plot(bn_rsk, evidence = list(CalibrationReady = "not_ready"), comparison = comp_r)
  stopifnot(inherits(pg, "ggplot"), inherits(pr, "ggplot"))
  for (p in list(pg, pr)) {
    edited <- p + ggplot2::labs(colour = "Node group")
    stopifnot(is.null(p$labels$title), is.null(p$labels$subtitle), is.null(p$labels$caption),
              is.null(p$labels$colour), identical(edited$labels$colour, "Node group"),
              inherits(edited$scales$get_scales("colour")$name, "waiver"),
              identical(attr(edited, "mfrmplanr_notes"), attr(p, "mfrmplanr_notes")))
  }
  notes <- attr(pr, "mfrmplanr_notes")
  stopifnot(any(grepl("Criterion", attr(pg, "mfrmplanr_notes"))),
            any(grepl(paste("Candidate:", comp_r$overview$Design[1L]), notes, fixed = TRUE)),
            any(grepl("CalibrationReady=not_ready", notes, fixed = TRUE)),
            any(grepl("Heuristic prior", notes)))
  if (requireNamespace("plotly", quietly = TRUE)) {
    w <- plot(bn_rsk, evidence = list(CalibrationReady = "not_ready"), comparison = comp_r,
              interactive = TRUE)
    stopifnot(is.null(w$x$layout$title), identical(attr(w, "mfrmplanr_notes"), notes))
    # Unsupported label layers used to leave the interactive graph unlabelled.
    text_labels <- function(widget) {
      traces <- widget$preRenderHook(widget)$x$data
      text <- unlist(lapply(traces, function(tr) if (identical(tr$mode, "text")) tr$text))
      sort(gsub("<br */?>", "\n", unname(text)))
    }
    edge_labels <- sprintf("%.2f", c(edges$weight, rep(.40, 3), rep(-.15, 3)))
    stopifnot(identical(text_labels(w), sort(pr$data$TopState)),
              identical(text_labels(plot(bn_gen, interactive = TRUE)),
                        sort(c(pg$data$Label, edge_labels))))
  }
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

# Panel-level risk is the probability of at least one whole-rater dropout.
rates <- c(low = .02, moderate = .08, high = .22)
risk <- bn_operational_risk(rates, c(0, 0, 0), workload_limit = 6)
g <- create_candidate_grid(c(11, 24), 6, topology = "spiral")
prob <- predict_design_risk(g, risk)$P_RaterDropout
for (i in seq_along(g$designs)) {
  load <- table(unique(g$designs[[i]][c("Person", "Rater")])$Rater)
  expected <- 1 - prod(1 - rates[1L + (load > 3.9) + (load > 6)])
  q <- query_bn_risk(risk, comparison = g, design = names(g$designs)[i])
  stopifnot(abs(prob[i] - expected) < 1e-12, abs(q$marginals$RaterDropout["present"] - expected) < 1e-12)
}

cpt <- risk$cpts$RaterDropout
for (values in list(c(1.1, -.1), c(.4, .4), c(NA, .2))) {
  bad <- cpt
  bad[, 1L] <- values
  stopifnot(inherits(try(bn_operational_risk(custom_cpts = list(RaterDropout = bad)), silent = TRUE), "try-error"))
}
bad <- cpt[2:1, , drop = FALSE]
stopifnot(inherits(try(bn_operational_risk(custom_cpts = list(RaterDropout = bad)), silent = TRUE), "try-error"))
cpt["present", ] <- .4
cpt["none", ] <- .6
panel_prior <- bn_operational_risk(custom_cpts = list(RaterDropout = cpt))
stopifnot(all(abs(predict_design_risk(g, panel_prior)$P_RaterDropout - .4) < 1e-12))

if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  grid <- function(n, k = 2L) create_candidate_grid(n, 6, sprintf("Cr%02d", 1:4),
    topology = "spiral", raters_per_examinee = k)
  simulate <- function(g, methods = "MML", risk = NULL, n = 1L, ...) {
    p <- make_planning_parameters(g)
    simulate_rating_designs(g, p$thresholds, p$rater_severity, p$criterion_difficulty,
      rating_min = p$rating_min, seed = 2026L, nsim = n, method = methods, bn_risk = risk, ...)
  }
  zero_one <- bn_operational_risk(c(0, 0, 1), c(0, 0, 0))
  drift <- bn_generating_model(workload_drift = .3, fatigue_noise_sd = .12)
  solo <- simulate(grid(30), risk = zero_one)
  both <- simulate(grid(c(30, 90)), risk = zero_one, bn_model = drift, keep_scores = TRUE)
  stopifnot(solo$replicates$ObservedRatingCells == 240L,
            identical(both$replicates$ObservedRatingCells, c(240L, 0L)),
            identical(both$replicates$DroppedRaters, c(0L, 6L)))
  score <- both$scores[both$scores$Design == both$replicates$Design[1L], ]
  replay <- fit_design_replicate(both)
  stopifnot(all(is.finite(score$Estimate)),
            max(abs(score$Estimate - both$replicates$TruthLocationShift[1L] -
              coef(replay, type = "person")[paste0("Person:", score$Person)])) < 1e-6)
  excluded <- fit_bn_from_simulation(simulate(grid(30, 1L), n = 15L))
  stopifnot(excluded$n_observations == 0L, all(vapply(excluded$empirical_counts, sum, numeric(1)) == 0))
  a <- simulate(grid(30), n = 15L)
  b <- simulate(grid(30), methods = c("MML", "JML"), n = 15L)
  single <- fit_bn_from_simulation(a)
  joint <- fit_bn_from_simulation(b)
  stopifnot(identical(single$empirical_counts$RaterDropout, joint$empirical_counts$RaterDropout),
            identical(single$cpts$RaterDropout, joint$cpts$RaterDropout), joint$n_observations == 15L,
            "Estimator" %in% joint$nodes$CalibrationReady$parents,
            "Estimator" %in% joint$nodes$TargetPrecisionMet$parents)
  for (method in c("MML", "JML")) {
    separate <- if (method == "MML") single else fit_bn_from_simulation(simulate(grid(30), methods = method, n = 15L))
    stopifnot(isTRUE(all.equal(unname(joint$cpts$CalibrationReady[, , , method]),
                               unname(separate$cpts$CalibrationReady))),
              isTRUE(all.equal(unname(joint$cpts$TargetPrecisionMet[, , , , method]),
                               unname(separate$cpts$TargetPrecisionMet))))
  }
  r <- summary(a, type = "ranking")
  stopifnot(r$Tier == "Borderline", r$UsableRate == 1,
            abs(r$UsableLower - .025^(1/15)) < 1e-12, r$UsableUpper == 1)
  # A missed rating is not evidence that a rater dropped out.
  lost <- simulate(grid(30), cell_missing = 1)
  post_lost <- fit_bn_from_simulation(lost)
  stopifnot(lost$replicates$ObservedRaters == 0, lost$replicates$DroppedRaters == 0L,
            post_lost$empirical_counts$RaterDropout[1L, 1L] == 1L)
}
