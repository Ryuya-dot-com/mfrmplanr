library(mfrmplanr)

# ------------------------------------------------------------------------------
# 1. Analytical Expected-Information Screen & Two-Stage Funnel (Theme 5)
# ------------------------------------------------------------------------------
grid_ps <- create_candidate_grid(
  n_examinees = c(30L, 60L),
  n_raters = 6L,
  criteria = sprintf("Cr%02d", 1:3),
  topology = "panel_share",
  raters_per_examinee = 2L,
  anchor_examinees = c(0L, 4L, 16L)
)
pr_ps <- make_planning_parameters(
  grid_ps, n_cat = 5L, rater_sd = 0.25,
  panel_gap = 0.0, cohort_gap = 0.80, seed = 2026L
)

scr_cml <- screen_candidate_designs(
  grid_ps, params = pr_ps, method = c("CML", "MML"),
  contrast_tolerance = 0.35,
  bias_target = list(rater = "r1", criterion = "Cr01", shift = 0.60),
  min_person_r2 = 0.70, max_rater_rmse = 0.35, top_k = 2L
)
stopifnot(
  inherits(scr_cml, "mfrmplanr_screen"),
  length(scr_cml$selected_designs) == 2L,
  length(scr_cml$filtered_comparison$designs) == 2L
)
tb_scr <- summary(scr_cml)
# Zero-bridge (`share0`) CML contrast must be detected as unidentified analytically,
# while MML contrast remains algebraically identified (via normal population prior):
sh0_cml <- tb_scr[tb_scr$BaseDesign == "P30_R6_share0_m2" & tb_scr$Estimator == "CML", ]
sh0_mml <- tb_scr[tb_scr$BaseDesign == "P30_R6_share0_m2" & tb_scr$Estimator == "MML", ]
stopifnot(
  !isTRUE(sh0_cml$ContrastIdentified),
  is.na(sh0_cml$AnalyticalContrastSE),
  isTRUE(sh0_mml$ContrastIdentified),
  is.finite(sh0_mml$AnalyticalContrastSE)
)
# Contrast SE shrinks monotonically as shared examinees increase from 4 to 16:
se_4  <- tb_scr$AnalyticalContrastSE[tb_scr$BaseDesign == "P60_R6_share4_m2"  & tb_scr$Estimator == "CML"]
se_16 <- tb_scr$AnalyticalContrastSE[tb_scr$BaseDesign == "P60_R6_share16_m2" & tb_scr$Estimator == "CML"]
stopifnot(is.finite(se_4), is.finite(se_16), se_16 < se_4)
invisible(capture.output(print(scr_cml)))

# ------------------------------------------------------------------------------
# 2. Sparse Optimization, K >= 3 Multi-Panel Linking & Live Monitoring (Theme 2)
# ------------------------------------------------------------------------------
caps <- c(5L, 5L, 8L, 8L, 12L, 12L)
opt_d <- optimize_rating_design(
  n_examinees = 24L, n_raters = 6L, raters_per_examinee = 2L,
  rater_capacity = caps, criteria = c("Cr01", "Cr02"),
  criterion = "A_optimal", max_swaps = 600L, seed = 101L
)
opt_meta <- attr(opt_d, "optimization")
stopifnot(
  all(opt_meta$rater_workloads <= caps),
  sum(opt_meta$rater_workloads) == 48L,
  opt_meta$final_loss <= opt_meta$initial_loss + 1e-12,
  opt_meta$final_fiedler > 0
)

mp_ring <- create_multi_panel_design(
  panel_examinees = c(16L, 16L, 16L),
  panel_raters = c(3L, 3L, 3L),
  raters_per_examinee = 2L,
  bridge_examinees = 4L,
  link_topology = "ring",
  criteria = c("Cr01", "Cr02"),
  panel_ability_means = c(-0.5, 0.0, 0.5)
)
comp_mp <- compare_rating_designs(list(Ring3 = mp_ring$design), rater_panels = mp_ring$rater_panels)
stopifnot(
  comp_mp$overview$Components == 1L,
  comp_mp$overview$FiedlerValue > 0,
  length(mp_ring$contrasts_vs_ref) == 2L,
  length(mp_ring$contrasts_pairwise) == 3L,
  length(mp_ring$ability_mean) == 48L
)
invisible(capture.output(print(mp_ring)))

# Simulate mid-scoring drop of Panel2-Panel3 and Panel3-Panel1 bridges so network splits:
obs_partial <- mp_ring$design[!(mp_ring$design$Rater %in% c("r7", "r8", "r9")), , drop = FALSE]
obs_partial$Score <- 3L
# Add disconnected Panel 3 internal ratings only:
p3_only <- mp_ring$design[mp_ring$design$Rater %in% c("r7", "r8", "r9") &
                          mp_ring$design$Person %in% paste0("p", 40:48), , drop = FALSE]
p3_only$Score <- 3L
obs_broken <- rbind(obs_partial, p3_only)

prog <- audit_scoring_progress(mp_ring, obs_broken)
stopifnot(
  prog$overview$ActiveComponents == 2L,
  !prog$overview$ConnectedNow,
  any(!prog$contrasts$IdentifiedNow)
)
invisible(capture.output(print(prog)))

sug <- suggest_bridge_assignments(
  mp_ring, observed_data = obs_broken, n_add = 3L,
  criterion = "contrast_optimal", contrast_weights = mp_ring$contrasts_vs_ref
)
stopifnot(
  !sug$before$connected,
  sug$after$connected,
  nrow(sug$recommendations) == 3L,
  sug$after$fiedler > 0
)

# ------------------------------------------------------------------------------
# 3. Prospective Multivariate G-Theory & Downstream Intervention Power (Theme 4)
# ------------------------------------------------------------------------------
grid_gt <- create_candidate_grid(
  n_examinees = 36L, n_raters = 6L,
  criteria = c("Fluency", "Accuracy"),
  extra_facets = list(Task = c("T1", "T2")),
  topology = c("spiral", "crossed"),
  raters_per_examinee = 2L
)
S_person <- matrix(c(1.0, 0.7, 0.7, 1.0), 2L, 2L)
S_pt     <- matrix(c(0.4, 0.2, 0.2, 0.4), 2L, 2L)
gt_proj <- project_incomplete_dstudy(
  grid_gt, var_person = S_person, var_person_task = S_pt,
  var_rater = 0.25, var_person_rater = 0.15, var_residual = 0.35
)
stopifnot(
  nrow(gt_proj) == 2L,
  all(gt_proj$G_Calibrated > gt_proj$G_Raw - 1e-8),
  all(gt_proj$G_Calibrated < gt_proj$TaskCeiling_G),
  # Crossed rater design eliminates unadjusted relative rater error (UnadjustedRaterVar == 0):
  abs(gt_proj$UnadjustedRaterVar[gt_proj$Design == "P36_R6_crossed"]) < 1e-12,
  gt_proj$UnadjustedRaterVar[gt_proj$Design == "P36_R6_spiral2"] > 0
)

# Confounded rater panels with zero bridge examinees hit zero power / infinite RequiredNPerGroup;
# adding bridge examinees restores positive power!
pw_conf <- plan_intervention_power(
  n_per_group = c(40L, 120L),
  effect_size = 0.60,
  n_tasks = c(1L, 2L),
  sd_person_task = 0.40,
  panel_confounded = TRUE,
  bridge_examinees = c(0L, 12L)
)
stopifnot(
  all(pw_conf$summary$AnalyticalPower[pw_conf$summary$BridgeExaminees == 0L] == 0),
  all(is.infinite(pw_conf$summary$RequiredNPerGroup[pw_conf$summary$BridgeExaminees == 0L])),
  all(pw_conf$summary$AnalyticalPower[pw_conf$summary$BridgeExaminees == 12L] > 0.30)
)
invisible(capture.output(print(pw_conf)))

# ------------------------------------------------------------------------------
# 4. mfrmr-backed checks: Analytical vs MC, Halo Remedies, Reporting Scale,
#    Latent-Regression Power, GMFRM / Centrality / Drift (Themes 1, 3, 4, 5)
# ------------------------------------------------------------------------------
if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  # 4a. Two-stage screen_top_k funnel in simulate_rating_designs():
  sim_funnel <- simulate_rating_designs(
    grid_ps,
    thresholds = pr_ps$thresholds,
    rater_severity = pr_ps$rater_severity,
    criterion_difficulty = pr_ps$criterion_difficulty,
    ability_mean = pr_ps$ability_mean,
    rating_min = pr_ps$rating_min,
    rater_contrasts = pr_ps$panel_contrast,
    method = "CML",
    nsim = 3L,
    seed = 2026L,
    screen_top_k = 2L
  )
  stopifnot(
    !is.null(sim_funnel$analytical_screen),
    nrow(sim_funnel$summary) == 2L,
    setequal(sim_funnel$summary$Design, sim_funnel$analytical_screen$selected_designs)
  )

  # 4b. Halo design-effect estimation, cluster_adjusted SE, bundle_sum remedy & reporting scale:
  d_halo <- create_candidate_grid(
    n_examinees = 36L, n_raters = 6L,
    criteria = sprintf("Cr%02d", 1:4),
    topology = "panel_share", raters_per_examinee = 2L, anchor_examinees = 12L
  )
  pr_halo <- make_planning_parameters(d_halo, n_cat = 5L, rater_sd = 0.25, panel_gap = 0.35, seed = 99L)
  bn_halo <- bn_generating_model(facet = "Criterion", halo_sd = 0.75)

  sim_naive <- simulate_rating_designs(
    d_halo, thresholds = pr_halo$thresholds, rater_severity = pr_halo$rater_severity,
    criterion_difficulty = pr_halo$criterion_difficulty, rating_min = pr_halo$rating_min,
    rater_contrasts = pr_halo$panel_contrast, reference_plan = "equal_common",
    bn_model = bn_halo, method = "CML", se_type = "model",
    keep_scores = TRUE, nsim = 6L, seed = 314L
  )
  sim_adj <- simulate_rating_designs(
    d_halo, thresholds = pr_halo$thresholds, rater_severity = pr_halo$rater_severity,
    criterion_difficulty = pr_halo$criterion_difficulty, rating_min = pr_halo$rating_min,
    rater_contrasts = pr_halo$panel_contrast, reference_plan = "equal_common",
    bn_model = bn_halo, method = "CML", se_type = "cluster_adjusted",
    keep_scores = TRUE, nsim = 6L, seed = 314L
  )
  sim_bnd <- simulate_rating_designs(
    d_halo, thresholds = pr_halo$thresholds, rater_severity = pr_halo$rater_severity,
    criterion_difficulty = pr_halo$criterion_difficulty, rating_min = pr_halo$rating_min,
    rater_contrasts = pr_halo$panel_contrast, reference_plan = "equal_common",
    bn_model = bn_halo, method = "CML", halo_remedy = "bundle_sum",
    keep_scores = TRUE, nsim = 6L, seed = 314L
  )

  ct_naive <- summary(sim_naive, type = "contrasts", tolerance = 0.30)
  ct_adj   <- summary(sim_adj,   type = "contrasts", tolerance = 0.30)
  ct_rep   <- summary(sim_adj,   type = "contrasts", tolerance = 0.25, scale = "reporting")
  rk_fair  <- summary(sim_bnd,   type = "ranking", min_usable_rate = 0.80,
                      max_fair_rmse = 0.60, min_fair_coverage = 0.50,
                      cut = 3.0, cut_scale = "fair", min_cut_accuracy = 0.60)
  stopifnot(
    # Cluster-adjusted contrast width under strong halo is strictly wider than naive model SE!
    ct_adj$MeanWidth > ct_naive$MeanWidth * 1.15,
    sim_adj$summary$MeanFairWidth > sim_naive$summary$MeanFairWidth,
    identical(ct_rep$Scale, "reporting_points"),
    all(is.finite(sim_bnd$summary$MeanFairRMSE)),
    "CutAccuracy" %in% names(rk_fair),
    !identical(summary(sim_naive, type = "specification"), summary(sim_adj, type = "specification")),
    !identical(summary(sim_naive, type = "specification"), summary(sim_bnd, type = "specification"))
  )

  # 4c. Monte Carlo 1-stage MML latent regression vs 2-stage EAP in plan_intervention_power():
  pw_mc <- plan_intervention_power(
    n_per_group = 24L, effect_size = 0.70, n_raters = 4L,
    raters_per_examinee = 2L, n_criteria = 3L, nsim = 2L, seed = 55L
  )
  stopifnot(
    !is.null(pw_mc$monte_carlo),
    is.finite(pw_mc$monte_carlo$MC_Bias_LatentReg),
    is.finite(pw_mc$monte_carlo$MC_Power_LatentReg)
  )

  # 4d. Extended rater effects (GMFRM slopes, centrality, cut shift) & session drift:
  d_re <- create_candidate_grid(
    n_examinees = 30L, n_raters = 4L, criteria = c("Cr01", "Cr02", "Cr03"),
    topology = "spiral", raters_per_examinee = 2L
  )
  re_out <- simulate_rater_effects(
    d_re, n_cat = 5L, rater_slope_sd = 0.30, centrality_sd = 0.25,
    cut_shift = list(cut = 0, shift = 0.30, bandwidth = 0.40),
    fit_models = c("RSM", "PCM_Rater", "GMFRM"), nsim = 2L, seed = 77L
  )
  stopifnot(
    inherits(re_out, "mfrmplanr_rater_effects"),
    nrow(re_out$summary) == 3L,
    all(re_out$summary$Converged >= 1L),
    is.finite(re_out$summary$MeanSlopeRMSE[re_out$summary$FitModel == "GMFRM"])
  )
  invisible(capture.output(print(re_out)))

  dr_out <- simulate_drift_design(
    n_waves = 3L, examinees_per_wave = 16L, n_raters = 4L,
    raters_per_examinee = 2L, daily_anchors = c(0L, 4L),
    drift_mode = "shock", drift_sd = 0.30, nsim = 2L, seed = 88L
  )
  stopifnot(
    inherits(dr_out, "mfrmplanr_drift_simulation"),
    nrow(dr_out$summary) == 2L,
    all(is.finite(dr_out$summary$TrajectoryRMSE_Drift))
  )
  invisible(capture.output(print(dr_out)))

  # 4e. 1-stage and 2-stage hierarchical random-testlet MML calibration (mfrmr >= 0.4.1):
  if ("fit_mfrm_testlet" %in% getNamespaceExports("mfrmr")) {
    d_tst1 <- create_candidate_grid(
      n_examinees = 48L, n_raters = 6L,
      criteria = sprintf("Cr%02d", 1:4),
      topology = "panel_share", raters_per_examinee = 2L, anchor_examinees = 16L
    )
    pr_tst1 <- make_planning_parameters(d_tst1, n_cat = 5L, rater_sd = 0.25, panel_gap = 0.35, seed = 99L)
    bn_tst1 <- bn_generating_model(facet = "Criterion", halo_sd = 0.85)

    sim_mml_naive <- simulate_rating_designs(
      d_tst1, thresholds = pr_tst1$thresholds, rater_severity = pr_tst1$rater_severity,
      criterion_difficulty = pr_tst1$criterion_difficulty, rating_min = pr_tst1$rating_min,
      rater_contrasts = pr_tst1$panel_contrast, reference_plan = "equal_common",
      bn_model = bn_tst1, method = "MML", mml_population = "estimate",
      halo_remedy = "none", keep_diagnostics = TRUE, nsim = 3L, seed = 314L
    )
    sim_mml_tst <- simulate_rating_designs(
      d_tst1, thresholds = pr_tst1$thresholds, rater_severity = pr_tst1$rater_severity,
      criterion_difficulty = pr_tst1$criterion_difficulty, rating_min = pr_tst1$rating_min,
      rater_contrasts = pr_tst1$panel_contrast, reference_plan = "equal_common",
      bn_model = bn_tst1, method = "MML", mml_population = "estimate",
      halo_remedy = "testlet_mml", keep_diagnostics = TRUE, nsim = 3L, seed = 314L
    )
    diag_tst  <- summary(sim_mml_tst, type = "diagnostics")
    ademp_tst <- format_ademp_report(sim_mml_tst)
    stopifnot(
      identical(sim_mml_tst$settings$testlet_facets, "Rater"),
      all(sim_mml_tst$replicates$TestletVariance1 > 0.25),
      sim_mml_tst$summary$MeanScaleRatio > sim_mml_naive$summary$MeanScaleRatio + 0.08,
      sim_mml_tst$summary$MeanFairWidth > sim_mml_naive$summary$MeanFairWidth * 1.15,
      sim_mml_tst$summary$MeanFairCoverage > sim_mml_naive$summary$MeanFairCoverage + 0.10,
      nrow(diag_tst) > 0L,
      grepl("testlet_mml", ademp_tst, fixed = TRUE)
    )

    # 2-stage hierarchical Person -> Task -> Task:Rater random-testlet simulation:
    d_2s <- create_candidate_grid(
      n_examinees = 40L, n_raters = 3L, criteria = c("Cr01", "Cr02", "Cr03", "Cr04"),
      extra_facets = list(Task = c("Ta01", "Ta02", "Ta03")),
      topology = "spiral", raters_per_examinee = 2L
    )
    pr_2s <- make_planning_parameters(d_2s, n_cat = 4L, seed = 515L)
    bn_2s <- bn_generating_model("Criterion", task_sd = 0.70, halo_sd = 0.80)
    sim_2s <- simulate_rating_designs(
      d_2s, thresholds = pr_2s$thresholds, rater_severity = pr_2s$rater_severity,
      criterion_difficulty = pr_2s$criterion_difficulty, facet_effects = pr_2s$facet_effects,
      rating_min = pr_2s$rating_min, bn_model = bn_2s,
      method = "MML", mml_population = "estimate", halo_remedy = "testlet_mml",
      nsim = 2L, seed = 515L
    )
    stopifnot(
      identical(sim_2s$settings$testlet_facets, c("Task", "Rater")),
      all(is.finite(sim_2s$replicates$TestletVariance1) & sim_2s$replicates$TestletVariance1 > 0.15),
      all(is.finite(sim_2s$replicates$TestletVariance2) & sim_2s$replicates$TestletVariance2 > 0.15)
    )
  } else {
    err_tst <- tryCatch(
      simulate_rating_designs(
        d_halo, thresholds = pr_halo$thresholds, rater_severity = pr_halo$rater_severity,
        criterion_difficulty = pr_halo$criterion_difficulty, rating_min = pr_halo$rating_min,
        method = "MML", halo_remedy = "testlet_mml", nsim = 1L, seed = 1L
      ),
      error = identity
    )
    stopifnot(inherits(err_tst, "error"), grepl("fit_mfrm_testlet", conditionMessage(err_tst), fixed = TRUE))
  }
}
