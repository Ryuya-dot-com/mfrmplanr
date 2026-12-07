library(mfrmplanr)

# 1. Fixed-budget cross-panel sharing topology ("panel_share")
grid <- create_candidate_grid(
  n_examinees = 60, n_raters = 6, criteria = sprintf("C%d", 1:4),
  topology = "panel_share", raters_per_examinee = 2,
  anchor_examinees = c(3, 15, 30, 60)
)
ov <- grid$overview
stopifnot(
  nrow(ov) == 4L,
  all(ov$RatingCells == 480L),
  all(ov$Connected),
  all(ov$Components == 1L)
)

panel_a <- paste0("r", 1:3)
panel_b <- paste0("r", 4:6)
shared_sets <- lapply(grid$designs, function(d) {
  pa <- unique(d$Person[d$Rater %in% panel_a])
  pb <- unique(d$Person[d$Rater %in% panel_b])
  intersect(pa, pb)
})
stopifnot(
  identical(lengths(shared_sets), c(P60_R6_share3_m2 = 3L, P60_R6_share15_m2 = 15L,
                                    P60_R6_share30_m2 = 30L, P60_R6_share60_m2 = 60L)),
  all(shared_sets[[1L]] %in% shared_sets[[2L]]),
  all(shared_sets[[2L]] %in% shared_sets[[3L]]),
  all(shared_sets[[3L]] %in% shared_sets[[4L]])
)

# Disconnected k = 0 check
err0 <- tryCatch(
  create_rating_design(20, 6, c("C1", "C2"), topology = "panel_share", anchor_examinees = 0, connected = TRUE),
  error = identity
)
stopifnot(inherits(err0, "error"))
disc0 <- create_rating_design(20, 6, c("C1", "C2"), topology = "panel_share", anchor_examinees = 0, connected = FALSE)
stopifnot(nrow(disc0) == 80L)

# Infeasible non-shared counts rejected upfront; cyclic R=8, P=8, share=8 connected:
err_infeas <- tryCatch(
  create_candidate_grid(20, 4, raters_per_examinee = 3, topology = "panel_share", anchor_examinees = c(0, 2, 10)),
  error = identity
)
stopifnot(inherits(err_infeas, "error"))
d_r8_p8 <- create_rating_design(8, 8, raters_per_examinee = 2, topology = "panel_share", anchor_examinees = 8)
stopifnot(
  nrow(d_r8_p8) == 16L,
  length(intersect(unique(d_r8_p8$Person[d_r8_p8$Rater %in% paste0("r", 1:4)]),
                   unique(d_r8_p8$Person[d_r8_p8$Rater %in% paste0("r", 5:8)]))) == 8L
)

# Analytic 80% two-sided equivalence formula uses qnorm(0.90) (= 75 at c = 0.8, tol = 0.30):
stopifnot(ceiling(((qnorm(0.975) + qnorm(0.90)) * 0.8 / 0.30)^2) == 75L)

# 2. Exact reporting-score translation & panel/cohort parameter generation
pr <- make_planning_parameters(
  grid, n_cat = 5, model = "RSM", rater_sd = 0.20,
  facet_sds = c(Criterion = sqrt(sum(c(-0.45, -0.15, 0.15, 0.45)^2) / 3)),
  panel_gap = 0.70, cohort_gap = 1.00
)
stopifnot(
  abs(sum(pr$panel_contrast$Panel_B_minus_A * pr$rater_severity) - 0.70) < 1e-12,
  length(pr$ability_mean) == 60L,
  abs(mean(pr$ability_mean[paste0("p", seq(2, 60, by = 2))]) -
        mean(pr$ability_mean[paste0("p", seq(1, 59, by = 2))]) - 1.00) < 1e-12
)
# Multi-P candidate grids preserve exact cohort_gap across every candidate P:
grid_mp <- create_candidate_grid(
  n_examinees = c(30, 60, 90), n_raters = 6, criteria = sprintf("C%d", 1:4),
  topology = "panel_share", raters_per_examinee = 2, anchor_examinees = 6
)
pr_mp <- make_planning_parameters(grid_mp, n_cat = 5, panel_gap = 0, cohort_gap = 1.00)
for (d_mp in grid_mp$designs) {
  pa_only <- setdiff(unique(d_mp$Person[d_mp$Rater %in% panel_a]), unique(d_mp$Person[d_mp$Rater %in% panel_b]))
  pb_only <- setdiff(unique(d_mp$Person[d_mp$Rater %in% panel_b]), unique(d_mp$Person[d_mp$Rater %in% panel_a]))
  stopifnot(abs(mean(pr_mp$ability_mean[pb_only]) - mean(pr_mp$ability_mean[pa_only]) - 1.00) < 1e-12)
}
# Nonfinite delta_logit returns structured NA shift without error, and 4-facet PCM step_facet maps cleanly:
stopifnot(is.na(mfrmplanr:::planner_reporting_shift(pr, NA_real_)$shift_points))
grid_4f <- create_candidate_grid(
  n_examinees = 24, n_raters = 6, criteria = c("C1", "C2", "C3"),
  extra_facets = list(Task = c("T1", "T2")), topology = "panel_share", anchor_examinees = 6
)
pr_pcm_task <- make_planning_parameters(grid_4f, n_cat = 4, model = "PCM", step_facet = "Task", panel_gap = 0.5)
pr_pcm_rater <- make_planning_parameters(grid_4f, n_cat = 4, model = "PCM", step_facet = "Rater", panel_gap = 0.5)
stopifnot(
  is.finite(mfrmplanr:::planner_reporting_shift(pr_pcm_task, 0.30)$shift_points),
  is.finite(mfrmplanr:::planner_reporting_shift(pr_pcm_rater, 0.30)$shift_points)
)
# Reversing PCM step list order leaves reporting-point shift invariant:
pr_pcm_rev <- pr_pcm_task
pr_pcm_rev$thresholds <- rev(pr_pcm_task$thresholds)
stopifnot(
  abs(mfrmplanr:::planner_reporting_shift(pr_pcm_task, 0.70)$shift_points -
        mfrmplanr:::planner_reporting_shift(pr_pcm_rev, 0.70)$shift_points) < 1e-14
)
# Conflicting custom panel memberships across candidate examinee IDs are rejected:
cust20 <- data.frame(Person = paste0("p", 1:20), Rater = c(rep("r1", 10), rep("r4", 10)), stringsAsFactors = FALSE)
cust40 <- data.frame(Person = paste0("p", 1:40), Rater = c(rep("r1", 20), rep("r4", 20)), stringsAsFactors = FALSE)
comp_conflict <- compare_rating_designs(list(D20 = cust20, D40 = cust40), allow_varying_people = TRUE)
stopifnot(inherits(tryCatch(make_planning_parameters(comp_conflict, cohort_gap = 1), error = identity), "error"))
stopifnot(inherits(tryCatch(
  mfrmplanr:::planner_generate_code(
    p_vals = 30L, n_rater = 6L, topology = "panel_share", raters_per_examinee = 2L,
    anchor_examinees = 6L, extra_df = NULL, n_cat = 5L, methods = "CML",
    model = "RSM", step_facet = NULL, reps = 5L, sd_person = 1, sd_rater = 0.2,
    rater_panel = "random", mml_population = "estimate", target_rel = 0.8, target_rater_rmse = 0.2,
    subskill_chain_weight = 0, halo_sd = 0, workload_drift = 0, use_bn_missingness = FALSE,
    seed = 2026L, panel_gap = 0.70
  ),
  error = identity
), "error"))
sh_tol <- mfrmplanr:::planner_reporting_shift(pr, 0.30, 0, 1)
sh_gap <- mfrmplanr:::planner_reporting_shift(pr, 0.70, 0, 1)
stopifnot(abs(sh_tol$shift_points - 1.02) < 0.02, abs(sh_gap$shift_points - 2.37) < 0.02)

# 3. Unequal-cohort simulation (MML bias vs CML invariance) & three-zone summary
if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  sub_grid <- create_candidate_grid(
    n_examinees = 60, n_raters = 6, criteria = sprintf("C%d", 1:4),
    topology = "panel_share", raters_per_examinee = 2, anchor_examinees = c(3, 30)
  )
  sim <- simulate_rating_designs(
    sub_grid,
    thresholds = pr$thresholds,
    rater_severity = pr$rater_severity,
    criterion_difficulty = pr$criterion_difficulty,
    ability_mean = pr$ability_mean,
    rating_min = pr$rating_min,
    method = c("MML", "CML"),
    mml_population = "estimate",
    rater_contrasts = pr$panel_contrast,
    nsim = 6L,
    seed = 2026L
  )
  # Default summary(type = "contrasts") remains unchanged:
  s_plain <- summary(sim, type = "contrasts")
  stopifnot(!"Tolerance" %in% names(s_plain))

  # Three-zone summary with tolerance = 0.30:
  s_zone <- summary(sim, type = "contrasts", tolerance = 0.30)
  stopifnot(
    all(c("Tolerance", "SharedPersons", "MedianSE", "PlanningConstantC",
          "SignalPositive", "SignalNegative", "Equivalent", "Hold", "TypeSError") %in% names(s_zone)),
    all(s_zone$SignalPositive + s_zone$SignalNegative + s_zone$Equivalent + s_zone$Hold == s_zone$Planned)
  )
  # Under +1.00 cohort gap, CML avoids common-mean MML's downward intake bias:
  est_mml3 <- subset(s_zone, Design == "P60_R6_share3_m2 [MML]")
  est_cml3 <- subset(s_zone, Design == "P60_R6_share3_m2 [CML]")
  est_cml30 <- subset(s_zone, Design == "P60_R6_share30_m2 [CML]")
  stopifnot(est_cml3$Bias - est_mml3$Bias > 0.40, abs(est_cml30$Bias) < 0.25)

  # Verify trade-off plot preserves candidate sharing order across equal-RatingCells designs:
  rk_z <- summary(sim, type = "ranking", min_usable_rate = 0.5, min_person_r2 = 0.5, max_rater_rmse = 0.5)
  p_tr <- mfrmplanr:::planner_tradeoff_ggplot(sim, rk_z)
  stopifnot(identical(levels(p_tr$data$PlanFactor), c("P60_R6_share3_m2", "P60_R6_share30_m2")))

  # Disconnected share0 reports SharedPersons = 0 rather than NA:
  grid_disc <- create_candidate_grid(
    n_examinees = 20, n_raters = 6, criteria = c("C1", "C2"),
    topology = "panel_share", raters_per_examinee = 2, anchor_examinees = c(0, 6)
  )
  pr_disc <- make_planning_parameters(grid_disc, n_cat = 4, panel_gap = 0.5)
  sim_disc <- simulate_rating_designs(
    grid_disc, thresholds = pr_disc$thresholds, rater_severity = pr_disc$rater_severity,
    criterion_difficulty = pr_disc$criterion_difficulty, rater_contrasts = pr_disc$panel_contrast,
    nsim = 2L, method = "CML", seed = 2026L
  )
  s_disc <- summary(sim_disc, type = "contrasts", tolerance = 0.30)
  stopifnot(identical(as.numeric(s_disc$SharedPersons), c(0, 6)))

  # Verify check_cml_contrast_bridge detects one-sided shared score separation:
  obs_sep <- data.frame(
    Person = c("p1", "p1", "p2", "p2", "p3", "p3"),
    Rater  = c("r1", "r2", "r3", "r4", "r1", "r4"),
    stringsAsFactors = FALSE
  )
  w_sep <- c(r1 = -0.5, r2 = -0.5, r3 = 0.5, r4 = 0.5)
  # Shared p3 has r1=1 (min) and r4=5 (max): one-sided only -> FALSE
  stopifnot(!mfrmplanr:::check_cml_contrast_bridge(obs_sep, c(2, 3, 2, 3, 1, 5), w_sep, 1L, 5L))
  # Shared p3 has r1=3 and r4=3 (interior on both sides) -> TRUE
  stopifnot(mfrmplanr:::check_cml_contrast_bridge(obs_sep, c(2, 3, 2, 3, 3, 3), w_sep, 1L, 5L))

  # Anchored panels with 0 shared examinees identify two-sided CML contrast via anchors:
  d_anc0 <- create_rating_design(60, 4, criteria = c("C1", "C2", "C3"),
                                 topology = "panel_share", raters_per_examinee = 2,
                                 anchor_examinees = 0, connected = FALSE)
  sim_anc0 <- simulate_rating_designs(
    compare_rating_designs(list(D = d_anc0)),
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.3, r2 = -0.1, r3 = 0.1, r4 = 0.3),
    criterion_difficulty = c(C1 = -0.2, C2 = 0, C3 = 0.2),
    method = "CML",
    rater_anchors = c(r1 = -0.3, r3 = 0.1),
    rater_contrasts = list(Panel = w_sep),
    nsim = 2L, seed = 42L
  )
  stopifnot(all(sim_anc0$contrast_intervals$Provided), all(is.finite(sim_anc0$contrast_intervals$SE)))

  # fit_design_replicate() aligns named ability_mean in both seed and sequential RNG modes:
  am_named <- stats::setNames(rep(c(-1, 1), each = 30), paste0("p", 1:60))
  sim_rep_s <- simulate_rating_designs(
    compare_rating_designs(list(D = sub_grid$designs[[1L]])),
    thresholds = pr$thresholds, rater_severity = pr$rater_severity,
    criterion_difficulty = pr$criterion_difficulty, ability_mean = am_named,
    rating_min = pr$rating_min, nsim = 1L, seed = 42L, keep_scores = TRUE
  )
  f_rep_s <- fit_design_replicate(sim_rep_s, "D", 1L)
  est_s <- stats::coef(f_rep_s, type = "person")[paste0("Person:", sim_rep_s$scores$Person)] +
    sim_rep_s$replicates$TruthLocationShift[1L]
  stopifnot(max(abs(est_s - sim_rep_s$scores$Estimate)) < 1e-10)

  set.seed(42L)
  sim_rep_q <- simulate_rating_designs(
    compare_rating_designs(list(D = sub_grid$designs[[1L]])),
    thresholds = pr$thresholds, rater_severity = pr$rater_severity,
    criterion_difficulty = pr$criterion_difficulty, ability_mean = am_named,
    rating_min = pr$rating_min, nsim = 1L, keep_scores = TRUE
  )
  f_rep_q <- fit_design_replicate(sim_rep_q, "D", 1L)
  est_q <- stats::coef(f_rep_q, type = "person")[paste0("Person:", sim_rep_q$scores$Person)] +
    sim_rep_q$replicates$TruthLocationShift[1L]
  stopifnot(max(abs(est_q - sim_rep_q$scores$Estimate)) < 1e-10)
}
