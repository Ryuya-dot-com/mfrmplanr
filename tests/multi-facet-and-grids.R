library(mfrmplanr)

# 1. Holistic 2-facet (Person x Rater) design
d2 <- create_rating_design(24, 4, criteria = NULL, raters_per_examinee = 2, topology = "spiral")
stopifnot(identical(names(d2), c("Person", "Rater")), nrow(d2) == 48L)
c2 <- compare_rating_designs(list(holistic = d2))
stopifnot(c2$overview$Components == 1L, c2$overview$ContextCells == 1L)

# 2. 4-facet (Person x Rater x Criterion x Task) design & anchor topology
d4_sp <- create_rating_design(
  24, 4, criteria = c("Content", "Language"),
  extra_facets = list(Task = c("T1", "T2")),
  raters_per_examinee = 2, topology = "spiral"
)
d4_an <- create_rating_design(
  24, 4, criteria = c("Content", "Language"),
  extra_facets = list(Task = c("T1", "T2")),
  raters_per_examinee = 1, topology = "anchor", anchor_examinees = 4
)
stopifnot(identical(names(d4_sp), c("Person", "Rater", "Criterion", "Task")),
          nrow(d4_sp) == 24L * 2L * 4L)
c4 <- compare_rating_designs(list(spiral = d4_sp, anchor = d4_an))
stopifnot(all(c4$overview$Components == 1L), all(c4$overview$ContextCells == 4L))

# 3. Candidate grid + exact-SD normal quantile parameter construction
grid <- create_candidate_grid(
  n_examinees = c(24, 48), n_raters = 6,
  criteria = c("C1", "C2", "C3"), extra_facets = list(Task = c("T1", "T2")),
  topology = "spiral", raters_per_examinee = 2
)
stopifnot(identical(grid$overview$Examinees, c(24L, 48L)))
params <- make_planning_parameters(
  grid, n_cat = 5L, rater_sd = 0.40,
  facet_sds = c(Criterion = 0.25, Task = 0.35)
)
stopifnot(abs(mean(params$rater_severity)) < 1e-14,
          abs(sd(params$rater_severity) - 0.40) < 1e-14,
          abs(sd(params$facet_effects$Criterion) - 0.25) < 1e-14,
          abs(sd(params$facet_effects$Task) - 0.35) < 1e-14)

if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0") {
  # Simulate holistic 2-facet design + random rater panel mode
  sim2_rand <- simulate_rating_designs(
    c2, thresholds = c(-0.8, 0, 0.8),
    rater_severity = 0.45,
    rater_panel = "random",
    rater_contrasts = list(r1_r2 = c(r1 = 1, r2 = -1)),
    nsim = 3L, seed = 501L
  )
  stopifnot(sim2_rand$summary$Usable == 3L,
            identical(sim2_rand$conditions$Panel, "random"),
            length(unique(sim2_rand$contrast_intervals$Truth)) == 3L)
  fit_r1 <- fit_design_replicate(sim2_rand, replicate = 1L)
  stopifnot(inherits(fit_r1, "mfrm_fit"))

  # Simulate 4-facet PCM with step_facet = "Task" and multi-estimator MML vs JML across varying P
  sim_grid <- simulate_rating_designs(
    grid,
    thresholds = list(T1 = c(-1, 0, 1), T2 = c(-0.6, 0, 0.6)),
    rater_severity = params$rater_severity,
    facet_effects = params$facet_effects,
    model = "PCM", step_facet = "Task",
    method = c("MML", "JML"), mml_population = "estimate",
    nsim = 3L, seed = 502L, keep_diagnostics = TRUE
  )
  stopifnot(nrow(sim_grid$summary) == 4L,
            all(c("MML", "JML") %in% sim_grid$summary$Estimator),
            all(is.finite(sim_grid$summary$MeanScaleRatio)),
            all(c("Person", "Rater", "Criterion", "Task") %in% unique(sim_grid$diagnostics$reliability$Facet)))

  # 3-tier MCSE ranking check (<15 reps triggers Borderline rather than blind Pass)
  rk <- summary(sim_grid, type = "ranking", min_usable_rate = 0.5, min_person_r2 = 0.5, max_rater_rmse = 0.6)
  stopifnot(nrow(rk) == 4L,
            all(c("Tier", "PersonR2MCSE", "RaterMCSE") %in% names(rk)),
            all(rk$Tier %in% c("Pass", "Borderline", "Shortfall")),
            any(rk$Tier == "Borderline"))
}
