library(mfrmplanr)

if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0") {
  # 1. MML three population modes in mfrmr 0.4.0
  d <- create_rating_design(36, 4, c("A", "B", "C"), raters_per_examinee = 2)
  comp <- compare_rating_designs(list(plan = d))
  stopifnot(is.finite(comp$overview$FiedlerValue), comp$overview$FiedlerValue > 0)

  panels <- c(r1 = "Panel1", r2 = "Panel1", r3 = "Panel2", r4 = "Panel2")
  comp_pan <- compare_rating_designs(list(plan = d), rater_panels = panels)
  res_tbl <- comp_pan$audits$plan$panel_resistance
  stopifnot(is.data.frame(res_tbl), is.finite(res_tbl$EffectiveResistance[1L]),
            res_tbl$EffectiveResistance[1L] > 0)

  for (pm in c("fixed_standard_normal", "estimate", "estimate_mean")) {
    sim <- simulate_rating_designs(
      comp, thresholds = c(-1, 0, 1),
      rater_severity = c(r1 = -0.5, r2 = -0.1, r3 = 0.1, r4 = 0.5),
      criterion_difficulty = c(A = -0.2, B = 0, C = 0.2),
      nsim = 2L, seed = 401L, method = "MML", mml_population = pm
    )
    stopifnot(all(sim$summary$Attempted == 2L), all(sim$summary$Usable > 0L),
              identical(sim$summary$PopulationMode, pm))
    if (pm == "estimate_mean") {
      stopifnot(all(sim$replicates$PopulationSD == 1),
                all(is.finite(sim$replicates$PopulationMean)))
    }
  }

  # 2. Partial rater anchors linking two otherwise disconnected rater panels
  p1 <- expand.grid(Person = paste0("p", 1:20), Rater = c("r1", "r2"),
                    Criterion = c("A", "B"), stringsAsFactors = FALSE)
  p2 <- expand.grid(Person = paste0("p", 21:40), Rater = c("r3", "r4"),
                    Criterion = c("A", "B"), stringsAsFactors = FALSE)
  split_d <- rbind(p1, p2)
  comp_split <- compare_rating_designs(list(split = split_d), allow_varying_people = FALSE)
  stopifnot(comp_split$overview$Components == 2L, comp_split$overview$FiedlerValue == 0)

  # Anchor one rater per component (r1 and r3), leaving r2 and r4 free!
  sim_part <- simulate_rating_designs(
    comp_split, thresholds = c(-0.8, 0, 0.8),
    rater_severity = c(r1 = -0.4, r2 = 0.2, r3 = -0.1, r4 = 0.5),
    criterion_difficulty = c(A = -0.2, B = 0.2),
    rater_anchors = c(r1 = -0.4, r3 = -0.1),
    rater_contrasts = list(free_diff = c(r2 = 1, r4 = -1)),
    nsim = 2L, seed = 402L, method = "MML"
  )
  stopifnot(sim_part$summary$Attempted == 2L,
            sim_part$summary$Usable == 2L,
            all(sim_part$replicates$RaterStatus == "free_raters_anchored"),
            all(sim_part$replicates$RatersEvaluated == 2L),
            all(is.finite(sim_part$replicates$RaterRMSE)),
            all(sim_part$contrast_intervals$Provided))

  # 3. Fair Average conditional interval coverage via mfrmr 0.4.0
  ref <- expand.grid(Rater = paste0("r", 1:4), Criterion = c("A", "B", "C"), stringsAsFactors = FALSE)
  sim_fair <- simulate_rating_designs(
    comp, thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.5, r2 = -0.1, r3 = 0.1, r4 = 0.5),
    criterion_difficulty = c(A = -0.2, B = 0, C = 0.2),
    reference_plan = ref, nsim = 2L, seed = 403L, method = "MML", mml_population = "estimate"
  )
  stopifnot("MeanFairCoverage" %in% names(sim_fair$summary),
            is.finite(sim_fair$summary$MeanFairCoverage))
}
