format_ademp_report <- function(x,
                                params = NULL,
                                methods = "MML",
                                model = c("RSM", "PCM"),
                                mml_population = "fixed_standard_normal",
                                mml_fixed_sd = NULL,
                                ability_mean = 0,
                                ability_sd = 1,
                                rater_panel = c("fixed", "random"),
                                nsim = 100L,
                                seed = NULL,
                                bn_model = NULL,
                                bn_risk = NULL,
                                cell_missing = 0,
                                rater_dropout = 0,
                                rater_anchors = NULL,
                                rater_contrasts = NULL,
                                criterion_contrasts = NULL,
                                panel_tolerance = NULL,
                                reference_plan = NULL,
                                bias_target = NULL,
                                residual_pca = "none",
                                targets = list(
                                  min_usable_rate = 0.90,
                                  min_person_r2 = 0.80,
                                  max_person_rmse = NULL,
                                  max_rater_rmse = 0.20,
                                  max_fair_rmse = NULL
                                ),
                                title = NULL) {
  is_sim <- inherits(x, "mfrmplanr_simulation")
  is_comp <- inherits(x, "mfrmplanr_designs")
  if (!is_sim && !is_comp) {
    stop("`x` must be an 'mfrmplanr_designs' (preregistration) or 'mfrmplanr_simulation' (completed report) object.",
         call. = FALSE)
  }
  if (!is.null(panel_tolerance)) limits <- contrast_tolerance_limits(panel_tolerance)
  if (!is.list(targets)) stop("`targets` must be a list of decision thresholds.", call. = FALSE)

  md_table <- function(df) {
    if (is.null(df) || !nrow(df)) return("_None_")
    hdr <- paste0("| ", paste(names(df), collapse = " | "), " |")
    sep <- paste0("| ", paste(ifelse(vapply(df, is.numeric, logical(1)), "---:", "---"), collapse = " | "), " |")
    fmt_cell <- function(col) {
      if (is.logical(col)) ifelse(is.na(col), "NA", ifelse(col, "Yes", "No"))
      else if (is.integer(col)) ifelse(is.na(col), "NA", as.character(col))
      else if (is.numeric(col)) ifelse(is.finite(col), sprintf("%.3f", col), "NA")
      else ifelse(is.na(col), "NA", gsub("\\|", "/", as.character(col)))
    }
    mat <- do.call(cbind, lapply(df, fmt_cell))
    rows <- apply(mat, 1L, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
    paste(c(hdr, sep, rows), collapse = "\n")
  }

  fmt_num <- function(v, d = 3L) {
    if (is.null(v) || !length(v) || !is.finite(v[1L])) "not set" else sprintf(paste0("%.", d, "f"), v[1L])
  }

  if (is_sim) {
    st <- x$settings
    if (missing(targets) && !is.null(x$settings$ranking_targets)) targets <- x$settings$ranking_targets
    comp <- x$comparison
    ov <- comp$overview
    base_ov <- if ("BaseDesign" %in% names(ov)) ov[!duplicated(ov$BaseDesign), , drop = FALSE] else ov
    if ("BaseDesign" %in% names(base_ov)) base_ov$Design <- base_ov$BaseDesign
    methods_use <- st$method
    model_use <- st$model
    step_facet_use <- st$step_facet
    mml_pop_use <- st$mml_population
    mml_sd_use <- st$mml_fixed_sd
    ab_mean_use <- st$ability_mean
    ab_sd_use <- st$ability_sd
    panel_mode <- if (is.null(st$rater_panel)) "fixed" else st$rater_panel
    nsim_use <- st$nsim
    seed_use <- st$seed
    bn_mod_use <- st$bn_model
    bn_rsk_use <- st$bn_risk
    c_miss_use <- st$cell_missing
    r_drop_use <- st$rater_dropout
    r_anc_use <- st$rater_anchors
    r_con_use <- st$rater_contrasts
    c_con_use <- st$criterion_contrasts
    ref_use <- st$reference_plan
    bias_use <- st$bias_target
    pca_use <- if (is.null(st$residual_pca)) "none" else st$residual_pca
    r_sev_use <- st$rater_severity
    thresholds_use <- st$thresholds
    rating_min_use <- st$rating_min
    person_score_use <- st$person_score
    prov <- x$provenance
  } else {
    comp <- x
    base_ov <- comp$overview
    model_use <- match.arg(model)
    rater_panel <- match.arg(rater_panel)
    panel_mode <- rater_panel
    methods_use <- if (length(comp$person_anchors) && missing(methods)) "JML" else unique(as.character(methods))
    mml_pop_use <- if ("MML" %in% methods_use) mml_population else "not_applicable"
    mml_sd_use <- mml_fixed_sd
    ab_mean_use <- if (!is.null(params$ability_mean)) params$ability_mean else ability_mean
    ab_sd_use <- ability_sd
    nsim_use <- as.integer(nsim)
    seed_use <- seed
    bn_mod_use <- bn_model
    bn_rsk_use <- bn_risk
    c_miss_use <- cell_missing
    r_drop_use <- rater_dropout
    r_anc_use <- rater_anchors
    r_con_use <- if (!is.null(rater_contrasts)) rater_contrasts else comp$rater_contrasts %||% params$panel_contrast
    c_con_use <- criterion_contrasts
    ref_use <- reference_plan
    bias_use <- bias_target
    pca_use <- residual_pca
    r_sev_use <- params$rater_severity
    thresholds_use <- params$thresholds
    step_facet_use <- params$step_facet
    rating_min_use <- if (!is.null(params$rating_min)) params$rating_min else 1L
    person_score_use <- "auto"
    prov <- list(
      R = R.version.string,
      platform = R.version$platform,
      mfrmplanr = as.character(utils::packageVersion("mfrmplanr")),
      mfrmr = if (requireNamespace("mfrmr", quietly = TRUE)) as.character(utils::packageVersion("mfrmr")) else "not_installed",
      draw_order = if (is.null(seed_use)) "canonical_ids_abilities_then_ratings_v1" else "lecuyer_replication_substreams_v1"
    )
  }

  doc_title <- if (!is.null(title) && nzchar(trimws(title))) trimws(title) else {
    if (is_sim) "ADEMP Simulation Study Report: Many-Facet Rating Design Planning"
    else "ADEMP Preregistration Protocol: Many-Facet Rating Design Planning"
  }
  stage_line <- if (is_sim) {
    sprintf("**Stage:** Completed Monte Carlo simulation report (%d planned replications per candidate x estimator)", nsim_use)
  } else {
    sprintf("**Stage:** Pre-simulation preregistration protocol (%d planned replications per candidate x estimator; empirical results pending execution)", nsim_use)
  }

  # Derive ability summary (within-person vs cohort dispersion)
  if (length(comp$person_anchors) && length(ab_mean_use) > 1L)
    ab_mean_use <- ab_mean_use[!names(ab_mean_use) %in% names(comp$person_anchors)]
  all_fixed <- length(comp$person_anchors) && all(vapply(comp$designs, function(d)
    all(d$Person %in% names(comp$person_anchors)), logical(1)))
  ab_homo <- length(ab_mean_use) <= 1L || max(abs(ab_mean_use - mean(ab_mean_use))) < 1e-12
  ab_desc <- if (all_fixed) "Every planned script has a known ability." else if (ab_homo) {
    sprintf("Homogeneous normal N(mean = %.3f, SD = %.3f logits)", mean(ab_mean_use), ab_sd_use)
  } else {
    marg_sd <- sqrt(ab_sd_use^2 + mean((ab_mean_use - mean(ab_mean_use))^2))
    sprintf("Cohort-mixture normal: person-specific means in [%.3f, %.3f] logits, within-person SD = %.3f, implied pooled marginal SD = %.3f logits",
            min(ab_mean_use), max(ab_mean_use), ab_sd_use, marg_sd)
  }

  n_steps <- if (!is.null(thresholds_use)) {
    if (is.list(thresholds_use)) length(thresholds_use[[1L]]) else length(thresholds_use)
  } else NA_integer_
  rubric_desc <- if (is.na(n_steps)) {
    sprintf("%s scale model", model_use)
  } else {
    sprintf("%s scale model (%d ordered categories: %d..%d)%s",
            model_use, n_steps + 1L, rating_min_use, rating_min_use + n_steps,
            if (model_use == "PCM" && !is.null(step_facet_use)) sprintf(", step owner facet = `%s`", step_facet_use) else "")
  }

  panel_desc <- if (panel_mode == "random") {
    sd_r <- if (is_sim && !is.null(st$rater_sd)) st$rater_sd else if (length(r_sev_use) == 1L) r_sev_use else if (length(r_sev_use) > 1L) stats::sd(r_sev_use) else NA_real_
    sprintf("Random rater panel resampled independently on each replication from normal severity population (SD = %s logits)", fmt_num(sd_r))
  } else if (!is.null(r_anc_use)) {
    sprintf("Fixed rater panel with %d anchored rater(s) (%s)", length(r_anc_use), paste(names(r_anc_use), collapse = ", "))
  } else {
    sd_r <- if (length(r_sev_use) > 1L) stats::sd(r_sev_use) else NA_real_
    sprintf("Fixed rater panel held constant across replications (sample SD = %s logits)", fmt_num(sd_r))
  }

  bn_desc <- if (is.null(bn_mod_use)) {
    "Conditional local independence given person ability, rater severity, and context facet locations (no subskill DAG, halo, or drift offsets)."
  } else {
    sp <- bn_mod_use$spec
    task_txt <- if (isTRUE((sp$task_sd %||% 0) > 0)) {
      sprintf(", %s_sd = %.3f", sp$task_facet %||% "Task", sp$task_sd)
    } else ""
    sprintf("Bayesian-network departure active: facet = `%s`, edges = %d, halo_sd = %.3f%s, workload_drift = %.3f, fatigue_noise_sd = %.3f.",
            if (is.null(sp$facet)) "none" else sp$facet,
            if (is.null(sp$edges)) 0L else nrow(sp$edges),
            sp$halo_sd %||% 0, task_txt, sp$workload_drift %||% 0, sp$fatigue_noise_sd %||% 0)
  }

  miss_desc <- if (!is.null(bn_rsk_use)) {
    sprintf("BN operational workload cascade (baseline cell_missing = %.3f, rater_dropout = %.3f, workload_limit = %d essays).",
            c_miss_use, r_drop_use, bn_rsk_use$params$workload_limit)
  } else if (c_miss_use > 0 || r_drop_use > 0) {
    sprintf("Independent random loss (cell_missing = %.3f, rater_dropout = %.3f).", c_miss_use, r_drop_use)
  } else {
    "Complete planned ratings (zero missing cells or rater dropout)."
  }

  cand_cols <- intersect(
    c("Design", "Examinees", "Raters", "ContextCells", "RatingCells",
      "MaxEssaysPerRater", "SharedEssays", "Components", "FiedlerValue"),
    names(base_ov)
  )
  cand_tbl <- md_table(base_ov[, cand_cols, drop = FALSE])

  # Aims bullets
  aims <- c(
    sprintf("- Compare **%d candidate assignment plan(s)** across **%s** calibration (`%d` planned replications per condition) to identify the minimum-workload design satisfying pre-specified usability and precision targets.",
            nrow(base_ov), paste(methods_use, collapse = ", "), nsim_use)
  )
  if (!is.null(r_con_use)) {
    aims <- c(aims, sprintf("- Evaluate rater severity contrast(s) (`%s`)%s.",
                            paste(names(r_con_use), collapse = ", "),
                            if (!is.null(panel_tolerance)) sprintf(" under a three-zone equivalence/review tolerance of [%g, %g] logits", limits[1L], limits[2L]) else ""))
  }
  if (!is.null(c_con_use)) {
    aims <- c(aims, sprintf("- Evaluate criterion difficulty contrast(s) (`%s`).", paste(names(c_con_use), collapse = ", ")))
  }
  if (!is.null(ref_use)) {
    aims <- c(aims, "- Evaluate common-reference **Fair Average** score recovery and interval coverage in rubric units.")
  }
  if (!is.null(bias_use)) {
    aims <- c(aims, sprintf("- Screen local rater-by-criterion differential severity (`%s x %s`, planted shift = %+.3f logits) for target detection vs. Holm familywise false-alarm rate.",
                            bias_use$rater, bias_use$criterion, bias_use$shift))
  }

  # Estimands
  estimands <- c(
    "- **`person_all` (Primary examinee precision):** Root-mean-square error (`PersonRMSE`) and squared correlation (`PersonR2`) on the fitted origin (`ability - TruthLocationShift`), requiring finite scores for *all* planned examinees with freely estimated ability.",
    "- **`rater_panel` (Rater calibration precision):** Full-panel rater severity `RaterRMSE` (centered within unanchored panels; on the anchored origin for free raters when rater or script anchors set the origin) and structural `ScaleRatio` (1.0 = unbiased logit scaling)."
  )
  if (!is.null(ref_use)) {
    estimands <- c(estimands, "- **`fair_all` (Common-reference expected score):** `FairRMSE`, `FairBias`, and conditional 95% interval coverage across equally/explicitly weighted common rater-by-context cells.")
  }
  if (!is.null(r_con_use) || !is.null(c_con_use)) {
    estimands <- c(estimands, sprintf("- **Linear facet contrasts:** Weighted location differences (%s) compared against generating contrast truth.",
                                      paste(c(names(r_con_use), names(c_con_use)), collapse = ", ")))
  }
  if (!is.null(bias_use)) {
    estimands <- c(estimands, "- **Local interaction screen:** Two-sided local cell test p-values across all scheduled `Rater x Criterion` cells under matched additive null and single-cell shifted arms.")
  }

  # Methods
  mml_txt <- if ("MML" %in% methods_use) {
    sd_clause <- if (!is.null(mml_sd_use) && mml_pop_use %in% c("fixed_normal", "estimate_mean", "fixed_standard_normal")) {
      sprintf(" (fixed SD = %.3f)", mml_sd_use)
    } else ""
    sprintf("; MML population mode = `%s`%s", mml_pop_use, sd_clause)
  } else ""
  remedy_txt <- if (is_sim && !identical(st$halo_remedy %||% "none", "none")) {
    if (identical(st$halo_remedy, "testlet_mml")) {
      sprintf(" Random-testlet MML quadrature (`halo_remedy = 'testlet_mml'`, hierarchy `Person -> %s`) active for MML.",
              paste(st$testlet_facets %||% "Rater", collapse = " -> "))
    } else {
      sprintf(" Halo remedy = `%s`.", st$halo_remedy)
    }
  } else ""
  methods_lines <- c(
    sprintf("- **Fitted measurement model:** `%s` calibrated via `mfrmr` (`method = %s`, `person_score = '%s'`%s).%s",
            model_use, paste(methods_use, collapse = ", "), person_score_use, mml_txt, remedy_txt),
    "- **Admissibility & identifiability gates:** A replication is eligible for recovery evaluation only when connected (or anchored), engine `InferenceReady == TRUE`, and `MissingStepCategories == 0` (every declared category observed per step owner).",
    if (is_sim && !is.null(x$contrast_intervals) && nrow(x$contrast_intervals) > 0L) {
      bases <- unique(contrast_rows_with_basis(x)$IntervalBasis)
      sprintf("- **Contrast interval basis:** %s.", paste(sprintf("`%s`", bases), collapse = ", "))
    } else if (!is_sim && length(c(r_con_use, c_con_use))) {
      "- **Planned contrast intervals:** Normal Wald intervals with the estimator's covariance and identifiability checks."
    }
  )

  # Performance measures & decision criteria
  t_u <- targets$min_usable_rate
  t_r2 <- targets$min_person_r2
  t_prmse <- targets$max_person_rmse
  t_rrmse <- targets$max_rater_rmse
  t_frmse <- targets$max_fair_rmse
  crit_parts <- c(
    if (!is.null(t_u)) sprintf("`UsableRate >= %.2f`", t_u),
    if (!is.null(t_r2)) sprintf("`MeanPersonR2 >= %.2f`", t_r2),
    if (!is.null(t_prmse)) sprintf("`MeanPersonRMSE <= %.3f`", t_prmse),
    if (!is.null(t_rrmse)) sprintf("`MeanRaterRMSE <= %.3f`", t_rrmse),
    if (!is.null(t_frmse)) sprintf("`MeanFairRMSE <= %.3f`", t_frmse)
  )
  perf_lines <- c(
    "- **Denominator contract:** Availability (`UsableRate`, `RaterPlannedRate`) retains *all* planned replications (including disconnected or non-convergent runs) in the denominator, with exact two-sided 95% Clopper-Pearson binomial intervals.",
    "- **Monte Carlo uncertainty:** Conditional precision metrics (`MeanPersonRMSE`, `MeanPersonR2`, `MeanRaterRMSE`, `MeanScaleRatio`) report between-replication Monte Carlo standard errors (`MCSE = SD / sqrt(K_eval)`, `NA` when fewer than 2 replications contribute).",
    sprintf("- **3-Tier recommendation rule:** Targets: %s. `Pass` requires >= 15 planned replications, all point targets met, exact 95%% availability lower bounds clearing `min_usable_rate`, and 95%% MC intervals (`mean +/- 1.96 MCSE`) clearing precision thresholds; `Borderline` meets point estimates with interval overlap; `Shortfall` misses one or more point or workload limits.",
            if (length(crit_parts)) paste(crit_parts, collapse = ", ") else "descriptive comparison only"),
    sprintf("- **Reproducibility & provenance:** Generator = `%s`, seed = `%s`, R = `%s`, `mfrmplanr` = `%s`, `mfrmr` = `%s`.",
            prov$draw_order,
            if (is.null(seed_use)) "session RNG (.Random.seed)" else as.character(seed_use),
            prov$R, prov$mfrmplanr, prov$mfrmr)
  )

  if (is_sim && !is.null(x$analytical_screen))
    perf_lines <- c(perf_lines, paste("- Designs selected before simulation:",
      paste(x$analytical_screen$selected_designs, collapse = ", ")))
  if (is_sim && !is.null(x$settings$ranking_targets) && !identical(targets, x$settings$ranking_targets))
    perf_lines <- c(perf_lines, "- This ranking uses revised targets. The simulated assignments and draws are unchanged.")

  results_block <- if (!is_sim) {
    paste(
      "## 6. Planned Results Tables (Pending Simulation Execution)",
      "",
      "_No simulation outcomes have been generated yet. Freeze this protocol prior to running `simulate_rating_designs()` for preregistration, then call `format_ademp_report(simulation, ...)` to populate empirical recovery, availability intervals, and MCSEs._",
      sep = "\n"
    )
  } else {
    rk <- summary(
      x, type = "ranking",
      min_usable_rate = t_u,
      min_person_r2 = t_r2,
      max_person_rmse = t_prmse,
      max_rater_rmse = t_rrmse,
      max_fair_rmse = t_frmse
    )
    rk_disp <- data.frame(
      Design = rk$BaseDesign,
      Estimator = rk$Estimator,
      Cells = rk$RatingCells,
      Usable = sprintf("%d/%d (%.0f%%)", rk$UsableReplicates, rk$PlannedReplicates, 100 * rk$UsableRate),
      PersonR2 = rk$MeanPersonR2,
      PersonRMSE = rk$MeanPersonRMSE,
      RaterRMSE = rk$MeanRaterRMSE,
      ScaleRatio = rk$MeanScaleRatio,
      Tier = rk$Tier,
      Decision = rk$Decision,
      stringsAsFactors = FALSE
    )
    sec <- c(
      "## 6. Empirical Monte Carlo Results",
      "",
      "### 6.1 Candidate Ranking & Precision Summary",
      "",
      md_table(rk_disp)
    )
    if (!is.null(x$contrast_intervals)) {
      ct <- summary(x, type = "contrasts", tolerance = panel_tolerance)
      ct_cols <- intersect(
        c("Design", "Contrast", "SharedPersons", "Planned", "Provided",
          "ConditionalCoverage", "Bias", "RMSE", "MeanHalfWidth",
          "ToleranceLower", "ToleranceUpper", "PositiveRate", "NegativeRate", "EquivalenceRate", "HoldRate", "TypeSRate"),
        names(ct)
      )
      sec <- c(sec, "", "### 6.2 Facet Contrast & Three-Zone Summary", "", md_table(ct[, ct_cols, drop = FALSE]))
    }
    if (!is.null(x$settings$reference_plan)) {
      fa <- summary(x, type = "fair_average")
      fa_cols <- intersect(
        c("Design", "PlannedReplicates", "CompleteReplicates", "MeanRMSE",
          "MeanBias", "ConditionalCoverage", "ProvidedAndCoveredRate"),
        names(fa)
      )
      sec <- c(sec, "", "### 6.3 Common-Reference Fair Average Summary", "", md_table(fa[, fa_cols, drop = FALSE]))
    }
    if (!is.null(x$bias_screen)) {
      bs <- summary(x, type = "bias")
      bs_cols <- intersect(
        c("Design", "Rater", "Criterion", "Shift", "PlannedReplicates",
          "TargetEvaluable", "TargetDetections", "DetectionRate",
          "NullEvaluable", "NullFalseFlags", "FamilywiseError"),
        names(bs)
      )
      sec <- c(sec, "", "### 6.4 Local Rater-by-Criterion Bias Screen", "", md_table(bs[, bs_cols, drop = FALSE]))
    }
    paste(sec, collapse = "\n")
  }

  out_txt <- paste(c(
    paste0("# ", doc_title),
    "",
    stage_line,
    "**Framework:** Morris, White, & Crowther (2019, *Stat. Med.*); Siepe et al. (2024, *Psychol. Methods*); Schroeders & Gnambs (2025, *AMPPS*).",
    "",
    "## 1. Aims (A)",
    "",
    aims,
    "",
    "## 2. Data-Generating Mechanisms (D)",
    "",
    sprintf("- **Context facets:** %s", if (length(comp$context_facets)) paste(comp$context_facets, collapse = " x ") else "Holistic 2-facet (`Person x Rater`)"),
    sprintf("- **Rubric & thresholds:** %s", rubric_desc),
    sprintf("- **Examinee ability distribution:** %s", ab_desc),
    if (length(comp$person_anchors)) sprintf("- %d calibrated scripts have fixed abilities in generation and ordinary JML fitting. The normal distribution describes free persons. Person recovery and decision denominators exclude the fixed scripts. Intervals condition on the supplied logits.", length(comp$person_anchors)),
    sprintf("- **Rater severity mechanism:** %s", panel_desc),
    sprintf("- **Local dependence / BN structure:** %s", bn_desc),
    sprintf("- **Missingness / dropout mechanism:** %s", miss_desc),
    "",
    "### Planned Candidate Designs",
    "",
    cand_tbl,
    "",
    "## 3. Estimands / Targets of Analysis (E)",
    "",
    estimands,
    "",
    "## 4. Methods (M)",
    "",
    methods_lines,
    "",
    "## 5. Performance Measures & Monte Carlo Design (P)",
    "",
    perf_lines,
    "",
    results_block
  ), collapse = "\n")

  structure(out_txt, class = c("mfrmplanr_ademp", "character"))
}

print.mfrmplanr_ademp <- function(x, ...) {
  cat(as.character(x), "\n", sep = "")
  invisible(x)
}

`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
