launch_planner <- function(...) {
  for (pkg in c("shiny", "ggplot2", "plotly", "knitr", "mfrmr")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("Install package '", pkg, "' to launch the interactive MFRM planner.", call. = FALSE)
    }
  }
  if (utils::packageVersion("mfrmr") < "0.4.0") {
    stop("The interactive MFRM planner requires 'mfrmr' (>= 0.4.0).", call. = FALSE)
  }
  app_dir <- system.file("shiny", "planner", package = "mfrmplanr")
  if (!nzchar(app_dir) || !dir.exists(app_dir)) {
    stop("Could not locate 'inst/shiny/planner' in the installed 'mfrmplanr' package.", call. = FALSE)
  }
  shiny::runApp(app_dir, ...)
}

exact_sd_quantiles <- function(ids, sd) {
  ids <- as.character(ids)
  if (!length(ids)) return(stats::setNames(numeric(0), character(0)))
  if (length(ids) == 1L || sd == 0) return(stats::setNames(rep(0, length(ids)), ids))
  z <- stats::qnorm(stats::ppoints(length(ids)))
  z <- z - mean(z)
  stats::setNames(z * (as.numeric(sd) / stats::sd(z)), ids)
}

make_planning_parameters <- function(comparison, n_cat = 5L, model = c("RSM", "PCM"),
                                     step_facet = NULL, rater_sd = 0.40,
                                     facet_sds = NULL, step_span = 2.4,
                                     rating_min = 1L, seed = 2026L) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs() or create_candidate_grid().",
         call. = FALSE)
  }
  model <- match.arg(model)
  if (!whole_number(n_cat) || n_cat < 2L) {
    stop("`n_cat` must be an integer of at least 2.", call. = FALSE)
  }
  if (!is.numeric(rater_sd) || length(rater_sd) != 1L || !is.finite(rater_sd) || rater_sd < 0) {
    stop("`rater_sd` must be a nonnegative finite scalar.", call. = FALSE)
  }
  if (!is.numeric(step_span) || length(step_span) != 1L || !is.finite(step_span) || step_span <= 0) {
    stop("`step_span` must be a positive finite scalar.", call. = FALSE)
  }
  if (!whole_number(rating_min)) {
    stop("`rating_min` must be an integer.", call. = FALSE)
  }

  combined <- do.call(rbind, unname(comparison$designs))
  raters <- sort(unique(combined$Rater), method = "radix")
  rater_sev <- exact_sd_quantiles(raters, rater_sd)

  context_facets <- comparison$context_facets
  ef_attr <- comparison$extra_facets_df
  crit_diff <- NULL
  facet_eff <- list()
  for (f in context_facets) {
    lvls <- sort(unique(combined[[f]]), method = "radix")
    sd_f <- if (!is.null(facet_sds) && f %in% names(facet_sds)) {
      as.numeric(facet_sds[[f]])
    } else if (!is.null(ef_attr) && f %in% ef_attr$name) {
      as.numeric(ef_attr$sd[match(f, ef_attr$name)])
    } else {
      0.30
    }
    if (!is.finite(sd_f) || sd_f < 0) {
      stop("Facet SD for '", f, "' must be a nonnegative finite number.", call. = FALSE)
    }
    vec <- exact_sd_quantiles(lvls, sd_f)
    if (f == "Criterion" && length(context_facets) == 1L) {
      crit_diff <- vec
    } else {
      facet_eff[[f]] <- vec
    }
  }
  if (!length(facet_eff)) facet_eff <- NULL

  n_steps <- as.integer(n_cat) - 1L
  base_steps <- if (n_steps == 1L) 0 else seq(-step_span / 2, step_span / 2, length.out = n_steps)
  all_nonperson <- c("Rater", context_facets)
  resolved_sf <- if (model == "PCM") {
    if (!is.null(step_facet) && step_facet %in% all_nonperson) step_facet else
      if ("Criterion" %in% context_facets) "Criterion" else
        if (length(context_facets)) context_facets[1L] else "Rater"
  } else NULL

  if (model == "RSM") {
    thresholds <- base_steps
  } else {
    old_kind <- RNGkind()
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      do.call(RNGkind, as.list(old_kind))
      if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
    })
    set.seed(as.integer(seed) + 991L, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    owners <- sort(unique(combined[[resolved_sf]]), method = "radix")
    thresholds <- stats::setNames(lapply(owners, function(ow) {
      jit <- if (n_steps == 1L) 0 else stats::rnorm(n_steps, 0, 0.18)
      base_steps + (jit - mean(jit))
    }), owners)
  }

  list(
    thresholds = thresholds,
    rater_severity = rater_sev,
    criterion_difficulty = crit_diff,
    facet_effects = facet_eff,
    step_facet = resolved_sf,
    rating_min = as.integer(rating_min)
  )
}

planner_p_candidates <- function(p_range, n_points = 3L) {
  lo <- max(6L, as.integer(min(p_range)))
  hi <- max(lo, as.integer(max(p_range)))
  n_pt <- max(1L, min(6L, as.integer(n_points)))
  if (n_pt == 1L || lo == hi) return(lo)
  unique(as.integer(round(seq(lo, hi, length.out = n_pt))))
}

planner_normalize_facets <- function(extra_df = NULL) {
  if (is.null(extra_df) || !nrow(extra_df)) {
    return(data.frame(name = character(0), levels = integer(0), sd = numeric(0), stringsAsFactors = FALSE))
  }
  nms <- trimws(as.character(extra_df$name))
  nms[!nzchar(nms)] <- sprintf("Facet%d", which(!nzchar(nms)))
  nms <- make.names(nms, unique = TRUE)
  reserved <- c("Person", "Rater", "Score")
  clash <- nms %in% reserved
  nms[clash] <- paste0(nms[clash], "_Facet")
  nms <- make.unique(nms, sep = "_")
  lvls <- pmax(2L, as.integer(extra_df$levels))
  sds <- pmax(0.05, as.numeric(extra_df$sd))
  data.frame(name = nms, levels = lvls, sd = sds, stringsAsFactors = FALSE)
}

planner_build_comparison <- function(p_vals, n_rater, topology = "spiral",
                                     raters_per_examinee = 2L, anchor_examinees = 6L,
                                     extra_df = NULL, max_essays_per_rater = NULL) {
  ef <- planner_normalize_facets(extra_df)
  criteria <- NULL
  extra_list <- list()
  if (nrow(ef) > 0L) {
    for (j in seq_len(nrow(ef))) {
      fnm <- ef$name[j]
      prefix <- substr(fnm, 1L, 2L)
      lvls <- sprintf("%s%02d", prefix, seq_len(ef$levels[j]))
      if (fnm == "Criterion" && is.null(criteria)) {
        criteria <- lvls
      } else {
        extra_list[[fnm]] <- lvls
      }
    }
  }
  if (!length(extra_list)) extra_list <- NULL

  comp <- create_candidate_grid(
    n_examinees = p_vals,
    n_raters = n_rater,
    criteria = criteria,
    extra_facets = extra_list,
    topology = topology,
    raters_per_examinee = raters_per_examinee,
    anchor_examinees = anchor_examinees,
    max_essays_per_rater = max_essays_per_rater,
    network = TRUE
  )
  comp$extra_facets_df <- ef
  comp
}

planner_make_bn_generator <- function(comparison, subskill_chain_weight = 0,
                                      halo_sd = 0, workload_drift = 0,
                                      fatigue_noise_sd = 0,
                                      include_baseline_dag = FALSE) {
  active <- subskill_chain_weight > 0 || halo_sd > 0 || abs(workload_drift) > 0 || fatigue_noise_sd > 0
  if (!active && !isTRUE(include_baseline_dag)) return(NULL)
  ctx <- comparison$context_facets
  target_facet <- if ("Criterion" %in% ctx) "Criterion" else if (length(ctx)) ctx[1L] else NULL
  edges <- NULL
  res_sd <- NULL
  if (!is.null(target_facet)) {
    lvls <- unique(comparison$designs[[1L]][[target_facet]])
    if (subskill_chain_weight > 0 && length(lvls) >= 2L) {
      w_chain <- min(0.90, subskill_chain_weight)
      w_direct <- sqrt(max(0.05, 1 - w_chain^2))
      e_ab <- data.frame(
        from = rep("Ability", length(lvls)),
        to = lvls,
        weight = c(1.0, rep(w_direct, length(lvls) - 1L)),
        stringsAsFactors = FALSE
      )
      e_ch <- data.frame(
        from = lvls[-length(lvls)],
        to = lvls[-1L],
        weight = rep(w_chain, length(lvls) - 1L),
        stringsAsFactors = FALSE
      )
      edges <- rbind(e_ab, e_ch)
      res_sd <- stats::setNames(rep(0.22, length(lvls)), lvls)
    } else if (isTRUE(include_baseline_dag) && length(lvls) >= 1L) {
      # Faithful 1D local-independence representation (Ability -> each criterion, residual = 0)
      edges <- data.frame(
        from = rep("Ability", length(lvls)),
        to = lvls,
        weight = rep(1.0, length(lvls)),
        stringsAsFactors = FALSE
      )
      res_sd <- stats::setNames(rep(0, length(lvls)), lvls)
    }
  }
  bn_generating_model(
    facet = target_facet,
    edges = edges,
    residual_sd = res_sd,
    halo_sd = halo_sd,
    workload_drift = workload_drift,
    fatigue_noise_sd = fatigue_noise_sd
  )
}

planner_format_kable <- function(ranking_df) {
  fmt_val_se <- function(val, se, d = 3) {
    ifelse(
      is.na(val),
      "\u2014",
      ifelse(
        is.finite(se),
        sprintf(paste0("%.", d, "f <span style='color:#666;font-size:0.86em;'>\u00b1%.", d, "f</span>"), val, se),
        sprintf(paste0("%.", d, "f"), val)
      )
    )
  }
  fmt_pct <- function(x) ifelse(is.na(x), "\u2014", sprintf("%.0f%%", 100 * x))

  tier_col <- if ("Tier" %in% names(ranking_df)) ranking_df$Tier else ifelse(ranking_df$Pass, "Pass", "Shortfall")
  badge <- ifelse(
    tier_col == "Pass",
    "<span style='background:#dff5e8;color:#0b6b3a;padding:2px 8px;border-radius:10px;font-weight:600;'>Pass</span>",
    ifelse(
      tier_col == "Borderline",
      sprintf("<span style='background:#fff8db;color:#8a5a00;padding:2px 8px;border-radius:10px;font-weight:600;'>%s</span>", ranking_df$Decision),
      sprintf("<span style='background:#fff0e6;color:#9a3400;padding:2px 8px;border-radius:10px;'>%s</span>", ranking_df$Decision)
    )
  )

  r2_se <- if ("PersonR2MCSE" %in% names(ranking_df)) ranking_df$PersonR2MCSE else rep(NA_real_, nrow(ranking_df))
  p_se  <- if ("PersonMCSE" %in% names(ranking_df)) ranking_df$PersonMCSE else rep(NA_real_, nrow(ranking_df))
  r_se  <- if ("RaterMCSE" %in% names(ranking_df)) ranking_df$RaterMCSE else rep(NA_real_, nrow(ranking_df))
  sr_se <- if ("ScaleRatioMCSE" %in% names(ranking_df)) ranking_df$ScaleRatioMCSE else rep(NA_real_, nrow(ranking_df))

  disp <- data.frame(
    Plan = ranking_df$BaseDesign,
    Estimator = ranking_df$Estimator,
    RatingsPerRaterCol = sprintf("%d (%.0f)", ranking_df$RatingCells, ranking_df$RatingsPerRater),
    Usable = sprintf("%s (%d/%d) [%s, %s]", fmt_pct(ranking_df$UsableRate),
                     ranking_df$UsableReplicates, ranking_df$PlannedReplicates,
                     fmt_pct(ranking_df$UsableLower), fmt_pct(ranking_df$UsableUpper)),
    PersonR2Col = fmt_val_se(ranking_df$MeanPersonR2, r2_se, 3),
    `Person RMSE` = fmt_val_se(ranking_df$MeanPersonRMSE, p_se, 3),
    `Rater RMSE` = ifelse(ranking_df$RaterTargetApplicable,
      sprintf("%s<br>Panel: %d/%d [%s, %s]", fmt_val_se(ranking_df$MeanRaterRMSE, r_se, 3),
        ranking_df$RaterReplicates, ranking_df$PlannedReplicates,
        fmt_pct(ranking_df$RaterPlannedLower), fmt_pct(ranking_df$RaterPlannedUpper)),
      "Not applicable (all raters fixed)"),
    `Scale Ratio` = fmt_val_se(ranking_df$MeanScaleRatio, sr_se, 2),
    Decision = badge,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  names(disp)[3L] <- "Ratings (Per Rater)"
  names(disp)[4L] <- "All persons [95% CI]"
  names(disp)[5L] <- paste0("Person r", "\u00b2", " (\u00b1MCSE)")
  names(disp)[7L] <- "Rater RMSE (\u00b1MCSE)"

  kb <- knitr::kable(
    disp,
    format = "html",
    escape = FALSE,
    align = c("l", "c", "r", "r", "r", "r", "r", "r", "l")
  )
  if (requireNamespace("kableExtra", quietly = TRUE)) {
    kb <- kableExtra::kable_styling(
      kb,
      bootstrap_options = c("hover", "condensed"),
      full_width = TRUE,
      font_size = 13.2
    )
    kb <- kableExtra::add_header_above(
      kb,
      c("Design & Workload" = 3, "Examinee Precision" = 3, "Rater Calibration" = 2, "Status" = 1)
    )
    if (any(tier_col == "Pass")) {
      kb <- kableExtra::row_spec(kb, 1L, bold = TRUE, background = "#f4fbf7")
    } else if (any(tier_col == "Borderline")) {
      kb <- kableExtra::row_spec(kb, 1L, bold = TRUE, background = "#fffdf2")
    }
  }
  as.character(kb)
}

planner_tradeoff_ggplot <- function(simulation, ranking_df,
                                    secondary_metric = c("MeanRaterRMSE", "MeanPersonRMSE", "MeanScaleRatio", "UsableRate"),
                                    target_rel = 0.80, target_rater_rmse = 0.20,
                                    palette = "okabe_ito") {
  secondary_metric <- match.arg(secondary_metric)
  df <- ranking_df
  base_order <- unique(df$BaseDesign[order(df$RatingCells)])
  df$PlanFactor <- factor(df$BaseDesign, levels = base_order)
  df$Estimator <- factor(df$Estimator, levels = unique(df$Estimator))

  sec_label <- switch(
    secondary_metric,
    MeanRaterRMSE = "Rater severity RMSE (logits, +/- 1.96 MCSE)",
    MeanPersonRMSE = "Person ability RMSE (logits, +/- 1.96 MCSE)",
    MeanScaleRatio = "Structural scale ratio (1.0 = unbiased, +/- 1.96 MCSE)",
    UsableRate = "Usable calibration rate (exact 95% interval)"
  )
  sec_ref <- switch(
    secondary_metric,
    MeanRaterRMSE = target_rater_rmse,
    MeanPersonRMSE = NA_real_,
    MeanScaleRatio = 1.0,
    UsableRate = 0.90
  )
  sec_mcse_col <- switch(
    secondary_metric,
    MeanRaterRMSE = "RaterMCSE",
    MeanPersonRMSE = "PersonMCSE",
    MeanScaleRatio = "ScaleRatioMCSE",
    UsableRate = "UsableMCSE"
  )

  r2_se <- if ("PersonR2MCSE" %in% names(df)) df$PersonR2MCSE else rep(NA_real_, nrow(df))
  sec_se <- if (sec_mcse_col %in% names(df)) df[[sec_mcse_col]] else rep(NA_real_, nrow(df))

  mk_tip <- function(metric_name, val_vec, se_vec) {
    v_str <- ifelse(
      is.na(val_vec),
      "NA",
      ifelse(is.finite(se_vec), sprintf("%.3f +/- %.3f (MCSE)", val_vec, se_vec), sprintf("%.3f", val_vec))
    )
    sprintf(
      "<b>%s (%s)</b><br>Ratings: %d (%.0f / rater)<br>%s: %s<br>Decision: %s",
      df$BaseDesign, df$Estimator, df$RatingCells, df$RatingsPerRater,
      metric_name, v_str, df$Decision
    )
  }

  r2_lo <- pmax(0, df$MeanPersonR2 - 1.96 * r2_se)
  r2_hi <- pmin(1, df$MeanPersonR2 + 1.96 * r2_se)
  sec_val <- df[[secondary_metric]]
  sec_lo <- pmax(0, sec_val - 1.96 * sec_se)
  sec_hi <- sec_val + 1.96 * sec_se
  sec_tip <- mk_tip(secondary_metric, sec_val, sec_se)
  if (secondary_metric == "UsableRate") {
    sec_lo <- df$UsableLower
    sec_hi <- df$UsableUpper
    sec_tip <- sprintf("%s (%s): %.1f%% usable [%.1f%%, %.1f%%]", df$BaseDesign, df$Estimator,
                       100 * sec_val, 100 * sec_lo, 100 * sec_hi)
  }

  long_df <- rbind(
    data.frame(
      PlanFactor = df$PlanFactor,
      Estimator = df$Estimator,
      Panel = "Person reliability (true-score r^2, +/- 1.96 MCSE)",
      Value = df$MeanPersonR2,
      Lower = r2_lo,
      Upper = r2_hi,
      Target = target_rel,
      Tooltip = mk_tip("Person r^2", df$MeanPersonR2, r2_se),
      stringsAsFactors = FALSE
    ),
    data.frame(
      PlanFactor = df$PlanFactor,
      Estimator = df$Estimator,
      Panel = sec_label,
      Value = sec_val,
      Lower = sec_lo,
      Upper = sec_hi,
      Target = sec_ref,
      Tooltip = sec_tip,
      stringsAsFactors = FALSE
    )
  )
  long_df$Panel <- factor(long_df$Panel,
                          levels = c("Person reliability (true-score r^2, +/- 1.96 MCSE)", sec_label))

  est_lvls <- levels(df$Estimator)
  cols <- stats::setNames(mfrmplanr_palette(length(est_lvls), palette), est_lvls)
  shapes <- stats::setNames(c(16L, 17L, 15L, 18L)[seq_along(est_lvls)], est_lvls)
  dodge <- ggplot2::position_dodge(width = 0.22)

  suppressWarnings(
    ggplot2::ggplot(long_df, ggplot2::aes(
      x = PlanFactor, y = Value, colour = Estimator, shape = Estimator,
      linetype = Estimator, group = Estimator, text = Tooltip
    )) +
      ggplot2::geom_hline(ggplot2::aes(yintercept = Target), linetype = "dashed",
                          colour = "#666666", linewidth = 0.45, na.rm = TRUE) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = Lower, ymax = Upper),
                             width = 0.14, linewidth = 0.52, alpha = 0.75,
                             position = dodge, na.rm = TRUE) +
      ggplot2::geom_line(linewidth = 0.72, alpha = 0.84, position = dodge, na.rm = TRUE) +
      ggplot2::geom_point(size = 2.8, alpha = 0.94, position = dodge, na.rm = TRUE) +
      ggplot2::facet_wrap(~ Panel, ncol = 1, scales = "free_y") +
      ggplot2::scale_colour_manual(values = cols, drop = FALSE) +
      ggplot2::scale_shape_manual(values = shapes, drop = FALSE) +
      ggplot2::labs(x = "Assignment design", y = NULL) +
      ggplot2::theme_bw(base_size = 11.5) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(angle = 14, hjust = 1),
        legend.position = "bottom",
        legend.title = ggplot2::element_blank()
      )
  )
}

planner_generate_code <- function(p_vals, n_rater, topology, raters_per_examinee,
                                  anchor_examinees, extra_df, n_cat, methods,
                                  model, step_facet, reps, sd_person, sd_rater,
                                  rater_panel, mml_population, target_rel, target_rater_rmse,
                                  subskill_chain_weight, halo_sd, workload_drift,
                                  use_bn_missingness, seed, criterion_pair = NULL, contrast_half_width = 0.2,
                                  ability_mean = 0, mml_fixed_sd = NULL,
                                  measurement_reports = character(), fit_basis = "plugin", bias_target = NULL) {
  ef <- planner_normalize_facets(extra_df)
  crit_line <- "criteria <- NULL"
  extra_lines <- "extra_facets <- NULL"
  facet_sds_line <- "facet_sds <- NULL"
  if (nrow(ef) > 0L) {
    has_crit <- "Criterion" %in% ef$name
    if (has_crit) {
      n_c <- ef$levels[match("Criterion", ef$name)]
      crit_line <- sprintf("criteria <- sprintf('Cr%%02d', 1:%d)", n_c)
    }
    rem <- ef[ef$name != "Criterion", , drop = FALSE]
    if (nrow(rem) > 0L) {
      parts <- vapply(seq_len(nrow(rem)), function(j) {
        sprintf("  %s = sprintf('%s%%02d', 1:%d)", rem$name[j], substr(rem$name[j], 1L, 2L), rem$levels[j])
      }, character(1))
      extra_lines <- paste0("extra_facets <- list(\n", paste(parts, collapse = ",\n"), "\n)")
    }
    sd_parts <- sprintf("%s = %.2f", ef$name, ef$sd)
    facet_sds_line <- sprintf("facet_sds <- c(%s)", paste(sd_parts, collapse = ", "))
  }

  # Public-only BN generator code (zero internal ::: calls)
  bn_gen_block <- "bn_gen <- NULL"
  if (subskill_chain_weight > 0 || halo_sd > 0 || abs(workload_drift) > 0) {
    target_f <- if ("Criterion" %in% ef$name) "Criterion" else if (nrow(ef) > 0L) ef$name[1L] else NULL
    if (!is.null(target_f) && subskill_chain_weight > 0) {
      n_lv <- ef$levels[match(target_f, ef$name)]
      pref <- substr(target_f, 1L, 2L)
      lv_str <- sprintf("sprintf('%s%%02d', 1:%d)", pref, n_lv)
      w_c <- min(0.90, subskill_chain_weight)
      w_d <- sqrt(max(0.05, 1 - w_c^2))
      bn_gen_block <- paste(
        sprintf("bn_lvls <- %s", lv_str),
        sprintf(
          "bn_edges <- rbind(\n  data.frame(from = 'Ability', to = bn_lvls, weight = c(1.0, rep(%.4f, length(bn_lvls) - 1L))),\n  data.frame(from = bn_lvls[-length(bn_lvls)], to = bn_lvls[-1L], weight = %.2f)\n)",
          w_d, w_c
        ),
        sprintf(
          "bn_gen <- bn_generating_model(\n  facet = '%s', edges = bn_edges,\n  residual_sd = setNames(rep(0.22, length(bn_lvls)), bn_lvls),\n  halo_sd = %.2f, workload_drift = %.2f\n)",
          target_f, halo_sd, workload_drift
        ),
        sep = "\n"
      )
    } else {
      f_arg <- if (is.null(target_f)) "NULL" else sprintf("'%s'", target_f)
      bn_gen_block <- sprintf(
        "bn_gen <- bn_generating_model(facet = %s, halo_sd = %.2f, workload_drift = %.2f)",
        f_arg, halo_sd, workload_drift
      )
    }
  }

  bn_risk_block <- if (isTRUE(use_bn_missingness)) {
    "bn_risk <- bn_operational_risk()\nprint(predict_design_risk(comparison, bn_risk))"
  } else {
    "bn_risk <- NULL\nprint(predict_design_risk(comparison))"
  }

  paste(c(
    "# Reproducible MFRM Sample-Size & Rating-Design Plan (100% public mfrmplanr API)",
    "library(mfrmplanr)",
    "",
    crit_line,
    extra_lines,
    facet_sds_line,
    "",
    sprintf(
      "comparison <- create_candidate_grid(\n  n_examinees = c(%s),\n  n_raters = %dL,\n  criteria = criteria,\n  extra_facets = extra_facets,\n  topology = '%s',\n  raters_per_examinee = %dL,\n  anchor_examinees = %dL\n)",
      paste0(p_vals, "L", collapse = ", "),
      as.integer(n_rater), topology,
      as.integer(raters_per_examinee), as.integer(anchor_examinees)
    ),
    "summary(comparison)",
    bn_risk_block,
    bn_gen_block,
    "",
    sprintf(
      "params <- make_planning_parameters(\n  comparison = comparison,\n  n_cat = %dL,\n  model = '%s',\n  step_facet = %s,\n  rater_sd = %.2f,\n  facet_sds = facet_sds,\n  seed = %dL\n)",
      as.integer(n_cat), model,
      if (is.null(step_facet) || model == "RSM") "NULL" else sprintf("'%s'", step_facet),
      sd_rater, as.integer(seed)
    ),
    "",
    sprintf(
      "simulation <- simulate_rating_designs(\n  comparison = comparison,\n  thresholds = params$thresholds,\n  rater_severity = params$rater_severity,\n  criterion_difficulty = params$criterion_difficulty,\n  facet_effects = params$facet_effects,\n  step_facet = params$step_facet,\n  nsim = %dL,\n  ability_mean = %.15g,\n  ability_sd = %.15g,\n  rating_min = params$rating_min,\n  model = '%s',\n  method = c(%s),\n%s  rater_panel = '%s',\n%s  seed = %dL,\n  keep_scores = TRUE,\n  bn_model = bn_gen,\n  bn_risk = bn_risk\n)",
      as.integer(reps), ability_mean, sd_person, model,
      paste(sprintf("'%s'", methods), collapse = ", "),
      if ("MML" %in% methods) paste0(sprintf("  mml_population = '%s',\n", mml_population),
        if (!is.null(mml_fixed_sd)) sprintf("  mml_fixed_sd = %.15g,\n", mml_fixed_sd)) else "",
      rater_panel, paste(c(
        if (!is.null(bias_target)) paste0("  bias_target = ", paste(deparse(bias_target), collapse = " "), ",\n"),
        if ("fair" %in% measurement_reports) "  reference_plan = 'equal_common',\n",
        if ("fit" %in% measurement_reports) "  keep_diagnostics = TRUE,\n",
        if (length(criterion_pair)) paste0("  criterion_contrasts = ",
          paste(deparse(planner_criterion_weights(criterion_pair)), collapse=" "), ",\n")), collapse = ""), as.integer(seed)
    ),
    "",
    sprintf(
      "ranking <- summary(simulation, type = 'ranking', min_usable_rate = 0.90, min_person_r2 = %.2f, max_rater_rmse = %.2f)",
      target_rel, target_rater_rmse
    ),
    "print(ranking)",
    if (!is.null(bias_target)) "print(summary(simulation, type = 'bias'))",
    if ("fair" %in% measurement_reports) "print(summary(simulation, type = 'fair_average'))",
    if ("fit" %in% measurement_reports) sprintf("print(summary(simulation, type = 'diagnostics', fit_basis = '%s'))",
                                                match.arg(fit_basis, c("plugin", "posterior"))),
    if (length(criterion_pair)) c("print(summary(simulation, type = 'contrasts'))",
      sprintf("print(summary(simulation, type = 'precision', metric = 'contrast_half_width', targets = %.15g))",
              contrast_half_width)),
    "",
    "# Export recommended rating assignment roster for field scoring",
    "best_plan <- head(ranking$BaseDesign[ranking$Tier == 'Pass'], 1L)",
    "# if (length(best_plan)) write.csv(comparison$designs[[best_plan]], 'rating_assignment_roster.csv', row.names = FALSE)",
    "",
    "# Posterior Bayesian network update & mfrmr 0.4.0 diagnostic wrappers",
    sprintf(
      "bn_post <- fit_bn_from_simulation(simulation, min_person_r2 = %.2f, max_rater_rmse = %.2f)",
      target_rel, target_rater_rmse
    ),
    "plot(bn_post)",
    "runs <- simulation$replicates",
    "if (any(is.finite(runs$PersonRMSE))) print(plot(simulation, metric = 'person', x_axis = 'design'))",
    "i <- which(runs$Attempted)[1L]",
    "if (is.na(i)) {",
    "  message('No attempted fit: ', paste(unique(runs$Status), collapse = ', '))",
    "} else {",
    "  print(plot_representative_fit(simulation, design = runs$Design[i], replicate = runs$Replicate[i], type = 'wright'))",
    "}"
  ), collapse = "\n")
}

utils::globalVariables(c("PlanFactor", "Panel", "Target", "Tooltip", "Lower", "Upper"))


planner_criterion_weights <- function(pair) {
  if (!length(pair)) return(NULL)
  if (length(pair) != 2L || anyNA(pair) || anyDuplicated(pair) || !all(grepl("^Cr[0-9]+$", pair)))
    stop("Select two distinct criterion levels.", call. = FALSE)
  stats::setNames(list(stats::setNames(c(1,-1),pair)), paste(pair,collapse=" minus "))
}
