launch_planner <- function(...) {
  for (pkg in c("shiny", "ggplot2", "plotly", "knitr", "mfrmr")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("Install package '", pkg, "' to launch the interactive MFRM planner.", call. = FALSE)
    }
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

natural_id_order <- function(ids) {
  ids <- as.character(ids)
  if (length(ids) <= 1L) return(ids)
  if (all(grepl("^[A-Za-z_]+[0-9]+$", ids))) {
    pref <- sub("[0-9]+$", "", ids)
    num <- suppressWarnings(as.integer(sub("^[A-Za-z_]+", "", ids)))
    if (!anyNA(num)) return(ids[order(pref, num)])
  }
  sort(ids, method = "radix")
}

make_planning_parameters <- function(comparison, n_cat = 5L, model = c("RSM", "PCM"),
                                     step_facet = NULL, rater_sd = 0.40,
                                     facet_sds = NULL, step_span = 2.4,
                                     rating_min = 1L, seed = 2026L,
                                     panel_gap = NULL, cohort_gap = 0,
                                     ability_mean = 0) {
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
  if (!is.null(panel_gap) && (!is.numeric(panel_gap) || length(panel_gap) != 1L || !is.finite(panel_gap))) {
    stop("`panel_gap` must be NULL or a finite scalar.", call. = FALSE)
  }
  if (!is.numeric(cohort_gap) || length(cohort_gap) != 1L || !is.finite(cohort_gap)) {
    stop("`cohort_gap` must be a finite scalar.", call. = FALSE)
  }
  if (!is.numeric(ability_mean) || length(ability_mean) != 1L || !is.finite(ability_mean)) {
    stop("`ability_mean` must be a finite scalar.", call. = FALSE)
  }

  combined <- do.call(rbind, unname(comparison$designs))
  raters <- sort(unique(combined$Rater), method = "radix")
  panel_contrast <- NULL
  if (is.null(panel_gap)) {
    rater_sev <- exact_sd_quantiles(raters, rater_sd)
  } else {
    if (length(raters) < 2L) {
      stop("`panel_gap` requires at least two planned raters.", call. = FALSE)
    }
    r_ord <- natural_id_order(raters)
    n_a <- max(1L, floor(length(r_ord) / 2))
    r_a <- r_ord[seq_len(n_a)]
    r_b <- r_ord[(n_a + 1L):length(r_ord)]
    sev_ord <- c(
      exact_sd_quantiles(r_a, rater_sd) - 0.5 * as.numeric(panel_gap),
      exact_sd_quantiles(r_b, rater_sd) + 0.5 * as.numeric(panel_gap)
    )
    rater_sev <- sev_ord[raters]
    w_ord <- c(
      stats::setNames(rep(-1 / length(r_a), length(r_a)), r_a),
      stats::setNames(rep(1 / length(r_b), length(r_b)), r_b)
    )
    panel_contrast <- list(Panel_B_minus_A = w_ord[raters])
  }

  out_ability_mean <- as.numeric(ability_mean)
  if (abs(cohort_gap) > 0) {
    if (length(raters) < 2L) {
      stop("`cohort_gap` requires at least two planned raters.", call. = FALSE)
    }
    people <- sort(unique(combined$Person), method = "radix")
    p_ord <- natural_id_order(people)
    r_all <- natural_id_order(raters)
    n_ra <- max(1L, floor(length(r_all) / 2))
    ra_ids <- r_all[seq_len(n_ra)]
    rb_ids <- setdiff(r_all, ra_ids)

    gs <- comparison$grid_spec
    is_anchor_grid <- !is.null(gs) && all(gs$Topology == "anchor")
    bench_ids <- if (is_anchor_grid) {
      p_ord[seq_len(min(max(0L, min(as.integer(gs$AnchorExaminees))), length(p_ord)))]
    } else character(0)

    all_only_a <- character(0)
    all_only_b <- character(0)
    for (d_cand in comparison$designs) {
      pa_c <- unique(d_cand$Person[d_cand$Rater %in% ra_ids])
      pb_c <- unique(d_cand$Person[d_cand$Rater %in% rb_ids])
      all_only_a <- union(all_only_a, setdiff(pa_c, pb_c))
      all_only_b <- union(all_only_b, setdiff(pb_c, pa_c))
    }
    conflict_p <- intersect(all_only_a, all_only_b)
    if (length(conflict_p)) {
      stop("Cannot assign one `cohort_gap` per Person ID because examinees switch panels across candidates (e.g. '",
           conflict_p[1L], "').", call. = FALSE)
    }

    ab_ord <- stats::setNames(rep(as.numeric(ability_mean), length(p_ord)), p_ord)
    ab_ord[intersect(p_ord, all_only_a)] <- ability_mean - 0.5 * cohort_gap
    ab_ord[intersect(p_ord, all_only_b)] <- ability_mean + 0.5 * cohort_gap
    unassigned <- setdiff(p_ord, c(bench_ids, all_only_a, all_only_b))
    if (length(unassigned) >= 2L) {
      ab_ord[unassigned[seq.int(1L, length(unassigned), by = 2L)]] <- ability_mean - 0.5 * cohort_gap
      ab_ord[unassigned[seq.int(2L, length(unassigned), by = 2L)]] <- ability_mean + 0.5 * cohort_gap
    }
    out_ability_mean <- ab_ord[people]
  }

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

  out <- list(
    thresholds = thresholds,
    rater_severity = rater_sev,
    criterion_difficulty = crit_diff,
    facet_effects = facet_eff,
    step_facet = resolved_sf,
    rating_min = as.integer(rating_min)
  )
  if (!is.null(panel_contrast)) out$panel_contrast <- panel_contrast
  if (abs(cohort_gap) > 0 || ability_mean != 0) out$ability_mean <- out_ability_mean
  out
}

planner_reporting_shift <- function(params, delta_logit, ability_mean = 0, ability_sd = 1) {
  eff_list <- list()
  if (!is.null(params$criterion_difficulty)) eff_list$Criterion <- params$criterion_difficulty
  if (!is.null(params$facet_effects)) eff_list <- c(eff_list, params$facet_effects)
  st_list <- if (is.list(params$thresholds)) params$thresholds else list(.shared = params$thresholds)
  n_steps <- length(st_list[[1L]])
  resolved_sf <- params$step_facet
  if (is.null(resolved_sf) && is.list(params$thresholds) && !is.null(names(params$thresholds))) {
    ow_nms <- names(params$thresholds)
    for (fnm in names(eff_list)) {
      if (setequal(ow_nms, names(eff_list[[fnm]]))) { resolved_sf <- fnm; break }
    }
    if (is.null(resolved_sf) && !is.null(params$rater_severity) &&
        setequal(ow_nms, names(params$rater_severity))) resolved_sf <- "Rater"
  }
  if (!length(eff_list)) {
    ctx_offsets <- 0
    ctx_owners <- NULL
  } else {
    lvl_grid <- do.call(expand.grid, c(lapply(eff_list, names), list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
    ctx_offsets <- numeric(nrow(lvl_grid))
    for (fnm in names(eff_list)) {
      ctx_offsets <- ctx_offsets + unname(eff_list[[fnm]][lvl_grid[[fnm]]])
    }
    ctx_owners <- if (!is.null(resolved_sf) && resolved_sf %in% names(lvl_grid)) {
      lvl_grid[[resolved_sf]]
    } else NULL
  }
  n_cells <- length(ctx_offsets)
  min_tot <- n_cells * params$rating_min
  max_tot <- n_cells * (params$rating_min + n_steps)
  if (!is.finite(delta_logit) || !all(is.finite(ability_mean)) || !is.finite(ability_sd) || ability_sd <= 0) {
    return(list(shift_points = NA_real_, n_cells = n_cells, min_total = min_tot, max_total = max_tot))
  }
  k_seq <- 0:n_steps
  sc_mat <- do.call(rbind, lapply(st_list, function(s) c(0, cumsum(s))))
  rownames(sc_mat) <- names(st_list)
  rater_pcm <- identical(resolved_sf, "Rater") && nrow(sc_mat) > 1L
  z_grid <- seq(-5.5, 5.5, length.out = 45L)
  w_grid <- stats::dnorm(z_grid)
  w_grid <- w_grid / sum(w_grid)
  th_grid <- mean(ability_mean) + ability_sd * z_grid
  exp_one <- function(sev_shift) {
    tot <- 0
    for (m_i in seq_along(th_grid)) {
      th <- th_grid[m_i]
      cell_sum <- 0
      for (c_j in seq_along(ctx_offsets)) {
        if (rater_pcm) {
          r_acc <- 0
          for (r_k in seq_len(nrow(sc_mat))) {
            lp <- k_seq * (th - sev_shift - ctx_offsets[c_j]) - sc_mat[r_k, ]
            p <- exp(lp - max(lp))
            r_acc <- r_acc + sum((p / sum(p)) * (k_seq + params$rating_min))
          }
          cell_sum <- cell_sum + r_acc / nrow(sc_mat)
        } else {
          sc_row <- if (!is.null(ctx_owners) && ctx_owners[c_j] %in% rownames(sc_mat)) {
            sc_mat[ctx_owners[c_j], ]
          } else {
            sc_mat[1L, ]
          }
          lp <- k_seq * (th - sev_shift - ctx_offsets[c_j]) - sc_row
          p <- exp(lp - max(lp))
          cell_sum <- cell_sum + sum((p / sum(p)) * (k_seq + params$rating_min))
        }
      }
      tot <- tot + w_grid[m_i] * cell_sum
    }
    tot
  }
  list(
    shift_points = exp_one(-0.5 * delta_logit) - exp_one(0.5 * delta_logit),
    n_cells = n_cells,
    min_total = min_tot,
    max_total = max_tot
  )
}

planner_share_candidates <- function(s_range, n_points = 4L, max_p = 60L) {
  lo <- max(0L, min(as.integer(max_p), as.integer(min(s_range))))
  hi <- max(lo, min(as.integer(max_p), as.integer(max(s_range))))
  n_pt <- max(1L, min(6L, as.integer(n_points)))
  if (n_pt == 1L || lo == hi) return(lo)
  unique(as.integer(round(seq(lo, hi, length.out = n_pt))))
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
  ov_base <- if (!is.null(simulation$comparison$overview)) {
    ov <- simulation$comparison$overview
    unique(if ("BaseDesign" %in% names(ov)) ov$BaseDesign else ov$Design)
  } else unique(df$BaseDesign)
  orig_pos <- match(df$BaseDesign, ov_base)
  base_order <- unique(df$BaseDesign[order(df$RatingCells, orig_pos)])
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

planner_screen_targets <- function(target_rel, target_rater_rmse, tolerance = NULL) {
  list(min_usable_rate = 0.90, min_person_r2 = target_rel,
       max_rater_rmse = target_rater_rmse, contrast_tolerance = tolerance)
}

planner_generate_code <- function(p_vals, n_rater, topology, raters_per_examinee,
                                  anchor_examinees, extra_df, n_cat, methods,
                                  model, step_facet, reps, sd_person, sd_rater,
                                  rater_panel, mml_population, target_rel, target_rater_rmse,
                                  subskill_chain_weight, halo_sd, workload_drift,
                                  use_bn_missingness, seed, criterion_pair = NULL, contrast_half_width = 0.2,
                                  ability_mean = 0, mml_fixed_sd = NULL,
                                  measurement_reports = character(), fit_basis = "plugin", bias_target = NULL, screen_rater = NULL,
                                  panel_gap = NULL, panel_tol = 0.30, cohort_gap = 0,
                                  screen_top_k = NULL, se_type = "model", halo_remedy = "none",
                                  target_fair_rmse = NULL) {
  if (!is.null(panel_gap) && identical(rater_panel, "random")) {
    stop("`panel_gap` requires `rater_panel = 'fixed'`.", call. = FALSE)
  }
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
    sd_parts <- sprintf("%s = %.15g", ef$name, ef$sd)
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
          "bn_edges <- rbind(\n  data.frame(from = 'Ability', to = bn_lvls, weight = c(1.0, rep(%.17g, length(bn_lvls) - 1L))),\n  data.frame(from = bn_lvls[-length(bn_lvls)], to = bn_lvls[-1L], weight = %.15g)\n)",
          w_d, w_c
        ),
        sprintf(
          "bn_gen <- bn_generating_model(\n  facet = '%s', edges = bn_edges,\n  residual_sd = setNames(rep(0.22, length(bn_lvls)), bn_lvls),\n  halo_sd = %.15g, workload_drift = %.15g\n)",
          target_f, halo_sd, workload_drift
        ),
        sep = "\n"
      )
    } else {
      f_arg <- if (is.null(target_f)) "NULL" else sprintf("'%s'", target_f)
      bn_gen_block <- sprintf(
        "bn_gen <- bn_generating_model(facet = %s, halo_sd = %.15g, workload_drift = %.15g)",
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
      "comparison <- create_candidate_grid(\n  n_examinees = c(%s),\n  n_raters = %dL,\n  criteria = criteria,\n  extra_facets = extra_facets,\n  topology = '%s',\n  raters_per_examinee = %dL,\n  anchor_examinees = c(%s)\n)",
      paste0(p_vals, "L", collapse = ", "),
      as.integer(n_rater), topology,
      as.integer(raters_per_examinee), paste0(as.integer(anchor_examinees), "L", collapse = ", ")
    ),
    "summary(comparison)",
    bn_risk_block,
    bn_gen_block,
    "",
    sprintf(
      "params <- make_planning_parameters(\n  comparison = comparison,\n  n_cat = %dL,\n  model = '%s',\n  step_facet = %s,\n  rater_sd = %.15g,\n  facet_sds = facet_sds,\n  seed = %dL%s\n)",
      as.integer(n_cat), model,
      if (is.null(step_facet) || model == "RSM") "NULL" else sprintf("'%s'", step_facet),
      sd_rater, as.integer(seed),
      paste0(
        if (!is.null(panel_gap)) sprintf(",\n  panel_gap = %.15g", panel_gap) else "",
        if (abs(cohort_gap) > 0) sprintf(",\n  cohort_gap = %.15g,\n  ability_mean = %.15g", cohort_gap, ability_mean) else ""
      )
    ),
    "",
    sprintf(
      "simulation <- simulate_rating_designs(\n  comparison = comparison,\n  thresholds = params$thresholds,\n  rater_severity = params$rater_severity,\n  criterion_difficulty = params$criterion_difficulty,\n  facet_effects = params$facet_effects,\n  step_facet = params$step_facet,\n  nsim = %dL,\n  ability_mean = %s,\n  ability_sd = %.15g,\n  rating_min = params$rating_min,\n  model = '%s',\n  method = c(%s),\n%s  rater_panel = '%s',\n%s  seed = %dL,\n  keep_scores = TRUE,\n  bn_model = bn_gen,\n  bn_risk = bn_risk\n)",
      as.integer(reps),
      if (abs(cohort_gap) > 0) "params$ability_mean" else sprintf("%.15g", ability_mean),
      sd_person, model,
      paste(sprintf("'%s'", methods), collapse = ", "),
      if ("MML" %in% methods) paste0(sprintf("  mml_population = '%s',\n", mml_population),
        if (!is.null(mml_fixed_sd)) sprintf("  mml_fixed_sd = %.15g,\n", mml_fixed_sd)) else "",
      rater_panel, paste(c(
        if (!is.null(panel_gap)) "  rater_contrasts = params$panel_contrast,\n",
        if (!is.null(bias_target)) paste0("  bias_target = ", paste(deparse(bias_target), collapse = " "), ",\n"),
        if ("fair" %in% measurement_reports) "  reference_plan = 'equal_common',\n",
        if ("fit" %in% measurement_reports) "  keep_diagnostics = TRUE,\n",
        if (!identical(se_type, "model")) sprintf("  se_type = '%s',\n", se_type),
        if (!identical(halo_remedy, "none")) sprintf("  halo_remedy = '%s',\n", halo_remedy),
        if (!is.null(screen_top_k) && screen_top_k > 0L) {
          targets <- planner_screen_targets(target_rel, target_rater_rmse, if (!is.null(panel_gap)) panel_tol)
          sprintf("  screen_top_k = %dL,\n  screen_targets = %s,\n",
                  as.integer(screen_top_k), paste(deparse(targets, control = c("showAttributes", "digits17")), collapse = " "))
        },
        if (length(criterion_pair)) paste0("  criterion_contrasts = ",
          paste(deparse(planner_criterion_weights(criterion_pair)), collapse=" "), ",\n")), collapse = ""), as.integer(seed)
    ),
    "",
    sprintf(
      "targets <- list(min_usable_rate = 0.90, min_person_r2 = %.15g, max_rater_rmse = %.15g%s)",
      target_rel, target_rater_rmse,
      if (!is.null(target_fair_rmse) && is.finite(target_fair_rmse) && target_fair_rmse > 0)
        sprintf(", max_fair_rmse = %.15g", target_fair_rmse) else ""
    ),
    "ranking <- do.call(summary, c(list(object = simulation, type = 'ranking'), targets))",
    "print(ranking)",
    if (!is.null(bias_target)) "print(summary(simulation, type = 'bias'))",
    if ("fair" %in% measurement_reports) "print(summary(simulation, type = 'fair_average'))",
    if ("fit" %in% measurement_reports) sprintf("print(summary(simulation, type = 'diagnostics', fit_basis = '%s'))",
                                                match.arg(fit_basis, c("plugin", "posterior"))),
    if ("fit" %in% measurement_reports) sprintf(
      "print(summary(simulation, type = 'fit_screen', fit_basis = '%s', rater = %s, mnsq_range = list(c(.7, 1.3), c(.5, 1.5))))",
      match.arg(fit_basis, c("plugin", "posterior")),
      if (length(screen_rater) && screen_rater %in% paste0("r", seq_len(n_rater)))
        encodeString(screen_rater, quote = '"') else "NULL"),
    if (!is.null(panel_gap)) sprintf("print(summary(simulation, type = 'contrasts', tolerance = %.15g))", panel_tol),
    if (length(criterion_pair)) c("print(summary(simulation, type = 'contrasts'))",
      sprintf("print(summary(simulation, type = 'precision', metric = 'contrast_half_width', targets = %.15g))",
              contrast_half_width)),
    "",
    "# Export recommended rating assignment roster for field scoring",
    "best_plan <- head(ranking$BaseDesign[ranking$Tier == 'Pass'], 1L)",
    "# if (length(best_plan)) write.csv(comparison$designs[[best_plan]], 'rating_assignment_roster.csv', row.names = FALSE)",
    "",
    "# Posterior Bayesian network update & mfrmr diagnostic wrappers",
    sprintf(
      "bn_post <- fit_bn_from_simulation(simulation, min_person_r2 = %.15g, max_rater_rmse = %.15g)",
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
    "}",
    "",
    "# Standardized ADEMP simulation report (Markdown for OSF / Registered Reports)",
    sprintf(
      "report <- format_ademp_report(simulation, targets = targets%s)\n# writeLines(report, 'ademp_simulation_report.md')",
      if (!is.null(panel_gap)) sprintf(", panel_tolerance = %.15g", panel_tol) else ""
    )
  ), collapse = "\n")
}

utils::globalVariables(c("PlanFactor", "Panel", "Target", "Tooltip", "Lower", "Upper"))


planner_criterion_weights <- function(pair) {
  if (!length(pair)) return(NULL)
  if (length(pair) != 2L || anyNA(pair) || anyDuplicated(pair) || !all(grepl("^Cr[0-9]+$", pair)))
    stop("Select two distinct criterion levels.", call. = FALSE)
  stats::setNames(list(stats::setNames(c(1,-1),pair)), paste(pair,collapse=" minus "))
}
