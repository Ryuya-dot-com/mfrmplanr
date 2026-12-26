summary.mfrmplanr_simulation <- function(object,
    type = c("overview", "targets", "conditions", "specification", "contrasts", "decisions", "precision", "ranking", "fair_average", "diagnostics", "bias", "fit_screen", "residual_pca", "influence"), ...) {
  type <- match.arg(type)
  if (type == "influence") return(summarize_contrast_deletions(object, ...))
  if (type == "bias") return(summarize_bias_screen(object, ...))
  if (type == "fit_screen") return(summarize_fit_screen(object, ...))
  if (type == "diagnostics") return(summarize_simulation_diagnostics(object, ...))
  if (type == "precision") return(summary_precision(object, ...))
  if (type == "decisions") return(summarize_cut_decisions(object, ...))
  if (type == "ranking") return(rank_rating_designs(object, ...))
  if (type == "contrasts") {
    dots <- list(...)
    sc_arg <- dots$scale
    dots$scale <- NULL
    sc_mode <- if (is.null(sc_arg)) "logit" else match.arg(sc_arg, c("logit", "reporting"))
    c_rows <- contrast_rows_with_basis(object)
    if (sc_mode == "reporting") {
      c_rows <- logit_contrast_to_reporting_rows(c_rows, object)
    }
    res_ct <- do.call(summarize_rater_contrasts, c(list(c_rows), dots))
    if (sc_mode == "reporting" && is.data.frame(res_ct) && nrow(res_ct) > 0L) {
      res_ct$Scale <- "reporting_points"
    }
    return(res_ct)
  }
  if (length(list(...))) {
    stop("Additional summary arguments require type = 'contrasts', 'decisions', 'precision', 'ranking', 'bias', 'diagnostics', or 'fit_screen'.",
         call. = FALSE)
  }
  if (type == "residual_pca") {
    rows <- object$diagnostics$residual_pca
    if (is.null(rows)) stop("Request residual_pca when simulating to summarize PCA availability.", call. = FALSE)
    groups <- simulation_groups(rows, c("Design", "Scope", "Facet"))
    return(do.call(rbind, unname(lapply(groups, function(ix) {
      r <- rows[ix, ]
      ready_full <- r$FullPanel & r$InferenceReady %in% TRUE
      data.frame(r[1L, c("Design", "Scope", "Facet", "PlannedLevels")],
        Planned = nrow(r), Computed = sum(r$Computed), FullPanel = sum(r$FullPanel),
        ReadyFullPanel = sum(ready_full), ComputedRate = mean(r$Computed),
        FullPanelRate = mean(r$FullPanel), ReadyFullPanelRate = mean(ready_full), row.names = NULL)
    }))))
  }
  if (type == "fair_average") return(fair_average_report(object))
  if (type == "overview") return(object$summary)
  if (type == "conditions") {
    if (is.null(object$conditions)) stop("This saved result has no conditions table.", call. = FALSE)
    return(object$conditions)
  }
  if (type == "specification") {
    if (is.null(object$specification)) stop("This saved result has no structured specification.", call. = FALSE)
    return(object$specification)
  }
  runs <- object$replicates
  definitions <- list(
    person_all = c("PersonRMSE", "PersonsPlanned", "PersonsEvaluated", "logit", "all_persons"),
    person_available = c("PartialPersonRMSE", "PersonsPlanned", "PersonsEvaluated", "logit", "available_persons"),
    rater_panel = c("RaterRMSE", "RatersPlanned", "RatersEvaluated", "logit", "all_panel_raters"))
  if ("FairRMSE" %in% names(runs)) definitions <- c(definitions, list(
    fair_all = c("FairRMSE", "PersonsPlanned", "FairEvaluated", "rating", "all_persons"),
    fair_available = c("PartialFairRMSE", "PersonsPlanned", "FairEvaluated", "rating", "available_persons")))
  required <- unique(c("Design", "Attempted", unlist(lapply(definitions, function(d) d[1:3]))))
  if (!all(required %in% names(runs))) {
    stop("This saved result lacks target-specific metrics or denominators.", call. = FALSE)
  }
  out <- lapply(unique(runs$Design), function(design) {
    r <- runs[runs$Design == design, , drop = FALSE]
    do.call(rbind, lapply(names(definitions), function(target) {
      d <- definitions[[target]]
      metric <- r[[d[1L]]]
      contributes <- is.finite(metric)
      data.frame(Design = design, Target = target, Scale = d[4L], Evaluation = d[5L],
        PlannedReplicates = nrow(r), AttemptedReplicates = sum(r$Attempted),
        EvaluatedReplicates = sum(contributes),
        PlannedEstimates = sum(as.double(r[[d[2L]]])),
        AvailableEstimates = sum(as.double(r[[d[3L]]])),
        ContributingEstimates = sum(as.double(r[[d[3L]]][contributes])),
        MeanRMSE = finite_mean(metric), MCSE = mcse(metric),
        stringsAsFactors = FALSE)
    }))
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

panel_is_fixed <- function(design, anchors) {
  !is.null(design) && length(anchors) > 0L && all(design$Rater %in% anchors)
}

rank_rating_designs <- function(object,
                                min_usable_rate = 0.90,
                                min_person_r2 = NULL,
                                max_person_rmse = NULL,
                                max_rater_rmse = NULL,
                                max_fair_rmse = NULL,
                                min_fair_coverage = NULL,
                                cut = NULL,
                                cut_scale = c("fair", "person"),
                                min_cut_accuracy = NULL) {
  if (!inherits(object, "mfrmplanr_simulation")) {
    stop("`object` must be an 'mfrmplanr_simulation' result.", call. = FALSE)
  }
  cut_scale <- match.arg(cut_scale)
  check_bound <- function(val, nm, prob = FALSE) {
    if (!is.null(val) && (!is.numeric(val) || length(val) != 1L || !is.finite(val) ||
        val < 0 || (prob && val > 1))) {
      stop("`", nm, "` must be a nonnegative finite scalar",
           if (prob) " in [0, 1]." else ".", call. = FALSE)
    }
  }
  check_bound(min_usable_rate, "min_usable_rate", prob = TRUE)
  check_bound(min_person_r2, "min_person_r2", prob = TRUE)
  check_bound(max_person_rmse, "max_person_rmse")
  check_bound(max_rater_rmse, "max_rater_rmse")
  check_bound(max_fair_rmse, "max_fair_rmse")
  check_bound(min_fair_coverage, "min_fair_coverage", prob = TRUE)
  check_bound(min_cut_accuracy, "min_cut_accuracy", prob = TRUE)
  if (!is.null(min_cut_accuracy) && is.null(cut)) {
    stop("Supply `cut` (numeric threshold) when setting `min_cut_accuracy`.", call. = FALSE)
  }
  cut_tbl <- if (!is.null(cut)) {
    if (!is.numeric(cut) || length(cut) != 1L || !is.finite(cut))
      stop("Ranking requires one finite cut. Use type = 'decisions' for multiple cuts.", call. = FALSE)
    summarize_cut_decisions(object, cuts = cut, scale = cut_scale)
  } else NULL

  s <- object$summary
  ov <- object$comparison$overview[match(s$Design, object$comparison$overview$Design), , drop = FALSE]
  usable_planned_rate <- ifelse(s$Planned > 0, s$Usable / s$Planned, NA_real_)
  usable_mcse <- ifelse(
    s$Planned > 1L & is.finite(usable_planned_rate),
    sqrt(pmax(0, usable_planned_rate * (1 - usable_planned_rate)) / s$Planned),
    NA_real_
  )
  exact_interval <- function(count) vapply(seq_len(nrow(s)), function(i) {
    if (s$Planned[i] == 0L || is.na(count[i])) return(c(NA_real_, NA_real_))
    as.numeric(stats::binom.test(count[i], s$Planned[i])$conf.int)
  }, numeric(2))
  interval <- exact_interval(s$Usable)
  panel_count <- s$RaterReplicates
  if (is.null(panel_count)) panel_count <- vapply(s$Design, function(d)
    sum(is.finite(object$replicates$RaterRMSE[object$replicates$Design == d])), integer(1))
  fixed <- vapply(s$Design, function(d) panel_is_fixed(object$comparison$designs[[d]],
    names(object$settings$rater_anchors)), logical(1))
  panel_count[fixed] <- NA_integer_
  panel_rate <- panel_count / s$Planned
  panel_interval <- exact_interval(panel_count)
  metric_count <- function(metric) {
    if (!metric %in% names(object$replicates)) return(rep(NA_integer_, nrow(s)))
    vapply(s$Design, function(d) sum(is.finite(object$replicates[[metric]][object$replicates$Design == d])), integer(1))
  }
  r2_count <- metric_count("PersonR2")
  fair_count <- metric_count("FairRMSE")
  r2_interval <- exact_interval(r2_count)
  fair_interval <- exact_interval(fair_count)
  r2_val <- if ("MeanPersonR2" %in% names(s)) s$MeanPersonR2 else rep(NA_real_, nrow(s))
  r2_mcse <- if ("PersonR2MCSE" %in% names(s)) s$PersonR2MCSE else {
    vapply(s$Design, function(d) mcse(object$replicates$PersonR2[object$replicates$Design == d]), numeric(1))
  }

  rows <- lapply(seq_len(nrow(s)), function(i) {
    reasons <- character()
    rater_target <- !is.null(max_rater_rmse) && !fixed[i]
    if (isFALSE(ov$WithinBudget[i])) reasons <- c(reasons, "Rating budget exceeded")
    if (isFALSE(ov$WithinRaterLimit[i])) reasons <- c(reasons, "Rater workload limit exceeded")
    if (rater_target && !is.null(min_usable_rate) &&
        (!is.finite(panel_rate[i]) || panel_rate[i] < min_usable_rate)) {
      reasons <- c(reasons, "Low rater-panel evaluation rate")
    }
    if (!is.null(min_usable_rate)) {
      if (!is.null(min_person_r2) && !isTRUE(r2_count[i] / s$Planned[i] >= min_usable_rate)) {
        reasons <- c(reasons, "Low person r2 evaluation rate")
      }
      if (!is.null(max_fair_rmse) && !isTRUE(fair_count[i] / s$Planned[i] >= min_usable_rate)) {
        reasons <- c(reasons, "Low Fair RMSE evaluation rate")
      }
    }
    if (!is.null(min_usable_rate) && (is.na(usable_planned_rate[i]) || usable_planned_rate[i] < min_usable_rate)) {
      reasons <- c(reasons, "Low usable rate")
    }
    if (!is.null(min_person_r2) && (is.na(r2_val[i]) || r2_val[i] < min_person_r2)) {
      reasons <- c(reasons, if (is.na(r2_val[i])) "Person r2 unavailable" else "Low person r2")
    }
    if (!is.null(max_person_rmse) && (is.na(s$MeanPersonRMSE[i]) || s$MeanPersonRMSE[i] > max_person_rmse)) {
      reasons <- c(reasons, if (is.na(s$MeanPersonRMSE[i])) "Person RMSE unavailable" else "High person RMSE")
    }
    if (rater_target && (is.na(s$MeanRaterRMSE[i]) || s$MeanRaterRMSE[i] > max_rater_rmse)) {
      reasons <- c(reasons, if (is.na(s$MeanRaterRMSE[i])) "Rater RMSE unavailable" else "High rater RMSE")
    }
    if (!is.null(max_fair_rmse)) {
      if (!"MeanFairRMSE" %in% names(s)) {
        stop("`max_fair_rmse` requires a simulation run with `reference_plan`.", call. = FALSE)
      }
      if (is.na(s$MeanFairRMSE[i]) || s$MeanFairRMSE[i] > max_fair_rmse) {
        reasons <- c(reasons, if (is.na(s$MeanFairRMSE[i])) "Fair RMSE unavailable" else "High Fair RMSE")
      }
    }
    if (!is.null(min_fair_coverage)) {
      if (!"MeanFairCoverage" %in% names(s)) {
        stop("`min_fair_coverage` requires a simulation run with `reference_plan`.", call. = FALSE)
      }
      if (is.na(s$MeanFairCoverage[i]) || s$MeanFairCoverage[i] < min_fair_coverage) {
        reasons <- c(reasons, if (is.na(s$MeanFairCoverage[i])) "Fair coverage unavailable" else "Low Fair CI coverage")
      }
    }
    if (!is.null(min_cut_accuracy) && !is.null(cut_tbl)) {
      c_row <- cut_tbl[cut_tbl$Design == s$Design[i], , drop = FALSE]
      acc_i <- if (nrow(c_row)) c_row$Accuracy[1L] else NA_real_
      if (is.na(acc_i) || acc_i < min_cut_accuracy) {
        reasons <- c(reasons, if (is.na(acc_i)) "Cut accuracy unavailable" else "Low cut accuracy")
      }
    }

    border_reasons <- character()
    if (!length(reasons)) {
      if (s$Planned[i] < 15L) {
        border_reasons <- c(border_reasons, "<15 reps")
      }
      if (!is.null(min_usable_rate) && interval[1L, i] < min_usable_rate) {
        border_reasons <- c(border_reasons, "Usable 95% interval")
      }
      if (!is.null(min_usable_rate) && !is.null(min_person_r2) && r2_count[i] != s$Usable[i] &&
          r2_interval[1L, i] < min_usable_rate) border_reasons <- c(border_reasons, "Person r2 availability interval")
      if (!is.null(min_usable_rate) && !is.null(max_fair_rmse) && fair_count[i] != s$Usable[i] &&
          fair_interval[1L, i] < min_usable_rate) border_reasons <- c(border_reasons, "Fair RMSE availability interval")
      if (!is.null(min_person_r2) &&
          (!is.finite(r2_mcse[i]) || (r2_val[i] - 1.96 * r2_mcse[i] < min_person_r2))) {
        border_reasons <- c(border_reasons, "Person r2 MCSE")
      }
      if (!is.null(max_person_rmse) &&
          (!is.finite(s$PersonMCSE[i]) || (s$MeanPersonRMSE[i] + 1.96 * s$PersonMCSE[i] > max_person_rmse))) {
        border_reasons <- c(border_reasons, "Person RMSE MCSE")
      }
      if (rater_target && !is.null(min_usable_rate) && panel_interval[1L, i] < min_usable_rate) {
        border_reasons <- c(border_reasons, "Rater-panel 95% interval")
      }
      if (rater_target &&
          (!is.finite(s$RaterMCSE[i]) || (s$MeanRaterRMSE[i] + 1.96 * s$RaterMCSE[i] > max_rater_rmse))) {
        border_reasons <- c(border_reasons, "Rater RMSE MCSE")
      }
      if (!is.null(max_fair_rmse) &&
          (!is.finite(s$FairMCSE[i]) || (s$MeanFairRMSE[i] + 1.96 * s$FairMCSE[i] > max_fair_rmse))) {
        border_reasons <- c(border_reasons, "Fair RMSE MCSE")
      }
      if (!is.null(min_fair_coverage) && "FairCoverageMCSE" %in% names(s) &&
          (!is.finite(s$FairCoverageMCSE[i]) || (s$MeanFairCoverage[i] - 1.96 * s$FairCoverageMCSE[i] < min_fair_coverage))) {
        border_reasons <- c(border_reasons, "Fair coverage MCSE")
      }
      if (!is.null(min_cut_accuracy) && !is.null(cut_tbl)) {
        c_row <- cut_tbl[cut_tbl$Design == s$Design[i], , drop = FALSE]
        if (nrow(c_row) && (!is.finite(c_row$AccuracyMCSE[1L]) ||
            c_row$Accuracy[1L] - 1.96 * c_row$AccuracyMCSE[1L] < min_cut_accuracy)) {
          border_reasons <- c(border_reasons, "Cut accuracy MCSE")
        }
      }
    }

    pass <- length(reasons) == 0L
    tier <- if (!pass) "Shortfall" else if (length(border_reasons)) "Borderline" else "Pass"
    decision_txt <- if (!pass) {
      paste(reasons, collapse = "; ")
    } else if (tier == "Borderline") {
      paste0("Borderline (", paste(border_reasons, collapse = ", "), ")")
    } else {
      "Pass"
    }

    if (!is.null(max_rater_rmse) && fixed[i]) {
      if (is.null(min_person_r2) && is.null(max_person_rmse) && is.null(max_fair_rmse) &&
          is.null(min_cut_accuracy) && is.null(min_fair_coverage) && pass) {
        tier <- "Not applicable"
        pass <- FALSE
        decision_txt <- "All rater severities fixed"
      } else decision_txt <- paste0(decision_txt, " (rater RMSE not applicable: all raters fixed)")
    }
    data.frame(
      Design = s$Design[i],
      BaseDesign = if ("BaseDesign" %in% names(s)) s$BaseDesign[i] else s$Design[i],
      Estimator = if ("Estimator" %in% names(s)) s$Estimator[i] else as.character(object$settings$method[1L]),
      Examinees = ov$Examinees[i],
      Raters = ov$Raters[i],
      RatingCells = ov$RatingCells[i],
      RatingsPerRater = round(ov$RatingCells[i] / ov$Raters[i], 1),
      MaxEssaysPerRater = ov$MaxEssaysPerRater[i],
      PlannedReplicates = s$Planned[i],
      UsableReplicates = s$Usable[i],
      PersonR2Replicates = r2_count[i], FairReplicates = fair_count[i],
      PersonR2PlannedLower = r2_interval[1L, i], PersonR2PlannedUpper = r2_interval[2L, i],
      FairPlannedLower = fair_interval[1L, i], FairPlannedUpper = fair_interval[2L, i],
      RaterReplicates = panel_count[i], RaterTargetApplicable = !fixed[i],
      RaterPlannedRate = panel_rate[i],
      RaterPlannedLower = panel_interval[1L, i], RaterPlannedUpper = panel_interval[2L, i],
      UsableRate = usable_planned_rate[i],
      UsableMCSE = usable_mcse[i],
      UsableLower = interval[1L, i], UsableUpper = interval[2L, i],
      MeanPersonR2 = r2_val[i],
      PersonR2MCSE = r2_mcse[i],
      MeanPersonRMSE = s$MeanPersonRMSE[i],
      PersonMCSE = s$PersonMCSE[i],
      MeanRaterRMSE = s$MeanRaterRMSE[i],
      RaterMCSE = s$RaterMCSE[i],
      MeanScaleRatio = if ("MeanScaleRatio" %in% names(s)) s$MeanScaleRatio[i] else NA_real_,
      ScaleRatioMCSE = if ("ScaleRatioMCSE" %in% names(s)) s$ScaleRatioMCSE[i] else NA_real_,
      MeanFairRMSE = if ("MeanFairRMSE" %in% names(s)) s$MeanFairRMSE[i] else NA_real_,
      Pass = pass,
      Tier = tier,
      Decision = decision_txt,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (!is.null(min_fair_coverage) && "MeanFairCoverage" %in% names(s)) {
    out$MeanFairCoverage <- s$MeanFairCoverage[match(out$Design, s$Design)]
  }
  if (!is.null(cut_tbl)) {
    out$CutAccuracy <- cut_tbl$Accuracy[match(out$Design, cut_tbl$Design)]
  }
  pop_cols <- intersect(c("PopulationMode", "TruthPopulationMean", "TruthPopulationSD",
                          "TruthWithinPersonSD", "AssumedPopulationSD"), names(s))
  out[pop_cols] <- s[match(out$Design, s$Design), pop_cols, drop = FALSE]
  tier_rank <- match(out$Tier, c("Pass", "Borderline", "Shortfall", "Not applicable"))
  ord <- order(
    tier_rank,
    out$RatingCells,
    ifelse(is.finite(out$MeanPersonRMSE), out$MeanPersonRMSE, Inf),
    ifelse(is.finite(out$MeanRaterRMSE), out$MeanRaterRMSE, Inf)
  )
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

replication_ratio <- function(n, d) {
  if (!sum(d)) return(c(NA_real_, NA_real_))
  rate <- sum(n) / sum(d)
  se <- if (sum(d > 0) > 1L) {
    stats::sd(n - rate * d) / sqrt(length(n)) / mean(d)
  } else NA_real_
  c(rate, se)
}

simulation_groups <- function(data, columns) {
  keys <- do.call(paste, lapply(data[columns], function(x) match(x, unique(x))))
  split(seq_len(nrow(data)), factor(keys, levels = unique(keys)))
}

print.mfrmplanr_simulation <- function(x, ..., row.names = FALSE) {
  columns <- c("Design", "Planned", "Attempted", "Usable",
               "MeanPersonRMSE", "MeanPersonR2", "MeanRaterRMSE", "MeanScaleRatio", "MeanFairRMSE")
  print(x$summary[intersect(columns, names(x$summary))], row.names = row.names, ...)
  cat("RMSE is conditional on evaluation eligibility; use summary(x, type = 'targets') for denominators.\n")
  invisible(x)
}

simulation_specification <- function(settings, designs) {
  ordered_effects <- function(x) if (is.null(x)) NULL else x[order(names(x), method = "radix")]
  thresholds <- settings$thresholds
  if (is.list(thresholds)) thresholds <- ordered_effects(thresholds)
  reference <- settings$reference_plan
  if (!is.null(reference)) {
    ord_cols <- setdiff(names(reference), "Weight")
    reference <- reference[do.call(order, c(reference[ord_cols], list(method = "radix"))), , drop = FALSE]
    rownames(reference) <- NULL
  }
  ctx_eff <- if (!is.null(settings$facet_effects) && length(settings$facet_effects)) {
    lapply(settings$facet_effects[order(names(settings$facet_effects), method = "radix")], ordered_effects)
  } else list()
  list(
    generation = list(
      model = settings$model,
      thresholds = thresholds,
      rater_severity = ordered_effects(settings$rater_severity),
      criterion_difficulty = ordered_effects(settings$criterion_difficulty),
      facet_effects = ctx_eff,
      step_facet = settings$step_facet,
      person_anchors = ordered_effects(settings$person_anchors),
      ability = list(distribution = "normal", mean = settings$ability_mean, sd = settings$ability_sd),
      rating_min = settings$rating_min,
      panel = if (!is.null(settings$rater_panel) && settings$rater_panel == "random") "random" else if (is.null(settings$rater_anchors)) "fixed" else "anchored",
      missingness = list(cell = settings$cell_missing, rater = settings$rater_dropout,
                         bn_risk = !is.null(settings$bn_risk)),
      conditional_independence = is.null(settings$bn_model),
      bn_generator = if (!is.null(settings$bn_model)) settings$bn_model$spec else NULL
    ),
    estimation = list(
      model = settings$model,
      method = settings$method,
      person_score = settings$person_score,
      population = settings$mml_population,
      population_sd = settings$mml_fixed_sd,
      se_type = settings$se_type %||% "model",
      halo_remedy = settings$halo_remedy %||% "none",
      testlet_facets = settings$testlet_facets,
      allow_partial = settings$allow_partial,
      person_anchors = ordered_effects(settings$person_anchors),
      anchors = settings$rater_anchors
    ),
    evaluation = list(
      person_truth = if (length(settings$person_anchors)) "free_persons_on_realized_calibration_origin" else "generating_ability_minus_facet_and_step_means",
      residual_pca = if (is.null(settings$residual_pca)) "none" else settings$residual_pca,
      rater_truth = if (length(settings$person_anchors)) "severity_on_realized_benchmark_or_facet_origin" else if (identical(settings$step_facet, "Rater")) "severity_plus_mean_rater_step_on_fitted_origin" else if (is.null(settings$rater_anchors)) "severity_centered_within_candidate_panel" else "free_raters_on_anchored_origin",
      fair_truth = "expected_rating_under_common_reference_plan",
      reference_plan = reference,
      gate = "engine_readiness_and_full_step_support",
      intervals = if (!length(c(settings$rater_contrasts, settings$criterion_contrasts))) "not_computed" else "model_covariance_normal_wald",
      rater_contrasts = settings$rater_contrasts, criterion_contrasts = settings$criterion_contrasts,
      interval_level = settings$interval_level,
      cut_decisions = "posthoc_requires_retained_scores"
    ),
    designs = designs[order(names(designs), method = "radix")]
  )
}
