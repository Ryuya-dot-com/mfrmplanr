summary.mfrmplanr_simulation <- function(object,
    type = c("overview", "targets", "conditions", "specification", "contrasts", "decisions", "precision", "ranking", "bias"), ...) {
  type <- match.arg(type)
  if (type == "bias") return(summarize_bias_screen(object, ...))
  if (type == "precision") return(summary_precision(object, ...))
  if (type == "decisions") return(summarize_cut_decisions(object, ...))
  if (type == "ranking") return(rank_rating_designs(object, ...))
  if (length(list(...))) {
    stop("Additional summary arguments require type = 'decisions', 'precision', 'ranking', or 'bias'.",
         call. = FALSE)
  }
  if (type == "contrasts") return(summarize_rater_contrasts(object$contrast_intervals))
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

rank_rating_designs <- function(object,
                                min_usable_rate = 0.90,
                                min_person_r2 = NULL,
                                max_person_rmse = NULL,
                                max_rater_rmse = NULL,
                                max_fair_rmse = NULL) {
  if (!inherits(object, "mfrmplanr_simulation")) {
    stop("`object` must be an 'mfrmplanr_simulation' result.", call. = FALSE)
  }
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

  s <- object$summary
  ov <- object$comparison$overview[match(s$Design, object$comparison$overview$Design), , drop = FALSE]
  usable_planned_rate <- ifelse(s$Planned > 0, s$Usable / s$Planned, NA_real_)
  usable_mcse <- ifelse(
    s$Planned > 1L & is.finite(usable_planned_rate),
    sqrt(pmax(0, usable_planned_rate * (1 - usable_planned_rate)) / s$Planned),
    NA_real_
  )
  use_full_r2 <- "MeanPersonR2" %in% names(s) && any(is.finite(s$MeanPersonR2))
  r2_val <- if ("MeanPartialPersonR2" %in% names(s)) {
    ifelse(is.finite(s$MeanPersonR2), s$MeanPersonR2, s$MeanPartialPersonR2)
  } else rep(NA_real_, nrow(s))

  runs <- object$replicates
  r2_mcse <- vapply(s$Design, function(dn) {
    sub <- runs[runs$Design == dn, , drop = FALSE]
    col <- if ("PersonR2" %in% names(sub) && any(is.finite(sub$PersonR2))) sub$PersonR2 else sub$PartialPersonR2
    mcse(col)
  }, numeric(1))

  rows <- lapply(seq_len(nrow(s)), function(i) {
    reasons <- character()
    if (!is.null(min_usable_rate) && (is.na(usable_planned_rate[i]) || usable_planned_rate[i] < min_usable_rate)) {
      reasons <- c(reasons, "Low usable rate")
    }
    if (!is.null(min_person_r2) && (is.na(r2_val[i]) || r2_val[i] < min_person_r2)) {
      reasons <- c(reasons, "Low person r2")
    }
    if (!is.null(max_person_rmse) && (is.na(s$MeanPersonRMSE[i]) || s$MeanPersonRMSE[i] > max_person_rmse)) {
      reasons <- c(reasons, "High person RMSE")
    }
    if (!is.null(max_rater_rmse) && (is.na(s$MeanRaterRMSE[i]) || s$MeanRaterRMSE[i] > max_rater_rmse)) {
      reasons <- c(reasons, "High rater RMSE")
    }
    if (!is.null(max_fair_rmse)) {
      if (!"MeanFairRMSE" %in% names(s)) {
        stop("`max_fair_rmse` requires a simulation run with `reference_plan`.", call. = FALSE)
      }
      if (is.na(s$MeanFairRMSE[i]) || s$MeanFairRMSE[i] > max_fair_rmse) {
        reasons <- c(reasons, "High Fair RMSE")
      }
    }

    border_reasons <- character()
    if (!length(reasons)) {
      if (s$Planned[i] < 15L) {
        border_reasons <- c(border_reasons, "<15 reps")
      }
      if (!is.null(min_usable_rate) && usable_planned_rate[i] < 1 &&
          (!is.finite(usable_mcse[i]) || (usable_planned_rate[i] - 1.96 * usable_mcse[i] < min_usable_rate))) {
        border_reasons <- c(border_reasons, "Usable MCSE")
      }
      if (!is.null(min_person_r2) &&
          (!is.finite(r2_mcse[i]) || (r2_val[i] - 1.96 * r2_mcse[i] < min_person_r2))) {
        border_reasons <- c(border_reasons, "Person r2 MCSE")
      }
      if (!is.null(max_person_rmse) &&
          (!is.finite(s$PersonMCSE[i]) || (s$MeanPersonRMSE[i] + 1.96 * s$PersonMCSE[i] > max_person_rmse))) {
        border_reasons <- c(border_reasons, "Person RMSE MCSE")
      }
      if (!is.null(max_rater_rmse) &&
          (!is.finite(s$RaterMCSE[i]) || (s$MeanRaterRMSE[i] + 1.96 * s$RaterMCSE[i] > max_rater_rmse))) {
        border_reasons <- c(border_reasons, "Rater RMSE MCSE")
      }
      if (!is.null(max_fair_rmse) &&
          (!is.finite(s$FairMCSE[i]) || (s$MeanFairRMSE[i] + 1.96 * s$FairMCSE[i] > max_fair_rmse))) {
        border_reasons <- c(border_reasons, "Fair RMSE MCSE")
      }
    }

    pass <- length(reasons) == 0L
    tier <- if (!pass) "Shortfall" else if (length(border_reasons)) "Borderline" else "Pass"
    decision_txt <- if (!pass) {
      paste(reasons, collapse = "; ")
    } else if (tier == "Borderline") {
      paste0("Pass (Borderline: ", paste(border_reasons, collapse = ", "), ")")
    } else {
      "Pass"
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
      UsableRate = usable_planned_rate[i],
      UsableMCSE = usable_mcse[i],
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
  tier_rank <- match(out$Tier, c("Pass", "Borderline", "Shortfall"))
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
      allow_partial = settings$allow_partial,
      anchors = settings$rater_anchors
    ),
    evaluation = list(
      person_truth = "generating_ability_minus_facet_and_step_means",
      rater_truth = if (is.null(settings$rater_anchors)) "severity_centered_within_candidate_panel" else "free_raters_on_anchored_origin",
      fair_truth = "expected_rating_under_common_reference_plan",
      reference_plan = reference,
      gate = "engine_readiness_and_full_step_support",
      intervals = if (is.null(settings$rater_contrasts)) "not_computed" else "model_covariance_normal_wald",
      rater_contrasts = settings$rater_contrasts,
      interval_level = settings$interval_level,
      cut_decisions = "posthoc_requires_retained_scores"
    ),
    designs = designs[order(names(designs), method = "radix")]
  )
}
