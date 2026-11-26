summary.mfrmplanr_simulation <- function(object,
    type = c("overview", "targets", "conditions", "specification", "contrasts", "decisions", "precision"), ...) {
  type <- match.arg(type)
  if (type == "precision") return(summary_precision(object, ...))
  if (type == "decisions") return(summarize_cut_decisions(object, ...))
  if (length(list(...))) {
    stop("Additional summary arguments require type = 'decisions' or 'precision'.",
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
        MeanRMSE = finite_mean(metric), MCSE = mcse(metric))
    }))
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

replication_ratio <- function(n, d) {
  if (!sum(d)) return(c(NA_real_, NA_real_))
  rate <- sum(n) / sum(d)
  # Keep zero-denominator runs in the delta method, but require replication
  # of the contributing observations to estimate their Monte Carlo variation.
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
  columns <- c("Design", "Planned", "Attempted", "Usable", "MeanPersonRMSE", "MeanRaterRMSE", "MeanFairRMSE")
  print(x$summary[intersect(columns, names(x$summary))], row.names = row.names, ...)
  cat("RMSE is conditional on evaluation eligibility; use summary(x, type = 'targets') for denominators.\n")
  invisible(x)
}

simulation_specification <- function(settings, designs) {
  ordered_effects <- function(x) x[order(names(x), method = "radix")]
  thresholds <- settings$thresholds
  if (is.list(thresholds)) thresholds <- ordered_effects(thresholds)
  reference <- settings$reference_plan
  if (!is.null(reference)) {
    reference <- reference[order(reference$Rater, reference$Criterion, method = "radix"), ]
    rownames(reference) <- NULL
  }
  list(generation = list(model = settings$model, thresholds = thresholds,
         rater_severity = ordered_effects(settings$rater_severity),
         criterion_difficulty = ordered_effects(settings$criterion_difficulty),
         ability = list(distribution = "normal", mean = settings$ability_mean, sd = settings$ability_sd),
         rating_min = settings$rating_min, panel = "fixed", missingness = list(cell=settings$cell_missing, rater=settings$rater_dropout),
         conditional_independence = TRUE),
       estimation = list(model = settings$model, method = settings$method,
         person_score = settings$person_score, population = settings$mml_population,
         allow_partial=settings$allow_partial,
         anchors = settings$rater_anchors),
       evaluation = list(person_truth = "generating_ability_minus_facet_and_step_means",
         rater_truth = "severity_centered_within_candidate_panel",
         fair_truth = "expected_rating_under_common_reference_plan",
         reference_plan = reference, gate = "engine_readiness_and_full_step_support",
         intervals = if (is.null(settings$rater_contrasts)) "not_computed" else "model_covariance_normal_wald",
         rater_contrasts = settings$rater_contrasts, interval_level = settings$interval_level,
         cut_decisions = "posthoc_requires_retained_scores"),
       designs = designs[order(names(designs), method = "radix")])
}
