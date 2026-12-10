validate_reference_plan <- function(plan, designs, facets = NULL) {
  if (is.null(facets)) {
    facets <- setdiff(names(designs[[1L]]), "Person")
  }
  if (identical(plan, "equal_common")) {
    cells <- lapply(designs, function(d) unique(d[facets]))
    plan <- Reduce(function(a, b) merge(a, b, by = facets, sort = FALSE), cells)
    if (!nrow(plan)) stop("No common reference cells. Supply an explicit reference_plan.", call. = FALSE)
    plan <- plan[do.call(order, c(lapply(plan, as.character), list(method = "radix"))), , drop = FALSE]
    rownames(plan) <- NULL
  }
  if (!is.data.frame(plan) || !nrow(plan) || anyDuplicated(names(plan)) ||
      !setequal(setdiff(names(plan), "Weight"), facets))
    stop("`reference_plan` needs ", paste(facets, collapse = ", "),
         " and optional Weight only.", call. = FALSE)
  out <- plan[facets]
  for (column in names(out)) {
    v <- out[[column]]
    if (!(is.character(v) || is.factor(v) || is.numeric(v)) || !is.null(dim(v)) || anyNA(v))
      stop("Invalid reference-plan IDs.", call. = FALSE)
    out[[column]] <- trimws(as.character(v))
    if (any(!nzchar(out[[column]])) ||
        any(vapply(designs, function(d) any(!out[[column]] %in% d[[column]]), logical(1))))
      stop("Reference levels must occur in every candidate design.", call. = FALSE)
  }
  if (anyDuplicated(out)) stop("Reference cells must be unique; use Weight instead.", call. = FALSE)
  w <- if (is.null(plan$Weight)) rep(1, nrow(out)) else plan$Weight
  if (!is.numeric(w) || !is.null(dim(w)) || any(!is.finite(w)) || any(w <= 0))
    stop("Reference weights must be finite and positive.", call. = FALSE)
  out$Weight <- (w / max(w)) / sum(w / max(w))
  out
}

# Truth uses generating parameters on their original scale, not fitted parameters
# or a candidate-specific zero-sum recentering.
true_fair_average <- function(theta, plan, severity, difficulty = NULL, steps, rating_min,
                              facet_effects = NULL, step_facet = NULL) {
  if (is.null(facet_effects)) {
    facet_effects <- list(Rater = severity)
    if (!is.null(difficulty)) facet_effects$Criterion <- difficulty
  } else if (is.null(facet_effects$Rater) && !is.null(severity)) {
    facet_effects <- c(list(Rater = severity), facet_effects)
  }
  plan_facets <- setdiff(names(plan), "Weight")
  if (is.null(step_facet)) {
    step_facet <- if ("Criterion" %in% plan_facets && all(plan$Criterion %in% names(steps))) {
      "Criterion"
    } else {
      NULL
    }
  }
  result <- numeric(length(theta))
  for (j in seq_len(nrow(plan))) {
    cell_shift <- sum(vapply(plan_facets, function(f) {
      eff <- facet_effects[[f]]
      if (is.null(eff)) 0 else unname(eff[as.character(plan[[f]][j])])
    }, numeric(1)))
    eta <- theta - cell_shift
    t <- if (!is.null(step_facet) && step_facet %in% names(plan)) {
      steps[[as.character(plan[[step_facet]][j])]]
    } else if (is.list(steps)) {
      steps[[1L]]
    } else {
      steps
    }
    logits <- outer(eta, 0:length(t)) -
      matrix(c(0, cumsum(t)), nrow = length(theta), ncol = length(t) + 1L, byrow = TRUE)
    if (any(!is.finite(logits))) stop("Nonfinite generating logits for the reference plan.", call. = FALSE)
    p <- exp(logits - apply(logits, 1L, max))
    result <- result + plan$Weight[j] * drop((p / rowSums(p)) %*% (rating_min + 0:length(t)))
  }
  result
}

fair_recovery <- function(estimate, truth, lower = NULL, upper = NULL) {
  ok <- is.finite(estimate)
  error <- estimate[ok] - truth[ok]
  full <- length(ok) > 0L && all(ok)
  out <- list(
    FairEvaluated = sum(ok),
    FairRMSE = if (full) sqrt(mean(error^2)) else NA_real_,
    FairBias = if (full) mean(error) else NA_real_,
    PartialFairRMSE = if (any(ok)) sqrt(mean(error^2)) else NA_real_,
    FairStatus = if (full) "all_scores" else if (any(ok)) "partial_scores" else "no_finite_scores"
  )
  if (!is.null(lower) && !is.null(upper)) {
    ci_ok <- ok & is.finite(lower) & is.finite(upper) & (upper >= lower)
    out$FairIntervalsEvaluated <- sum(ci_ok)
    out$FairIntervalsCovered <- sum(lower[ci_ok] <= truth[ci_ok] & truth[ci_ok] <= upper[ci_ok])
    out$FairCoverage <- if (any(ci_ok)) out$FairIntervalsCovered / out$FairIntervalsEvaluated else NA_real_
    out$FairMeanWidth <- if (any(ci_ok)) mean(upper[ci_ok] - lower[ci_ok]) else NA_real_
  }
  out
}

summarize_fair_simulation <- function(run) {
  out <- data.frame(
    FairReplicates = sum(is.finite(run$FairRMSE)),
    MeanFairRMSE = finite_mean(run$FairRMSE), FairMCSE = mcse(run$FairRMSE),
    MeanFairBias = finite_mean(run$FairBias),
    PartialFairReplicates = sum(is.finite(run$PartialFairRMSE)),
    MeanPartialFairRMSE = finite_mean(run$PartialFairRMSE),
    PartialFairMCSE = mcse(run$PartialFairRMSE),
    FairEvaluatedScores = sum(as.double(run$FairEvaluated)),
    FairEvaluationRate = if (any(run$PersonsPlanned > 0L)) sum(as.double(run$FairEvaluated)) / sum(as.double(run$PersonsPlanned)) else NA_real_,
    FairCompleteRate = sum(is.finite(run$FairRMSE)) / nrow(run)
  )
  if ("FairCoverage" %in% names(run)) {
    out$MeanFairCoverage <- finite_mean(run$FairCoverage)
    out$FairCoverageMCSE <- mcse(run$FairCoverage)
    out$MeanFairWidth <- finite_mean(run$FairMeanWidth)
  }
  out
}

fair_average_report <- function(object) {
  s <- object$summary
  if (is.null(object$settings$reference_plan) || !"MeanFairRMSE" %in% names(s))
    stop("Supply reference_plan when simulating to evaluate Fair Average.", call. = FALSE)
  r <- object$replicates
  do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
    rows <- r[r$Design == s$Design[i], , drop = FALSE]
    planned <- sum(as.double(rows$PersonsPlanned))
    provided <- covered <- width <- interval_reps <- NA_real_
    availability <- coverage <- overall <- c(NA_real_, NA_real_)
    if (all(c("FairIntervalsEvaluated", "FairCoverage") %in% names(rows))) {
      provided <- sum(as.double(rows$FairIntervalsEvaluated))
      interval_reps <- sum(rows$FairIntervalsEvaluated > 0L)
      finite_width <- rows$FairIntervalsEvaluated > 0 & is.finite(rows$FairMeanWidth)
      if (any(finite_width)) width <- stats::weighted.mean(rows$FairMeanWidth[finite_width],
                                                           rows$FairIntervalsEvaluated[finite_width])
      counts <- rows$FairIntervalsCovered
      if (is.null(counts)) counts <- ifelse(rows$FairIntervalsEvaluated == 0, 0,
                                            round(rows$FairIntervalsEvaluated * rows$FairCoverage))
      covered <- sum(as.double(counts))
      availability <- replication_ratio(rows$FairIntervalsEvaluated, rows$PersonsPlanned)
      coverage <- replication_ratio(counts, rows$FairIntervalsEvaluated)
      overall <- replication_ratio(counts, rows$PersonsPlanned)
    }
    data.frame(Design = s$Design[i], ReferenceCells = nrow(object$settings$reference_plan),
      PlannedReplicates = nrow(rows), AttemptedReplicates = sum(rows$Attempted %in% TRUE),
      ConvergedReplicates = sum(rows$Converged %in% TRUE), CompleteReplicates = s$FairReplicates[i],
      IntervalReplicates = interval_reps,
      PlannedScores = planned, AvailableScores = s$FairEvaluatedScores[i],
      MeanRMSE = s$MeanFairRMSE[i], RMSE_MCSE = s$FairMCSE[i], MeanBias = s$MeanFairBias[i],
      IntervalLevel = if (is.null(object$settings$interval_level)) NA_real_ else object$settings$interval_level,
      IntervalsProvided = provided,
      IntervalsCovered = covered, MeanIntervalWidth = width,
      IntervalAvailability = availability[1L], AvailabilityMCSE = availability[2L],
      ConditionalCoverage = coverage[1L], CoverageMCSE = coverage[2L],
      ProvidedAndCoveredRate = overall[1L], ProvidedAndCoveredMCSE = overall[2L])
  }))
}
