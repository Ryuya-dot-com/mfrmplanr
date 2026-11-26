validate_reference_plan <- function(plan, designs) {
  if (!is.data.frame(plan) || !nrow(plan) || anyDuplicated(names(plan)) ||
      !setequal(setdiff(names(plan), "Weight"), c("Rater", "Criterion")))
    stop("`reference_plan` needs Rater, Criterion and optional Weight only.", call. = FALSE)
  out <- plan[c("Rater", "Criterion")]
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
true_fair_average <- function(theta, plan, severity, difficulty, steps, rating_min) {
  result <- numeric(length(theta))
  for (j in seq_len(nrow(plan))) {
    eta <- theta - severity[plan$Rater[j]] - difficulty[plan$Criterion[j]]
    t <- steps[[plan$Criterion[j]]]
    logits <- outer(eta, 0:length(t)) -
      matrix(c(0, cumsum(t)), nrow = length(theta), ncol = length(t) + 1L, byrow = TRUE)
    if (any(!is.finite(logits))) stop("Nonfinite generating logits for the reference plan.", call. = FALSE)
    p <- exp(logits - apply(logits, 1L, max))
    result <- result + plan$Weight[j] * drop((p / rowSums(p)) %*% (rating_min + 0:length(t)))
  }
  result
}

fair_recovery <- function(estimate, truth) {
  ok <- is.finite(estimate)
  error <- estimate[ok] - truth[ok]
  full <- all(ok)
  list(FairEvaluated = sum(ok),
       FairRMSE = if (full) sqrt(mean(error^2)) else NA_real_,
       FairBias = if (full) mean(error) else NA_real_,
       PartialFairRMSE = if (any(ok)) sqrt(mean(error^2)) else NA_real_,
       FairStatus = if (full) "all_scores" else if (any(ok)) "partial_scores" else "no_finite_scores")
}

summarize_fair_simulation <- function(run) {
  data.frame(FairReplicates = sum(is.finite(run$FairRMSE)),
             MeanFairRMSE = finite_mean(run$FairRMSE), FairMCSE = mcse(run$FairRMSE),
             MeanFairBias = finite_mean(run$FairBias),
             PartialFairReplicates = sum(is.finite(run$PartialFairRMSE)),
             MeanPartialFairRMSE = finite_mean(run$PartialFairRMSE),
             PartialFairMCSE = mcse(run$PartialFairRMSE),
             FairEvaluatedScores = sum(as.double(run$FairEvaluated)),
             FairEvaluationRate = sum(as.double(run$FairEvaluated)) / sum(as.double(run$PersonsPlanned)),
             FairCompleteRate = sum(is.finite(run$FairRMSE)) / nrow(run))
}
