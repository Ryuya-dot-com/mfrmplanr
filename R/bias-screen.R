validate_bias_target <- function(target, design) {
  id <- function(x) is.character(x) && is.null(dim(x)) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (!is.list(target) || length(target) != 3L ||
      !setequal(names(target), c("rater", "criterion", "shift")) ||
      !id(target$rater) || !id(target$criterion) ||
      !is.numeric(target$shift) || !is.null(dim(target$shift)) || length(target$shift) != 1L ||
      !is.finite(target$shift) || target$shift == 0)
    stop("bias_target needs one rater ID, one criterion ID and a nonzero finite severity shift in logits.", call. = FALSE)
  if (!"Criterion" %in% names(design) || !any(design$Rater == target$rater & design$Criterion == target$criterion))
    stop("The selected Rater x Criterion cell must be scheduled in at least one candidate.", call. = FALSE)
}

screen_bias_cells <- function(fit, missing_steps, family, target, target_row = NULL) {
  out <- list(status = "complete", min_p = NA_real_, min_holm = NA_real_,
              target_p = NA_real_, target_holm = NA_real_)
  if (inherits(fit, "error")) {
    out$status <- conditionMessage(fit)
  } else if (!is.null(fit$error) && nzchar(fit$error)) {
    out$status <- "fit_error"
  } else if (!isTRUE(fit$readiness$ready)) {
    out$status <- "inference_not_ready"
  } else if (missing_steps > 0L) {
    out$status <- "missing_step_categories"
  } else if (length(unique(family$Rater)) < 2L || length(unique(family$Criterion)) < 2L) {
    out$status <- "no_interaction_comparison"
  } else {
    tab <- fit$local_bias
    if (!is.data.frame(tab) || !nrow(tab)) {
      out$status <- "incomplete_test_family"
      return(out)
    }
    levels <- fit$encoding$facet_levels
    r_idx <- match(family$Rater, levels$Rater)
    c_idx <- match(family$Criterion, levels$Criterion)
    if (anyNA(r_idx) || anyNA(c_idx)) {
      out$status <- "incomplete_test_family"
      return(out)
    }
    p_mat <- matrix(NA_real_, nrow = length(levels$Rater), ncol = length(levels$Criterion))
    p_mat[cbind(tab$LevelA_Index, tab$LevelB_Index)] <- tab$pValue
    p_vals <- p_mat[cbind(r_idx, c_idx)]
    if (length(p_vals) != nrow(family) || any(!is.finite(p_vals))) {
      out$status <- "incomplete_test_family"
      return(out)
    }
    holm <- stats::p.adjust(p_vals, "holm")
    i <- if (!is.null(target_row)) target_row else
      which(family$Rater == target$rater & family$Criterion == target$criterion)
    out$min_p <- min(p_vals)
    out$min_holm <- min(holm)
    if (length(i)) {
      out$target_p <- p_vals[i]
      out$target_holm <- holm[i]
    } else out$status <- "target_not_scheduled"
  }
  out
}

summarize_bias_screen <- function(object, adjustment = c("holm", "none")) {
  adjustment <- match.arg(adjustment)
  r <- object$bias_screen
  target <- object$settings$bias_target
  if (is.null(r) || is.null(target)) stop("Supply bias_target when simulating.", call. = FALSE)
  event <- function(p) {
    available <- sum(is.finite(p))
    flags <- sum(p < .05, na.rm = TRUE)
    ci <- if (available) stats::binom.test(flags, available)$conf.int else c(NA_real_, NA_real_)
    c(available, flags, if (available) flags / available else NA_real_, unname(ci), flags / length(p))
  }
  do.call(rbind, lapply(split(r, factor(r$Design, levels = unique(r$Design))), function(d) {
    power <- event(if (adjustment == "holm") d$TargetHolm else d$TargetP)
    fwer <- event(if (adjustment == "holm") d$NullMinHolm else d$NullMinP)
    data.frame(Design = d$Design[1L], Rater = target$rater, Criterion = target$criterion,
      Shift = target$shift, Adjustment = adjustment, Alpha = .05,
      FamilyCells = d$FamilyCells[1L], TargetRatings = d$TargetRatings[1L],
      TargetPersons = d$TargetPersons[1L], PlannedReplicates = nrow(d),
      TargetEvaluable = power[1L], TargetDetections = power[2L], DetectionRate = power[3L],
      DetectionLower = power[4L], DetectionUpper = power[5L], DetectedPerPlanned = power[6L],
      NullEvaluable = fwer[1L], NullFalseFlags = fwer[2L], FamilywiseError = fwer[3L],
      FamilywiseLower = fwer[4L], FamilywiseUpper = fwer[5L], FalseFlagPerPlanned = fwer[6L])
  }))
}
