validate_rater_contrasts <- function(contrasts, designs, facet = "Rater") {
  if (is.null(contrasts)) return(NULL)
  if (!is.list(contrasts) || !length(contrasts) || is.null(names(contrasts)) ||
      anyNA(names(contrasts)) || any(!nzchar(trimws(names(contrasts)))) || anyDuplicated(names(contrasts)))
    stop("Supply a uniquely named nonempty list of ", facet, " contrasts.", call. = FALSE)
  for (c in contrasts) {
    if (!is.numeric(c) || !is.null(dim(c)) || !length(c) || any(!is.finite(c)) ||
        is.null(names(c)) || anyNA(names(c)) || anyDuplicated(names(c)) ||
        any(!nzchar(names(c))) || !any(c != 0) ||
        abs(sum(c / max(abs(c)))) > 1e-10 ||
        any(vapply(designs, function(d) any(!names(c) %in% d[[facet]]), logical(1))))
      stop("Each facet contrast needs finite named weights summing to zero and levels present in every design.", call. = FALSE)
  }
  contrasts
}

rater_contrast_interval <- function(coefficients, covariance, weights, truth, level,
                                    anchored_ids = character()) {
  ids <- names(weights)[weights != 0]
  w <- weights[ids]
  out <- list(Estimate = NA_real_, SE = NA_real_, Lower = NA_real_, Upper = NA_real_,
              Covered = NA, Provided = FALSE, Status = "covariance_unavailable", Reason = "")
  if (all(ids %in% names(coefficients)) && all(is.finite(coefficients[ids])))
    out$Estimate <- sum(w * coefficients[ids])
  if (!is.matrix(covariance)) return(out)

  free_ids <- setdiff(ids, anchored_ids)
  if (!length(free_ids)) {
    out$Status <- "invalid_contrast_variance_or_estimate"
    return(out)
  }
  if (!all(free_ids %in% rownames(covariance)) || !all(free_ids %in% colnames(covariance))) {
    return(out)
  }
  v_free <- covariance[free_ids, free_ids, drop = FALSE]
  if (any(!is.finite(v_free)) || !isTRUE(all.equal(v_free, t(v_free), tolerance = 1e-10))) {
    return(out)
  }
  w_free <- w[free_ids]
  variance <- as.numeric(crossprod(w_free, v_free %*% w_free))
  if (!is.finite(variance) || variance <= 0 || !is.finite(out$Estimate)) {
    out$Status <- "invalid_contrast_variance_or_estimate"
    return(out)
  }
  out$SE <- sqrt(variance)
  margin <- stats::qnorm((1 + level) / 2) * out$SE
  bounds <- out$Estimate + c(-margin, margin)
  if (any(!is.finite(bounds))) return(out)
  out$Lower <- bounds[1L]; out$Upper <- bounds[2L]
  out$Covered <- out$Lower <= truth && truth <= out$Upper
  out$Provided <- TRUE; out$Status <- "provided"
  out
}

evaluate_jml_contrasts <- function(fit, contrasts, rows, observed, evaluate) {
  for (facet in unique(rows$Facet)) {
    idx <- which(rows$Facet == facet)
    weights <- lapply(contrasts[rows$Contrast[idx]], function(w) w[w != 0])
    present <- vapply(weights, function(w) all(names(w) %in% observed[[facet]]), logical(1))
    rows$Status[idx[!present]] <- "unobserved_contrast_level"
    rows$Reason[idx[!present]] <- "A nonzero-weight level has no observed ratings."
    idx <- idx[present]
    if (!length(idx)) next
    report <- tryCatch(evaluate(fit, weights[present], facet = facet, level = rows$Level[1L])$estimates,
                       error = identity)
    if (inherits(report, "error")) {
      rows$Status[idx] <- "contrast_error"
      rows$Reason[idx] <- conditionMessage(report)
      next
    }
    report <- report[match(rows$Contrast[idx], report$Contrast), , drop = FALSE]
    fields <- c("Status", "Estimate", "SE", "Lower", "Upper", "SharedPersons", "JMLInformativeSharedPersons")
    rows[idx, fields] <- report[fields]
    provided <- report$Status == "provided"
    invalid <- provided & !(is.finite(report$Lower) & is.finite(report$Upper))
    rows$Status[idx[invalid]] <- "nonfinite_interval"
    rows[idx[invalid], c("Lower", "Upper")] <- NA_real_
    rows$Provided[idx] <- provided & !invalid
    rows$Reason[idx] <- ifelse(rows$Provided[idx], "", rows$Status[idx])
    ok <- idx[rows$Provided[idx]]
    rows$Covered[ok] <- rows$Lower[ok] <= rows$Truth[ok] & rows$Truth[ok] <= rows$Upper[ok]
  }
  rows
}

contrast_rows_with_basis <- function(object) {
  rows <- object$contrast_intervals
  if (is.null(rows) || !is.null(rows$IntervalBasis)) return(rows)
  method <- object$conditions$Method[match(rows$Design, object$conditions$Design)]
  rows$IntervalBasis <- "unrecorded"
  if (length(method)) {
    rows$IntervalBasis[which(!is.na(method) & method != "JML")] <- "model_covariance"
    basis <- if (identical(object$specification$evaluation$jml_contrast_gate,
                          "target_specific_JML_and_full_step_support")) "target_specific_JML" else
      "legacy_JML_covariance_only"
    rows$IntervalBasis[which(method == "JML")] <- basis
  }
  rows
}

contrast_shared_persons <- function(obs_df, facet, weights) {
  pos <- names(weights)[weights > 0]
  neg <- names(weights)[weights < 0]
  if (!length(pos) || !length(neg) || !facet %in% names(obs_df)) return(NA_integer_)
  p_pos <- unique(obs_df$Person[obs_df[[facet]] %in% pos])
  p_neg <- unique(obs_df$Person[obs_df[[facet]] %in% neg])
  as.integer(length(intersect(p_pos, p_neg)))
}

check_cml_contrast_bridge <- function(obs_df, scores_vec, weights, rating_min, rating_max,
                                      anchored_ids = character(), precomputed = NULL) {
  ids <- names(weights)[weights != 0]
  if (!is.null(precomputed)) {
    obs_raters <- precomputed$obs_raters
    nr <- precomputed$nr
    by_p <- precomputed$by_p
    r_int <- precomputed$r_int
  } else {
    obs_raters <- unique(obs_df$Rater)
    if (!length(ids) || !all(ids %in% obs_raters)) return(FALSE)
    nr <- length(obs_raters)
    r_int <- match(obs_df$Rater, obs_raters)
    by_p <- split(seq_len(nrow(obs_df)), obs_df$Person)
  }
  if (!length(ids) || !all(ids %in% obs_raters)) return(FALSE)
  reach <- diag(TRUE, nr)
  anc <- intersect(anchored_ids, obs_raters)
  if (length(anc) >= 2L) {
    anc_idx <- match(anc, obs_raters)
    reach[anc_idx, anc_idx] <- TRUE
  }
  is_gt <- scores_vec > rating_min
  is_lt <- scores_vec < rating_max
  for (rows in by_p) {
    if (length(rows) < 2L) next
    gt <- unique(r_int[rows[is_gt[rows]]])
    if (!length(gt)) next
    lt <- unique(r_int[rows[is_lt[rows]]])
    if (length(lt)) reach[gt, lt] <- TRUE
  }
  for (k in seq_len(nr)) {
    if (!any(reach[, k])) next
    reach <- reach | outer(reach[, k], reach[k, ], `&`)
  }
  mutual <- reach & t(reach)
  visited <- rep(FALSE, nr)
  for (u in seq_len(nr)) {
    if (visited[u]) next
    comp_idx <- which(mutual[u, ])
    visited[comp_idx] <- TRUE
    comp_raters <- obs_raters[comp_idx]
    if (any(comp_raters %in% anc)) next
    w_comp <- sum(weights[intersect(names(weights), comp_raters)])
    if (abs(w_comp) > 1e-10) return(FALSE)
  }
  TRUE
}

summarize_rater_contrasts <- function(rows, tolerance = NULL) {
  if (is.null(rows)) stop("No contrasts were requested for this simulation.", call. = FALSE)
  if (!is.null(tolerance) && (!is.numeric(tolerance) || length(tolerance) != 1L ||
      !is.finite(tolerance) || tolerance < 0)) {
    stop("`tolerance` must be NULL or a finite nonnegative scalar.", call. = FALSE)
  }
  groups <- unique(rows[c("Design", "Contrast")])
  out <- lapply(seq_len(nrow(groups)), function(i) {
    r <- rows[rows$Design == groups$Design[i] & rows$Contrast == groups$Contrast[i], ]
    provided <- r$Provided
    covered <- provided & r$Covered
    p <- r[provided, , drop = FALSE]
    endpoints_known <- all(c("Truth", "Lower", "Upper") %in% names(p)) &&
      all(is.finite(p$Truth) & is.finite(p$Lower) & is.finite(p$Upper)) && !anyNA(p$Covered)
    above <- below <- if (nrow(p)) NA_integer_ else 0L
    if (endpoints_known) {
      above <- sum(p$Lower > p$Truth)
      below <- sum(p$Upper < p$Truth)
    }
    paired <- is.finite(p$Estimate) & is.finite(p$Truth) & is.finite(p$SE) & p$SE >= 0
    errors <- (p$Estimate - p$Truth)[paired]
    error_sd <- stats::sd(errors)
    rms_se <- sqrt(finite_mean(p$SE[paired]^2))
    base <- data.frame(
      Design = groups$Design[i], Contrast = groups$Contrast[i], Level = r$Level[1L],
      Planned = nrow(r), Attempted = sum(r$Attempted),
      Converged = if ("Converged" %in% names(r)) sum(r$Converged, na.rm = TRUE) else NA_integer_,
      Estimated = if ("Estimate" %in% names(r)) sum(is.finite(r$Estimate)) else NA_integer_,
      IntervalBasis = if (is.null(r$IntervalBasis)) "unrecorded" else r$IntervalBasis[1L],
      JMLVerifiedProvided = if (identical(r$IntervalBasis[1L], "target_specific_JML")) sum(provided) else NA_integer_,
      Unidentified = sum(r$Status == "unidentified_contrast", na.rm = TRUE),
      NoFiniteMLE = sum(r$Status == "no_finite_contrast_mle", na.rm = TRUE),
      Provided = sum(provided), Covered = sum(covered),
      ProvisionRate = mean(provided),
      ProvisionMCSE = sqrt(mean(provided) * (1 - mean(provided)) / nrow(r)),
      ConditionalCoverage = if (any(provided)) mean(r$Covered[provided]) else NA_real_,
      CoverageMCSE = if (any(provided)) sqrt(mean(r$Covered[provided]) * (1 - mean(r$Covered[provided])) / sum(provided)) else NA_real_,
      ProvidedAndCoveredRate = mean(covered),
      ProvidedAndCoveredMCSE = sqrt(mean(covered) * (1 - mean(covered)) / nrow(r)),
      Bias = finite_mean(r$Estimate - r$Truth), RMSE = sqrt(finite_mean((r$Estimate - r$Truth)^2)),
      MeanHalfWidth = finite_mean((r$Upper - r$Lower) / 2),
      MeanWidth = finite_mean(r$Upper - r$Lower), WidthMCSE = mcse(r$Upper - r$Lower),
      stringsAsFactors = FALSE
    )
    base$AboveTruth <- above
    base$BelowTruth <- below
    base$DiagnosticReplicates <- length(errors)
    base$DiagnosticBias <- finite_mean(errors)
    base$ErrorSD <- error_sd
    base$RMSSE <- rms_se
    base$SEToErrorSD <- if (is.finite(error_sd) && error_sd > 0) rms_se / error_sd else NA_real_
    if (is.null(tolerance)) return(base)
    sig_pos <- provided & is.finite(r$Lower) & r$Lower > tolerance
    sig_neg <- provided & is.finite(r$Upper) & r$Upper < -tolerance
    equiv <- provided & is.finite(r$Lower) & is.finite(r$Upper) &
      r$Lower >= -tolerance & r$Upper <= tolerance
    hold <- !(sig_pos | sig_neg | equiv)
    tr <- if ("Truth" %in% names(r)) r$Truth else rep(NA_real_, nrow(r))
    type_s <- (is.finite(tr) & tr > 0 & sig_neg) | (is.finite(tr) & tr < 0 & sig_pos)
    sh_vec <- if ("SharedPersons" %in% names(r)) r$SharedPersons[is.finite(r$SharedPersons)] else integer()
    sh_med <- if (length(sh_vec)) stats::median(sh_vec) else NA_real_
    med_se <- if ("SE" %in% names(r) && any(provided & is.finite(r$SE))) stats::median(r$SE[provided & is.finite(r$SE)]) else NA_real_
    c_val <- if (is.finite(med_se) && is.finite(sh_med) && sh_med > 0) med_se * sqrt(sh_med) else NA_real_
    cbind(
      base,
      data.frame(
        Tolerance = tolerance,
        SharedPersons = sh_med,
        MedianSE = med_se,
        PlanningConstantC = c_val,
        SignalPositive = sum(sig_pos),
        SignalNegative = sum(sig_neg),
        Equivalent = sum(equiv),
        Hold = sum(hold),
        TypeSError = sum(type_s),
        PositiveRate = mean(sig_pos),
        NegativeRate = mean(sig_neg),
        EquivalenceRate = mean(equiv),
        HoldRate = mean(hold),
        TypeSRate = mean(type_s),
        stringsAsFactors = FALSE
      )
    )
  })
  out <- do.call(rbind, out)
  if ("Facet" %in% names(rows)) out$Facet <- rows$Facet[match(out$Contrast, rows$Contrast)]
  out
}
