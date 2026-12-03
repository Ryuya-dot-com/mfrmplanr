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

summarize_rater_contrasts <- function(rows) {
  if (is.null(rows)) stop("No contrasts were requested for this simulation.", call. = FALSE)
  groups <- unique(rows[c("Design", "Contrast")])
  out <- lapply(seq_len(nrow(groups)), function(i) {
    r <- rows[rows$Design == groups$Design[i] & rows$Contrast == groups$Contrast[i], ]
    provided <- r$Provided
    covered <- provided & !is.na(r$Covered) & r$Covered
    data.frame(
      Design = groups$Design[i], Contrast = groups$Contrast[i], Level = r$Level[1L],
      Planned = nrow(r), Attempted = sum(r$Attempted),
      Converged = if ("Converged" %in% names(r)) sum(r$Converged, na.rm = TRUE) else NA_integer_,
      Estimated = if ("Estimate" %in% names(r)) sum(is.finite(r$Estimate)) else NA_integer_,
      Provided = sum(provided), Covered = sum(covered),
      ProvisionRate = mean(provided),
      ProvisionMCSE = sqrt(mean(provided) * (1 - mean(provided)) / nrow(r)),
      ConditionalCoverage = if (any(provided)) mean(r$Covered[provided]) else NA_real_,
      CoverageMCSE = if (any(provided)) sqrt(mean(r$Covered[provided]) * (1 - mean(r$Covered[provided])) / sum(provided)) else NA_real_,
      ProvidedAndCoveredRate = mean(covered),
      ProvidedAndCoveredMCSE = sqrt(mean(covered) * (1 - mean(covered)) / nrow(r)),
      Bias = finite_mean(r$Estimate-r$Truth), RMSE = sqrt(finite_mean((r$Estimate-r$Truth)^2)),
      MeanHalfWidth = finite_mean((r$Upper-r$Lower)/2),
      MeanWidth = finite_mean(r$Upper - r$Lower), WidthMCSE = mcse(r$Upper - r$Lower),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  if ("Facet" %in% names(rows)) out$Facet <- rows$Facet[match(out$Contrast, rows$Contrast)]
  out
}
