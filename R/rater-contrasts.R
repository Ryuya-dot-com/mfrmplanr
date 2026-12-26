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

evaluate_model_contrasts <- function(fit, contrasts, rows, observed) {
  for (facet in unique(rows$Facet)) {
    idx <- which(rows$Facet == facet)
    weights <- lapply(contrasts[rows$Contrast[idx]], function(w) w[w != 0])
    present <- vapply(weights, function(w) all(names(w) %in% observed[[facet]]), logical(1))
    rows$Status[idx[!present]] <- "unobserved_contrast_level"
    rows$Reason[idx[!present]] <- "A nonzero-weight level has no observed ratings."
    idx <- idx[present]
    if (!length(idx)) next
    report <- tryCatch(mfrm_contrasts(fit, weights[present], facet = facet, level = rows$Level[1L])$estimates,
                       error = identity)
    if (inherits(report, "error")) {
      rows$Status[idx] <- "contrast_error"
      rows$Reason[idx] <- conditionMessage(report)
      next
    }
    report <- report[match(rows$Contrast[idx], report$Contrast), , drop = FALSE]
    fields <- c("Status", "Estimate", "SE", "Lower", "Upper", "SharedPersons",
                "JMLInformativeSharedPersons", "WithinPersonSupport", "ComparedPersons", "LinkBasis")
    fields <- intersect(fields, names(report))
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
    if (abs(w_comp) / max(abs(weights)) > 1e-10) return(FALSE)
  }
  TRUE
}

contrast_tolerance_limits <- function(tolerance) {
  if (!is.numeric(tolerance) || !is.null(dim(tolerance)) || !length(tolerance) %in% 1:2 ||
      any(!is.finite(tolerance)))
    stop("Supply a finite tolerance or a pair of tolerance limits.", call. = FALSE)
  limits <- if (length(tolerance) == 1L) c(-tolerance, tolerance) else tolerance
  if (limits[1L] > 0 || limits[2L] < 0)
    stop("The lower tolerance limit must be <= 0 and the upper limit >= 0.", call. = FALSE)
  unname(limits)
}

provided_contrast_intervals <- function(rows) {
  ok <- rows$Provided %in% TRUE
  if (!is.null(rows$Status)) ok <- ok & rows$Status %in% "provided"
  # Older saved objects may only record provision and coverage counts.
  if (!all(c("Lower", "Upper") %in% names(rows))) return(ok)
  ok & is.finite(rows$Lower) & is.finite(rows$Upper) & rows$Lower <= rows$Upper
}

planning_interval_decisions <- function(rows, limits) {
  if (!all(c("Lower", "Upper") %in% names(rows))) return(rep("hold", nrow(rows)))
  # Saved simulations can also be summarized without the optional fitting package.
  ok <- rows$Provided
  zone <- rep("hold", nrow(rows))
  zone[ok & rows$Lower >= limits[1L] & rows$Upper <= limits[2L]] <- "equivalent"
  zone[ok & rows$Lower > limits[2L]] <- "above_tolerance"
  zone[ok & rows$Upper < limits[1L]] <- "below_tolerance"
  zone
}

summarize_rater_contrasts <- function(rows, tolerance = NULL) {
  if (is.null(rows)) stop("No contrasts were requested for this simulation.", call. = FALSE)
  rows$Provided <- provided_contrast_intervals(rows)
  if (!is.null(tolerance)) {
    limits <- contrast_tolerance_limits(tolerance)
    rows$DecisionZone <- planning_interval_decisions(rows, limits)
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
      PopulationLinked = sum(grepl("population_assumption_linked", r$Status)),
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
      MeanHalfWidth = finite_mean((p$Upper - p$Lower) / 2),
      MeanWidth = finite_mean(p$Upper - p$Lower), WidthMCSE = mcse(p$Upper - p$Lower),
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
    sig_pos <- r$DecisionZone == "above_tolerance"
    sig_neg <- r$DecisionZone == "below_tolerance"
    equiv <- r$DecisionZone == "equivalent"
    hold <- r$DecisionZone == "hold"
    tr <- if ("Truth" %in% names(r)) r$Truth else rep(NA_real_, nrow(r))
    type_s <- (is.finite(tr) & tr > 0 & sig_neg) | (is.finite(tr) & tr < 0 & sig_pos)
    sh_vec <- if ("SharedPersons" %in% names(r)) r$SharedPersons[is.finite(r$SharedPersons)] else integer()
    sh_med <- if (length(sh_vec)) stats::median(sh_vec) else NA_real_
    med_se <- if ("SE" %in% names(r) && any(provided & is.finite(r$SE))) stats::median(r$SE[provided & is.finite(r$SE)]) else NA_real_
    c_val <- if (is.finite(med_se) && is.finite(sh_med) && sh_med > 0) med_se * sqrt(sh_med) else NA_real_
    cbind(
      base,
      data.frame(
        Tolerance = if (limits[1L] == -limits[2L]) limits[2L] else NA_real_,
        ToleranceLower = limits[1L], ToleranceUpper = limits[2L],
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

# Use the actual simulated calibration. The planning and deletion intervals
# must share their baseline before a change in decision can be counted.
contrast_deletions <- function(fit, ctx, baseline) {
  keep <- provided_contrast_intervals(baseline)
  rows <- baseline[keep, , drop = FALSE]
  evaluate <- getExportedValue("mfrmr", "mfrm_contrasts")
  fast_rbind_dfs(lapply(unique(rows$Facet), function(facet) {
    selected <- rows[rows$Facet == facet, , drop = FALSE]
    weights <- lapply(ctx$contrasts[selected$Contrast], function(w) w[w != 0])
    checks <- evaluate(fit, weights, facet = facet, level = ctx$interval_level,
                       leave_one_out = ctx$leave_one_out)
    d <- checks$influence
    if (!nrow(d)) return(NULL)
    idx <- match(d$Contrast, selected$Contrast)
    same <- is.finite(d$BaselineEstimate) & is.finite(d$BaselineSE) &
      abs(d$BaselineEstimate - selected$Estimate[idx]) <= 1e-7 &
      abs(d$BaselineSE - selected$SE[idx]) <= 1e-7
    d$Comparable[!same] <- FALSE
    d$Status[!same] <- "incompatible_baseline"
    if (!(ctx$audit_contrasts && length(ctx$person_anchors) && ctx$rating_max - ctx$rating_min == 1L)) {
      missing <- d$Comparable & d$MissingStepCategories > 0L
      d$Status[missing] <- "missing_step_categories"
      d$Comparable[missing] <- FALSE
    }
    if (ctx$method_i == "CML" && facet == "Rater") {
      obs <- fit$encoding$retained_data
      for (i in which(d$Comparable)) {
        left <- obs[as.character(obs$Person) != d$OmittedPerson[i], , drop = FALSE]
        if (!check_cml_contrast_bridge(left, left$Score, weights[[d$Contrast[i]]],
                                       ctx$rating_min, ctx$rating_max, names(ctx$rater_anchors))) {
          d$Comparable[i] <- FALSE
          d$Status[i] <- "one_sided_bridge_separation"
        }
      }
    }
    data.frame(Design = selected$Design[idx], Replicate = selected$Replicate[idx],
               d[c("Facet","Contrast","OmittedPerson","RemovedRows","Estimate","SE","Lower","Upper",
                   "Change","Status","Comparable","MissingStepCategories","SharedPersons","LinkBasis","LostDirectOverlap","Detail")])
  }))
}

summarize_contrast_deletions <- function(object, tolerance = NULL, by_replicate = FALSE) {
  if (is.null(object$settings$leave_one_out))
    stop("Request leave_one_out when simulating rating designs.", call. = FALSE)
  if (!is.logical(by_replicate) || length(by_replicate) != 1L || is.na(by_replicate))
    stop("by_replicate must be TRUE or FALSE.", call. = FALSE)
  r <- object$contrast_intervals
  r$Provided <- provided_contrast_intervals(r)
  d <- object$influence
  r$Omissions <- r$Comparable <- integer(nrow(r))
  r$MaxAbsChange <- NA_real_
  r$LostDirectOverlap <- FALSE
  if (!is.null(tolerance)) {
    limits <- contrast_tolerance_limits(tolerance)
    r$Decision <- planning_interval_decisions(r, limits)
    r$AnyChanged <- NA
  }
  if (NROW(d)) {
    # Match whole identifiers, including designs and labels containing spaces.
    keys <- c("Design","Replicate","Contrast")
    both <- rbind(r[keys], d[keys])
    id <- do.call(paste, lapply(both, function(v) match(v, unique(v))))
    idx <- match(id[-seq_len(nrow(r))], id[seq_len(nrow(r))])
    if (anyNA(idx)) stop("Deletion rows have no matching baseline.", call. = FALSE)
    if (!is.null(tolerance)) {
      d$Provided <- d$Comparable
      changed <- planning_interval_decisions(d, limits) != r$Decision[idx]
    }
    for (part in split(seq_len(nrow(d)), idx)) {
      i <- idx[part[1L]]
      ok <- part[d$Comparable[part]]
      r$Omissions[i] <- length(part)
      r$LostDirectOverlap[i] <- any(d$LostDirectOverlap[part], na.rm=TRUE)
      r$Comparable[i] <- length(ok)
      if (!length(ok)) next
      r$MaxAbsChange[i] <- max(abs(d$Change[ok]))
      if (!is.null(tolerance) && (any(changed[ok]) || length(ok) == length(part)))
        r$AnyChanged[i] <- any(changed[ok])
    }
  }
  r$Complete <- r$Omissions > 0 & r$Omissions == r$Comparable
  if (by_replicate) return(r)
  fast_rbind_dfs(lapply(simulation_groups(r,c("Design","Contrast")), function(ix) {
    a <- r[ix, , drop = FALSE]
    out <- data.frame(Design=a$Design[1], Contrast=a$Contrast[1], Facet=a$Facet[1],
                      Planned=nrow(a), BaselineProvided=sum(a$Provided),
                      NoUnits=sum(a$Provided & a$Omissions==0L),
                      Omissions=sum(a$Omissions), Comparable=sum(a$Comparable),
                      AnyUnavailable=sum(a$Omissions > a$Comparable), Complete=sum(a$Complete),
                      LostDirectOverlap=sum(a$LostDirectOverlap),
                      MeanMaxAbsChange=finite_mean(a$MaxAbsChange[a$Complete]))
    if (!is.null(tolerance)) {
      out$ToleranceLower <- limits[1L]
      out$ToleranceUpper <- limits[2L]
      out$AnyChanged <- sum(a$AnyChanged, na.rm=TRUE)
      out$Stable <- sum(!a$AnyChanged, na.rm=TRUE)
      out$Unresolved <- sum(is.na(a$AnyChanged))
      out$StableHold <- sum(!a$AnyChanged & a$Decision == "hold", na.rm=TRUE)
      out$StableConclusive <- out$Stable - out$StableHold
      out$StableRate <- out$Stable / out$Planned
      out$StableConclusiveRate <- out$StableConclusive / out$Planned
      out$AnyChangedRate <- out$AnyChanged / out$Planned
    }
    out
  }))
}
