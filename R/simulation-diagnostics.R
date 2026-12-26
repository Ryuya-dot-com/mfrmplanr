# Preserve planned levels, including unavailable diagnostics; never retain the fit.
simulation_diagnostics <- function(fit, design, name, replicate, status, residual_pca = "none", pca_plan = list()) {
  facets <- names(design)
  measures <- do.call(rbind, lapply(facets, function(f) data.frame(
    Facet = f, Level = sort(unique(as.character(design[[f]])), method = "radix"),
    stringsAsFactors = FALSE)))
  for (n in c("Estimate", "ModelSE", "RealSE", "ObsCount", "ObsAvg", "ExpAvg", "FairM", "FairZ", "Infit", "Outfit", "InfitZSTD", "OutfitZSTD",
              "PostInfit", "PostOutfit", "PostInfitZSTD", "PostOutfitZSTD"))
    measures[[n]] <- NA_real_
  reliability <- data.frame(
    Facet = facets,
    PlannedLevels = vapply(facets, function(f) length(unique(design[[f]])), integer(1)),
    ReportedN = NA_integer_, ModelValidLevels = 0L, RealValidLevels = 0L,
    ReliabilityBasis = NA_character_, stringsAsFactors = FALSE
  )
  for (n in c("ModelReliability", "RealReliability", "ModelSeparation", "RealSeparation", "Strata"))
    reliability[[n]] <- NA_real_
  measures$Status <- reliability$Status <- status
  ready <- NA; reason <- ""
  diagnostic <- NULL
  pca_error <- NULL
  if (!is.null(fit) && inherits(fit, "mfrm_testlet")) {
    ready <- isTRUE(fit$readiness$ready)
    if (!ready) reason <- paste(fit$readiness$reason_codes, collapse = " | ")
    for (f in facets) {
      ix <- which(measures$Facet == f)
      k <- match(f, reliability$Facet)
      if (f == "Person") {
        m <- match(measures$Level[ix], as.character(fit$person$Person))
        measures$Estimate[ix] <- fit$person$Estimate[m]
        measures$ModelSE[ix] <- fit$person$SD[m]
        measures$ObsCount[ix] <- fit$person$ObsCount[m]
        if ("FairM" %in% names(fit$person)) measures$FairM[ix] <- fit$person$FairM[m]
        measures$Status[ix] <- ifelse(is.na(m), "level_unavailable", "computed")
        rel_p <- fit$eap_reliability
        reliability$ReportedN[k] <- nrow(fit$person)
        reliability$ModelValidLevels[k] <- sum(is.finite(fit$person$Estimate) & is.finite(fit$person$SD) & fit$person$SD > 0)
        reliability$ReliabilityBasis[k] <- "testlet_eap"
        reliability$ModelReliability[k] <- rel_p
        reliability$ModelSeparation[k] <- if (is.finite(rel_p) && rel_p > 0 && rel_p < 1) sqrt(rel_p / (1 - rel_p)) else NA_real_
        reliability$Status[k] <- "computed"
      } else {
        sub_f <- fit$facets[fit$facets$Facet == f, , drop = FALSE]
        m <- match(measures$Level[ix], as.character(sub_f$Level))
        measures$Estimate[ix] <- sub_f$Estimate[m]
        measures$ModelSE[ix] <- sub_f$ModelSE[m]
        measures$ObsCount[ix] <- sub_f$ObsCount[m]
        measures$Status[ix] <- ifelse(is.na(m), "level_unavailable", "computed")
        ok_f <- is.finite(sub_f$Estimate) & is.finite(sub_f$ModelSE) & sub_f$ModelSE > 0
        reliability$ReportedN[k] <- nrow(sub_f)
        reliability$ModelValidLevels[k] <- sum(ok_f)
        reliability$ReliabilityBasis[k] <- "testlet_model"
        if (sum(ok_f) >= 2L) {
          vf <- stats::var(sub_f$Estimate[ok_f])
          mse <- mean(sub_f$ModelSE[ok_f]^2)
          rf <- if (vf > mse && vf > 0) (vf - mse) / vf else 0
          reliability$ModelReliability[k] <- rf
          reliability$ModelSeparation[k] <- if (rf > 0 && rf < 1) sqrt(rf / (1 - rf)) else 0
        }
        reliability$Status[k] <- if (nrow(sub_f)) "computed" else "facet_unavailable"
      }
    }
  } else if (!is.null(fit)) {
    diagnostic <- tryCatch(mfrmr::diagnose_mfrm(fit, fit_method = "plugin", residual_pca = residual_pca), error = identity)
    if (length(pca_plan) && inherits(diagnostic, "error")) {
      pca_error <- conditionMessage(diagnostic)
      diagnostic <- tryCatch(mfrmr::diagnose_mfrm(fit, fit_method = "plugin"), error = identity)
    }
    if (inherits(diagnostic, "error")) {
      measures$Status <- reliability$Status <- "diagnostic_error"
      reason <- conditionMessage(diagnostic)
    } else {
      ready <- isTRUE(diagnostic$readiness$ready)
      if (!ready) reason <- paste(diagnostic$readiness$reason_codes, collapse = " | ")
      source_measures <- diagnostic$measures
      # Accept both engine naming conventions for the mean squares.
      for (metric in c("Infit", "Outfit", "PostInfit", "PostOutfit")) {
        explicit <- paste0(metric, "MnSq")
        if (explicit %in% names(source_measures)) source_measures[[metric]] <- source_measures[[explicit]]
      }
      for (f in facets) {
        ix <- which(measures$Facet == f)
        source <- source_measures[source_measures$Facet == f, ]
        matched <- match(measures$Level[ix], as.character(source$Level))
        columns <- intersect(names(source), names(measures))
        columns <- setdiff(columns, c("Facet", "Level", "Status"))
        measures[ix, columns] <- source[matched, columns, drop = FALSE]
        if (!"FairZ" %in% names(source)) {
          raw <- if (f == "Person") fit$person else fit$facets[fit$facets$Facet == f, , drop = FALSE]
          ids <- if (f == "Person") raw$Person else raw$Level
          if ("FairZ" %in% names(raw)) measures$FairZ[ix] <- raw$FairZ[match(measures$Level[ix], ids)]
        }
        measures$Status[ix] <- ifelse(is.na(matched), "level_unavailable", "computed")
        k <- match(f, reliability$Facet)
        r <- diagnostic$reliability[diagnostic$reliability$Facet == f, ]
        if (nrow(r) == 1L) {
          columns <- intersect(names(r), names(reliability))
          columns <- setdiff(columns, c("Facet", "Status"))
          reliability[k, columns] <- r[, columns, drop = FALSE]
          reliability$ReportedN[k] <- r$N
          for (kind in c("Model", "Real")) {
            reliability[k, paste0(kind, "ValidLevels")] <-
              sum(is.finite(source$Estimate) & is.finite(source[[paste0(kind, "SE")]]) &
                    source[[paste0(kind, "SE")]] > 0)
          }
          reliability$Status[k] <- "computed"
        } else {
          reliability$Status[k] <- "facet_unavailable"
        }
      }
    }
  }
  stamp <- function(x) {
    x$Design <- name; x$Replicate <- replicate; x$InferenceReady <- ready
    x$FitStatus <- status; x$DiagnosticReason <- reason; x
  }
  out <- list(measures = stamp(measures), reliability = stamp(reliability))
  if (length(pca_plan)) {
    rows <- lapply(seq_along(pca_plan), function(i) {
      facet <- names(pca_plan)[i]
      pc <- if (nzchar(facet)) diagnostic$residual_pca_by_facet[[facet]] else diagnostic$residual_pca_overall
      computed <- !is.null(pc$pca) && is.null(pc$error)
      levels <- if (computed) rownames(pc$pca$loadings) else colnames(pc$residual_matrix)
      row <- data.frame(Scope = if (nzchar(facet)) "facet" else "overall", Facet = facet,
        PlannedLevels = length(pca_plan[[i]]), Computed = computed,
        FullPanel = computed && length(levels) == length(pca_plan[[i]]) && setequal(levels, pca_plan[[i]]),
        FirstEigenvalue = if (computed) pc$pca$values[1L] else NA_real_,
        PCAReason = if (!is.null(pca_error)) pca_error else if (!is.null(pc$error)) pc$error else
          if (is.null(fit)) status else if (!computed) "pca_unavailable" else "")
      row$Levels <- I(list(as.character(levels)))
      row
    })
    out$residual_pca <- stamp(do.call(rbind, rows))
  }
  out
}

summarize_simulation_diagnostics <- function(object, fit_basis = c("plugin", "posterior"),
                                             mnsq_range = c(.70, 1.30)) {
  fit_basis <- match.arg(fit_basis)
  if (is.null(object$diagnostics))
    stop("Set keep_diagnostics = TRUE when simulating to summarize fit and separation.", call. = FALSE)
  bands <- diagnostic_bands(mnsq_range)
  report <- function(table, columns, fit, limits = NULL) {
    groups <- simulation_groups(table, c("Design", "Facet"))
    do.call(rbind, unname(lapply(groups, function(ix) {
      g <- table[ix, , drop = FALSE]
      ready <- g$InferenceReady %in% TRUE & g$Status == "computed"
      if (fit && fit_basis == "posterior" && !is.null(object$conditions$Method)) {
        ready <- ready & g$Design %in% object$conditions$Design[object$conditions$Method == "MML"]
      }
      do.call(rbind, lapply(columns, function(metric) {
        values <- g[[metric]]
        if (is.null(values)) values <- rep(NA_real_, nrow(g))
        use <- ready & is.finite(values)
        v <- values[use]
        means <- vapply(split(v, g$Replicate[use]), mean, numeric(1))
        bases <- if (fit) fit_basis else unique(stats::na.omit(g$ReliabilityBasis[use]))
        low <- if (fit) sum(v < limits[1L]) else NA_integer_
        high <- if (fit) sum(v > limits[2L]) else NA_integer_
        outside <- c(NA_real_, NA_real_)
        if (fit) {
          reps <- match(g$Replicate, unique(g$Replicate))
          flagged <- use & (values < limits[1L] | values > limits[2L])
          outside <- replication_ratio(tabulate(reps[flagged], max(reps)),
                                       tabulate(reps[use], max(reps)))
        }
        data.frame(Design = g$Design[1L], Facet = g$Facet[1L], Metric = metric,
          Basis = if (length(bases)) paste(bases, collapse = " / ") else NA_character_,
          PlannedReplicates = length(unique(g$Replicate)), EvaluatedReplicates = length(means),
          PlannedValues = nrow(g), EvaluatedValues = length(v), Mean = finite_mean(means),
          MCSE = mcse(means), LowerLimit = if (fit) limits[1L] else NA_real_,
          UpperLimit = if (fit) limits[2L] else NA_real_, Below = low, Above = high,
          OutsideRate = outside[1L], OutsideMCSE = outside[2L])
      }))
    })))
  }
  prefix <- if (fit_basis == "posterior") "Post" else ""
  fits <- lapply(bands, function(limits)
    report(object$diagnostics$measures, paste0(prefix, c("Infit", "Outfit")), TRUE, limits))
  rbind(report(object$diagnostics$reliability, c("ModelSeparation", "RealSeparation"), FALSE),
        do.call(rbind, fits))
}

diagnostic_bands <- function(x) {
  bands <- if (is.list(x) && !is.data.frame(x)) x else list(x)
  valid <- function(b) is.numeric(b) && !is.object(b) && !is.complex(b) &&
    is.null(dim(b)) && length(b) == 2L && all(is.finite(b)) && b[1] >= 0 && b[2] > b[1]
  if (!length(bands) || !all(vapply(bands, valid, logical(1))))
    stop("Supply a pair or list of pairs of increasing, nonnegative finite MnSq limits.", call. = FALSE)
  unique(lapply(unname(bands), as.double))
}

summarize_fit_screen <- function(object, rater = NULL, fit_basis = c("plugin", "posterior"),
                                 mnsq_range = c(.70, 1.30)) {
  basis <- match.arg(fit_basis)
  bands <- diagnostic_bands(mnsq_range)
  measures <- object$diagnostics$measures
  if (is.null(measures))
    stop("Set keep_diagnostics = TRUE when simulating to summarize fit.", call. = FALSE)
  raters <- measures[measures$Facet == "Rater", , drop = FALSE]
  if (!nrow(raters)) stop("No planned rater diagnostics are available.", call. = FALSE)
  if (!is.null(rater) && (!is.character(rater) || length(rater) != 1L || is.na(rater) ||
                          !rater %in% raters$Level))
    stop("Select one planned rater ID.", call. = FALSE)
  prefix <- if (basis == "posterior") "Post" else ""
  output <- list()
  for (design in unique(raters$Design)) {
    g <- raters[raters$Design == design, ]
    condition <- object$conditions[match(design, object$conditions$Design), , drop = FALSE]
    ready <- g$InferenceReady %in% TRUE & g$Status == "computed"
    if (basis == "posterior" && length(condition$Method)) ready <- ready & condition$Method %in% "MML"
    reps <- unique(g$Replicate)
    values <- lapply(paste0(prefix, c("Infit", "Outfit")), function(col) {
      x <- g[[col]]
      if (is.null(x)) x <- rep(NA_real_, nrow(g))
      x[!ready | !is.finite(x)] <- NA_real_
      x
    })
    for (b in bands) for (scope in c("any_rater", if (!is.null(rater)) "target_rater")) {
      selected <- if (scope == "any_rater") rep(TRUE, nrow(g)) else g$Level == rater
      scheduled <- any(selected)
      group <- factor(g$Replicate[selected], levels = reps)
      lo <- lapply(values, function(x) x[selected] < b[1L])
      hi <- lapply(values, function(x) x[selected] > b[2L])
      for (metric in c("Infit", "Outfit", "Either")) {
        i <- switch(metric, Infit = 1L, Outfit = 2L, Either = 1:2)
        below <- Reduce(`|`, lo[i])
        above <- Reduce(`|`, hi[i])
        rules <- list(below = below, above = above, outside = below | above)
        for (direction in names(rules)) {
          event <- vapply(split(rules[[direction]], group),
            function(x) if (length(x)) any(x) else NA, logical(1))
          hits <- event %in% TRUE
          known <- !is.na(event)
          est <- replication_ratio(as.integer(hits), as.integer(known))
          output[[length(output) + 1L]] <- data.frame(Design = design, Scope = scope,
            Rater = if (scope == "target_rater") rater else NA_character_,
            Basis = basis, Unit = "replication", TargetScheduled = scheduled, Metric = metric, Direction = direction,
            LowerLimit = b[1L], UpperLimit = b[2L], Planned = length(event), Evaluable = sum(known),
            Flagged = sum(hits), ConditionalRate = est[1L], MCSE = est[2L],
            AvailableRate = if (scheduled) mean(known) else NA_real_,
            FlaggedPerPlanned = if (scheduled) mean(hits) else NA_real_)
        }
      }
    }
  }
  tab <- do.call(rbind, output)
  cols <- intersect(c("Method", "Examinees", "Raters", "Criteria", "MinRatersPerEssay",
                      "MaxRatersPerEssay", "SharedEssays", "EssayAssignments", "RatingCells"), names(object$conditions))
  if (length(cols)) tab <- cbind(tab, object$conditions[match(tab$Design, object$conditions$Design), cols, drop = FALSE])
  rownames(tab) <- NULL
  tab
}
