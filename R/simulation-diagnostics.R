# Preserve planned levels, including unavailable diagnostics; never retain the fit.
simulation_diagnostics <- function(fit, design, name, replicate, status) {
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
  if (!is.null(fit)) {
    diagnostic <- tryCatch(mfrmr::diagnose_mfrm(fit), error = identity)
    if (inherits(diagnostic, "error")) {
      measures$Status <- reliability$Status <- "diagnostic_error"
      reason <- conditionMessage(diagnostic)
    } else {
      ready <- isTRUE(diagnostic$readiness$ready)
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
  list(measures = stamp(measures), reliability = stamp(reliability))
}

summarize_simulation_diagnostics <- function(object, fit_basis = c("plugin", "posterior"),
                                             mnsq_range = c(.70, 1.30)) {
  fit_basis <- match.arg(fit_basis)
  if (is.null(object$diagnostics))
    stop("Set keep_diagnostics = TRUE when simulating to summarize fit and separation.", call. = FALSE)
  if (!is.numeric(mnsq_range) || length(mnsq_range) != 2L || any(!is.finite(mnsq_range)) ||
      mnsq_range[1L] < 0 || mnsq_range[1L] >= mnsq_range[2L])
    stop("Supply two increasing, nonnegative finite MnSq limits.", call. = FALSE)
  report <- function(table, columns, fit) {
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
        low <- if (fit) sum(v < mnsq_range[1L]) else NA_integer_
        high <- if (fit) sum(v > mnsq_range[2L]) else NA_integer_
        outside <- c(NA_real_, NA_real_)
        if (fit) {
          reps <- match(g$Replicate, unique(g$Replicate))
          flagged <- use & (values < mnsq_range[1L] | values > mnsq_range[2L])
          outside <- replication_ratio(tabulate(reps[flagged], max(reps)),
                                       tabulate(reps[use], max(reps)))
        }
        data.frame(Design = g$Design[1L], Facet = g$Facet[1L], Metric = metric,
          Basis = if (length(bases)) paste(bases, collapse = " / ") else NA_character_,
          PlannedReplicates = length(unique(g$Replicate)), EvaluatedReplicates = length(means),
          PlannedValues = nrow(g), EvaluatedValues = length(v), Mean = finite_mean(means),
          MCSE = mcse(means), LowerLimit = if (fit) mnsq_range[1L] else NA_real_,
          UpperLimit = if (fit) mnsq_range[2L] else NA_real_, Below = low, Above = high,
          OutsideRate = outside[1L], OutsideMCSE = outside[2L])
      }))
    })))
  }
  prefix <- if (fit_basis == "posterior") "Post" else ""
  rbind(report(object$diagnostics$reliability, c("ModelSeparation", "RealSeparation"), FALSE),
        report(object$diagnostics$measures, paste0(prefix, c("Infit", "Outfit")), TRUE))
}
