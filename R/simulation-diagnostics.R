# Preserve planned levels, including unavailable diagnostics; never retain the fit.
simulation_diagnostics <- function(fit, design, name, replicate, status) {
  facets <- names(design)
  measures <- do.call(rbind, lapply(facets, function(f) data.frame(
    Facet = f, Level = sort(unique(as.character(design[[f]])), method = "radix"),
    stringsAsFactors = FALSE)))
  for (n in c("Estimate", "ModelSE", "RealSE", "ObsCount", "Infit", "Outfit", "InfitZSTD", "OutfitZSTD"))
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
      for (f in facets) {
        ix <- which(measures$Facet == f)
        source <- diagnostic$measures[diagnostic$measures$Facet == f, ]
        matched <- match(measures$Level[ix], as.character(source$Level))
        columns <- intersect(names(source), names(measures))
        columns <- setdiff(columns, c("Facet", "Level", "Status"))
        measures[ix, columns] <- source[matched, columns, drop = FALSE]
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
