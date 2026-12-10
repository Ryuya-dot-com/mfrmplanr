# Fixed script abilities on a common external logit scale.
validate_person_anchors <- function(values, ids) {
  if (is.null(values)) return(NULL)
  if (!is.numeric(values) || is.complex(values) || !is.null(dim(values)) || !length(values) ||
      any(!is.finite(values)) || is.null(names(values)))
    stop("person_anchors must be a named finite numeric vector of known abilities.", call. = FALSE)
  names(values) <- trimws(names(values))
  if (anyNA(names(values)) || any(!nzchar(names(values))) || anyDuplicated(names(values)) ||
      any(!names(values) %in% ids))
    stop("person_anchors needs unique, nonblank Person IDs present in the candidate rosters.", call. = FALSE)
  values
}

planning_anchor_table <- function(design, person_anchors, rater_anchors) {
  elements <- function(facet, values) {
    ids <- intersect(names(values), design[[facet]])
    if (length(ids)) data.frame(Facet = facet, Level = ids, Anchor = unname(values[ids]))
  }
  rbind(elements("Person", person_anchors), elements("Rater", rater_anchors))
}

benchmark_design_audit <- function(d, audit, values, contrasts, panels) {
  people <- audit$examinees
  raters <- audit$raters
  fixed <- people$Person %in% names(values)
  components <- sort(unique(raters$Component))
  counts <- tabulate(match(people$Component[fixed], components), length(components))
  by_component <- data.frame(Component = components, BenchmarkScripts = counts)
  by_panel <- if (!is.null(panels)) {
    do.call(rbind, lapply(split(unique(d$Rater), panels[unique(d$Rater)]), function(ids) {
      rows <- d$Rater %in% ids & d$Person %in% names(values)
      data.frame(Panel = unname(panels[ids[1L]]), BenchmarkScripts = length(unique(d$Person[rows])),
                 BenchmarkRatings = sum(rows))
    }))
  }
  by_target <- lapply(names(contrasts), function(label) {
    w <- contrasts[[label]]
    weights <- numeric(nrow(raters))
    weights[match(names(w), raters$Rater)] <- w / max(abs(w))
    component_weight <- rowsum(weights, factor(raters$Component, levels = components))[, 1L]
    required <- abs(component_weight) > 1e-10
    identified <- !any(required & counts == 0L)
    critical <- if (identified) people$Person[fixed & people$Component %in% components[required & counts == 1L]]
    data.frame(Contrast = label, GraphEstimable = identified,
               CriticalBenchmarks = length(critical), CriticalIDs = I(list(as.character(critical))))
  })
  list(components = by_component, panels = by_panel, contrasts = do.call(rbind, by_target))
}

benchmark_panel_contrasts <- function(panels, raters) {
  if (is.null(panels)) return(NULL)
  if (!is.character(panels) || is.null(names(panels)) || anyDuplicated(names(panels)) ||
      anyNA(panels[raters]) || any(!nzchar(trimws(panels[raters]))))
    stop("rater_panels must assign every candidate rater to a named panel.", call. = FALSE)
  groups <- split(raters, panels[raters])
  if (length(groups) < 2L) return(NULL)
  pairs <- utils::combn(names(groups), 2L, simplify = FALSE)
  weights <- lapply(pairs, function(pair) {
    a <- groups[[pair[1L]]]
    b <- groups[[pair[2L]]]
    stats::setNames(c(rep(-1/length(a), length(a)), rep(1/length(b), length(b))), c(a, b))
  })
  stats::setNames(weights, vapply(pairs, function(x) paste(x[2L], "minus", x[1L]), ""))
}

# Unit information per distinct script-rater pair. A fixed script contributes
# to the rater diagonal without a nuisance person parameter to profile out.
benchmark_bridge_objective <- function(L, contrasts) {
  dec <- pseudoinverse_psd(L)
  if (is.null(contrasts))
    return(list(unresolved = ncol(dec$null_basis), loss = mean(diag(dec$pinv))))
  projection <- crossprod(dec$null_basis, contrasts)
  unresolved <- sum(colSums(projection^2) / colSums(contrasts^2))
  variances <- colSums(contrasts * (dec$pinv %*% contrasts))
  list(unresolved = unresolved, loss = max(variances))
}

benchmark_rater_offset <- function(rows, context_effects, step_facet, step_means) {
  context <- sum(vapply(names(context_effects), function(f)
    mean(context_effects[[f]][unique(rows[[f]])]), numeric(1)))
  step <- if (is.null(step_facet)) step_means[[1L]] else if (step_facet == "Rater") 0 else
    mean(step_means[unique(rows[[step_facet]])])
  context + step
}

engine_supports_person_anchors <- function() {
  if (!requireNamespace("mfrmr", quietly = TRUE)) return(FALSE)
  # The first fixed-ability build predates the public sensitivity function.
  "mfrm_anchor_sensitivity" %in% getNamespaceExports("mfrmr") ||
    utils::packageVersion("mfrmr") == "0.4.1.9000"
}
