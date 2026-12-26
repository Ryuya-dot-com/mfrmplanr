mfrmplanr_palette <- function(n, palette = c("okabe_ito", "viridis", "monochrome")) {
  palette <- match.arg(palette)
  n <- max(1L, as.integer(n))
  if (palette == "okabe_ito") {
    base_cols <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7",
                   "#E69F00", "#56B4E9", "#F0E442", "#000000")
    if (n <= length(base_cols)) return(base_cols[seq_len(n)])
    return(grDevices::colorRampPalette(base_cols)(n))
  }
  if (palette == "viridis") {
    stops <- c("#440154", "#3B528B", "#21918C", "#5EC962", "#FDE725")
    if (n == 1L) return("#21918C")
    return(grDevices::colorRampPalette(stops)(n))
  }
  if (n == 1L) return("#222222")
  grDevices::grey.colors(n, start = 0.15, end = 0.72)
}

# Keep mappings on the editable widget. Plotly must evaluate any added
# traces before the HTML renderer can omit R formulas from its copy.
planner_plotly_renderer <- function(build) {
  force(build)
  function(widget) {
    if (is.function(build)) widget <- build(widget)
    if (length(widget$x$attrs)) {
      widget$x$attrs <- lapply(widget$x$attrs, function(layer) {
        if (inherits(layer, "plotly_eval")) {
          layer[vapply(layer, inherits, logical(1), "formula")] <- NULL
        }
        layer
      })
    }
    widget
  }
}

# ggplotly drops text justification and leaves panel-edge anchors at
# +/-Inf. Preserve vertical placement and keep those labels inside the panel.
planner_text_positions <- function(w, p) {
  labels <- do.call(rbind, lapply(ggplot2::ggplot_build(p)$data, function(d) {
    if (all(c("label", "vjust") %in% names(d)) && is.numeric(d$vjust))
      d[c("label", "vjust")]
  }))
  for (i in seq_along(w$x$data)) {
    tr <- w$x$data[[i]]
    if (!identical(tr$mode, "text") || !is.numeric(tr$x) || !length(tr$x)) next
    axis <- if (is.null(tr$xaxis)) "xaxis" else sub("^x", "xaxis", tr$xaxis)
    limits <- w$x$layout[[axis]]$range
    if (!is.numeric(limits) || length(limits) != 2L || !all(is.finite(limits)) || diff(limits) <= 0) next
    tr$x[tr$x == -Inf] <- limits[1L] + .01 * diff(limits)
    tr$x[tr$x == Inf] <- limits[2L] - .01 * diff(limits)
    v <- if (is.null(labels)) .5 else labels$vjust[match(tr$text, labels$label)]
    v[is.na(v)] <- .5
    vertical <- ifelse(v < .5, "top", ifelse(v > .5, "bottom", "middle"))
    fraction <- (tr$x - limits[1L]) / diff(limits)
    horizontal <- ifelse(fraction < .25, "right", ifelse(fraction > .75, "left", "center"))
    tr$textposition <- paste(vertical, horizontal)
    w$x$data[[i]] <- tr
  }
  w
}

mfrmplanr_to_plotly <- function(p, tooltip = NULL) {
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("Install the optional 'plotly' package for `interactive = TRUE`.", call. = FALSE)
  }
  notes <- attr(p, "mfrmplanr_notes")
  if (is.null(notes)) notes <- attr(p, "mfrm_notes")
  # Layers are reference objects. Override the geom on a child of each
  # label layer so the caller's static plot keeps its boxed labels.
  boxed <- vapply(p$layers, function(layer) inherits(layer$geom, "GeomLabel"), logical(1))
  if (any(boxed)) {
    p$layers[boxed] <- lapply(p$layers[boxed], function(layer) {
      ggplot2::ggproto(NULL, layer, geom = ggplot2::GeomText)
    })
  }
  w <- if (is.null(tooltip)) {
    plotly::ggplotly(p)
  } else {
    plotly::ggplotly(p, tooltip = tooltip)
  }
  if (any(boxed) || any(vapply(w$x$data, function(tr)
      identical(tr$mode, "text") && is.numeric(tr$x) && any(is.infinite(tr$x)), logical(1)))) {
    w <- planner_text_positions(w, p)
  }
  w$preRenderHook <- planner_plotly_renderer(w$preRenderHook)
  # Deduplicate faceted ggplotly legend entries such as "(MML,1)"
  seen <- character()
  for (i in seq_along(w$x$data)) {
    nm <- w$x$data[[i]]$name
    if (is.null(nm) || !nzchar(nm)) next
    clean_nm <- gsub("^\\((.*),[0-9]+\\)$", "\\1", nm)
    w$x$data[[i]]$name <- clean_nm
    w$x$data[[i]]$legendgroup <- clean_nm
    if (clean_nm %in% seen) {
      w$x$data[[i]]$showlegend <- FALSE
    } else {
      seen <- c(seen, clean_nm)
    }
  }
  attr(w, "mfrmplanr_notes") <- notes
  attr(w, "mfrm_notes") <- notes
  w
}

build_theoretical_mfrm_fit <- function(design_df, thresholds, rater_severity,
                                       criterion_difficulty = NULL, facet_effects = NULL,
                                       model = c("RSM", "PCM"), step_facet = NULL,
                                       rating_min = 0L) {
  model <- match.arg(model)
  context_facets <- setdiff(names(design_df), c("Person", "Rater"))
  all_facets <- c("Rater", context_facets)
  ctx_eff <- resolve_facet_effects(context_facets, criterion_difficulty, facet_effects, design_df)
  all_eff <- c(list(Rater = rater_severity[unique(design_df$Rater)]), ctx_eff)

  anc_rows <- lapply(names(all_eff), function(f) {
    v <- all_eff[[f]]
    data.frame(Facet = f, Level = names(v), Anchor = unname(v), stringsAsFactors = FALSE)
  })
  anc_df <- do.call(rbind, anc_rows)

  if (model == "RSM") {
    if (!is.numeric(thresholds) || !length(thresholds) || any(!is.finite(thresholds))) {
      stop("RSM `thresholds` must be a finite numeric vector.", call. = FALSE)
    }
    n_steps <- length(thresholds)
    rating_max <- as.integer(rating_min) + n_steps
    sc_df <- data.frame(
      Level = "Common",
      From = seq.int(as.integer(rating_min), rating_max - 1L),
      To = seq.int(as.integer(rating_min) + 1L, rating_max),
      Value = as.numeric(thresholds),
      stringsAsFactors = FALSE
    )
    resolved_sf <- NULL
  } else {
    resolved_sf <- if (!is.null(step_facet)) step_facet else if ("Criterion" %in% context_facets) {
      "Criterion"
    } else if (length(context_facets)) context_facets[1L] else "Rater"
    owners <- sort(unique(design_df[[resolved_sf]]), method = "radix")
    if (!is.list(thresholds) || !setequal(names(thresholds), owners)) {
      stop("PCM `thresholds` must be a named list covering every ", resolved_sf, " level.", call. = FALSE)
    }
    n_steps <- length(thresholds[[1L]])
    rating_max <- as.integer(rating_min) + n_steps
    sc_df <- do.call(rbind, lapply(owners, function(ow) {
      data.frame(
        Level = ow,
        From = seq.int(as.integer(rating_min), rating_max - 1L),
        To = seq.int(as.integer(rating_min) + 1L, rating_max),
        Value = as.numeric(thresholds[[ow]]),
        stringsAsFactors = FALSE
      )
    }))
  }

  # Replicate design_df across n_k synthetic cohorts so every context observes all categories
  # while preserving exact per-person context exposure and zero repeated cells
  n_k <- n_steps + 1L
  n_d <- nrow(design_df)
  syn_list <- lapply(seq_len(n_k), function(k_idx) {
    sub <- design_df
    sub$Person <- paste0(sub$Person, "__syn", k_idx)
    sub$Score <- as.integer(rating_min) + ((seq_len(n_d) + k_idx - 2L) %% n_k)
    sub
  })
  syn <- do.call(rbind, syn_list)
  rownames(syn) <- NULL

  suppressWarnings(mfrmr::fit_mfrm(
    data = syn,
    person = "Person",
    facets = all_facets,
    score = "Score",
    model = model,
    method = "MML",
    mml_integration = "fixed",
    population_sd = 1,
    step_facet = resolved_sf,
    anchors = anc_df,
    step_constraints = sc_df,
    rating_min = as.integer(rating_min),
    rating_max = rating_max,
    maxit = 80L
  ))
}

plot_design_information <- function(comparison, design = NULL, fit = NULL,
                                    thresholds = NULL, rater_severity = NULL,
                                    criterion_difficulty = NULL, facet_effects = NULL,
                                    model = c("RSM", "PCM"), step_facet = NULL,
                                    rating_min = 0L,
                                    type = c("information", "ccc", "level_information"),
                                    theta_range = c(-4, 4), theta_points = 201L,
                                    palette = c("okabe_ito", "viridis", "monochrome"),
                                    base_size = 11, interactive = FALSE, ..., by = NULL) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install 'ggplot2' to plot design information.", call. = FALSE)
  }
  type <- match.arg(type)
  palette <- match.arg(palette)
  model <- match.arg(model)
  if (is.null(design)) design <- names(comparison$designs)[1L]
  if (!is.character(design) || length(design) != 1L || !design %in% names(comparison$designs)) {
    stop("Select one known `design` name in `comparison`.", call. = FALSE)
  }
  d <- comparison$designs[[design]]
  nonperson_facets <- setdiff(names(d), "Person")

  if (type == "level_information" && is.null(by))
    stop("Supply a facet name in `by` for level information.", call. = FALSE)
  if (!is.null(by) && !"by" %in% names(formals(mfrmr::compute_information)))
    stop("Install a version of mfrmr supporting compute_information(by = ...).", call. = FALSE)
  if (is.null(fit)) {
    if (is.null(thresholds) || is.null(rater_severity)) {
      stop("Supply either a fitted `fit` ('mfrm_fit') or planning `thresholds` and `rater_severity`.",
           call. = FALSE)
    }
    r_sub <- rater_severity[unique(d$Rater)]
    fit <- build_theoretical_mfrm_fit(
      design_df = d,
      thresholds = thresholds,
      rater_severity = r_sub,
      criterion_difficulty = criterion_difficulty,
      facet_effects = facet_effects,
      model = model,
      step_facet = step_facet,
      rating_min = rating_min
    )
    args <- list(exposure_basis = "per_person_average")
    basis_note <- paste("Design:", design, "(exact per-examinee average context exposure)")
  } else {
    # External pilot fit: evaluate on the first planned examinee's integer rating_plan
    p1 <- d$Person[1L]
    d_p1 <- d[d$Person == p1, nonperson_facets, drop = FALSE]
    rp <- stats::aggregate(list(Count = rep(1L, nrow(d_p1))), d_p1, sum)
    args <- list(rating_plan = rp)
    basis_note <- paste("Design:", design, "(examinee", p1, "assigned rating plan)")
  }
  args$by <- by
  info <- do.call(mfrmr::compute_information,
                  c(list(fit = fit, theta_range = theta_range, theta_points = theta_points), args))
  p <- graphics::plot(info, type = type, palette = palette, base_size = base_size, ...) +
    ggplot2::theme_bw(base_size = base_size)
  notes <- c(basis_note, attr(p, "mfrm_notes"))
  attr(p, "mfrm_notes") <- notes
  attr(p, "mfrmplanr_notes") <- notes
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}

fit_design_replicate <- function(simulation, design = NULL, replicate = 1L) {
  if (!inherits(simulation, "mfrmplanr_simulation")) {
    stop("`simulation` must be an 'mfrmplanr_simulation' result.", call. = FALSE)
  }
  designs <- simulation$comparison$designs
  if (is.null(design)) design <- names(designs)[1L]
  if (!is.character(design) || length(design) != 1L || !design %in% names(designs)) {
    stop("Unknown `design` name.", call. = FALSE)
  }
  if (!is.numeric(replicate) || length(replicate) != 1L || !is.finite(replicate) ||
      !replicate %in% simulation$settings$replicate_ids) {
    stop("`replicate` must be one of the simulated `replicate_ids`.", call. = FALSE)
  }

  runs <- simulation$replicates
  run <- runs[runs$Design == design & runs$Replicate == replicate, , drop = FALSE]
  if (nrow(run) != 1L) stop("Missing or ambiguous replicate record.", call. = FALSE)
  if (!isTRUE(run$Attempted)) {
    stop("Fit was not attempted for ", design, ", replicate ", replicate, " (", run$Status, ").", call. = FALSE)
  }
  st <- simulation$settings
  cond_row <- simulation$conditions[simulation$conditions$Design == design, , drop = FALSE]
  method_use <- if (nrow(cond_row) && "Method" %in% names(cond_row)) cond_row$Method[1L] else st$method[1L]
  pop_mode <- if (method_use == "MML") st$mml_population else "not_applicable"

  use_testlet <- identical(st$halo_remedy, "testlet_mml") && method_use == "MML"
  replay_ids <- replicate
  batch <- use_testlet && !is.null(run$TestletBatchStart) && !is.na(run$TestletBatchStart)
  legacy <- use_testlet && is.null(run$TestletBatchStart)
  if (batch || legacy) {
    design_runs <- runs[runs$Design == design, , drop = FALSE]
    prefix <- design_runs[seq_len(match(replicate, design_runs$Replicate)), , drop = FALSE]
    if (batch) prefix <- prefix[which(prefix$TestletBatchStart == run$TestletBatchStart), , drop = FALSE]
    replay_ids <- prefix$Replicate
  }
  last <- length(replay_ids)
  d_raw <- designs[[design]]
  d <- d_raw[do.call(order, c(d_raw, list(method = "radix"))), , drop = FALSE]
  rownames(d) <- NULL
  context_facets <- setdiff(names(d), c("Person", "Rater"))
  all_nonperson_facets <- c("Rater", context_facets)

  # Reconstruct scores on the exact canonical union of cells used during simulation
  all_designs_canon <- lapply(simulation$comparison$designs, function(z) {
    z <- z[do.call(order, c(z, list(method = "radix"))), , drop = FALSE]
    rownames(z) <- NULL
    z
  })
  combined <- unique(do.call(rbind, unname(all_designs_canon)))
  combined <- combined[do.call(order, c(combined, list(method = "radix"))), , drop = FALSE]
  rownames(combined) <- NULL
  people <- sort(unique(combined$Person), method = "radix")
  all_raters <- sort(unique(combined$Rater), method = "radix")
  ab_mean_use <- if (length(st$ability_mean) == 1L && is.null(names(st$ability_mean))) {
    as.numeric(st$ability_mean)
  } else {
    unname(st$ability_mean[people])
  }

  ctx_only_sev <- numeric(nrow(combined))
  for (f in context_facets) {
    ctx_only_sev <- ctx_only_sev + st$facet_effects[[f]][combined[[f]]]
  }
  cell_sev <- st$rater_severity[combined$Rater] + ctx_only_sev
  shared_steps <- st$model == "RSM"
  steps_list <- if (shared_steps) {
    if (identical(context_facets, "Criterion")) {
      cr_s <- sort(unique(combined$Criterion), method = "radix")
      stats::setNames(rep(list(st$thresholds), length(cr_s)), cr_s)
    } else {
      list(.shared = st$thresholds)
    }
  } else {
    st$thresholds[sort(unique(combined[[st$step_facet]]), method = "radix")]
  }
  steps_mat <- do.call(rbind, steps_list)
  step_owner_keys <- if (shared_steps) {
    if (identical(context_facets, "Criterion")) combined$Criterion else rep(rownames(steps_mat)[1L], nrow(combined))
  } else {
    combined[[st$step_facet]]
  }

  seed_use <- if (!is.null(st$seed)) st$seed else 1L
  if (!is.null(st$seed)) {
    is_classic_3f <- identical(context_facets, "Criterion")
    if (is_classic_3f) {
      criteria_sorted <- sort(unique(combined$Criterion), method = "radix")
      ctx_keys <- NULL; ctx_levels <- NULL
    } else if (!length(context_facets)) {
      criteria_sorted <- NULL; ctx_keys <- rep(".holistic", nrow(combined)); ctx_levels <- ".holistic"
    } else {
      criteria_sorted <- NULL
      ctx_df <- unique(combined[context_facets])
      ctx_df <- ctx_df[do.call(order, c(ctx_df, list(method = "radix"))), , drop = FALSE]
      ctx_levels <- do.call(paste, c(ctx_df, list(sep = "\r")))
      ctx_keys <- do.call(paste, c(combined[context_facets], list(sep = "\r")))
    }
    levels_map <- lapply(combined, unique)
    key_fn <- function(df) do.call(paste, Map(match, df, levels_map))
    idx <- match(key_fn(d), key_fn(combined))
    gen <- simulation_stream_draws(
      combined, people, all_raters, criteria_sorted,
      ids = replay_ids, seed = seed_use,
      ability_mean = ab_mean_use, ability_sd = st$ability_sd,
      severity = cell_sev, steps = steps_mat, rating_min = st$rating_min,
      cell_missing = st$cell_missing, rater_dropout = st$rater_dropout,
      context_keys = ctx_keys, context_levels = ctx_levels,
      step_owner_keys = step_owner_keys,
      bn_model = st$bn_model, bn_risk = st$bn_risk,
      rater_panel = if (is.null(st$rater_panel)) "fixed" else st$rater_panel,
      rater_mean = if (is.null(st$rater_mean)) 0 else st$rater_mean,
      rater_sd = st$rater_sd,
      legacy_cell_loss = !isTRUE(simulation$randomization$independent_cell_loss),
      candidate_rows = if (isTRUE(simulation$randomization$candidate_workload)) list(idx) else NULL,
      context_severity = ctx_only_sev, person_anchors = st$person_anchors
    )
    obs <- if (isTRUE(simulation$randomization$candidate_workload) && !is.null(gen$candidate_observed)) {
      gen$candidate_observed[[1L]]
    } else gen$observed[idx, , drop = FALSE]
    scores <- if (is.null(gen$candidate_scores)) gen$scores[idx, , drop = FALSE] else gen$candidate_scores[[1L]]
  } else if (!is.null(simulation$provenance$rng_initial)) {
    check_normal_rng(simulation$provenance$rng_kind)
    old_kind <- RNGkind()
    check_normal_rng(old_kind)
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      do.call(RNGkind, as.list(old_kind))
      if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
    })
    do.call(RNGkind, as.list(simulation$provenance$rng_kind))
    assign(".Random.seed", simulation$provenance$rng_initial, envir = .GlobalEnv)
    nsim_tot <- st$nsim
    ab <- matrix(stats::rnorm(as.double(length(people)) * nsim_tot,
                              mean = rep(ab_mean_use, length.out = length(people)), sd = st$ability_sd),
                 nrow = length(people))
    if (length(st$person_anchors)) ab[match(names(st$person_anchors), people), ] <- st$person_anchors
    p_idx <- match(combined$Person, people)
    rep_pos <- match(replay_ids, st$replicate_ids)
    sc_cols <- matrix(0L, nrow(combined), last)
    for (ii in seq_len(max(rep_pos))) {
      eta <- ab[p_idx, ii] - cell_sev
      draw <- draw_rating_scale(eta, if (shared_steps) st$thresholds else steps_mat[step_owner_keys, , drop = FALSE]) + st$rating_min
      j <- match(ii, rep_pos)
      if (!is.na(j)) sc_cols[, j] <- draw
    }
    levels_map <- lapply(combined, unique)
    key_fn <- function(df) do.call(paste, Map(match, df, levels_map))
    idx <- match(key_fn(d), key_fn(combined))
    obs <- matrix(TRUE, nrow(d), last)
    scores <- sc_cols[idx, , drop = FALSE]
  } else {
    stop("Cannot replay replicate without stored `seed` or `rng_initial`.", call. = FALSE)
  }

  n_steps <- ncol(steps_mat)
  rating_max <- st$rating_min + n_steps
  rating_min <- st$rating_min
  if (identical(st$halo_remedy, "bundle_sum")) {
    bundle <- collapse_criteria_bundle(d, as.matrix(scores), as.matrix(obs), rating_min, rating_max)
    d <- bundle$design
    scores <- bundle$score_mat
    obs <- bundle$obs_mat
    all_nonperson_facets <- setdiff(all_nonperson_facets, "Criterion")
    rating_min <- bundle$rating_min
    rating_max <- bundle$rating_max
  }
  keep <- obs[, last]
  dat <- d[keep, , drop = FALSE]
  dat$Score <- scores[keep, last]
  if (!nrow(dat)) stop("Selected replicate has zero observed ratings.", call. = FALSE)
  anc_df <- planning_anchor_table(dat, st$person_anchors, st$rater_anchors)

  population <- mml_fit_population(pop_mode, st$mml_fixed_sd)

  if (use_testlet) {
    tst <- testlet_population(pop_mode, population)
    args <- list(person = "Person", testlet = st$testlet_facets, facets = all_nonperson_facets,
                 score = "Score", model = st$model, step_facet = st$step_facet,
                 rating_min = rating_min, rating_max = rating_max, anchors = anc_df,
                 fixed_population_mean = tst$mean, fixed_person_variance = tst$var,
                 # Older simulation objects deliberately skipped the check.
                 verify_quadrature = isTRUE(st$verify_quadrature))
    fit_batch <- function(cols) {
      fits <- do.call(getExportedValue("mfrmr", "mfrm_testlet_batch_fit"),
                      c(list(data = d, score_matrix = scores[, cols, drop = FALSE]), args))
      fits[[length(fits)]]
    }
    if (batch) return(fit_batch(seq_len(last)))
    fit <- do.call(getExportedValue("mfrmr", "fit_mfrm_testlet"), c(list(data = dat), args))
    if (!legacy) return(fit)
    # Older results lack the batch boundary. Confirm a reconstructed fit against saved parameters.
    matches <- function(f) {
      isTRUE(all.equal(unname(c(f$population_mean, sqrt(f$person_variance), f$testlet_variance)),
                       unname(c(run$PopulationMean, run$PopulationSD, run$TestletVariance1,
                                if (length(f$testlet_variance) == 2L) run$TestletVariance2)), tolerance = 1e-9))
    }
    if (matches(fit)) return(fit)
    complete <- which(colSums(obs) == nrow(d))
    if (last %in% complete) {
      for (first in seq_along(complete)) {
        fit <- fit_batch(complete[first:length(complete)])
        if (matches(fit)) return(fit)
      }
    }
    stop("The saved testlet fit could not be reproduced from its recorded parameters.", call. = FALSE)
  }

  suppressWarnings(mfrmr::fit_mfrm(
    data = dat,
    person = "Person",
    facets = all_nonperson_facets,
    score = "Score",
    model = st$model,
    method = method_use,
    person_score = if (st$person_score %in% c("auto", "EAP", "WLE")) st$person_score else "auto",
    step_facet = st$step_facet,
    anchors = anc_df,
    bias_facets = if (!is.null(st$bias_target)) c("Rater", "Criterion"),
    population_formula = population$formula,
    population_sd = population$sd,
    rating_min = rating_min,
    rating_max = rating_max
  ))
}

plot_representative_fit <- function(x, design = NULL, replicate = 1L,
                                    type = c("wright", "pathway", "raters", "steps",
                                             "category_curves", "persons", "person_fit",
                                             "residual_qq", "qc", "fit_sensitivity",
                                             "cut_sensitivity", "dstudy_frontier"),
                                    d_study_grid = NULL,
                                    palette = c("okabe_ito", "viridis", "monochrome"),
                                    base_size = 11, interactive = FALSE, ...) {
  type <- match.arg(type)
  palette <- match.arg(palette)

  fit <- if (inherits(x, c("mfrm_fit", "mfrm_testlet"))) {
    x
  } else if (inherits(x, "mfrmplanr_simulation")) {
    fit_design_replicate(x, design = design, replicate = replicate)
  } else {
    stop("`x` must be an 'mfrmplanr_simulation' or 'mfrm_fit' object.", call. = FALSE)
  }

  if (inherits(fit, "mfrm_testlet")) {
    if (!type %in% c("wright", "persons")) {
      stop("Testlet fits support the Wright map and person estimates for representative plots.", call. = FALSE)
    }
    locations <- data.frame(Facet = "Person", Level = fit$person$Person, Estimate = fit$person$Estimate)
    if (type == "wright") locations <- rbind(locations, fit$facets[c("Facet", "Level", "Estimate")])
    p <- ggplot2::ggplot(locations, ggplot2::aes(x = Facet, y = Estimate)) +
      ggplot2::geom_point(alpha = 0.55, colour = mfrmplanr_palette(1L, palette)) +
      ggplot2::labs(x = NULL, y = "Location (logits)")
    attr(p, "mfrm_notes") <- "Random-testlet MML"
  } else if (type == "dstudy_frontier") {
    dat <- fit$encoding$retained_data
    facets <- fit$encoding$base_facets
    wf <- mfrmr::mfrm_workflow(dat, person = "Person", facets = facets, score = "Score")
    wf <- mfrmr::step_mfrm_measure(wf, model = fit$model, method = fit$method)
    wf <- mfrmr::step_mfrm_gtheory(wf, d_study_grid = d_study_grid)
    args <- list(...)
    if (is.null(args$draw)) args$draw <- FALSE
    p <- do.call(graphics::plot, c(list(x = wf, type = type, palette = palette,
                                      base_size = base_size), args))
  } else {
    p <- graphics::plot(fit, type = type, palette = palette, base_size = base_size,
                        interactive = FALSE, ...)
  }
  p <- p + ggplot2::theme_bw(base_size = base_size)
  attr(p, "mfrmplanr_notes") <- attr(p, "mfrm_notes")
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}

utils::globalVariables(c("Facet", "Estimate"))
