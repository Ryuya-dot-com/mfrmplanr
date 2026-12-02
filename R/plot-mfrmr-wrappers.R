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

mfrmplanr_to_plotly <- function(p, tooltip = NULL) {
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("Install the optional 'plotly' package for `interactive = TRUE`.", call. = FALSE)
  }
  notes <- attr(p, "mfrmplanr_notes")
  if (is.null(notes)) notes <- attr(p, "mfrm_notes")
  w <- if (is.null(tooltip)) {
    suppressWarnings(plotly::ggplotly(p))
  } else {
    suppressWarnings(plotly::ggplotly(p, tooltip = tooltip))
  }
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
  if (!requireNamespace("mfrmr", quietly = TRUE) ||
      utils::packageVersion("mfrmr") < "0.4.0") {
    stop("Theoretical MFRM information curves require 'mfrmr' (>= 0.4.0).", call. = FALSE)
  }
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
                                    type = c("information", "ccc"),
                                    theta_range = c(-4, 4), theta_points = 201L,
                                    palette = c("okabe_ito", "viridis", "monochrome"),
                                    base_size = 11, interactive = FALSE, ...) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  if (!requireNamespace("mfrmr", quietly = TRUE) ||
      utils::packageVersion("mfrmr") < "0.4.0") {
    stop("`plot_design_information()` requires 'mfrmr' (>= 0.4.0).", call. = FALSE)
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

  built_theoretical <- is.null(fit)
  if (built_theoretical) {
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
    info <- mfrmr::compute_information(
      fit = fit,
      theta_range = theta_range,
      theta_points = theta_points,
      exposure_basis = "per_person_average"
    )
    basis_note <- paste("Design:", design, "(exact per-examinee average context exposure)")
  } else {
    # External pilot fit: evaluate on the first planned examinee's integer rating_plan
    p1 <- d$Person[1L]
    d_p1 <- d[d$Person == p1, nonperson_facets, drop = FALSE]
    rp <- stats::aggregate(list(Count = rep(1L, nrow(d_p1))), d_p1, sum)
    info <- mfrmr::compute_information(
      fit = fit,
      theta_range = theta_range,
      theta_points = theta_points,
      rating_plan = rp
    )
    basis_note <- paste("Design:", design, "(examinee", p1, "assigned rating plan)")
  }
  p <- graphics::plot(info, type = type, palette = palette, base_size = base_size, ...)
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
  if (!requireNamespace("mfrmr", quietly = TRUE) ||
      utils::packageVersion("mfrmr") < "0.4.0") {
    stop("`fit_design_replicate()` requires 'mfrmr' (>= 0.4.0).", call. = FALSE)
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
      ids = replicate, seed = seed_use,
      ability_mean = st$ability_mean, ability_sd = st$ability_sd,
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
      context_severity = ctx_only_sev
    )
    obs <- if (isTRUE(simulation$randomization$candidate_workload) && !is.null(gen$candidate_observed)) {
      gen$candidate_observed[[1L]][, 1L]
    } else gen$observed[idx, 1L]
    dat <- d[obs, , drop = FALSE]
    dat$Score <- if (is.null(gen$candidate_scores)) gen$scores[idx[obs], 1L] else gen$candidate_scores[[1L]][obs, 1L]
  } else if (!is.null(simulation$provenance$rng_initial)) {
    old_kind <- RNGkind()
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      do.call(RNGkind, as.list(old_kind))
      if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    })
    do.call(RNGkind, as.list(simulation$provenance$rng_kind))
    assign(".Random.seed", simulation$provenance$rng_initial, envir = .GlobalEnv)
    nsim_tot <- st$nsim
    ab <- matrix(stats::rnorm(as.double(length(people)) * nsim_tot, mean = st$ability_mean, sd = st$ability_sd),
                 nrow = length(people))
    p_idx <- match(combined$Person, people)
    rep_pos <- match(replicate, st$replicate_ids)
    sc_col <- integer(nrow(combined))
    for (ii in seq_len(rep_pos)) {
      eta <- ab[p_idx, ii] - cell_sev
      sc_col <- draw_rating_scale(eta, if (shared_steps) st$thresholds else steps_mat[step_owner_keys, , drop = FALSE]) + st$rating_min
    }
    levels_map <- lapply(combined, unique)
    key_fn <- function(df) do.call(paste, Map(match, df, levels_map))
    idx <- match(key_fn(d), key_fn(combined))
    dat <- d
    dat$Score <- sc_col[idx]
  } else {
    stop("Cannot replay replicate without stored `seed` or `rng_initial`.", call. = FALSE)
  }

  if (!nrow(dat)) stop("Selected replicate has zero observed ratings.", call. = FALSE)
  n_steps <- ncol(steps_mat)
  rating_max <- st$rating_min + n_steps
  anc_df <- if (!is.null(st$rater_anchors)) {
    keep_a <- intersect(names(st$rater_anchors), unique(dat$Rater))
    if (length(keep_a)) data.frame(Facet = "Rater", Level = keep_a,
                                   Anchor = unname(st$rater_anchors[keep_a]), stringsAsFactors = FALSE) else NULL
  } else NULL

  pop_formula_arg <- if (method_use == "MML" && pop_mode %in% c("estimate", "estimate_mean")) ~ 1 else NULL
  pop_sd_arg <- if (method_use == "MML" && pop_mode %in% c("fixed_standard_normal", "estimate_mean")) 1 else NULL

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
    population_formula = pop_formula_arg,
    population_sd = pop_sd_arg,
    rating_min = st$rating_min,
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
  if (!requireNamespace("mfrmr", quietly = TRUE) ||
      utils::packageVersion("mfrmr") < "0.4.0") {
    stop("`plot_representative_fit()` requires 'mfrmr' (>= 0.4.0).", call. = FALSE)
  }
  type <- match.arg(type)
  palette <- match.arg(palette)

  fit <- if (inherits(x, "mfrm_fit")) {
    x
  } else if (inherits(x, "mfrmplanr_simulation")) {
    fit_design_replicate(x, design = design, replicate = replicate)
  } else {
    stop("`x` must be an 'mfrmplanr_simulation' or 'mfrm_fit' object.", call. = FALSE)
  }

  if (type == "dstudy_frontier") {
    dat <- fit$encoding$retained_data
    facets <- fit$encoding$base_facets
    wf <- mfrmr::mfrm_workflow(dat, person = "Person", facets = facets, score = "Score")
    wf <- mfrmr::step_mfrm_measure(wf, model = fit$model, method = fit$method)
    wf <- mfrmr::step_mfrm_gtheory(wf, d_study_grid = d_study_grid)
    p <- graphics::plot(wf, type = "dstudy_frontier", palette = palette, base_size = base_size, ...)
    if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
    return(p)
  }

  # Delegate to mfrmr 0.4.0's plot.mfrm_fit and convert cleanly for Shiny/Plotly
  p <- graphics::plot(fit, type = type, palette = palette, base_size = base_size,
                      interactive = FALSE, ...)
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}
