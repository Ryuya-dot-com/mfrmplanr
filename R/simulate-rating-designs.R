simulate_rating_designs <- function(comparison, thresholds, rater_severity,
                                    criterion_difficulty = NULL, nsim = 100L,
                                    ability_sd = 1, rating_min = 0L,
                                    batch_size = 10L, threads = 1L,
                                    model = c("RSM", "PCM"),
                                    method = c("MML", "JML", "CML", "JML_jeffreys"),
                                    person_score = c("auto", "EAP", "WLE"),
                                    mml_population = c("fixed_standard_normal", "estimate", "estimate_mean", "fixed_normal", "estimate_sd"),
                                    ability_mean = 0, reference_plan = NULL,
                                    seed = NULL, replicate_ids = seq_len(nsim),
                                    rater_contrasts = NULL, interval_level = 0.95,
                                    keep_scores = FALSE, cell_missing = 0, rater_dropout = 0,
                                    allow_partial = FALSE, rater_anchors = NULL,
                                    keep_diagnostics = FALSE,
                                    facet_effects = NULL, step_facet = NULL,
                                    bn_model = NULL, bn_risk = NULL,
                                    rater_panel = c("fixed", "random"), criterion_contrasts = NULL,
                                    mml_fixed_sd = NULL, progress = NULL, bias_target = NULL,
                                    residual_pca = c("none", "facet", "overall", "both"),
                                    se_type = c("model", "sandwich", "cluster_adjusted"),
                                    halo_remedy = c("none", "bundle_sum", "testlet_mml"),
                                    testlet_facets = NULL,
                                    screen_top_k = NULL,
                                    leave_one_out = c("none", "shared", "person"),
                                    screen_targets = NULL) {
  leave_one_out <- match.arg(leave_one_out)
  residual_pca <- match.arg(residual_pca)
  se_type <- match.arg(se_type)
  halo_remedy <- match.arg(halo_remedy)
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  person_anchors <- comparison$person_anchors
  if (missing(rater_contrasts)) rater_contrasts <- comparison$rater_contrasts
  rater_panel <- match.arg(rater_panel)
  if (!is.logical(keep_scores) || length(keep_scores) != 1L || is.na(keep_scores))
    stop("`keep_scores` must be TRUE or FALSE.", call. = FALSE)
  for (prob in list(cell_missing, rater_dropout))
    if (!is.numeric(prob) || length(prob) != 1L || !is.finite(prob) || prob < 0 || prob > 1)
      stop("Missingness probabilities must be in [0, 1].", call. = FALSE)
  if ((cell_missing > 0 || rater_dropout > 0) && is.null(seed))
    stop("An explicit seed is required for reproducible missingness.", call. = FALSE)
  if ((!is.null(bn_model) || !is.null(bn_risk)) && is.null(seed))
    stop("An explicit seed is required for reproducible Bayesian network simulation.", call. = FALSE)
  if (rater_panel == "random" && is.null(seed))
    stop("An explicit seed is required for random rater-panel simulation.", call. = FALSE)
  if (rater_panel == "random" && !is.null(rater_anchors))
    stop("`rater_anchors` cannot be combined with `rater_panel = 'random'`.", call. = FALSE)
  if (!is.null(bn_model) && !inherits(bn_model, "mfrmplanr_bn_generator"))
    stop("`bn_model` must be created with bn_generating_model().", call. = FALSE)
  if (!is.null(bn_risk) && !inherits(bn_risk, "mfrmplanr_bn_risk"))
    stop("`bn_risk` must be created with bn_operational_risk().", call. = FALSE)
  if (!is.logical(allow_partial) || length(allow_partial) != 1L || is.na(allow_partial))
    stop("`allow_partial` must be TRUE or FALSE.", call. = FALSE)
  if (!is.logical(keep_diagnostics) || length(keep_diagnostics) != 1L || is.na(keep_diagnostics))
    stop("`keep_diagnostics` must be TRUE or FALSE.", call. = FALSE)
  keep_diagnostics <- keep_diagnostics || residual_pca != "none"

  model <- match.arg(model)
  methods <- if (missing(method)) {
    if (length(person_anchors)) "JML" else "MML"
  } else {
    if (!is.character(method) || !length(method) || anyNA(method)) {
      stop("`method` must name one or more supported estimators.", call. = FALSE)
    }
    unique(vapply(method, match.arg, character(1),
                  choices = c("MML", "JML", "CML", "JML_jeffreys")))
  }
  if (length(person_anchors)) {
    if (any(methods != "JML") || halo_remedy != "none")
      stop("Fixed script abilities require ordinary RSM/PCM JML on the original rating scale.", call. = FALSE)
  }
  if (se_type == "sandwich" && !all(methods == "MML")) {
    stop("`se_type = 'sandwich'` requires `method = 'MML'`; use `se_type = 'cluster_adjusted'` for CML or JML.",
         call. = FALSE)
  }
  if (!is.null(testlet_facets) && halo_remedy != "testlet_mml") {
    stop("Supply `testlet_facets` only when `halo_remedy = 'testlet_mml'`.", call. = FALSE)
  }
  if (halo_remedy == "bundle_sum") {
    if (!"Criterion" %in% comparison$context_facets) {
      stop("`halo_remedy = 'bundle_sum'` requires a 'Criterion' facet in candidate designs.", call. = FALSE)
    }
    if (!is.null(criterion_contrasts) || !is.null(bias_target) || identical(step_facet, "Criterion")) {
      stop("`halo_remedy = 'bundle_sum'` collapses 'Criterion' into a performance sum score and cannot be combined with `criterion_contrasts`, `bias_target`, or `step_facet = 'Criterion'`.",
           call. = FALSE)
    }
  }
  if (halo_remedy == "testlet_mml") {
    if (!("MML" %in% methods)) {
      stop("`halo_remedy = 'testlet_mml'` requires `'MML'` in `method`.", call. = FALSE)
    }
  }
  if (!is.null(screen_targets)) {
    valid <- c("min_usable_rate", "min_person_r2", "max_person_rmse", "max_rater_rmse", "contrast_tolerance")
    if (is.null(screen_top_k) || !is.list(screen_targets) || is.null(names(screen_targets)) ||
        anyDuplicated(names(screen_targets)) || !all(names(screen_targets) %in% valid))
      stop("Use a named list of screening thresholds with `screen_top_k`.", call. = FALSE)
  }
  analytical_screen <- NULL
  if (!is.null(screen_top_k)) {
    if (!whole_number(screen_top_k) || screen_top_k < 1L) {
      stop("`screen_top_k` must be NULL or a positive whole number.", call. = FALSE)
    }
    analytical_screen <- do.call(screen_candidate_designs, c(list(
      comparison = comparison,
      thresholds = thresholds,
      rater_severity = rater_severity,
      criterion_difficulty = criterion_difficulty,
      facet_effects = facet_effects,
      step_facet = step_facet,
      ability_mean = ability_mean,
      ability_sd = ability_sd,
      rating_min = rating_min,
      model = model,
      method = methods,
      rater_anchors = rater_anchors,
      rater_contrasts = rater_contrasts,
      criterion_contrasts = criterion_contrasts,
      bias_target = bias_target,
      interval_level = interval_level,
      top_k = as.integer(screen_top_k)
    ), screen_targets))
    analytical_screen$candidates <- comparison
    comparison <- analytical_screen$filtered_comparison
    filt_comb <- do.call(rbind, unname(comparison$designs))
    if (!is.null(names(ability_mean)) && all(unique(filt_comb$Person) %in% names(ability_mean))) {
      ability_mean <- ability_mean[unique(filt_comb$Person)]
    }
    if (!is.null(names(rater_severity)) && all(unique(filt_comb$Rater) %in% names(rater_severity))) {
      rater_severity <- rater_severity[unique(filt_comb$Rater)]
    }
  }
  multi_method <- length(methods) > 1L
  person_score <- match.arg(person_score)
  population_explicit <- !missing(mml_population)
  mml_population <- match.arg(mml_population)
  if (!("MML" %in% methods) && population_explicit) {
    stop("`mml_population` applies only to MML calibration.", call. = FALSE)
  }
  if (!is.null(mml_fixed_sd)) {
    if (!("MML" %in% methods) || !mml_population %in% c("estimate_mean", "fixed_normal"))
      stop("Supply `mml_fixed_sd` with MML and 'estimate_mean' or 'fixed_normal'.", call. = FALSE)
    if (!is.numeric(mml_fixed_sd) || length(mml_fixed_sd) != 1L || !is.null(dim(mml_fixed_sd)) ||
        !is.finite(mml_fixed_sd) || mml_fixed_sd <= 0)
      stop("`mml_fixed_sd` must be a positive finite SD in logits.", call. = FALSE)
  }
  if (!is.null(progress) && !is.function(progress)) stop("`progress` must be a function.", call. = FALSE)
  population <- mml_fit_population(mml_population, mml_fixed_sd)
  if (!is.numeric(ability_mean) || !is.null(dim(ability_mean)) || !length(ability_mean) || any(!is.finite(ability_mean))) {
    stop("`ability_mean` must be a finite scalar or named numeric vector per Person.", call. = FALSE)
  }
  for (m_i in methods) {
    if ((m_i %in% c("JML", "JML_jeffreys") && person_score != "auto") ||
        (m_i == "CML" && person_score == "EAP")) {
      stop("This calibration method does not support the requested person scoring.",
           call. = FALSE)
    }
    if (m_i == "MML" && halo_remedy == "testlet_mml" && person_score == "WLE") {
      stop("`halo_remedy = 'testlet_mml'` scores examinees via posterior EAP (`person_score = 'auto'` or `'EAP'`).",
           call. = FALSE)
    }
  }
  resolve_score_method <- function(m_i) {
    if (m_i == "MML") {
      if (person_score == "auto") "EAP" else person_score
    } else if (m_i == "CML") "WLE" else m_i
  }

  if (!whole_number(nsim) || nsim < 1 || nsim > .Machine$integer.max) {
    stop("`nsim` must be a positive whole number.", call. = FALSE)
  }
  if (!is.null(seed) && (!whole_number(seed) || seed < 0 || seed > .Machine$integer.max)) {
    stop("`seed` must be NULL or a nonnegative integer within R's integer range.", call. = FALSE)
  }
  if (!is.numeric(replicate_ids) || !is.null(dim(replicate_ids)) ||
      length(replicate_ids) != nsim || any(!is.finite(replicate_ids)) ||
      any(replicate_ids < 1 | replicate_ids > .Machine$integer.max |
          replicate_ids != trunc(replicate_ids)) || anyDuplicated(replicate_ids)) {
    stop("`replicate_ids` must contain nsim distinct positive integers.", call. = FALSE)
  }
  replicate_ids <- as.integer(replicate_ids)
  if (is.null(seed) && !identical(replicate_ids, seq_len(nsim))) {
    stop("Explicit `seed` is required for nondefault `replicate_ids`.", call. = FALSE)
  }
  if (!is.numeric(ability_sd) || length(ability_sd) != 1L ||
      !is.finite(ability_sd) || ability_sd <= 0) {
    stop("`ability_sd` must be a positive finite number.", call. = FALSE)
  }
  for (arg in c("batch_size", "threads")) {
    value <- get(arg, inherits = FALSE)
    if (!whole_number(value) || value < 1 || value > .Machine$integer.max) {
      stop("`", arg, "` must be a positive whole number.", call. = FALSE)
    }
  }
  if (!is.numeric(interval_level) || length(interval_level) != 1L ||
      !is.finite(interval_level) || interval_level <= 0 || interval_level >= 1)
    stop("`interval_level` must be a finite number strictly between zero and one.", call. = FALSE)

  # Canonical ID order makes random draws and fitted level order independent
  # of candidate order and the order of input rows.
  designs <- lapply(comparison$designs, function(d) {
    d <- d[do.call(order, c(d, list(method = "radix"))), , drop = FALSE]
    rownames(d) <- NULL
    d
  })
  context_facets <- setdiff(names(designs[[1L]]), c("Person", "Rater"))
  all_nonperson_facets <- c("Rater", context_facets)
  resolved_testlet_facets <- NULL
  if (halo_remedy == "testlet_mml") {
    resolved_testlet_facets <- if (!is.null(testlet_facets)) {
      if (!is.character(testlet_facets) || length(testlet_facets) < 1L || length(testlet_facets) > 2L ||
          anyNA(testlet_facets) || anyDuplicated(testlet_facets) ||
          !all(testlet_facets %in% all_nonperson_facets)) {
        stop("`testlet_facets` must name 1 or 2 distinct non-person facets (",
             paste(all_nonperson_facets, collapse = ", "), ").", call. = FALSE)
      }
      testlet_facets
    } else if (!is.null(bn_model) && isTRUE((bn_model$spec$task_sd %||% 0) > 0) &&
               bn_model$spec$task_facet %in% context_facets) {
      c(bn_model$spec$task_facet, "Rater")
    } else {
      "Rater"
    }
    if (!length(setdiff(all_nonperson_facets, resolved_testlet_facets))) {
      stop("`halo_remedy = 'testlet_mml'` requires repeated ratings within each testlet block (e.g., a 'Criterion' facet).",
           call. = FALSE)
    }
  }
  testlet_pop <- testlet_population(mml_population, population)
  combined <- do.call(rbind, unname(designs))
  if (!is.null(bias_target)) validate_bias_target(bias_target, combined)
  people <- sort(unique(combined$Person), method = "radix")
  if (length(ability_mean) == 1L && is.null(names(ability_mean))) {
    ability_mean_vec <- stats::setNames(rep(as.numeric(ability_mean), length(people)), people)
    scalar_ability_mean <- TRUE
  } else {
    check_effects(ability_mean, people, "ability_mean")
    ability_mean_vec <- ability_mean[people]
    scalar_ability_mean <- max(abs(ability_mean_vec - mean(ability_mean_vec))) < 1e-12
  }
  all_raters <- sort(unique(combined$Rater), method = "radix")

  if (rater_panel == "random" && is.numeric(rater_severity) &&
      length(rater_severity) == 1L && is.null(names(rater_severity))) {
    if (!is.finite(rater_severity) || rater_severity <= 0) {
      stop("Scalar `rater_severity` (SD for `rater_panel = 'random'`) must be a positive finite number.",
           call. = FALSE)
    }
    rater_mean_gen <- 0
    rater_sd_gen <- as.numeric(rater_severity)
    rater_severity <- stats::setNames(rep(0, length(all_raters)), all_raters)
  } else {
    check_effects(rater_severity, unique(combined$Rater), "rater_severity")
    if (rater_panel == "random") {
      if (length(rater_severity) < 2L || stats::sd(rater_severity) <= 0) {
        stop("`rater_panel = 'random'` requires positive variance in `rater_severity` (or a positive scalar SD).",
             call. = FALSE)
      }
      rater_mean_gen <- mean(rater_severity)
      rater_sd_gen <- stats::sd(rater_severity)
    } else {
      rater_mean_gen <- 0
      rater_sd_gen <- NULL
    }
  }
  resolved_context_effects <- resolve_facet_effects(
    context_facets = context_facets,
    criterion_difficulty = criterion_difficulty,
    facet_effects = facet_effects,
    combined = combined
  )
  all_facet_effects <- c(list(Rater = rater_severity), resolved_context_effects)

  valid_steps <- function(x) is.numeric(x) && is.null(dim(x)) &&
    length(x) > 0L && all(is.finite(x))
  shared_steps <- model == "RSM"
  if (shared_steps) {
    if (!is.null(step_facet)) {
      stop("`step_facet` applies only to PCM.", call. = FALSE)
    }
    if (!valid_steps(thresholds)) {
      stop("RSM `thresholds` must be a finite numeric vector.", call. = FALSE)
    }
    resolved_step_facet <- NULL
    if (identical(context_facets, "Criterion")) {
      criteria_sorted <- sort(unique(combined$Criterion), method = "radix")
      steps <- stats::setNames(rep(list(thresholds), length(criteria_sorted)), criteria_sorted)
    } else {
      steps <- list(.shared = thresholds)
    }
  } else {
    resolved_step_facet <- if (!is.null(step_facet)) {
      if (!is.character(step_facet) || length(step_facet) != 1L ||
          !step_facet %in% all_nonperson_facets) {
        stop("`step_facet` must name one of the non-person facets (",
             paste(all_nonperson_facets, collapse = ", "), ").", call. = FALSE)
      }
      step_facet
    } else if ("Criterion" %in% context_facets) {
      "Criterion"
    } else if (length(context_facets)) {
      context_facets[1L]
    } else {
      "Rater"
    }
    step_owners <- sort(unique(combined[[resolved_step_facet]]), method = "radix")
    if (!is.list(thresholds) || is.null(names(thresholds)) ||
        anyDuplicated(names(thresholds)) || !setequal(names(thresholds), step_owners) ||
        !all(vapply(thresholds, valid_steps, logical(1))) ||
        length(unique(lengths(thresholds))) != 1L) {
      stop("PCM `thresholds` must be a named list with equally many finite steps for every ",
           resolved_step_facet, " level.", call. = FALSE)
    }
    steps <- thresholds[step_owners]
  }
  n_steps <- length(steps[[1L]])
  if (!whole_number(rating_min) || rating_min < -.Machine$integer.max ||
      as.double(rating_min) + n_steps > .Machine$integer.max) {
    stop("`rating_min` and the implied maximum must be representable integers.",
         call. = FALSE)
  }
  rating_max <- rating_min + n_steps

  if (!is.null(reference_plan)) {
    reference_plan <- validate_reference_plan(reference_plan, designs, facets = all_nonperson_facets)
  }
  rater_contrasts <- validate_rater_contrasts(rater_contrasts, designs)
  criterion_contrasts <- validate_rater_contrasts(criterion_contrasts, designs, "Criterion")
  contrasts <- c(rater_contrasts, criterion_contrasts)
  if (leave_one_out != "none") {
    if (!length(contrasts))
      stop("Specify rater_contrasts or criterion_contrasts for leave_one_out.", call. = FALSE)
    if (!all(methods %in% c("CML","JML","MML")) || se_type != "model" || halo_remedy != "none")
      stop("Deletion checks require ordinary CML, JML or MML, model SEs and halo_remedy = 'none'.", call. = FALSE)
  }
  if (anyDuplicated(names(contrasts))) stop("Give every contrast a distinct name across facets.", call. = FALSE)
  contrast_facets <- stats::setNames(c(rep("Rater", length(rater_contrasts)),
                                      rep("Criterion", length(criterion_contrasts))), names(contrasts))
  step_means <- vapply(steps, mean, numeric(1))
  location_truth <- function(facet, effects) {
    if (identical(facet, resolved_step_facet)) effects + step_means[names(effects)] else effects
  }
  anchor_offset <- 0
  contrast_truth <- function(label, severities) {
    f <- contrast_facets[[label]]
    w <- contrasts[[label]]
    effect <- if (f == "Rater") severities else all_facet_effects[[f]]
    sum(w * location_truth(f, effect)[names(w)])
  }
  if (!is.null(rater_anchors)) {
    if (!is.numeric(rater_anchors) || !is.null(dim(rater_anchors)) || !length(rater_anchors) ||
        any(!is.finite(rater_anchors)) || is.null(names(rater_anchors)) ||
        anyDuplicated(names(rater_anchors)) || any(!names(rater_anchors) %in% unique(combined$Rater))) {
      stop("`rater_anchors` must give named finite values for one or more planned Rater IDs.",
           call. = FALSE)
    }
    differences <- location_truth("Rater", rater_severity)[names(rater_anchors)] - rater_anchors
    if (length(person_anchors)) {
      anchor_offset <- differences[[1L]]
      if (any(abs(differences - anchor_offset) > 1e-10))
        stop("Rater anchors must preserve generating severity differences on the benchmark scale.", call. = FALSE)
      for (d in designs) {
        if (any(d$Person %in% names(person_anchors)) && any(d$Rater %in% names(rater_anchors)) &&
            abs(anchor_offset + benchmark_rater_offset(d, resolved_context_effects, resolved_step_facet, step_means)) > 1e-10)
          stop("Rater anchors and script abilities must use the same origin after centering the other facets and steps.", call. = FALSE)
      }
    } else if (identical(resolved_step_facet, "Rater")) {
      anchor_offset <- differences[[1L]]
      if (any(abs(differences - anchor_offset) > 1e-10))
        stop("PCM rater anchors must preserve differences between severity plus mean rater step.", call. = FALSE)
    } else if (any(abs(differences) > 1e-10)) {
      stop("Fixed-rater planning currently requires anchors equal to generating severities.",
           call. = FALSE)
    }
    if (!is.null(rater_contrasts)) {
      all_fixed <- vapply(rater_contrasts, function(w) {
        all(names(w)[w != 0] %in% names(rater_anchors))
      }, logical(1))
      if (any(all_fixed)) {
        stop("Fixed-rater planning currently supports RSM/PCM without contrasts restricted to anchored raters.",
             call. = FALSE)
      }
    }
  }
  if (!is.null(bn_model)) {
    validate_bn_against_facets(bn_model, context_facets, combined)
  }

  overview <- comparison$overview
  anchor_names <- names(rater_anchors)
  disconn <- vapply(seq_along(designs), function(j) {
    !audit_is_linked_or_anchored(comparison$audits[[j]]$raters, anchor_names,
      comparison$audits[[j]]$examinees, names(person_anchors))
  }, logical(1))
  incomp <- !allow_partial & overview$IncompleteAssignments != 0L
  # Disconnected panels can support specific differences without a common score scale.
  audit_methods <- if (length(contrasts)) {
    intersect(methods, c("JML", if (se_type == "model" && halo_remedy == "none") c("MML", "CML")))
  }
  eligible <- !incomp & (!disconn | length(audit_methods) > 0L)
  excluded <- ifelse(disconn & incomp, "disconnected_and_incomplete_rubric",
                     ifelse(disconn, "disconnected",
                            ifelse(incomp, "incomplete_rubric", "not_attempted")))

  bias_null <- candidate_observed <- candidate_scores <- dropped <- NULL
  randomization <- NULL
  rng_initial <- NULL
  rater_matrix <- NULL
  if (any(eligible)) {
    if (is.null(seed)) {
      check_normal_rng(RNGkind())
      if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) stats::runif(1L)
      rng_initial <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    }
    unique_cells <- unique(combined)
    unique_cells <- unique_cells[do.call(order, c(unique_cells, list(method = "radix"))), , drop = FALSE]
    rownames(unique_cells) <- NULL
    if (!is.null(bias_target)) {
      target <- unique_cells$Rater == bias_target$rater & unique_cells$Criterion == bias_target$criterion
      target_rows <- which(target)
    }
    levels_map <- lapply(unique_cells, unique)
    key <- function(d) do.call(paste, Map(match, d, levels_map))
    cell_keys <- key(unique_cells)
    cell_index <- lapply(designs, function(d) match(key(d), cell_keys))
    rm(cell_keys)

    ctx_only_severity <- numeric(nrow(unique_cells))
    for (f in context_facets) {
      ctx_only_severity <- ctx_only_severity + resolved_context_effects[[f]][unique_cells[[f]]]
    }
    cell_severity <- rater_severity[unique_cells$Rater] + ctx_only_severity
    steps_mat <- do.call(rbind, steps)
    step_owner_keys <- if (shared_steps) {
      if (identical(context_facets, "Criterion")) unique_cells$Criterion else rep(rownames(steps_mat)[1L], nrow(unique_cells))
    } else {
      unique_cells[[resolved_step_facet]]
    }

    if (!is.null(seed)) {
      is_classic_3f <- identical(context_facets, "Criterion")
      if (is_classic_3f) {
        criteria_sorted <- sort(unique(combined$Criterion), method = "radix")
        ctx_keys <- NULL
        ctx_levels <- NULL
      } else if (!length(context_facets)) {
        criteria_sorted <- NULL
        ctx_keys <- rep(".holistic", nrow(unique_cells))
        ctx_levels <- ".holistic"
      } else {
        criteria_sorted <- NULL
        ctx_df <- unique(unique_cells[context_facets])
        ctx_df <- ctx_df[do.call(order, c(ctx_df, list(method = "radix"))), , drop = FALSE]
        ctx_levels <- do.call(paste, c(ctx_df, list(sep = "\r")))
        ctx_keys <- do.call(paste, c(unique_cells[context_facets], list(sep = "\r")))
      }
      generated <- simulation_stream_draws(
        unique_cells, people, all_raters, criteria_sorted,
        replicate_ids, seed, unname(ability_mean_vec), ability_sd,
        cell_severity, steps_mat, rating_min, cell_missing, rater_dropout,
        context_keys = ctx_keys, context_levels = ctx_levels,
        step_owner_keys = step_owner_keys,
        bn_model = bn_model, bn_risk = bn_risk,
        rater_panel = rater_panel, rater_mean = rater_mean_gen,
        rater_sd = rater_sd_gen, context_severity = ctx_only_severity,
        candidate_rows = cell_index, bias_target = bias_target,
        omit_complete_observed = TRUE, person_anchors = person_anchors
      )
      ability <- generated$ability
      rater_matrix <- generated$rater_matrix
      bias_null <- generated$bias_null
      shifted <- generated$shifted
      scores <- generated$scores
      observed <- generated$observed
      candidate_observed <- generated$candidate_observed
      candidate_scores <- generated$candidate_scores
      dropped <- generated$dropped
      randomization <- generated$randomization
      rm(generated)
    } else {
      ability <- matrix(stats::rnorm(as.double(length(people)) * nsim,
                          mean = rep(unname(ability_mean_vec), times = nsim), sd = ability_sd),
                        nrow = length(people), dimnames = list(people, NULL))
      if (length(person_anchors)) ability[names(person_anchors), ] <- person_anchors
      person_index <- match(unique_cells$Person, people)
      scores <- matrix(0L, nrow(unique_cells), nsim)
      observed <- NULL
      cell_steps <- if (shared_steps) thresholds else steps_mat[step_owner_keys, , drop = FALSE]
      target_steps <- if (!is.null(bias_target)) {
        if (shared_steps) thresholds else steps_mat[step_owner_keys[target], , drop = FALSE]
      }
      if (!is.null(bias_target)) shifted <- matrix(0L, length(target_rows), nsim)
      for (i in seq_len(nsim)) {
        eta <- ability[person_index, i] - cell_severity
        u <- stats::runif(length(eta))
        scores[, i] <- draw_rating_scale(eta, cell_steps, u) + rating_min
        if (!is.null(bias_target)) {
          shifted[, i] <- draw_rating_scale(eta[target] - bias_target$shift, target_steps, u[target]) + rating_min
        }
      }
      rm(cell_steps, target_steps)
    }
  }

  rng_after_generation <- if (any(eligible) && is.null(seed)) get(".Random.seed", envir = .GlobalEnv) else NULL

  fair_truth <- if (!is.null(reference_plan) && any(eligible)) {
    if (rater_panel == "random") {
      ft_mat <- matrix(NA_real_, nrow = length(people), ncol = nsim)
      for (col_i in seq_len(nsim)) {
        eff_i <- c(list(Rater = rater_matrix[, col_i]), resolved_context_effects)
        ft_mat[, col_i] <- true_fair_average(
          ability[, col_i], reference_plan, rater_matrix[, col_i],
          difficulty = criterion_difficulty, steps = steps, rating_min = rating_min,
          facet_effects = eff_i, step_facet = resolved_step_facet
        )
      }
      ft_mat
    } else {
      matrix(
        true_fair_average(
          as.vector(ability), reference_plan, rater_severity,
          difficulty = criterion_difficulty, steps = steps, rating_min = rating_min,
          facet_effects = all_facet_effects, step_facet = resolved_step_facet
        ),
        nrow = length(people)
      )
    }
  } else NULL

  # Expand evaluation tasks across designs and requested methods
  tasks <- list()
  for (j in seq_along(designs)) {
    base_nm <- names(designs)[j]
    for (m_i in methods) {
      task_nm <- if (multi_method) paste0(base_nm, " [", m_i, "]") else base_nm
      tasks[[length(tasks) + 1L]] <- list(
        task_name = task_nm,
        base_name = base_nm,
        design_idx = j,
        method = m_i
      )
    }
  }

  comparison_out <- if (!multi_method) {
    comparison
  } else {
    ov_list <- lapply(tasks, function(tk) {
      row <- overview[tk$design_idx, , drop = FALSE]
      row$BaseDesign <- tk$base_name
      row$Estimator <- tk$method
      row$Design <- tk$task_name
      row
    })
    comp_copy <- comparison
    comp_copy$overview <- do.call(rbind, ov_list)
    rownames(comp_copy$overview) <- NULL
    comp_copy$designs <- stats::setNames(
      lapply(tasks, function(tk) comparison$designs[[tk$design_idx]]),
      vapply(tasks, `[[`, character(1), "task_name")
    )
    comp_copy$audits <- stats::setNames(
      lapply(tasks, function(tk) comparison$audits[[tk$design_idx]]),
      vapply(tasks, `[[`, character(1), "task_name")
    )
    comp_copy
  }

  conditions <- comparison_out$overview
  conditions$MaxRatersPerEssay <- vapply(comparison_out$audits,
                                         function(a) max(a$examinees$Raters), integer(1))
  conditions$GeneratingModel <- if (is.null(bn_model)) model else paste0(model, "+BN")
  conditions$FittedModel <- model
  conditions$Method <- vapply(tasks, `[[`, character(1), "method")
  conditions$ScoreMethod <- vapply(conditions$Method, resolve_score_method, character(1))
  conditions$PopulationMode <- ifelse(conditions$Method == "MML", mml_population, "not_applicable")
  conditions$AssumedPopulationSD <- ifelse(conditions$Method == "MML",
                                            if (is.null(population$sd)) NA_real_ else population$sd, NA_real_)
  conditions$Panel <- if (rater_panel == "random") "random" else if (is.null(rater_anchors)) "fixed" else if (length(rater_anchors) == length(all_raters)) "anchored_all" else "anchored_partial"
  conditions$Missingness <- if (!is.null(bn_risk)) {
    "bn_operational_cascade"
  } else if (cell_missing > 0 || rater_dropout > 0) {
    "independent_cell_and_rater_loss"
  } else {
    "none"
  }
  conditions$CellMissingProbability <- cell_missing
  conditions$RaterDropoutProbability <- rater_dropout
  conditions$AssignmentSource <- "supplied_design"
  task_elig <- vapply(tasks, function(tk) {
    eligible[tk$design_idx] && (!disconn[tk$design_idx] || tk$method %in% audit_methods)
  }, logical(1))
  conditions$ObservedRatingCells <- ifelse(
    task_elig & is.null(bn_risk) & cell_missing == 0 & rater_dropout == 0,
    conditions$RatingCells,
    NA_integer_
  )
  conditions$ReferencePlan <- if (is.null(reference_plan)) "none" else "common"

  n_workers <- resolve_parallel_workers(threads)
  n_elig_tasks <- sum(task_elig)
  cl <- NULL
  if (n_workers > 1L && n_elig_tasks > 0L && nsim > 1L &&
      (nsim >= 4L || n_elig_tasks * as.double(nsim) >= 8)) {
    cl <- tryCatch({
      c_pool <- parallel::makePSOCKcluster(min(n_workers, nsim))
      lp <- .libPaths()
      init_fn <- eval(
        str2lang("function(paths) { .libPaths(paths); loadNamespace('mfrmplanr'); TRUE }"),
        envir = .GlobalEnv
      )
      parallel::clusterCall(c_pool, init_fn, lp)
      c_pool
    }, error = function(e) NULL)
    if (!is.null(cl)) {
      on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
    }
  }

  runs <- lapply(seq_along(tasks), function(t_idx) {
    tk <- tasks[[t_idx]]
    j <- tk$design_idx
    name <- tk$task_name
    method_i <- tk$method
    score_method_i <- resolve_score_method(method_i)
    pop_mode_i <- if (method_i == "MML") mml_population else "not_applicable"
    design <- designs[[j]]
    design_people <- sort(unique(design$Person), method = "radix")
    design_person_idx <- match(design_people, people)
    design_raters <- unique(design$Rater)
    elig_j <- task_elig[t_idx]
    audit_contrasts <- method_i %in% audit_methods
    excl_j <- excluded[j]

    results <- data.frame(
      Design = name, Replicate = replicate_ids,
      ObservedRatingCells = NA_integer_, ObservedPersons = NA_integer_,
      DroppedRaters = NA_integer_, ObservedRaters = NA_integer_, ObservedComponents = NA_integer_,
      Attempted = elig_j, Converged = NA, Iterations = NA_integer_,
      InferenceReady = NA, MissingCategories = NA_integer_,
      MissingStepCategories = NA_integer_, ScoreMethod = score_method_i,
      TruthLocationShift = NA_real_,
      PopulationMode = pop_mode_i, AssumedPopulationSD = conditions$AssumedPopulationSD[t_idx],
      TruthPopulationMean = NA_real_, TruthPopulationSD = ability_sd,
      TruthWithinPersonSD = ability_sd,
      FixedPopulationMatchesTruth = NA,
      PopulationMean = NA_real_, PopulationSD = NA_real_,
      TestletVariance1 = NA_real_, TestletVariance2 = NA_real_,
      PersonsPlanned = sum(!design_people %in% names(person_anchors)), RatersPlanned = length(design_raters),
      PersonsFinite = NA_integer_, RatersFinite = NA_integer_,
      PersonsEvaluated = 0L, RatersEvaluated = 0L,
      PartialPersonRMSE = NA_real_, RaterUsable = NA,
      PersonStatus = "not_attempted", RaterStatus = "not_attempted",
      Usable = NA, Status = excl_j, FailedStage = NA_character_,
      Reason = "", PersonRMSE = NA_real_, RaterRMSE = NA_real_,
      PersonR2 = NA_real_, PartialPersonR2 = NA_real_, ScaleRatio = NA_real_,
      stringsAsFactors = FALSE
    )
    if (halo_remedy == "testlet_mml") {
      results$TestletBatchStart <- NA_integer_
      results$QuadratureVerified <- results$QuadratureStable <- NA
    }
    if (multi_method) {
      results$BaseDesign <- tk$base_name
      results$Estimator <- method_i
    }

    if (!is.null(reference_plan)) {
      results$FairEvaluated <- 0L
      results$FairRMSE <- results$FairBias <- results$PartialFairRMSE <- NA_real_
      results$FairIntervalsEvaluated <- results$FairIntervalsCovered <- 0L
      results$FairCoverage <- results$FairMeanWidth <- NA_real_
      results$FairStatus <- "not_attempted"
      results$FairReason <- ""
    }

    compute_location_shift <- function(obs_rows_df, active_anchors, r_sev_vec = rater_severity) {
      if (any(obs_rows_df$Person %in% names(person_anchors))) return(0)
      r_shift <- if (length(active_anchors) > 0L) anchor_offset else mean(r_sev_vec[unique(obs_rows_df$Rater)])
      ctx_shift <- sum(vapply(context_facets, function(f) {
        mean(resolved_context_effects[[f]][unique(obs_rows_df[[f]])])
      }, numeric(1)))
      if (identical(resolved_step_facet, "Rater") && length(active_anchors))
        return(ctx_shift + anchor_offset)
      st_shift <- if (shared_steps) {
        mean(thresholds)
      } else {
        obs_owners <- unique(obs_rows_df[[resolved_step_facet]])
        mean(step_means[obs_owners])
      }
      r_shift + ctx_shift + st_shift
    }

    marginal_ab_sd <- function(means_vec) {
      if (!length(means_vec)) return(NA_real_)
      sqrt(ability_sd^2 + mean((means_vec - mean(means_vec))^2))
    }
    planned_active_anchors <- intersect(names(rater_anchors), design_raters)
    truth_shift <- if (rater_panel == "random") NA_real_ else compute_location_shift(design, planned_active_anchors)
    design_ab_means <- ability_mean_vec[setdiff(design_people, names(person_anchors))]
    design_ab_homo <- length(design_ab_means) > 0L && max(abs(design_ab_means - mean(design_ab_means))) < 1e-12
    if (length(person_anchors)) results$BenchmarkScripts <- length(intersect(design_people, names(person_anchors)))
    results$TruthLocationShift <- truth_shift
    results$TruthPopulationMean <- if (rater_panel == "random" || !length(design_ab_means)) NA_real_ else mean(design_ab_means) - truth_shift
    results$TruthPopulationSD <- marginal_ab_sd(design_ab_means)
    if (!length(design_ab_means)) results$TruthWithinPersonSD <- NA_real_
    if (pop_mode_i %in% c("fixed_standard_normal", "fixed_normal") && rater_panel != "random") {
      results$FixedPopulationMatchesTruth <- design_ab_homo &&
        abs(mean(design_ab_means) - truth_shift) < 1e-10 &&
        abs(ability_sd - population$sd) < 1e-10
    }

    intervals <- if (length(contrasts)) {
      tb <- expand.grid(Contrast = names(contrasts), Replicate = replicate_ids,
                        stringsAsFactors = FALSE)
      tb$Design <- name
      tb$Facet <- unname(contrast_facets[tb$Contrast])
      tb$Truth <- vapply(tb$Contrast, contrast_truth, numeric(1), severities = rater_severity)
      if (rater_panel == "random") {
        for (label in names(rater_contrasts)) {
          tb$Truth[tb$Contrast == label] <- if (is.null(rater_matrix)) NA_real_ else
            apply(rater_matrix, 2L, function(severities) contrast_truth(label, severities))
        }
      }
      tb$IntervalBasis <- if (se_type == "sandwich") "sandwich_covariance" else
        if (se_type == "cluster_adjusted") "cluster_adjusted_covariance" else
        if (audit_contrasts) paste0("target_specific_", method_i) else
        if (method_i == "JML") "legacy_JML_covariance_only" else "model_covariance"
      tb$Converged <- FALSE
      tb$Level <- interval_level
      tb$Attempted <- elig_j
      tb$Estimate <- tb$SE <- tb$Lower <- tb$Upper <- NA_real_
      tb$Covered <- NA; tb$Provided <- FALSE
      tb$Status <- if (elig_j) "fit_error" else excl_j
      tb$Reason <- ""
      planned_sh <- vapply(names(contrasts), function(cn) {
        contrast_shared_persons(design, contrast_facets[[cn]], contrasts[[cn]])
      }, integer(1))
      tb$SharedPersons <- unname(planned_sh[tb$Contrast])
      tb$JMLInformativeSharedPersons <- NA_integer_
      tb$WithinPersonSupport <- NA
      tb$ComparedPersons <- NA_integer_
      tb$LinkBasis <- NA_character_
      tb
    } else NULL

    saved_scores <- if (keep_scores) {
      tb <- expand.grid(Person = design_people, Replicate = replicate_ids, stringsAsFactors = FALSE)
      tb$Design <- name
      tb$Truth <- if (any(eligible)) as.vector(ability[design_person_idx, , drop = FALSE]) else NA_real_
      if (length(person_anchors)) tb$FixedAbility <- tb$Person %in% names(person_anchors)
      tb$Estimate <- NA_real_
      tb$Status <- if (elig_j) "fit_error" else excl_j
      if (!is.null(reference_plan)) {
        tb$FairTruth <- if (any(eligible)) as.vector(fair_truth[design_person_idx, , drop = FALSE]) else NA_real_
        tb$FairEstimate <- NA_real_
        tb$FairStatus <- tb$Status
      }
      tb
    } else NULL

    pca_plan <- list()
    if (residual_pca %in% c("facet", "both"))
      pca_plan <- lapply(design[all_nonperson_facets], function(x) unique(as.character(x)))
    if (residual_pca %in% c("overall", "both")) {
      combinations <- unique(design[all_nonperson_facets])
      pca_plan <- c(pca_plan, list(do.call(paste, c(combinations, sep = "_"))))
      names(pca_plan)[length(pca_plan)] <- ""
    }
    diagnostics <- if (keep_diagnostics) lapply(replicate_ids, function(id)
      simulation_diagnostics(NULL, design, name, id, if (elig_j) "fit_error" else excl_j, residual_pca, pca_plan)) else NULL

    bias_runs <- NULL
    if (!is.null(bias_target)) {
      family <- unique(design[c("Rater", "Criterion")])
      target_design <- design$Rater == bias_target$rater & design$Criterion == bias_target$criterion
      bias_runs <- data.frame(Design = name, Replicate = replicate_ids,
        FamilyCells = nrow(family), TargetRatings = sum(target_design),
        TargetPersons = length(unique(design$Person[target_design])),
        ObservedTargetRatings = NA_integer_, NullStatus = excl_j, ShiftedStatus = excl_j,
        NullMinP = NA_real_, NullMinHolm = NA_real_, TargetP = NA_real_, TargetHolm = NA_real_)
    }
    report <- function(n, stage) {
      if (!is.null(progress)) progress((t_idx - 1) * nsim + n, length(tasks) * as.double(nsim),
                                       paste(tk$base_name, method_i, stage, sep = " / "))
    }
    if (!elig_j) {
      report(nsim, "excluded")
      return(list(metrics = results, intervals = intervals,
                  scores = saved_scores, diagnostics = diagnostics, bias = bias_runs))
    }

    design_scores <- if (is.null(candidate_scores)) scores[cell_index[[j]], , drop = FALSE] else candidate_scores[[j]]
    design_observed <- if (!is.null(candidate_observed)) {
      candidate_observed[[j]]
    } else if (!is.null(observed)) {
      observed[cell_index[[j]], , drop = FALSE]
    } else {
      NULL
    }
    all_complete <- is.null(design_observed)
    shift_rows <- if (!is.null(bias_target)) match(cell_index[[j]][target_design], target_rows) else NULL
    family_target_row <- if (!is.null(bias_target)) {
      which(family$Rater == bias_target$rater & family$Criterion == bias_target$criterion)
    } else NULL
    results$DroppedRaters <- if (is.null(dropped)) 0L else dropped[j, ]
    if (all_complete) {
      results$ObservedRatingCells <- nrow(design)
      results$ObservedPersons <- length(design_people)
      results$ObservedRaters <- length(design_raters)
      results$ObservedComponents <- overview$Components[j]
    }

    planned_anchor_df <- planning_anchor_table(design, person_anchors, rater_anchors)
    step_groups <- if (!shared_steps) split(seq_len(nrow(design)), design[[resolved_step_facet]]) else NULL
    cml_bridge_pre <- if (all_complete && method_i == "CML" && length(contrasts)) {
      list(
        obs_raters = design_raters,
        nr = length(design_raters),
        r_int = match(design$Rater, design_raters),
        by_p = split(seq_len(nrow(design)), design$Person)
      )
    } else NULL

    task_ctx <- list(
      design = design, name = name,
      all_nonperson_facets = all_nonperson_facets,
      context_facets = context_facets,
      resolved_context_effects = resolved_context_effects,
      model = model, method_i = method_i, person_score = person_score,
      resolved_step_facet = resolved_step_facet,
      population = population, pop_mode_i = pop_mode_i,
      rating_min = rating_min, rating_max = rating_max,
      n_steps = n_steps, shared_steps = shared_steps,
      thresholds = thresholds, step_means = step_means, step_groups = step_groups,
      inner_threads = if (is.null(cl)) n_workers else 1L,
      design_people = design_people, design_raters = design_raters,
      rater_anchors = rater_anchors, person_anchors = person_anchors,
      planned_active_anchors = planned_active_anchors,
      planned_anchor_df = planned_anchor_df,
      anchor_offset = anchor_offset,
      overview_comp = overview$Components[j],
      is_linked_plan = !disconn[j],
      audit_contrasts = audit_contrasts,
      leave_one_out = leave_one_out,
      rater_panel = rater_panel, rater_severity = rater_severity,
      ability_mean_vec = ability_mean_vec, ability_sd = ability_sd,
      all_complete = all_complete,
      truth_shift = truth_shift,
      bias_target = bias_target, family = family,
      target_design = if (!is.null(bias_target)) target_design else NULL,
      family_target_row = family_target_row,
      contrasts = contrasts, contrast_facets = contrast_facets,
      interval_level = interval_level,
      se_type = se_type,
      halo_remedy = halo_remedy,
      resolved_testlet_facets = resolved_testlet_facets,
      testlet_pop = testlet_pop,
      cml_bridge_pre = cml_bridge_pre,
      reference_plan = reference_plan,
      keep_scores = keep_scores, keep_diagnostics = keep_diagnostics,
      residual_pca = residual_pca, pca_plan = pca_plan
    )

    n_dp <- length(design_people)
    n_ct <- length(contrasts)
    build_payload <- function(indices) {
      ci_rows <- if (n_ct > 0L) as.vector(outer(seq_len(n_ct), (indices - 1L) * n_ct, "+")) else integer()
      sc_rows <- if (keep_scores) as.vector(outer(seq_len(n_dp), (indices - 1L) * n_dp, "+")) else integer()
      list(
        indices = indices,
        replicate_ids = replicate_ids[indices],
        score_batch = design_scores[, indices, drop = FALSE],
        obs_batch = if (!all_complete) design_observed[, indices, drop = FALSE] else NULL,
        ability_batch = ability[design_person_idx, indices, drop = FALSE],
        rater_batch = if (rater_panel == "random") rater_matrix[, indices, drop = FALSE] else NULL,
        null_batch = if (!is.null(bias_target) && !is.null(bias_null)) {
          bias_null[cell_index[[j]], indices, drop = FALSE]
        } else NULL,
        shifted_sub = if (!is.null(bias_target)) shifted[shift_rows, indices, drop = FALSE] else NULL,
        fair_truth_batch = if (!is.null(reference_plan)) {
          fair_truth[design_person_idx, indices, drop = FALSE]
        } else NULL,
        results = results[indices, , drop = FALSE],
        intervals = if (!is.null(intervals)) intervals[ci_rows, , drop = FALSE] else NULL,
        scores = if (keep_scores) saved_scores[sc_rows, , drop = FALSE] else NULL,
        bias = if (!is.null(bias_runs)) bias_runs[indices, , drop = FALSE] else NULL
      )
    }

    report(0L, "fitting")
    chunk_outs <- list()
    if (!is.null(cl) && nsim > 1L) {
      set_ctx_fn <- eval(
        str2lang("function(ctx) asNamespace('mfrmplanr')$set_worker_task_ctx(ctx)"),
        envir = .GlobalEnv
      )
      clear_ctx_fn <- eval(
        str2lang("function() asNamespace('mfrmplanr')$clear_worker_task_ctx()"),
        envir = .GlobalEnv
      )
      exec_chunk_fn <- eval(
        str2lang("function(payload) asNamespace('mfrmplanr')$run_worker_chunk(payload)"),
        envir = .GlobalEnv
      )

      parallel::clusterCall(cl, set_ctx_fn, task_ctx)
      on.exit(try(parallel::clusterCall(cl, clear_ctx_fn), silent = TRUE), add = TRUE)
      n_cl <- length(cl)
      wave_sz <- if (is.null(progress)) nsim else max(as.double(batch_size) * n_cl, n_cl)
      for (w_start in seq.int(1L, nsim, by = wave_sz)) {
        w_idx <- seq.int(w_start, min(nsim, w_start + wave_sz - 1))
        if (!is.null(bias_target)) report(w_start - 1L, "screening the null and shifted cell")
        n_sub <- min(length(w_idx), n_cl)
        sub_list <- if (n_sub <= 1L) list(w_idx) else {
          lapply(parallel::splitIndices(length(w_idx), n_sub), function(k) w_idx[k])
        }
        payloads <- lapply(sub_list, build_payload)
        w_res <- parallel::parLapply(cl, payloads, exec_chunk_fn)
        chunk_outs <- c(chunk_outs, w_res)
        report(max(w_idx), "processed")
      }
      try(parallel::clusterCall(cl, clear_ctx_fn), silent = TRUE)
    } else {
      step_sz <- if (is.null(progress)) max(batch_size, 32L) else batch_size
      for (start in seq.int(1L, nsim, by = step_sz)) {
        indices <- seq.int(start, min(nsim, start + as.double(step_sz) - 1))
        chunk_outs[[length(chunk_outs) + 1L]] <- run_simulation_chunk(
          task_ctx,
          build_payload(indices),
          report_stage = function(st) report(start - 1L, st)
        )
        report(max(indices), "processed")
      }
    }

    list(
      metrics = fast_rbind_dfs(lapply(chunk_outs, `[[`, "results")),
      influence = if (leave_one_out != "none") fast_rbind_dfs(lapply(chunk_outs, `[[`, "influence")) else NULL,
      intervals = if (!is.null(intervals)) fast_rbind_dfs(lapply(chunk_outs, `[[`, "intervals")) else NULL,
      scores = if (keep_scores) fast_rbind_dfs(lapply(chunk_outs, `[[`, "scores")) else NULL,
      diagnostics = if (keep_diagnostics) unlist(lapply(chunk_outs, `[[`, "diagnostics"), recursive = FALSE) else NULL,
      bias = if (!is.null(bias_runs)) fast_rbind_dfs(lapply(chunk_outs, `[[`, "bias")) else NULL
    )
  })

  rm(list = intersect(c("scores", "observed", "bias_null", "shifted", "candidate_scores",
                        "candidate_observed", "ability", "fair_truth"), ls()))

  diagnostic_results <- if (keep_diagnostics) {
    entries <- unlist(lapply(runs, `[[`, "diagnostics"), recursive = FALSE)
    tables <- list(measures = fast_rbind_dfs(lapply(entries, `[[`, "measures")),
                   reliability = fast_rbind_dfs(lapply(entries, `[[`, "reliability")))
    if (length(entries) && residual_pca != "none")
      tables$residual_pca <- fast_rbind_dfs(lapply(entries, `[[`, "residual_pca"))
    tables
  } else NULL
  score_results <- fast_rbind_dfs(lapply(runs, `[[`, "scores"))
  contrast_intervals <- fast_rbind_dfs(lapply(runs, `[[`, "intervals"))
  bias_results <- fast_rbind_dfs(lapply(runs, `[[`, "bias"))
  if (leave_one_out != "none")
    influence <- fast_rbind_dfs(lapply(runs, `[[`, "influence"))
  runs <- lapply(runs, `[[`, "metrics")
  summaries <- fast_rbind_dfs(lapply(runs, summarize_rating_simulation))
  if (multi_method) {
    summaries$BaseDesign <- vapply(tasks, `[[`, character(1), "base_name")
    summaries$Estimator <- vapply(tasks, `[[`, character(1), "method")
  }
  if (!is.null(reference_plan)) summaries <- cbind(summaries,
    do.call(rbind, lapply(runs, summarize_fair_simulation)))
  fair_pairs <- if (!is.null(reference_plan) && length(runs) > 1L) do.call(rbind, lapply(runs[-1L], function(run) {
    delta <- run$FairRMSE - runs[[1L]]$FairRMSE
    data.frame(Design = run$Design[1L], Reference = runs[[1L]]$Design[1L],
               MatchedReplicates = sum(is.finite(delta)),
               MeanDifference = finite_mean(delta), MCSE = mcse(delta),
               stringsAsFactors = FALSE)
  })) else NULL
  pairs <- if (length(runs) > 1L) lapply(runs[-1L], function(run) {
    delta <- run$PersonRMSE - runs[[1L]]$PersonRMSE
    data.frame(Design = run$Design[1L], Reference = runs[[1L]]$Design[1L],
               MatchedReplicates = sum(is.finite(delta)),
               MeanDifference = finite_mean(delta), MCSE = mcse(delta),
               stringsAsFactors = FALSE)
  }) else list()

  settings_out <- list(
    model = model,
    method = if (multi_method) methods else methods[1L],
    person_score = if (multi_method) person_score else resolve_score_method(methods[1L]),
    thresholds = thresholds,
    rater_severity = rater_severity,
    criterion_difficulty = criterion_difficulty,
    facet_effects = resolved_context_effects,
    step_facet = resolved_step_facet,
    ability_sd = ability_sd, ability_mean = ability_mean,
    mml_population = if ("MML" %in% methods) mml_population else "not_applicable",
    mml_fixed_sd = if ("MML" %in% methods) population$sd,
    rating_min = rating_min, nsim = nsim,
    batch_size = batch_size, threads = threads, reference_plan = reference_plan,
    seed = seed, replicate_ids = replicate_ids,
    rater_contrasts = rater_contrasts, criterion_contrasts = criterion_contrasts, interval_level = interval_level,
    keep_diagnostics = keep_diagnostics, keep_scores = keep_scores, residual_pca = residual_pca,
    cell_missing = cell_missing, rater_dropout = rater_dropout,
    allow_partial = allow_partial, rater_anchors = rater_anchors, person_anchors = person_anchors,
    bn_model = bn_model, bn_risk = bn_risk,
    rater_panel = rater_panel, rater_mean = rater_mean_gen, rater_sd = rater_sd_gen,
    se_type = se_type, halo_remedy = halo_remedy,
    verify_quadrature = if (halo_remedy == "testlet_mml") TRUE,
    testlet_facets = resolved_testlet_facets, screen_top_k = screen_top_k,
    screen_targets = screen_targets
  )

  output <- structure(list(
    schema_version = 1L,
    conditions = conditions,
    randomization = randomization,
    provenance = list(
      rng_kind = RNGkind(), rng_initial = rng_initial,
      rng_after_generation = rng_after_generation,
      draw_order = if (is.null(seed)) "canonical_ids_abilities_then_ratings_v1" else
        "lecuyer_replication_substreams_v1",
      pairing_scope = "within_result", R = R.version.string,
      platform = R.version$platform,
      mfrmplanr = as.character(utils::packageVersion("mfrmplanr")),
      mfrmr = if (any(eligible)) as.character(utils::packageVersion("mfrmr")) else NA_character_
    ),
    diagnostics = diagnostic_results,
    scores = score_results,
    contrast_intervals = contrast_intervals,
    summary = summaries,
    paired_person_rmse = do.call(rbind, pairs),
    paired_fair_rmse = fair_pairs,
    replicates = fast_rbind_dfs(runs),
    settings = settings_out,
    comparison = comparison_out
  ), class = "mfrmplanr_simulation")
  if (!is.null(bias_target)) {
    output$settings$bias_target <- bias_target
    output$bias_screen <- bias_results
  }
  if (!is.null(analytical_screen)) {
    output$analytical_screen <- analytical_screen
  }
  output$specification <- simulation_specification(output$settings, comparison_out$designs)
  if (leave_one_out != "none") {
    output$settings$leave_one_out <- leave_one_out
    output$specification$evaluation$leave_one_out <- leave_one_out
    output$influence <- influence
  }
  if (!is.null(analytical_screen)) output$specification$screening <- analytical_screen$settings
  if (keep_diagnostics && halo_remedy != "testlet_mml")
    output$specification$evaluation$diagnostic_methods <- c(standard = "plugin", Post = "posterior")
  if (length(audit_methods)) output$specification$evaluation$target_specific <- audit_methods
  if ("JML" %in% audit_methods)
    output$specification$evaluation$jml_contrast_gate <- "target_specific_JML_and_full_step_support"
  if (!is.null(bias_target)) output$specification$evaluation$bias_target <- bias_target
  output
}

resolve_facet_effects <- function(context_facets, criterion_difficulty, facet_effects, combined) {
  if (!length(context_facets)) {
    if (!is.null(criterion_difficulty) || (!is.null(facet_effects) && length(facet_effects))) {
      stop("Holistic 2-facet designs have no context facets; omit `criterion_difficulty` and `facet_effects`.",
           call. = FALSE)
    }
    return(list())
  }
  out <- list()
  if (!is.null(facet_effects)) {
    if (!is.list(facet_effects) || is.data.frame(facet_effects) || is.null(names(facet_effects)) ||
        anyDuplicated(names(facet_effects))) {
      stop("`facet_effects` must be a uniquely named list of numeric vectors.", call. = FALSE)
    }
    out <- facet_effects
  }
  if (!is.null(criterion_difficulty)) {
    if (!"Criterion" %in% context_facets) {
      stop("`criterion_difficulty` was supplied, but designs have no 'Criterion' column.", call. = FALSE)
    }
    if ("Criterion" %in% names(out)) {
      stop("Supply 'Criterion' effects via either `criterion_difficulty` or `facet_effects`, not both.",
           call. = FALSE)
    }
    out$Criterion <- criterion_difficulty
  }
  if (!setequal(names(out), context_facets)) {
    missing_f <- setdiff(context_facets, names(out))
    extra_f <- setdiff(names(out), context_facets)
    if (identical(context_facets, "Criterion") && is.null(criterion_difficulty)) {
      stop("Supply `criterion_difficulty` (named numeric vector) for Criterion levels.", call. = FALSE)
    }
    stop("Facet effects must match design context facets (missing: ",
         paste(missing_f, collapse = ", "),
         if (length(extra_f)) paste0("; unexpected: ", paste(extra_f, collapse = ", ")) else "",
         ").", call. = FALSE)
  }
  for (f in context_facets) {
    check_effects(out[[f]], unique(combined[[f]]),
                  if (f == "Criterion" && !is.null(criterion_difficulty)) "criterion_difficulty" else paste0("facet_effects$", f))
  }
  out[context_facets]
}

audit_is_linked_or_anchored <- function(audit_raters, anchor_names = NULL, examinees = NULL, benchmark_ids = NULL) {
  comps <- unique(audit_raters$Component)
  if (length(comps) <= 1L) return(TRUE)
  fixed <- c(audit_raters$Component[audit_raters$Rater %in% anchor_names],
             examinees$Component[examinees$Person %in% benchmark_ids])
  all(comps %in% fixed)
}

# Counts of finite estimates describe availability, not permission for inference.
rating_recovery <- function(persons, true_persons, raters, true_raters, gate,
                            rater_observed = rep(TRUE, length(raters)),
                            anchored_raters = character(),
                            facet_coefs = NULL, context_facets = character(),
                            context_effects = list(), step_facet = NULL,
                            obs_df = NULL, fixed_origin = FALSE) {
  finite <- is.finite(persons)
  finite_raters <- is.finite(raters)
  out <- list(
    PersonsFinite = sum(finite), RatersFinite = sum(finite_raters),
    PersonsEvaluated = 0L, RatersEvaluated = 0L,
    PartialPersonRMSE = NA_real_, PersonRMSE = NA_real_, RaterRMSE = NA_real_,
    PersonR2 = NA_real_, PartialPersonR2 = NA_real_, ScaleRatio = NA_real_,
    Usable = FALSE, RaterUsable = FALSE,
    PersonStatus = gate, RaterStatus = gate
  )
  if (gate != "ready") return(out)
  out$PersonsEvaluated <- sum(finite)
  out$PersonStatus <- if (!length(persons)) "no_free_persons" else if (all(finite)) "all_scores" else
    if (any(finite)) "partial_scores" else "no_finite_scores"
  if (any(finite)) {
    ep <- persons[finite]
    tp <- true_persons[finite]
    out$PartialPersonRMSE <- sqrt(mean((ep - tp)^2))
    if (length(ep) >= 2L && stats::sd(ep) > 1e-12 && stats::sd(tp) > 1e-12) {
      out$PartialPersonR2 <- as.numeric(stats::cor(ep, tp)^2)
    }
  }
  if (length(persons) && all(finite)) {
    out$Usable <- TRUE
    out$PersonRMSE <- out$PartialPersonRMSE
    out$PersonR2 <- out$PartialPersonR2
  }

  rater_ids <- names(raters)
  if (is.null(rater_ids)) rater_ids <- names(true_raters)
  if (is.null(rater_ids)) rater_ids <- as.character(seq_along(raters))
  free_mask <- !(rater_ids %in% anchored_raters)
  if (!any(free_mask)) {
    out$RaterStatus <- "fixed_calibration"
    out$RaterRMSE <- NA_real_
    out$RaterUsable <- FALSE
    out$RatersEvaluated <- 0L
  } else if (any(!rater_observed)) {
    out$RaterStatus <- "unobserved_raters"
  } else if (!fixed_origin && length(anchored_raters) == 0L && length(raters) < 2L) {
    out$RaterStatus <- "single_rater"
  } else if (!all(finite_raters[free_mask])) {
    out$RaterStatus <- "nonfinite_rater_estimates"
  } else if (fixed_origin || length(anchored_raters) > 0L) {
    out$RaterStatus <- "free_raters_anchored"
    err_free <- raters[free_mask] - true_raters[free_mask]
    out$RaterRMSE <- sqrt(mean(err_free^2))
    out$RatersEvaluated <- sum(free_mask)
    out$RaterUsable <- TRUE
  } else {
    out$RaterStatus <- "all_raters"
    error <- raters - true_raters
    out$RaterRMSE <- sqrt(mean((error - mean(error))^2))
    out$RatersEvaluated <- length(raters)
    out$RaterUsable <- TRUE
  }

  # Structural scale ratio across observed unanchored non-step facets (1.0 = unbiased scale)
  est_vec <- numeric(0)
  tru_vec <- numeric(0)
  if (sum(free_mask & rater_observed & finite_raters) >= 2L) {
    idx_r <- free_mask & rater_observed & finite_raters
    er <- unname(raters[idx_r])
    tr <- unname(true_raters[idx_r])
    est_vec <- c(est_vec, er - mean(er))
    tru_vec <- c(tru_vec, tr - mean(tr))
  }
  if (!is.null(facet_coefs) && length(context_facets)) {
    non_step_ctx <- setdiff(context_facets, step_facet)
    for (f in non_step_ctx) {
      lvls <- if (!is.null(obs_df)) unique(obs_df[[f]]) else names(context_effects[[f]])
      ef <- facet_coefs[paste0(f, ":", lvls)]
      tf <- context_effects[[f]][lvls]
      ok_f <- is.finite(ef) & is.finite(tf)
      if (sum(ok_f) >= 2L) {
        est_vec <- c(est_vec, unname(ef[ok_f]) - mean(ef[ok_f]))
        tru_vec <- c(tru_vec, unname(tf[ok_f]) - mean(tf[ok_f]))
      }
    }
  }
  if (length(tru_vec) >= 2L && sum(tru_vec^2) > 1e-12) {
    out$ScaleRatio <- sum(est_vec * tru_vec) / sum(tru_vec^2)
  }

  out
}

check_effects <- function(effects, ids, name) {
  if (!is.numeric(effects) || !is.null(dim(effects)) || any(!is.finite(effects)) ||
      is.null(names(effects)) || anyDuplicated(names(effects)) ||
      !setequal(names(effects), ids)) {
    stop("`", name, "` must give one named finite value for each planned ID.",
         call. = FALSE)
  }
}

draw_rating_scale <- function(eta, thresholds, uniforms = stats::runif(length(eta))) {
  per_row <- is.matrix(thresholds)
  if (per_row && nrow(thresholds) != length(eta))
    stop("Supply one threshold row per rating predictor.", call. = FALSE)
  n_steps <- if (per_row) ncol(thresholds) else length(thresholds)
  if (!per_row) steps <- cumsum(thresholds)
  # Each column is first a log weight, then a scaled weight in the same buffer.
  weights <- matrix(0, length(eta), n_steps + 1L)
  maximum <- numeric(length(eta))
  step_sum <- 0
  for (k in seq_len(n_steps)) {
    step_sum <- if (per_row) step_sum + thresholds[, k] else steps[k]
    value <- eta * k - step_sum
    if (any(!is.finite(value))) {
      stop("The generating parameters are too large for finite category logits.", call. = FALSE)
    }
    weights[, k + 1L] <- value
    maximum <- pmax.int(maximum, value)
  }
  for (k in seq_len(n_steps + 1L)) weights[, k] <- exp(weights[, k] - maximum)
  target <- uniforms * rowSums(weights)
  cumulative <- numeric(length(eta))
  score <- integer(length(eta))
  for (k in seq_len(n_steps)) {
    cumulative <- cumulative + weights[, k]
    score <- score + (target >= cumulative)
  }
  score
}

finite_mean <- function(x) {
  if (any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_
}

mcse <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) > 1L) stats::sd(x) / sqrt(length(x)) else NA_real_
}

summarize_rating_simulation <- function(run) {
  attempted <- sum(run$Attempted)
  usable <- sum(run$Usable, na.rm = TRUE)
  interval <- if (attempted) stats::binom.test(usable, attempted)$conf.int else c(NA, NA)
  data.frame(
    Design = run$Design[1L], PopulationMode = run$PopulationMode[1L],
    AssumedPopulationSD = if (is.null(run$AssumedPopulationSD)) NA_real_ else run$AssumedPopulationSD[1L],
    TruthPopulationMean = if (length(unique(run$TruthPopulationMean)) == 1L) run$TruthPopulationMean[1L] else NA_real_,
    TruthPopulationSD = if (length(unique(run$TruthPopulationSD)) == 1L) run$TruthPopulationSD[1L] else NA_real_,
    TruthWithinPersonSD = if ("TruthWithinPersonSD" %in% names(run)) run$TruthWithinPersonSD[1L] else run$TruthPopulationSD[1L],
    FixedPopulationMatchesTruth = if (length(unique(run$FixedPopulationMatchesTruth)) == 1L) run$FixedPopulationMatchesTruth[1L] else NA,
    Planned = nrow(run), Attempted = attempted,
    Converged = sum(run$Converged, na.rm = TRUE),
    InferenceReady = sum(run$InferenceReady, na.rm = TRUE),
    FullScaleObserved = sum(run$MissingCategories == 0L, na.rm = TRUE),
    FullStepSupport = sum(run$MissingStepCategories == 0L, na.rm = TRUE),
    Usable = usable, UsableRate = if (attempted) usable / attempted else NA_real_,
    UsableLower = interval[1L], UsableUpper = interval[2L],
    MeanPersonRMSE = finite_mean(run$PersonRMSE), PersonMCSE = mcse(run$PersonRMSE),
    MeanPersonR2 = finite_mean(run$PersonR2), PersonR2MCSE = mcse(run$PersonR2),
    PersonReplicates = sum(is.finite(run$PersonRMSE)),
    PartialPersonReplicates = sum(is.finite(run$PartialPersonRMSE)),
    MeanPartialPersonRMSE = finite_mean(run$PartialPersonRMSE),
    PartialPersonMCSE = mcse(run$PartialPersonRMSE),
    MeanPartialPersonR2 = finite_mean(run$PartialPersonR2),
    PlannedPersonScores = sum(as.double(run$PersonsPlanned)),
    AttemptedPersonScores = sum(as.double(run$PersonsPlanned[run$Attempted])),
    EvaluatedPersonScores = sum(as.double(run$PersonsEvaluated)),
    PersonEvaluationRate = if (any(run$PersonsPlanned > 0L)) sum(as.double(run$PersonsEvaluated)) / sum(as.double(run$PersonsPlanned)) else NA_real_,
    PlannedRaterEstimates = sum(as.double(run$RatersPlanned)),
    EvaluatedRaterEstimates = sum(as.double(run$RatersEvaluated)),
    RaterUsableRate = if (attempted) sum(run$RaterUsable, na.rm = TRUE) / attempted else NA_real_,
    RaterReplicates = sum(is.finite(run$RaterRMSE)),
    MeanRaterRMSE = finite_mean(run$RaterRMSE), RaterMCSE = mcse(run$RaterRMSE),
    MeanScaleRatio = finite_mean(run$ScaleRatio), ScaleRatioMCSE = mcse(run$ScaleRatio),
    stringsAsFactors = FALSE
  )
}


# Shared by calibration and deterministic replay, including older saved runs.
testlet_population <- function(mml_population, population) {
  list(
    mean = if (mml_population %in% c("fixed_standard_normal", "fixed_normal", "estimate_sd")) 0.0 else NULL,
    var  = if (mml_population == "fixed_standard_normal") 1.0 else
           if (mml_population %in% c("fixed_normal", "estimate_mean")) as.double(population$sd)^2 else NULL
  )
}

mml_fit_population <- function(mode, fixed_sd = NULL) {
  if (is.null(mode)) mode <- "fixed_standard_normal"
  formula <- switch(mode, estimate = ~ 1, estimate_mean = ~ 1, estimate_sd = ~ 0, NULL)
  sd <- if (mode %in% c("fixed_standard_normal", "fixed_normal", "estimate_mean")) {
    if (is.null(fixed_sd)) 1 else fixed_sd
  }
  list(formula = formula, sd = sd)
}

resolve_parallel_workers <- function(threads) {
  n <- as.integer(threads)
  if (!is.finite(n) || n <= 1L) return(1L)
  limit <- tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_", ""))
  if (nzchar(limit) && !limit %in% c("false", "no", "0")) n <- min(n, 2L)
  n
}

fast_rbind_dfs <- function(dfs) {
  dfs <- dfs[!vapply(dfs, is.null, logical(1))]
  if (!length(dfs)) return(NULL)
  if (length(dfs) == 1L) {
    out <- dfs[[1L]]
    rownames(out) <- NULL
    return(out)
  }
  first <- dfs[[1L]]
  cols <- names(first)
  res <- stats::setNames(vector("list", length(cols)), cols)
  for (nm in cols) {
    col1 <- first[[nm]]
    if (is.list(col1)) {
      combined_list <- unlist(lapply(dfs, `[[`, nm), recursive = FALSE, use.names = FALSE)
      res[[nm]] <- if (inherits(col1, "AsIs")) I(combined_list) else combined_list
    } else {
      res[[nm]] <- unlist(lapply(dfs, `[[`, nm), recursive = FALSE, use.names = FALSE)
    }
  }
  list2DF(res)
}

.worker_state <- new.env(parent = emptyenv())
set_worker_task_ctx <- function(ctx) {
  .worker_state$ctx <- ctx
  TRUE
}
clear_worker_task_ctx <- function() {
  .worker_state$ctx <- NULL
  TRUE
}
run_worker_chunk <- function(payload) {
  run_simulation_chunk(.worker_state$ctx, payload)
}

run_simulation_chunk <- function(ctx, payload, report_stage = NULL) {
  nb <- length(payload$indices)
  design <- ctx$design
  n_rows <- nrow(design)
  n_cat <- ctx$n_steps + 1L
  r_min <- ctx$rating_min
  n_dp <- length(ctx$design_people)
  n_dr <- length(ctx$design_raters)
  n_ct <- length(ctx$contrasts)
  person_keys <- paste0("Person:", ctx$design_people)
  rater_keys <- paste0("Rater:", ctx$design_raters)

  use_bundle <- identical(ctx$halo_remedy, "bundle_sum")
  use_testlet <- identical(ctx$halo_remedy, "testlet_mml") && identical(ctx$method_i, "MML")
  bundle_meta <- NULL
  fit_design <- design
  fit_facets <- ctx$all_nonperson_facets
  fit_rmin <- r_min
  fit_rmax <- ctx$rating_max
  fit_ref_plan <- ctx$reference_plan
  fit_score_batch <- payload$score_batch
  fit_obs_batch <- payload$obs_batch
  if (use_bundle) {
    bundle_meta <- collapse_criteria_bundle(
      design = design, score_mat = payload$score_batch, obs_mat = payload$obs_batch,
      rating_min = r_min, rating_max = ctx$rating_max,
      reference_plan = ctx$reference_plan, context_col = "Criterion"
    )
    fit_design <- bundle_meta$design
    fit_facets <- setdiff(ctx$all_nonperson_facets, "Criterion")
    fit_rmin <- bundle_meta$rating_min
    fit_rmax <- bundle_meta$rating_max
    fit_ref_plan <- bundle_meta$reference_plan
    fit_score_batch <- bundle_meta$score_mat
    fit_obs_batch <- bundle_meta$obs_mat
  }
  fit_n_rows <- nrow(fit_design)
  fit_ctx_facets <- setdiff(fit_facets, "Rater")

  engine_std <- function(data_arg, matrix_arg, anchors_arg, ids) {
    fits <- mfrmr::mfrm_batch_fit(
      data_arg, person = "Person", facets = fit_facets,
      score = "Score", score_matrix = matrix_arg,
      model = ctx$model, method = ctx$method_i, person_score = ctx$person_score,
      step_facet = ctx$resolved_step_facet,
      anchors = anchors_arg,
      bias_facets = if (!is.null(ctx$bias_target)) c("Rater", "Criterion"),
      population_formula = if (ctx$method_i == "MML") ctx$population$formula,
      population_sd = if (ctx$method_i == "MML") ctx$population$sd,
      rating_min = fit_rmin, rating_max = fit_rmax,
      threads = ctx$inner_threads, return_fits = TRUE,
      replicate_id = ids, on_error = "record"
    )
    status <- attr(fits, "status")
    if (!identical(status$ReplicateID, as.character(ids)) || !identical(names(fits), status$ReplicateID))
      stop("Batch results do not match requested replicate IDs.", call. = FALSE)
    for (i in which(!is.na(status$FailedStage)))
      attr(fits[[i]], "failed_stage") <- status$FailedStage[i]
    fits
  }
  engine <- if (!use_testlet) {
    engine_std
  } else {
    batch_tst_fn <- getExportedValue("mfrmr", "mfrm_testlet_batch_fit")
    single_tst_fn <- getExportedValue("mfrmr", "fit_mfrm_testlet")
    function(data_arg, matrix_arg, anchors_arg, ids) {
      if (!is.null(matrix_arg)) {
        return(batch_tst_fn(
          data = data_arg, score_matrix = matrix_arg,
          person = "Person", testlet = ctx$resolved_testlet_facets,
          facets = fit_facets, score = "Score", model = ctx$model,
          step_facet = ctx$resolved_step_facet,
          rating_min = fit_rmin, rating_max = fit_rmax,
          anchors = anchors_arg,
          fixed_population_mean = ctx$testlet_pop$mean,
          fixed_person_variance = ctx$testlet_pop$var,
          verify_quadrature = TRUE
        ))
      }
      lapply(data_arg, function(d_i) {
        tryCatch(
          single_tst_fn(
            data = d_i, person = "Person", testlet = ctx$resolved_testlet_facets,
            facets = fit_facets, score = "Score", model = ctx$model,
            step_facet = ctx$resolved_step_facet,
            rating_min = fit_rmin, rating_max = fit_rmax,
            anchors = anchors_arg,
            fixed_population_mean = ctx$testlet_pop$mean,
            fixed_person_variance = ctx$testlet_pop$var,
            verify_quadrature = TRUE
          ),
          error = identity
        )
      })
    }
  }

  refit_local <- function(score_mat, obs_mat, ids = payload$replicate_ids, eng_fn = engine) {
    m <- ncol(score_mat)
    comp_b <- rep.int(ctx$overview_comp, m)
    link_b <- rep.int(ctx$is_linked_plan, m)
    if (is.null(obs_mat)) {
      return(list(fits = eng_fn(fit_design, score_mat, ctx$planned_anchor_df, ids),
                  components = comp_b, linked = link_b, batch_start = rep.int(1L, m)))
    }
    complete <- colSums(obs_mat) == fit_n_rows
    if (all(complete)) {
      return(list(fits = eng_fn(fit_design, score_mat, ctx$planned_anchor_df, ids),
                  components = comp_b, linked = link_b, batch_start = rep.int(1L, m)))
    }
    realized <- lapply(seq_len(m), function(b) {
      d <- fit_design[obs_mat[, b], , drop = FALSE]
      d$Score <- score_mat[obs_mat[, b], b]
      d
    })
    valid <- rep.int(TRUE, m)
    for (b in which(!complete)) {
      d <- realized[[b]]
      if (!nrow(d)) {
        comp_b[b] <- 0L
        valid[b] <- FALSE
      } else {
        aud_b <- audit_rating_design(d, context_facets = fit_ctx_facets)
        comp_b[b] <- length(unique(aud_b$raters$Component))
        link_b[b] <- audit_is_linked_or_anchored(aud_b$raters, names(ctx$rater_anchors), aud_b$examinees, names(ctx$person_anchors))
        valid[b] <- link_b[b] || ctx$audit_contrasts
      }
    }
    out <- lapply(seq_len(m), function(b) structure(list(
      message = if (comp_b[b] == 0L) "no_observed_ratings" else "observed_disconnected",
      call = NULL), class = c("mfrmplanr_design_error", "error", "condition")))
    batch_start <- rep.int(NA_integer_, m)
    if (any(valid)) {
      if (all(complete[valid])) {
        batch_start[valid] <- which(valid)[1L]
        out[valid] <- eng_fn(fit_design, score_mat[, valid, drop = FALSE], ctx$planned_anchor_df, ids[valid])
      } else if (is.null(ctx$rater_anchors) && is.null(ctx$person_anchors)) {
        out[valid] <- eng_fn(realized[valid], NULL, NULL, ids[valid])
      } else {
        for (b in which(valid)) {
          anchors <- planning_anchor_table(realized[[b]], ctx$person_anchors, ctx$rater_anchors)
          origins_conflict <- all(c("Person", "Rater") %in% anchors$Facet) &&
            abs(ctx$anchor_offset + benchmark_rater_offset(realized[[b]], ctx$resolved_context_effects,
                                                            ctx$resolved_step_facet, ctx$step_means)) > 1e-10
          if (origins_conflict) {
            out[[b]] <- structure(list(message = "incompatible_observed_anchor_origins", call = NULL),
                                  class = c("mfrmplanr_design_error", "error", "condition"))
          } else out[[b]] <- eng_fn(realized[b], NULL, anchors, ids[b])[[1L]]
        }
      }
    }
    list(fits = out, components = comp_b, linked = link_b, batch_start = batch_start)
  }

  fit_batch_local <- function(score_mat, obs_mat, eng_fn = engine) {
    res_fit <- tryCatch(suppressWarnings(refit_local(score_mat, obs_mat, eng_fn = eng_fn)), error = identity)
    if (!inherits(res_fit, "error")) return(res_fit)
    m <- ncol(score_mat)
    comp_b <- rep.int(ctx$overview_comp, m)
    link_b <- rep.int(ctx$is_linked_plan, m)
    fits <- vector("list", m)
    batch_start <- rep.int(NA_integer_, m)
    for (b in seq_len(m)) {
      obs_b <- if (!is.null(obs_mat)) obs_mat[, b, drop = FALSE] else NULL
      one <- tryCatch(suppressWarnings(refit_local(score_mat[, b, drop = FALSE], obs_b, payload$replicate_ids[b], eng_fn = eng_fn)), error = identity)
      if (inherits(one, "error")) {
        fits[[b]] <- one
      } else {
        if (!is.na(one$batch_start[1L])) batch_start[b] <- b
        fits[[b]] <- one$fits[[1L]]
        comp_b[b] <- one$components[1L]
        link_b[b] <- one$linked[1L]
      }
    }
    list(fits = fits, components = comp_b, linked = link_b, batch_start = batch_start)
  }

  count_missing_cats <- function(vals) {
    if (!length(vals)) return(n_cat)
    n_cat - sum(tabulate(vals - r_min + 1L, n_cat) > 0L)
  }
  missing_steps <- function(values, obs_col = NULL) {
    if (ctx$shared_steps) {
      return(count_missing_cats(if (is.null(obs_col)) values else values[obs_col]))
    }
    sum(vapply(ctx$step_groups, function(rows) {
      sub_rows <- if (is.null(obs_col)) rows else rows[obs_col[rows]]
      count_missing_cats(values[sub_rows])
    }, integer(1)))
  }
  compute_location_shift <- function(obs_rows_df, active_anchors, r_sev_vec) {
    if (any(obs_rows_df$Person %in% names(ctx$person_anchors))) return(0)
    r_shift <- if (length(active_anchors) > 0L) ctx$anchor_offset else mean(r_sev_vec[unique(obs_rows_df$Rater)])
    ctx_shift <- sum(vapply(ctx$context_facets, function(f) {
      mean(ctx$resolved_context_effects[[f]][unique(obs_rows_df[[f]])])
    }, numeric(1)))
    if (identical(ctx$resolved_step_facet, "Rater") && length(active_anchors)) {
      return(ctx_shift + ctx$anchor_offset)
    }
    st_shift <- if (ctx$shared_steps) {
      mean(ctx$thresholds)
    } else {
      mean(ctx$step_means[unique(obs_rows_df[[ctx$resolved_step_facet]])])
    }
    r_shift + ctx_shift + st_shift
  }
  marginal_ab_sd <- function(means_vec) {
    if (!length(means_vec)) return(NA_real_)
    sqrt(ctx$ability_sd^2 + mean((means_vec - mean(means_vec))^2))
  }
  loc_truth_rater <- function(effects) {
    if (identical("Rater", ctx$resolved_step_facet)) effects + ctx$step_means[names(effects)] else effects
  }

  main_out <- fit_batch_local(fit_score_batch, fit_obs_batch)
  fits <- main_out$fits
  comp_vec <- main_out$components
  linked_vec <- main_out$linked

  if (!is.null(ctx$bias_target)) {
    if (!is.null(report_stage)) report_stage("screening the null and shifted cell")
    null_mat <- if (is.null(payload$null_batch)) payload$score_batch else payload$null_batch
    null_fits <- if (is.null(payload$null_batch) && !use_testlet) {
      fits
    } else {
      fit_batch_local(null_mat, payload$obs_batch, eng_fn = engine_std)$fits
    }
    shifted_mat <- null_mat
    shifted_mat[ctx$target_design, ] <- payload$shifted_sub
    shifted_fits <- fit_batch_local(shifted_mat, payload$obs_batch, eng_fn = engine_std)$fits
  }

  # Work on plain column lists inside the loop to avoid [<-.data.frame overhead
  res_list <- as.list(payload$results)
  if (use_testlet) res_list$TestletBatchStart <- payload$replicate_ids[main_out$batch_start]
  ci_list <- if (!is.null(payload$intervals)) as.list(payload$intervals) else NULL
  sc_list <- if (!is.null(payload$scores)) as.list(payload$scores) else NULL
  bias_list <- if (!is.null(payload$bias)) as.list(payload$bias) else NULL
  diag_list <- if (ctx$keep_diagnostics) vector("list", nb) else NULL
  check_influence <- !is.null(ctx$leave_one_out) && ctx$leave_one_out != "none"
  if (check_influence) deletion_rows <- vector("list", nb)

  free_person <- !ctx$design_people %in% names(ctx$person_anchors)
  all_p_obs <- rep.int(TRUE, n_dp)
  all_r_obs <- rep.int(TRUE, n_dr)
  planned_target_n <- if (!is.null(ctx$bias_target)) sum(ctx$target_design) else 0L

  for (b in seq_len(nb)) {
    r_sev_i <- if (ctx$rater_panel == "random") payload$rater_batch[, b] else ctx$rater_severity
    fit <- fits[[b]]
    has_solver_err <- !inherits(fit, "error") && !is.null(fit$error) && nzchar(fit$error)
    ix <- (b - 1L) * n_dp + seq_len(n_dp)
    indices_ci <- if (n_ct > 0L) (b - 1L) * n_ct + seq_len(n_ct) else integer()
    if (ctx$keep_diagnostics && (inherits(fit, "error") || has_solver_err)) {
      diag_list[[b]] <- simulation_diagnostics(
        NULL, fit_design, ctx$name, payload$replicate_ids[b],
        if (inherits(fit, "mfrmplanr_design_error")) conditionMessage(fit) else "fit_error",
        ctx$residual_pca, ctx$pca_plan
      )
    }

    if (ctx$all_complete) {
      obs_col <- NULL
      obs_df <- design
      person_observed <- all_p_obs
      rater_observed <- all_r_obs
      obs_active_anchors <- ctx$planned_active_anchors
      shift_i <- if (ctx$rater_panel == "random") {
        compute_location_shift(design, obs_active_anchors, r_sev_i)
      } else {
        ctx$truth_shift
      }
      if (ctx$rater_panel == "random") {
        obs_ab_vec <- ctx$ability_mean_vec[ctx$design_people[free_person]]
        obs_mean_ab <- if (length(obs_ab_vec)) mean(obs_ab_vec) else NA_real_
        obs_homo_ab <- length(obs_ab_vec) > 0L && max(abs(obs_ab_vec - obs_mean_ab)) < 1e-12
        res_list$TruthLocationShift[b] <- shift_i
        res_list$TruthPopulationMean[b] <- obs_mean_ab - shift_i
        if (ctx$pop_mode_i %in% c("fixed_standard_normal", "fixed_normal")) {
          res_list$FixedPopulationMatchesTruth[b] <- is.finite(shift_i) && obs_homo_ab &&
            abs(obs_mean_ab - shift_i) < 1e-10 && abs(ctx$ability_sd - ctx$population$sd) < 1e-10
        }
      }
      scores_obs_b <- payload$score_batch[, b]
    } else {
      obs_col <- payload$obs_batch[, b]
      obs_df <- design[obs_col, , drop = FALSE]
      person_observed <- ctx$design_people %in% obs_df$Person
      rater_observed <- ctx$design_raters %in% obs_df$Rater
      obs_active_anchors <- intersect(names(ctx$rater_anchors), unique(obs_df$Rater))
      if (ctx$keep_scores && any(!person_observed)) {
        sc_list$Status[ix[!person_observed]] <- "not_observed"
        if (!is.null(ctx$reference_plan)) sc_list$FairStatus[ix[!person_observed]] <- "not_observed"
      }
      res_list$ObservedRatingCells[b] <- sum(obs_col)
      res_list$ObservedPersons[b] <- sum(person_observed)
      res_list$ObservedRaters[b] <- sum(rater_observed)
      res_list$ObservedComponents[b] <- comp_vec[b]
      shift_i <- if (any(obs_col)) compute_location_shift(obs_df, obs_active_anchors, r_sev_i) else NA_real_
      obs_ab_vec <- ctx$ability_mean_vec[ctx$design_people[person_observed & free_person]]
      obs_mean_ab <- if (length(obs_ab_vec)) mean(obs_ab_vec) else NA_real_
      obs_homo_ab <- length(obs_ab_vec) > 0L && max(abs(obs_ab_vec - obs_mean_ab)) < 1e-12
      res_list$TruthLocationShift[b] <- shift_i
      res_list$TruthPopulationMean[b] <- obs_mean_ab - shift_i
      res_list$TruthPopulationSD[b] <- marginal_ab_sd(obs_ab_vec)
      if (ctx$pop_mode_i %in% c("fixed_standard_normal", "fixed_normal")) {
        res_list$FixedPopulationMatchesTruth[b] <- is.finite(shift_i) && obs_homo_ab &&
          abs(obs_mean_ab - shift_i) < 1e-10 && abs(ctx$ability_sd - ctx$population$sd) < 1e-10
      }
      scores_obs_b <- payload$score_batch[obs_col, b]
    }

    miss_cat <- if (use_bundle) {
      b_vals <- if (is.null(fit_obs_batch)) fit_score_batch[, b] else fit_score_batch[fit_obs_batch[, b], b]
      b_ncat <- fit_rmax - fit_rmin + 1L
      if (!length(b_vals)) b_ncat else b_ncat - sum(tabulate(b_vals - fit_rmin + 1L, b_ncat) > 0L)
    } else count_missing_cats(scores_obs_b)
    miss_step <- if (use_bundle) miss_cat else if (ctx$shared_steps) miss_cat else missing_steps(payload$score_batch[, b], obs_col)
    res_list$MissingCategories[b] <- miss_cat
    res_list$MissingStepCategories[b] <- miss_step

    if (!is.null(ctx$bias_target)) {
      null_missing <- if (is.null(payload$null_batch)) miss_step else missing_steps(null_mat[, b], obs_col)
      null <- screen_bias_cells(null_fits[[b]], null_missing, ctx$family, ctx$bias_target, ctx$family_target_row)
      alt <- screen_bias_cells(shifted_fits[[b]], missing_steps(shifted_mat[, b], obs_col),
                               ctx$family, ctx$bias_target, ctx$family_target_row)
      bias_list$ObservedTargetRatings[b] <- if (ctx$all_complete) planned_target_n else sum(ctx$target_design & obs_col)
      bias_list$NullStatus[b] <- null$status
      bias_list$ShiftedStatus[b] <- alt$status
      bias_list$NullMinP[b] <- null$min_p
      bias_list$NullMinHolm[b] <- null$min_holm
      bias_list$TargetP[b] <- alt$target_p
      bias_list$TargetHolm[b] <- alt$target_holm
    }

    if (inherits(fit, "mfrmplanr_design_error")) {
      msg <- conditionMessage(fit)
      res_list$Attempted[b] <- FALSE
      res_list$Status[b] <- msg
      res_list$PersonStatus[b] <- res_list$RaterStatus[b] <- msg
      if (!is.null(ci_list)) {
        ci_list$Attempted[indices_ci] <- FALSE
        ci_list$Status[indices_ci] <- msg
      }
      if (ctx$keep_scores) sc_list$Status[ix[person_observed]] <- msg
      if (!is.null(ctx$reference_plan)) {
        res_list$FairStatus[b] <- msg
        if (ctx$keep_scores) sc_list$FairStatus[ix[person_observed]] <- msg
      }
      next
    }
    res_list$Usable[b] <- FALSE
    res_list$RaterUsable[b] <- FALSE
    if (inherits(fit, "error") || has_solver_err) {
      msg <- if (inherits(fit, "error")) conditionMessage(fit) else as.character(fit$error)
      if (!is.null(ci_list)) ci_list$Reason[indices_ci] <- msg
      res_list$Status[b] <- "fit_error"
      res_list$FailedStage[b] <- attr(fit, "failed_stage") %||% "fit"
      if (!is.null(ctx$reference_plan)) {
        res_list$FairStatus[b] <- "fit_error"
        res_list$FairReason[b] <- msg
      }
      res_list$PersonStatus[b] <- res_list$RaterStatus[b] <- "fit_error"
      res_list$Reason[b] <- msg
      next
    }
    is_tst_fit <- inherits(fit, "mfrm_testlet")
    if (is_tst_fit) {
      res_list$QuadratureVerified[b] <- fit$checks$QuadratureVerified
      res_list$QuadratureStable[b] <- fit$checks$QuadratureStable
      res_list$PopulationMean[b] <- fit$population_mean
      res_list$PopulationSD[b] <- sqrt(max(0, fit$person_variance))
      res_list$TestletVariance1[b] <- fit$testlet_variance[[1L]]
      if (length(fit$testlet_variance) >= 2L) {
        res_list$TestletVariance2[b] <- fit$testlet_variance[[2L]]
      }
      res_list$Iterations[b] <- as.integer(fit$iterations)
      res_list$Converged[b] <- isTRUE(fit$converged)
      res_list$InferenceReady[b] <- isTRUE(fit$readiness$ready)
      res_list$Status[b] <- fit$readiness$status
      ready_reasons <- fit$readiness$reason_codes
    } else {
      if (ctx$method_i == "MML") {
        res_list$PopulationMean[b] <- if (ctx$pop_mode_i %in% c("fixed_standard_normal", "fixed_normal", "estimate_sd")) {
          0
        } else {
          unname(fit$population$coefficients["(Intercept)"])
        }
        res_list$PopulationSD[b] <- fit$population$sigma
      }
      result <- summary(fit)
      res_list$Iterations[b] <- as.integer(result$overview$Iterations)
      res_list$Converged[b] <- isTRUE(result$overview$Converged)
      res_list$InferenceReady[b] <- isTRUE(result$readiness$ready)
      res_list$Status[b] <- result$readiness$status
      ready_reasons <- result$readiness$reason_codes
    }
    if (ctx$keep_diagnostics) {
      diag_list[[b]] <- simulation_diagnostics(
        fit, fit_design, ctx$name, payload$replicate_ids[b], res_list$Status[b],
        ctx$residual_pca, ctx$pca_plan
      )
    }
    reason_str <- paste(ready_reasons, collapse = ", ")
    if (miss_step > 0L) {
      reason_str <- paste(c(ready_reasons, "missing_step_categories"), collapse = ", ")
    }
    res_list$Reason[b] <- reason_str

    persons <- stats::coef(fit, type = "person")[person_keys]
    facet_coefs <- stats::coef(fit, type = "facets")
    locations <- facet_coefs[rater_keys]
    gate <- if (!linked_vec[b]) "observed_disconnected" else
      if (!res_list$InferenceReady[b]) "inference_not_ready" else
      if (miss_step > 0L) "missing_step_categories" else "ready"

    deff_b <- if (!use_bundle && !is_tst_fit && ctx$se_type %in% c("cluster_adjusted", "sandwich")) {
      estimate_halo_design_effect(obs_df, scores_obs_b)$deff
    } else 1.0
    n_p_obs <- sum(person_observed)
    cr1_factor <- if (n_p_obs > 1L) n_p_obs / (n_p_obs - 1L) else 1.0

    if (!is.null(ci_list)) {
      ci_list$Converged[indices_ci] <- res_list$Converged[b]
      ci_list$Status[indices_ci] <- gate
      ci_list$Reason[indices_ci] <- reason_str
      if (!ctx$all_complete && nrow(obs_df) > 0L) {
        for (row in indices_ci) {
          ci_list$SharedPersons[row] <- contrast_shared_persons(
            obs_df, ci_list$Facet[row], ctx$contrasts[[ci_list$Contrast[row]]]
          )
        }
      }
      if (ctx$audit_contrasts && (miss_step == 0L ||
          (length(ctx$person_anchors) && ctx$rating_max - ctx$rating_min == 1L))) {
        ci_sub <- list2DF(lapply(ci_list, `[`, indices_ci))
        obs_model <- if (use_bundle) {
          if (is.null(fit_obs_batch)) fit_design else fit_design[fit_obs_batch[, b], , drop = FALSE]
        } else obs_df
        ci_eval <- evaluate_model_contrasts(fit, ctx$contrasts, ci_sub, obs_model)
        if (ctx$se_type == "cluster_adjusted" && deff_b > 1.0) {
          ok_c <- which(ci_eval$Provided & is.finite(ci_eval$SE) & is.finite(ci_eval$Estimate))
          if (length(ok_c)) {
            z_lv <- stats::qnorm((1 + ctx$interval_level) / 2)
            ci_eval$SE[ok_c] <- ci_eval$SE[ok_c] * sqrt(deff_b)
            ci_eval$Lower[ok_c] <- ci_eval$Estimate[ok_c] - z_lv * ci_eval$SE[ok_c]
            ci_eval$Upper[ok_c] <- ci_eval$Estimate[ok_c] + z_lv * ci_eval$SE[ok_c]
            ci_eval$Covered[ok_c] <- ci_eval$Lower[ok_c] <= ci_eval$Truth[ok_c] &
              ci_eval$Truth[ok_c] <= ci_eval$Upper[ok_c]
          }
        }
        for (column in names(ci_eval)) ci_list[[column]][indices_ci] <- ci_eval[[column]]
      } else if (ctx$audit_contrasts) {
        ci_list$Status[indices_ci] <- "missing_step_categories"
      } else if (gate == "ready") {
        u_facets <- unique(ctx$contrast_facets)
        covariances <- stats::setNames(lapply(u_facets, function(f) {
          if (ctx$se_type == "sandwich") {
            v_sw <- tryCatch(stats::vcov(fit, facet = f, se_type = "sandwich"), error = identity)
            if (is.matrix(v_sw)) v_sw * cr1_factor else v_sw
          } else if (ctx$se_type == "cluster_adjusted") {
            v_mod <- tryCatch(stats::vcov(fit, facet = f, se_type = "model"), error = identity)
            if (ctx$method_i == "MML") {
              v_sw <- tryCatch(stats::vcov(fit, facet = f, se_type = "sandwich"), error = function(e) NULL)
              if (is.matrix(v_sw) && is.matrix(v_mod)) {
                # Take the more conservative variance along the diagonal/overall scale on sparse bridges
                sw_cr1 <- v_sw * cr1_factor
                mod_deff <- v_mod * deff_b
                if (sum(diag(sw_cr1)) >= sum(diag(mod_deff))) sw_cr1 else mod_deff
              } else if (is.matrix(v_mod)) v_mod * deff_b else v_mod
            } else if (is.matrix(v_mod)) {
              v_mod * deff_b
            } else v_mod
          } else {
            tryCatch(stats::vcov(fit, facet = f, se_type = "model"), error = identity)
          }
        }), u_facets)
        for (row in indices_ci) {
          f <- ci_list$Facet[row]
          w <- ctx$contrasts[[ci_list$Contrast[row]]]
          covariance <- covariances[[f]]
          ids <- names(w)
          coefs <- stats::setNames(facet_coefs[paste0(f, ":", ids)], ids)
          obs_chk <- if (use_bundle) {
            if (is.null(fit_obs_batch)) fit_design else fit_design[fit_obs_batch[, b], , drop = FALSE]
          } else obs_df
          sc_chk <- if (use_bundle) {
            if (is.null(fit_obs_batch)) fit_score_batch[, b] else fit_score_batch[fit_obs_batch[, b], b]
          } else scores_obs_b
          if (ctx$method_i == "CML" && f == "Rater" &&
              !check_cml_contrast_bridge(obs_chk, sc_chk, w, fit_rmin, fit_rmax,
                                         anchored_ids = obs_active_anchors,
                                         precomputed = if (use_bundle) NULL else ctx$cml_bridge_pre)) {
            ci_list$Status[row] <- "one_sided_bridge_separation"
            ci_list$Reason[row] <- "Shared examinee scores do not support a finite two-sided CML contrast."
          } else if (inherits(covariance, "error")) {
            ci_list$Status[row] <- "covariance_error"
            ci_list$Reason[row] <- conditionMessage(covariance)
          } else {
            ci <- rater_contrast_interval(
              coefs, covariance, w, ci_list$Truth[row], ctx$interval_level,
              anchored_ids = if (f == "Rater") obs_active_anchors else character()
            )
            for (column in names(ci)) ci_list[[column]][row] <- ci[[column]]
          }
        }
      }
    }

    if (check_influence) {
      baseline <- list2DF(lapply(ci_list, function(x) x[indices_ci]))
      deletion_rows[[b]] <- contrast_deletions(fit, ctx, baseline)
    }

    fair <- NULL
    if (!is.null(ctx$reference_plan)) {
      res_list$FairStatus[b] <- gate
      if (gate == "ready") {
        fair <- if (is_tst_fit) {
          tryCatch({
            cal_eff <- lapply(stats::setNames(fit_facets, fit_facets), function(f) {
              sub_f <- fit$facets[fit$facets$Facet == f, , drop = FALSE]
              stats::setNames(sub_f$Estimate, sub_f$Level)
            })
            cal_steps <- if (ctx$shared_steps) {
              as.double(fit$step_mat[1L, ])
            } else {
              stats::setNames(
                lapply(seq_len(nrow(fit$step_mat)), function(g) as.double(fit$step_mat[g, ])),
                fit$prep$step_owners
              )
            }
            z_f <- stats::qnorm((1 + ctx$interval_level) / 2)
            th_hat <- fit$person$Estimate
            th_sd <- fit$person$SD
            est_f <- true_fair_average(
              th_hat, fit_ref_plan, severity = cal_eff$Rater,
              steps = cal_steps, rating_min = fit_rmin,
              facet_effects = cal_eff, step_facet = ctx$resolved_step_facet
            )
            lo_raw <- true_fair_average(
              th_hat - z_f * th_sd, fit_ref_plan, severity = cal_eff$Rater,
              steps = cal_steps, rating_min = fit_rmin,
              facet_effects = cal_eff, step_facet = ctx$resolved_step_facet
            )
            hi_raw <- true_fair_average(
              th_hat + z_f * th_sd, fit_ref_plan, severity = cal_eff$Rater,
              steps = cal_steps, rating_min = fit_rmin,
              facet_effects = cal_eff, step_facet = ctx$resolved_step_facet
            )
            data.frame(
              Person = fit$person$Person,
              Estimate = est_f,
              Lower = pmin(lo_raw, hi_raw),
              Upper = pmax(lo_raw, hi_raw),
              stringsAsFactors = FALSE
            )
          }, error = identity)
        } else {
          tryCatch(
            suppressWarnings(mfrmr::fair_average_table(
              fit, reference_plan = fit_ref_plan,
              fair_se = TRUE, ci_level = ctx$interval_level
            )$reference_scores),
            error = function(e) {
              tryCatch(mfrmr::fair_average_table(fit, reference_plan = fit_ref_plan)$reference_scores,
                       error = identity)
            }
          )
        }
        if (inherits(fair, "error")) {
          res_list$FairStatus[b] <- "fair_error"
          res_list$FairReason[b] <- conditionMessage(fair)
        } else {
          if (use_bundle) {
            cn_div <- bundle_meta$n_criteria
            fair$Estimate <- fair$Estimate / cn_div
            if ("Lower" %in% names(fair)) fair$Lower <- fair$Lower / cn_div
            if ("Upper" %in% names(fair)) fair$Upper <- fair$Upper / cn_div
          }
          m_idx <- match(ctx$design_people, fair$Person)
          est_fv <- fair$Estimate[m_idx]
          lo_vec <- if ("Lower" %in% names(fair)) fair$Lower[m_idx] else NULL
          hi_vec <- if ("Upper" %in% names(fair)) fair$Upper[m_idx] else NULL
          if (!use_bundle && deff_b > 1.0 && !is.null(lo_vec) && !is.null(hi_vec)) {
            inf_f <- sqrt(deff_b)
            lo_vec <- pmax(r_min, est_fv - inf_f * (est_fv - lo_vec))
            hi_vec <- pmin(ctx$rating_max, est_fv + inf_f * (hi_vec - est_fv))
          }
          metrics <- fair_recovery(
            est_fv[free_person],
            payload$fair_truth_batch[free_person, b],
            lower = lo_vec[free_person], upper = hi_vec[free_person]
          )
          for (column in names(metrics)) res_list[[column]][b] <- metrics[[column]]
        }
      }
    }

    if (ctx$keep_scores) {
      sc_list$Status[ix] <- ifelse(
        !person_observed, "not_observed",
        if (gate == "ready") ifelse(is.finite(persons), "evaluated", "nonfinite_score") else gate
      )
      if (gate == "ready") sc_list$Estimate[ix] <- persons + shift_i
      fixed_ix <- which(!free_person & person_observed)
      if (length(fixed_ix)) {
        sc_list$Estimate[ix[fixed_ix]] <- unname(ctx$person_anchors[ctx$design_people[fixed_ix]])
        sc_list$Status[ix[fixed_ix]] <- "fixed_by_design"
      }
      if (!is.null(ctx$reference_plan)) {
        sc_list$FairStatus[ix] <- ifelse(person_observed, res_list$FairStatus[b], "not_observed")
        if (gate == "ready" && !is.null(fair) && !inherits(fair, "error")) {
          values <- fair$Estimate[match(ctx$design_people, fair$Person)]
          sc_list$FairEstimate[ix] <- values
          sc_list$FairStatus[ix] <- ifelse(
            !person_observed, "not_observed",
            ifelse(is.finite(values), "evaluated", "nonfinite_score")
          )
        }
      }
    }

    fixed_origin <- any(obs_df$Person %in% names(ctx$person_anchors))
    rater_truth <- loc_truth_rater(r_sev_i[ctx$design_raters])
    if (fixed_origin) {
      rater_truth <- rater_truth + benchmark_rater_offset(obs_df, ctx$resolved_context_effects,
                                                          ctx$resolved_step_facet, ctx$step_means)
    } else if (length(obs_active_anchors)) rater_truth <- rater_truth - ctx$anchor_offset
    recovery <- rating_recovery(
      persons = persons[free_person],
      true_persons = payload$ability_batch[free_person, b] - shift_i,
      raters = stats::setNames(locations, ctx$design_raters),
      true_raters = rater_truth, fixed_origin = fixed_origin,
      gate = gate,
      rater_observed = rater_observed,
      anchored_raters = obs_active_anchors,
      facet_coefs = facet_coefs,
      context_facets = if (use_bundle) fit_ctx_facets else ctx$context_facets,
      context_effects = if (use_bundle) ctx$resolved_context_effects[fit_ctx_facets] else ctx$resolved_context_effects,
      step_facet = ctx$resolved_step_facet,
      obs_df = obs_df
    )
    for (column in names(recovery)) res_list[[column]][b] <- recovery[[column]]
    if (gate == "ready" && !res_list$Usable[b]) {
      res_list$Reason[b] <- paste(c(
        ready_reasons,
        if (any(free_person & !person_observed)) "unobserved_persons",
        if (any(free_person & person_observed & !is.finite(persons))) "nonfinite_person_scores"
      ), collapse = ", ")
    }
  }

  list(
    results = list2DF(res_list),
    intervals = if (!is.null(ci_list)) list2DF(ci_list) else NULL,
    influence = if (check_influence) fast_rbind_dfs(deletion_rows) else NULL,
    scores = if (!is.null(sc_list)) list2DF(sc_list) else NULL,
    diagnostics = diag_list,
    bias = if (!is.null(bias_list)) list2DF(bias_list) else NULL
  )
}
