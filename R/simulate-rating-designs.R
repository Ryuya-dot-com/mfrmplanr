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
                                    mml_fixed_sd = NULL, progress = NULL, bias_target = NULL) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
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

  model <- match.arg(model)
  methods <- if (missing(method)) {
    "MML"
  } else {
    if (!is.character(method) || !length(method) || anyNA(method)) {
      stop("`method` must name one or more supported estimators.", call. = FALSE)
    }
    unique(vapply(method, match.arg, character(1),
                  choices = c("MML", "JML", "CML", "JML_jeffreys")))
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
  if (!is.numeric(ability_mean) || length(ability_mean) != 1L || !is.finite(ability_mean)) {
    stop("`ability_mean` must be a finite number.", call. = FALSE)
  }
  for (m_i in methods) {
    if ((m_i %in% c("JML", "JML_jeffreys") && person_score != "auto") ||
        (m_i == "CML" && person_score == "EAP")) {
      stop("This calibration method does not support the requested person scoring.",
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
  combined <- do.call(rbind, unname(designs))
  if (!is.null(bias_target)) validate_bias_target(bias_target, combined)
  people <- sort(unique(combined$Person), method = "radix")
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
  if (anyDuplicated(names(contrasts))) stop("Give every contrast a distinct name across facets.", call. = FALSE)
  contrast_facets <- stats::setNames(c(rep("Rater", length(rater_contrasts)),
                                      rep("Criterion", length(criterion_contrasts))), names(contrasts))
  contrast_truth <- function(label, severities) {
    f <- contrast_facets[[label]]
    w <- contrasts[[label]]
    effect <- if (f == "Rater") severities else all_facet_effects[[f]]
    if (identical(f, resolved_step_facet)) effect <- effect + vapply(steps[names(effect)], mean, numeric(1))
    sum(w * effect[names(w)])
  }
  if (!is.null(rater_anchors)) {
    if (!is.numeric(rater_anchors) || !is.null(dim(rater_anchors)) || !length(rater_anchors) ||
        any(!is.finite(rater_anchors)) || is.null(names(rater_anchors)) ||
        anyDuplicated(names(rater_anchors)) || any(!names(rater_anchors) %in% unique(combined$Rater))) {
      stop("`rater_anchors` must give named finite values for one or more planned Rater IDs.",
           call. = FALSE)
    }
    if (any(abs(rater_anchors - rater_severity[names(rater_anchors)]) > 1e-10)) {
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
    !audit_is_linked_or_anchored(comparison$audits[[j]]$raters, anchor_names)
  }, logical(1))
  incomp <- !allow_partial & overview$IncompleteAssignments != 0L
  eligible <- !disconn & !incomp
  excluded <- ifelse(disconn & incomp, "disconnected_and_incomplete_rubric",
                     ifelse(disconn, "disconnected",
                            ifelse(incomp, "incomplete_rubric", "not_attempted")))

  if (any(eligible) &&
      (!requireNamespace("mfrmr", quietly = TRUE) ||
       utils::packageVersion("mfrmr") < "0.4.0")) {
    stop("Simulation requires 'mfrmr' version 0.4.0 or later.", call. = FALSE)
  }

  bias_null <- candidate_observed <- candidate_scores <- dropped <- NULL
  randomization <- NULL
  rng_initial <- NULL
  rater_matrix <- NULL
  if (any(eligible)) {
    if (is.null(seed)) {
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
    cell_index <- lapply(designs, function(d) match(key(d), key(unique_cells)))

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
        replicate_ids, seed, ability_mean, ability_sd,
        cell_severity, steps_mat, rating_min, cell_missing, rater_dropout,
        context_keys = ctx_keys, context_levels = ctx_levels,
        step_owner_keys = step_owner_keys,
        bn_model = bn_model, bn_risk = bn_risk,
        rater_panel = rater_panel, rater_mean = rater_mean_gen,
        rater_sd = rater_sd_gen, context_severity = ctx_only_severity, candidate_rows = cell_index, bias_target = bias_target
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
      ability <- matrix(stats::rnorm(as.double(length(people)) * nsim, mean = ability_mean, sd = ability_sd),
                        nrow = length(people), dimnames = list(people, NULL))
      person_index <- match(unique_cells$Person, people)
      scores <- matrix(0L, nrow(unique_cells), nsim)
      observed <- matrix(TRUE, nrow(unique_cells), nsim)
      if (!is.null(bias_target)) shifted <- matrix(0L, length(target_rows), nsim)
      for (i in seq_len(nsim)) {
        eta <- ability[person_index, i] - cell_severity
        u <- stats::runif(length(eta))
        scores[, i] <- draw_rating_scale(eta,
          if (shared_steps) thresholds else steps_mat[step_owner_keys, , drop = FALSE], u) + rating_min
        if (!is.null(bias_target)) {
          shifted[, i] <- draw_rating_scale(eta[target] - bias_target$shift,
            if (shared_steps) thresholds else steps_mat[step_owner_keys[target], , drop = FALSE], u[target]) + rating_min
        }
      }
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
  task_elig <- vapply(tasks, function(tk) eligible[tk$design_idx], logical(1))
  conditions$ObservedRatingCells <- ifelse(
    task_elig & is.null(bn_risk) & cell_missing == 0 & rater_dropout == 0,
    conditions$RatingCells,
    NA_integer_
  )
  conditions$ReferencePlan <- if (is.null(reference_plan)) "none" else "common"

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
    elig_j <- eligible[j]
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
      FixedPopulationMatchesTruth = NA,
      PopulationMean = NA_real_, PopulationSD = NA_real_,
      PersonsPlanned = length(design_people), RatersPlanned = length(design_raters),
      PersonsFinite = NA_integer_, RatersFinite = NA_integer_,
      PersonsEvaluated = 0L, RatersEvaluated = 0L,
      PartialPersonRMSE = NA_real_, RaterUsable = NA,
      PersonStatus = "not_attempted", RaterStatus = "not_attempted",
      Usable = NA, Status = excl_j,
      Reason = "", PersonRMSE = NA_real_, RaterRMSE = NA_real_,
      PersonR2 = NA_real_, PartialPersonR2 = NA_real_, ScaleRatio = NA_real_,
      stringsAsFactors = FALSE
    )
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
      r_shift <- if (length(active_anchors) > 0L) 0 else mean(r_sev_vec[unique(obs_rows_df$Rater)])
      ctx_shift <- sum(vapply(context_facets, function(f) {
        mean(resolved_context_effects[[f]][unique(obs_rows_df[[f]])])
      }, numeric(1)))
      st_shift <- if (shared_steps) {
        mean(thresholds)
      } else {
        obs_owners <- unique(obs_rows_df[[resolved_step_facet]])
        mean(vapply(steps[obs_owners], mean, numeric(1)))
      }
      r_shift + ctx_shift + st_shift
    }

    planned_active_anchors <- intersect(names(rater_anchors), design_raters)
    truth_shift <- if (rater_panel == "random") NA_real_ else compute_location_shift(design, planned_active_anchors)
    results$TruthLocationShift <- truth_shift
    results$TruthPopulationMean <- if (rater_panel == "random") NA_real_ else ability_mean - truth_shift
    if (pop_mode_i %in% c("fixed_standard_normal", "fixed_normal") && rater_panel != "random") {
      results$FixedPopulationMatchesTruth <- abs(ability_mean - truth_shift) < 1e-10 &&
        abs(ability_sd - population$sd) < 1e-10
    }

    intervals <- if (length(contrasts)) {
      tb <- expand.grid(Contrast = names(contrasts), Replicate = replicate_ids,
                        stringsAsFactors = FALSE)
      tb$Design <- name
      tb$Facet <- unname(contrast_facets[tb$Contrast])
      tb$Truth <- vapply(tb$Contrast, contrast_truth, numeric(1), severities = rater_severity)
      tb$Converged <- FALSE
      tb$Level <- interval_level
      tb$Attempted <- elig_j
      tb$Estimate <- tb$SE <- tb$Lower <- tb$Upper <- NA_real_
      tb$Covered <- NA; tb$Provided <- FALSE
      tb$Status <- if (elig_j) "fit_error" else excl_j
      tb$Reason <- ""
      tb
    } else NULL

    saved_scores <- if (keep_scores) {
      tb <- expand.grid(Person = design_people, Replicate = replicate_ids, stringsAsFactors = FALSE)
      tb$Design <- name
      tb$Truth <- if (any(eligible)) as.vector(ability[design_person_idx, , drop = FALSE]) else NA_real_
      tb$Estimate <- NA_real_
      tb$Status <- if (elig_j) "fit_error" else excl_j
      if (!is.null(reference_plan)) {
        tb$FairTruth <- if (any(eligible)) as.vector(fair_truth[design_person_idx, , drop = FALSE]) else NA_real_
        tb$FairEstimate <- NA_real_
        tb$FairStatus <- tb$Status
      }
      tb
    } else NULL

    diagnostics <- if (keep_diagnostics) lapply(replicate_ids, function(id)
      simulation_diagnostics(NULL, design, name, id, if (elig_j) "fit_error" else excl_j)) else NULL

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
    design_observed <- if (is.null(candidate_observed)) observed[cell_index[[j]], , drop = FALSE] else candidate_observed[[j]]
    if (!is.null(bias_target)) {
      null_design <- if (is.null(bias_null)) design_scores else bias_null[cell_index[[j]], , drop = FALSE]
      shifted_design <- null_design
      shifted_design[target_design, ] <- shifted[match(cell_index[[j]][target_design], target_rows), , drop = FALSE]
    }
    results$DroppedRaters <- if (is.null(dropped)) 0L else dropped[j, ]

    make_anchor_df <- function(obs_raters) {
      if (is.null(rater_anchors)) return(NULL)
      keep_a <- intersect(names(rater_anchors), obs_raters)
      if (!length(keep_a)) return(NULL)
      data.frame(Facet = "Rater", Level = keep_a, Anchor = unname(rater_anchors[keep_a]),
                 stringsAsFactors = FALSE)
    }

    engine <- function(data_arg, matrix_arg, anchors_arg) {
      mfrmr::mfrm_batch_fit(
        data_arg, person = "Person", facets = all_nonperson_facets,
        score = "Score", score_matrix = matrix_arg,
        model = model, method = method_i, person_score = person_score,
        step_facet = resolved_step_facet,
        anchors = anchors_arg,
        bias_facets = if (!is.null(bias_target)) c("Rater", "Criterion"),
        population_formula = if (method_i == "MML") population$formula,
        population_sd = if (method_i == "MML") population$sd,
        rating_min = rating_min, rating_max = rating_max,
        threads = threads, return_fits = TRUE
      )
    }

    components <- rep(overview$Components[j], nsim)
    refit <- function(columns, score_data) {
      complete <- colSums(design_observed[, columns, drop = FALSE]) == nrow(design)
      if (all(complete)) {
        return(engine(design, score_data[, columns, drop = FALSE], make_anchor_df(design_raters)))
      }
      realized <- lapply(columns, function(i) {
        d <- design[design_observed[, i], , drop = FALSE]
        d$Score <- score_data[design_observed[, i], i]
        d
      })
      valid <- rep(TRUE, length(columns))
      for (b in which(!complete)) {
        d <- realized[[b]]
        if (!nrow(d)) {
          components[columns[b]] <<- 0L
          valid[b] <- FALSE
        } else {
          aud_b <- audit_rating_design(d, context_facets = context_facets)
          components[columns[b]] <<- length(unique(aud_b$raters$Component))
          valid[b] <- audit_is_linked_or_anchored(aud_b$raters, names(rater_anchors))
        }
      }
      out <- lapply(columns, function(i) structure(list(
        message = if (components[i] == 0L) "no_observed_ratings" else "observed_disconnected",
        call = NULL), class = c("mfrmplanr_design_error", "error", "condition")))
      if (any(valid)) {
        if (all(complete[valid])) {
          out[valid] <- engine(design, score_data[, columns[valid], drop = FALSE],
                               make_anchor_df(design_raters))
        } else if (is.null(rater_anchors)) {
          out[valid] <- engine(realized[valid], NULL, NULL)
        } else {
          # Under partial/full anchoring with missingness, observed rater sets can vary by replicate
          for (b in which(valid)) {
            obs_r_b <- unique(realized[[b]]$Rater)
            out[[b]] <- engine(realized[b], NULL, make_anchor_df(obs_r_b))[[1L]]
          }
        }
      }
      out
    }

    fit_batch <- function(columns, score_data) {
      fits <- tryCatch(suppressWarnings(refit(columns, score_data)), error = identity)
      if (inherits(fits, "error")) {
        fits <- lapply(columns, function(i) tryCatch(suppressWarnings(refit(i, score_data))[[1L]], error = identity))
      }
      fits
    }
    step_groups <- if (!shared_steps) split(seq_len(nrow(design)), design[[resolved_step_facet]])
    missing_steps <- function(values, obs) {
      if (shared_steps) return(n_steps + 1L - length(unique(values[obs])))
      sum(vapply(step_groups, function(rows) {
        n_steps + 1L - length(unique(values[rows[obs[rows]]]))
      }, integer(1)))
    }
    report(0L, "fitting")
    n_dp <- length(design_people)
    for (start in seq.int(1L, nsim, by = batch_size)) {
      indices <- seq.int(start, min(nsim, start + as.double(batch_size) - 1))
      fits <- fit_batch(indices, design_scores)
      if (!is.null(bias_target)) {
        report(start - 1L, "screening the null and shifted cell")
        null_fits <- if (is.null(bias_null)) fits else fit_batch(indices, null_design)
        shifted_fits <- fit_batch(indices, shifted_design)
      }
      for (b in seq_along(indices)) {
        i <- indices[b]
        r_sev_i <- if (rater_panel == "random") rater_matrix[, i] else rater_severity
        true_raters <- r_sev_i[design_raters]
        fit <- fits[[b]]
        ix <- (as.double(i) - 1) * n_dp + seq_len(n_dp)
        indices_ci <- (as.double(i) - 1) * length(contrasts) + seq_along(contrasts)
        if (!is.null(intervals) && rater_panel == "random") {
          for (row in indices_ci[intervals$Facet[indices_ci] == "Rater"])
            intervals$Truth[row] <- contrast_truth(intervals$Contrast[row], r_sev_i)
        }
        if (keep_diagnostics && inherits(fit, "error")) {
          diagnostics[[i]] <- simulation_diagnostics(
            NULL, design, name, replicate_ids[i],
            if (inherits(fit, "mfrmplanr_design_error")) conditionMessage(fit) else "fit_error"
          )
        }
        obs <- design_observed[, i]
        obs_df <- design[obs, , drop = FALSE]
        person_observed <- design_people %in% obs_df$Person
        rater_observed <- design_raters %in% obs_df$Rater
        obs_active_anchors <- intersect(names(rater_anchors), unique(obs_df$Rater))

        if (keep_scores) {
          saved_scores$Status[ix[!person_observed]] <- "not_observed"
          if (!is.null(reference_plan)) saved_scores$FairStatus[ix[!person_observed]] <- "not_observed"
        }
        results$ObservedRatingCells[i] <- sum(obs)
        results$ObservedPersons[i] <- length(unique(obs_df$Person))
        results$ObservedRaters[i] <- length(unique(obs_df$Rater))
        results$ObservedComponents[i] <- components[i]
        shift_i <- if (any(obs)) compute_location_shift(obs_df, obs_active_anchors, r_sev_i) else NA_real_
        results$TruthLocationShift[i] <- shift_i
        results$TruthPopulationMean[i] <- ability_mean - shift_i
        if (pop_mode_i %in% c("fixed_standard_normal", "fixed_normal")) {
          results$FixedPopulationMatchesTruth[i] <- is.finite(shift_i) &&
            abs(ability_mean - shift_i) < 1e-10 && abs(ability_sd - population$sd) < 1e-10
        }
        results$MissingCategories[i] <- n_steps + 1L - length(unique(design_scores[obs, i]))
        results$MissingStepCategories[i] <- if (shared_steps) results$MissingCategories[i] else
          missing_steps(design_scores[, i], obs)
        if (!is.null(bias_target)) {
          null_missing <- if (is.null(bias_null)) results$MissingStepCategories[i] else missing_steps(null_design[, i], obs)
          null <- screen_bias_cells(null_fits[[b]], null_missing, family, bias_target)
          alt <- screen_bias_cells(shifted_fits[[b]], missing_steps(shifted_design[, i], obs), family, bias_target)
          bias_runs$ObservedTargetRatings[i] <- sum(target_design & obs)
          bias_runs$NullStatus[i] <- null$status
          bias_runs$ShiftedStatus[i] <- alt$status
          bias_runs$NullMinP[i] <- null$min_p
          bias_runs$NullMinHolm[i] <- null$min_holm
          bias_runs$TargetP[i] <- alt$target_p
          bias_runs$TargetHolm[i] <- alt$target_holm
        }
        if (inherits(fit, "mfrmplanr_design_error")) {
          results$Attempted[i] <- FALSE
          results$Status[i] <- conditionMessage(fit)
          results$PersonStatus[i] <- results$RaterStatus[i] <- conditionMessage(fit)
          if (!is.null(intervals)) {
            intervals$Attempted[indices_ci] <- FALSE
            intervals$Status[indices_ci] <- conditionMessage(fit)
          }
          if (keep_scores) saved_scores$Status[ix[person_observed]] <- conditionMessage(fit)
          if (!is.null(reference_plan)) {
            results$FairStatus[i] <- conditionMessage(fit)
            if (keep_scores) saved_scores$FairStatus[ix[person_observed]] <- conditionMessage(fit)
          }
          next
        }
        results$Usable[i] <- FALSE
        results$RaterUsable[i] <- FALSE
        if (inherits(fit, "error")) {
          if (!is.null(intervals)) intervals$Reason[indices_ci] <- conditionMessage(fit)
          results$Status[i] <- "fit_error"
          if (!is.null(reference_plan)) {
            results$FairStatus[i] <- "fit_error"
            results$FairReason[i] <- conditionMessage(fit)
          }
          results$PersonStatus[i] <- results$RaterStatus[i] <- "fit_error"
          results$Reason[i] <- conditionMessage(fit)
          next
        }
        if (method_i == "MML") {
          results$PopulationMean[i] <- if (pop_mode_i %in% c("fixed_standard_normal", "fixed_normal", "estimate_sd")) {
            0
          } else {
            unname(fit$population$coefficients["(Intercept)"])
          }
          results$PopulationSD[i] <- fit$population$sigma
        }
        result <- summary(fit)
        results$Iterations[i] <- as.integer(result$overview$Iterations)
        results$Converged[i] <- isTRUE(result$overview$Converged)
        results$InferenceReady[i] <- isTRUE(result$readiness$ready)
        results$Status[i] <- result$readiness$status
        if (keep_diagnostics) {
          diagnostics[[i]] <- simulation_diagnostics(fit, design, name, replicate_ids[i], results$Status[i])
        }
        results$Reason[i] <- paste(result$readiness$reason_codes, collapse = ", ")
        if (results$MissingStepCategories[i] > 0L) {
          results$Reason[i] <- paste(c(result$readiness$reason_codes,
                                       "missing_step_categories"), collapse = ", ")
        }
        persons <- stats::coef(fit, type = "person")[paste0("Person:", design_people)]
        facet_coefs <- stats::coef(fit, type = "facets")
        locations <- facet_coefs[paste0("Rater:", design_raters)]
        gate <- if (!results$InferenceReady[i]) "inference_not_ready" else
          if (results$MissingStepCategories[i] > 0L) "missing_step_categories" else "ready"

        if (!is.null(intervals)) {
          intervals$Converged[indices_ci] <- results$Converged[i]
          intervals$Status[indices_ci] <- gate
          intervals$Reason[indices_ci] <- results$Reason[i]
          if (gate == "ready") {
            covariances <- lapply(unique(contrast_facets), function(f)
              tryCatch(stats::vcov(fit, facet = f, se_type = "model"), error = identity))
            names(covariances) <- unique(contrast_facets)
            for (row in indices_ci) {
              f <- intervals$Facet[row]
              w <- contrasts[[intervals$Contrast[row]]]
              covariance <- covariances[[f]]
              ids <- names(w)
              coefs <- stats::setNames(facet_coefs[paste0(f, ":", ids)], ids)
              if (inherits(covariance, "error")) {
                intervals$Status[row] <- "covariance_error"
                intervals$Reason[row] <- conditionMessage(covariance)
              } else {
                ci <- rater_contrast_interval(
                  coefs, covariance,
                  w, intervals$Truth[row], interval_level,
                  anchored_ids = if (f == "Rater") obs_active_anchors else character()
                )
                for (column in names(ci)) intervals[row, column] <- ci[[column]]
              }
            }
          }
        }
        if (!is.null(reference_plan)) {
          results$FairStatus[i] <- gate
          if (gate == "ready") {
            fair <- tryCatch(
              suppressWarnings(mfrmr::fair_average_table(
                fit, reference_plan = reference_plan,
                fair_se = TRUE, ci_level = interval_level
              )$reference_scores),
              error = function(e) {
                tryCatch(mfrmr::fair_average_table(fit, reference_plan = reference_plan)$reference_scores,
                         error = identity)
              }
            )
            if (inherits(fair, "error")) {
              results$FairStatus[i] <- "fair_error"
              results$FairReason[i] <- conditionMessage(fair)
            } else {
              m_idx <- match(design_people, fair$Person)
              lo_vec <- if ("Lower" %in% names(fair)) fair$Lower[m_idx] else NULL
              hi_vec <- if ("Upper" %in% names(fair)) fair$Upper[m_idx] else NULL
              metrics <- fair_recovery(
                fair$Estimate[m_idx],
                fair_truth[design_person_idx, i],
                lower = lo_vec, upper = hi_vec
              )
              for (column in names(metrics)) results[i, column] <- metrics[[column]]
            }
          }
        }
        if (keep_scores) {
          saved_scores$Status[ix] <- ifelse(
            !person_observed, "not_observed",
            if (gate == "ready") ifelse(is.finite(persons), "evaluated", "nonfinite_score") else gate
          )
          if (gate == "ready") saved_scores$Estimate[ix] <- persons + shift_i
          if (!is.null(reference_plan)) {
            saved_scores$FairStatus[ix] <- ifelse(person_observed, results$FairStatus[i], "not_observed")
            if (gate == "ready" && !inherits(fair, "error")) {
              values <- fair$Estimate[match(design_people, fair$Person)]
              saved_scores$FairEstimate[ix] <- values
              saved_scores$FairStatus[ix] <- ifelse(
                !person_observed, "not_observed",
                ifelse(is.finite(values), "evaluated", "nonfinite_score")
              )
            }
          }
        }
        recovery <- rating_recovery(
          persons = persons,
          true_persons = ability[design_person_idx, i] - shift_i,
          raters = stats::setNames(locations, design_raters),
          true_raters = true_raters,
          gate = gate,
          rater_observed = rater_observed,
          anchored_raters = obs_active_anchors,
          facet_coefs = facet_coefs,
          context_facets = context_facets,
          context_effects = resolved_context_effects,
          step_facet = resolved_step_facet,
          obs_df = obs_df
        )
        for (column in names(recovery)) results[i, column] <- recovery[[column]]
        if (gate == "ready" && !results$Usable[i]) {
          results$Reason[i] <- paste(c(
            result$readiness$reason_codes,
            if (any(!person_observed)) "unobserved_persons",
            if (any(person_observed & !is.finite(persons))) "nonfinite_person_scores"
          ), collapse = ", ")
        }
      }
      rm(fits, fit)
      report(max(indices), "processed")
    }
    list(metrics = results, intervals = intervals, scores = saved_scores, diagnostics = diagnostics, bias = bias_runs)
  })

  diagnostic_results <- if (keep_diagnostics) {
    entries <- unlist(lapply(runs, `[[`, "diagnostics"), recursive = FALSE)
    list(measures = do.call(rbind, lapply(entries, `[[`, "measures")),
         reliability = do.call(rbind, lapply(entries, `[[`, "reliability")))
  } else NULL
  score_results <- do.call(rbind, lapply(runs, `[[`, "scores"))
  contrast_intervals <- do.call(rbind, lapply(runs, `[[`, "intervals"))
  bias_results <- do.call(rbind, lapply(runs, `[[`, "bias"))
  runs <- lapply(runs, `[[`, "metrics")
  summaries <- do.call(rbind, lapply(runs, summarize_rating_simulation))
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
    keep_diagnostics = keep_diagnostics, keep_scores = keep_scores,
    cell_missing = cell_missing, rater_dropout = rater_dropout,
    allow_partial = allow_partial, rater_anchors = rater_anchors,
    bn_model = bn_model, bn_risk = bn_risk,
    rater_panel = rater_panel, rater_mean = rater_mean_gen, rater_sd = rater_sd_gen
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
    replicates = do.call(rbind, runs),
    settings = settings_out,
    comparison = comparison_out
  ), class = "mfrmplanr_simulation")
  if (!is.null(bias_target)) {
    output$settings$bias_target <- bias_target
    output$bias_screen <- bias_results
  }
  output$specification <- simulation_specification(output$settings, comparison_out$designs)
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

audit_is_linked_or_anchored <- function(audit_raters, anchor_names = NULL) {
  comps <- unique(audit_raters$Component)
  if (length(comps) <= 1L) return(TRUE)
  if (is.null(anchor_names) || !length(anchor_names)) return(FALSE)
  by_comp <- split(audit_raters$Rater, audit_raters$Component)
  all(vapply(by_comp, function(rs) any(rs %in% anchor_names), logical(1)))
}

# Counts of finite estimates describe availability, not permission for inference.
rating_recovery <- function(persons, true_persons, raters, true_raters, gate,
                            rater_observed = rep(TRUE, length(raters)),
                            anchored_raters = character(),
                            facet_coefs = NULL, context_facets = character(),
                            context_effects = list(), step_facet = NULL,
                            obs_df = NULL) {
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
  out$PersonStatus <- if (all(finite)) "all_scores" else
    if (any(finite)) "partial_scores" else "no_finite_scores"
  if (any(finite)) {
    ep <- persons[finite]
    tp <- true_persons[finite]
    out$PartialPersonRMSE <- sqrt(mean((ep - tp)^2))
    if (length(ep) >= 2L && stats::sd(ep) > 1e-12 && stats::sd(tp) > 1e-12) {
      out$PartialPersonR2 <- as.numeric(stats::cor(ep, tp)^2)
    }
  }
  if (all(finite)) {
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
  } else if (length(anchored_raters) == 0L && length(raters) < 2L) {
    out$RaterStatus <- "single_rater"
  } else if (!all(finite_raters[free_mask])) {
    out$RaterStatus <- "nonfinite_rater_estimates"
  } else if (length(anchored_raters) > 0L) {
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
    TruthPopulationSD = run$TruthPopulationSD[1L],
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
    PersonEvaluationRate = sum(as.double(run$PersonsEvaluated)) / sum(as.double(run$PersonsPlanned)),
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
mml_fit_population <- function(mode, fixed_sd = NULL) {
  if (is.null(mode)) mode <- "fixed_standard_normal"
  formula <- switch(mode, estimate = ~ 1, estimate_mean = ~ 1, estimate_sd = ~ 0, NULL)
  sd <- if (mode %in% c("fixed_standard_normal", "fixed_normal", "estimate_mean")) {
    if (is.null(fixed_sd)) 1 else fixed_sd
  }
  list(formula = formula, sd = sd)
}
