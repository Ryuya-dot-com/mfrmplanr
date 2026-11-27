simulate_rating_designs <- function(comparison, thresholds, rater_severity,
                                    criterion_difficulty, nsim = 100L,
                                    ability_sd = 1, rating_min = 0L,
                                    batch_size = 10L, threads = 1L,
                                    model = c("RSM", "PCM"),
                                    method = c("MML", "JML", "CML", "JML_jeffreys"),
                                    person_score = c("auto", "EAP", "WLE"),
                                    mml_population = c("fixed_standard_normal", "estimate"),
                                    ability_mean = 0, reference_plan = NULL,
                                    seed = NULL, replicate_ids = seq_len(nsim),
                                    rater_contrasts = NULL, interval_level = 0.95,
                                    keep_scores = FALSE, cell_missing = 0, rater_dropout = 0,
                                    allow_partial = FALSE, rater_anchors = NULL,
                                    keep_diagnostics = FALSE) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  if (!is.logical(keep_scores) || length(keep_scores)!=1L || is.na(keep_scores))
    stop("`keep_scores` must be TRUE or FALSE.", call.=FALSE)
  for (prob in list(cell_missing,rater_dropout))
    if(!is.numeric(prob)||length(prob)!=1L||!is.finite(prob)||prob<0||prob>1)
      stop("Missingness probabilities must be in [0, 1].",call.=FALSE)
  if((cell_missing>0 || rater_dropout>0) && is.null(seed))
    stop("An explicit seed is required for reproducible missingness.",call.=FALSE)
  if(!is.logical(allow_partial)||length(allow_partial)!=1L||is.na(allow_partial))
    stop("`allow_partial` must be TRUE or FALSE.",call.=FALSE)
  if (!is.logical(keep_diagnostics) || length(keep_diagnostics)!=1L || is.na(keep_diagnostics))
    stop("`keep_diagnostics` must be TRUE or FALSE.",call.=FALSE)
  model <- match.arg(model)
  method <- match.arg(method)
  person_score <- match.arg(person_score)
  population_explicit <- !missing(mml_population)
  mml_population <- match.arg(mml_population)
  if (method != "MML" && population_explicit) {
    stop("`mml_population` applies only to MML calibration.", call. = FALSE)
  }
  population_mode <- if (method == "MML") mml_population else "not_applicable"
  if (!is.numeric(ability_mean) || length(ability_mean) != 1L ||
      !is.finite(ability_mean)) {
    stop("`ability_mean` must be a finite number.", call. = FALSE)
  }
  if ((method %in% c("JML", "JML_jeffreys") && person_score != "auto") ||
      (method == "CML" && person_score == "EAP")) {
    stop("This calibration method does not support the requested person scoring.",
         call. = FALSE)
  }
  score_method <- if (method == "MML") {
    if (person_score == "auto") "EAP" else person_score
  } else if (method == "CML") "WLE" else method
  criteria <- sort(unique(comparison$designs[[1L]]$Criterion), method = "radix")
  valid_steps <- function(x) is.numeric(x) && is.null(dim(x)) &&
    length(x) > 0L && all(is.finite(x))
  shared_steps <- model=="RSM"
  if (shared_steps) {
    if (!valid_steps(thresholds)) {
      stop("RSM `thresholds` must be a finite numeric vector.", call. = FALSE)
    }
    steps <- stats::setNames(rep(list(thresholds), length(criteria)), criteria)
  } else {
    if (!is.list(thresholds) || is.null(names(thresholds)) ||
        anyDuplicated(names(thresholds)) || !setequal(names(thresholds), criteria) ||
        !all(vapply(thresholds, valid_steps, logical(1))) ||
        length(unique(lengths(thresholds))) != 1L) {
      stop("PCM `thresholds` must be a named list with equally many finite steps for every criterion.",
           call. = FALSE)
    }
    steps <- thresholds[criteria]
  }
  n_steps <- length(steps[[1L]])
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
  if (!whole_number(rating_min) || rating_min < -.Machine$integer.max ||
      as.double(rating_min) + n_steps > .Machine$integer.max) {
    stop("`rating_min` and the implied maximum must be representable integers.",
         call. = FALSE)
  }
  for (arg in c("batch_size", "threads")) {
    value <- get(arg, inherits = FALSE)
    if (!whole_number(value) || value < 1 || value > .Machine$integer.max) {
      stop("`", arg, "` must be a positive whole number.", call. = FALSE)
    }
  }
  rating_max <- rating_min + n_steps

  # Canonical ID order makes random draws and fitted level order independent
  # of candidate order and the order of input rows.
  designs <- lapply(comparison$designs, function(d) {
    d <- d[do.call(order, c(d, list(method = "radix"))), , drop = FALSE]
    rownames(d) <- NULL
    d
  })
  if (!is.null(reference_plan)) reference_plan <- validate_reference_plan(reference_plan, designs)
  rater_contrasts <- validate_rater_contrasts(rater_contrasts, designs)
  if (!is.numeric(interval_level) || length(interval_level) != 1L ||
      !is.finite(interval_level) || interval_level <= 0 || interval_level >= 1)
    stop("`interval_level` must be a finite number strictly between zero and one.", call. = FALSE)
  overview <- comparison$overview
  disconn <- overview$Components != 1L & is.null(rater_anchors)
  incomp <- !allow_partial & overview$IncompleteAssignments != 0L
  eligible <- !disconn & !incomp
  excluded <- ifelse(disconn & incomp, "disconnected_and_incomplete_rubric",
                     ifelse(disconn, "disconnected",
                            ifelse(incomp, "incomplete_rubric", "not_attempted")))
  combined <- do.call(rbind, unname(designs))
  people <- sort(unique(combined$Person), method = "radix")
  check_effects(rater_severity, unique(combined$Rater), "rater_severity")
  check_effects(criterion_difficulty, unique(combined$Criterion), "criterion_difficulty")
  if(!is.null(rater_anchors)) {
    check_effects(rater_anchors,unique(combined$Rater),"rater_anchors")
    if(!is.null(rater_contrasts))
      stop("Fixed-rater planning currently supports RSM/PCM without rater interval contrasts.",call.=FALSE)
    if(any(abs(rater_anchors-rater_severity[names(rater_anchors)])>1e-10))
      stop("Fixed-rater planning currently requires anchors equal to generating severities.",call.=FALSE)
  }
  if (any(eligible) &&
      (!requireNamespace("mfrmr", quietly = TRUE) ||
       utils::packageVersion("mfrmr") < "0.3.2")) {
    stop("Simulation requires 'mfrmr' version 0.3.2 or later.", call. = FALSE)
  }

  randomization <- NULL
  rng_initial <- NULL
  if (any(eligible)) {
    if (is.null(seed)) {
      if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) stats::runif(1L)
      rng_initial <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    }
    # Equal cells use the same latent person and the same conditional draw.
    unique_cells <- unique(combined)
    unique_cells <- unique_cells[do.call(order, c(unique_cells, list(method = "radix"))), ]
    # Integer codes avoid collisions when user IDs contain separators.
    levels <- lapply(unique_cells, unique)
    key <- function(d) do.call(paste, Map(match, d, levels))
    cell_index <- lapply(designs, function(d) match(key(d), key(unique_cells)))
    if (!is.null(seed)) {
      generated <- simulation_stream_draws(unique_cells, people,
        sort(unique(combined$Rater), method = "radix"), criteria,
        replicate_ids, seed, ability_mean, ability_sd,
        rater_severity[unique_cells$Rater] + criterion_difficulty[unique_cells$Criterion],
        do.call(rbind, steps), rating_min, cell_missing, rater_dropout)
      ability <- generated$ability
      scores <- generated$scores
      observed <- generated$observed
      randomization <- generated$randomization
      rm(generated)
    } else {
    ability <- matrix(stats::rnorm(as.double(length(people)) * nsim, mean = ability_mean, sd = ability_sd),
                      nrow = length(people), dimnames = list(people, NULL))
    person_index <- match(unique_cells$Person, people)
    severity <- rater_severity[unique_cells$Rater] +
      criterion_difficulty[unique_cells$Criterion]
    scores <- matrix(0L, nrow(unique_cells), nsim)
    observed <- matrix(TRUE,nrow(unique_cells),nsim)
    for (i in seq_len(nsim)) {
      eta <- ability[person_index, i] - severity
      scores[, i] <- draw_rating_scale(eta,
        if (model == "RSM") thresholds else do.call(rbind, steps)[unique_cells$Criterion, , drop = FALSE]) + rating_min
    }
    }
  }

  rng_after_generation <- if (any(eligible) && is.null(seed)) get(".Random.seed", envir = .GlobalEnv) else NULL
  conditions <- overview
  conditions$MaxRatersPerEssay <- vapply(comparison$audits,
    function(a) max(a$examinees$Raters), integer(1))
  conditions$GeneratingModel <- conditions$FittedModel <- model
  conditions$Method <- method
  conditions$ScoreMethod <- score_method
  conditions$PopulationMode <- population_mode
  conditions$Panel <- "fixed"
  conditions$Missingness <- if(cell_missing>0 || rater_dropout>0) "independent_cell_and_rater_loss" else "none"
  conditions$CellMissingProbability <- cell_missing
  conditions$RaterDropoutProbability <- rater_dropout
  conditions$AssignmentSource <- "supplied_design"
  conditions$ObservedRatingCells <- ifelse(eligible & cell_missing==0 & rater_dropout==0, conditions$RatingCells, NA_integer_)
  conditions$ReferencePlan <- if (is.null(reference_plan)) "none" else "common"

  fair_truth <- if (!is.null(reference_plan) && any(eligible))
    matrix(true_fair_average(as.vector(ability), reference_plan, rater_severity,
                            criterion_difficulty, steps, rating_min), nrow = length(people)) else NULL
  runs <- lapply(seq_along(designs), function(j) {
    name <- names(designs)[j]
    results <- data.frame(Design = name, Replicate = replicate_ids,
                          ObservedRatingCells = NA_integer_, ObservedPersons = NA_integer_,
                          ObservedRaters = NA_integer_, ObservedComponents = NA_integer_,
                          Attempted = eligible[j], Converged = NA, Iterations = NA_integer_,
                          InferenceReady = NA, MissingCategories = NA_integer_,
                          MissingStepCategories = NA_integer_, ScoreMethod = score_method,
                          TruthLocationShift = NA_real_,
                          PopulationMode = population_mode,
                          TruthPopulationMean = NA_real_, TruthPopulationSD = ability_sd,
                          FixedPopulationMatchesTruth = NA,
                          PopulationMean = NA_real_, PopulationSD = NA_real_,
                          PersonsPlanned = length(people), RatersPlanned = length(unique(designs[[j]]$Rater)),
                          PersonsFinite = NA_integer_, RatersFinite = NA_integer_,
                          PersonsEvaluated = 0L, RatersEvaluated = 0L,
                          PartialPersonRMSE = NA_real_, RaterUsable = NA,
                          PersonStatus = "not_attempted", RaterStatus = "not_attempted",
                          Usable = NA, Status = excluded[j],
                          Reason = "", PersonRMSE = NA_real_, RaterRMSE = NA_real_)

    if (!is.null(reference_plan)) {
      results$FairEvaluated <- 0L
      results$FairRMSE <- results$FairBias <- results$PartialFairRMSE <- NA_real_
      results$FairStatus <- "not_attempted"
      results$FairReason <- ""
    }
    design <- designs[[j]]
    # Each fitted non-person facet and each step owner is centered by level.
    truth_shift <- (if(is.null(rater_anchors)) mean(rater_severity[unique(design$Rater)]) else 0) +
      mean(criterion_difficulty[criteria]) + mean(vapply(steps, mean, numeric(1)))
    results$TruthLocationShift <- truth_shift
    results$TruthPopulationMean <- ability_mean - truth_shift
    if (population_mode == "fixed_standard_normal") {
      results$FixedPopulationMatchesTruth <- abs(ability_mean - truth_shift) < 1e-10 &&
        abs(ability_sd - 1) < 1e-10
    }
    intervals <- if (!is.null(rater_contrasts)) {
      tb <- expand.grid(Contrast=names(rater_contrasts), Replicate=replicate_ids,
                        stringsAsFactors=FALSE)
      tb$Design <- name
      tb$Truth <- vapply(rater_contrasts, function(w) sum(w*rater_severity[names(w)]), numeric(1))[tb$Contrast]
      tb$Level <- interval_level
      tb$Attempted <- eligible[j]
      tb$Estimate <- tb$SE <- tb$Lower <- tb$Upper <- NA_real_
      tb$Covered <- NA; tb$Provided <- FALSE
      tb$Status <- if (eligible[j]) "fit_error" else excluded[j]
      tb$Reason <- ""
      tb
    } else NULL
    saved_scores <- if (keep_scores) {
      tb <- expand.grid(Person=people,Replicate=replicate_ids,stringsAsFactors=FALSE)
      tb$Design <- name
      tb$Truth <- if (any(eligible)) as.vector(ability) else NA_real_
      tb$Estimate <- NA_real_
      tb$Status <- if (eligible[j]) "fit_error" else excluded[j]
      if (!is.null(reference_plan)) {
        tb$FairTruth <- if (any(eligible)) as.vector(fair_truth) else NA_real_
        tb$FairEstimate <- NA_real_
        tb$FairStatus <- tb$Status
      }
      tb
    } else NULL
    diagnostics <- if(keep_diagnostics) lapply(replicate_ids,function(id)
      simulation_diagnostics(NULL,design,name,id,if(eligible[j]) "fit_error" else excluded[j])) else NULL
    if (!eligible[j]) return(list(metrics=results, intervals=intervals, scores=saved_scores, diagnostics=diagnostics))
    design_scores <- scores[cell_index[[j]], , drop = FALSE]
    engine <- function(data, matrix) mfrmr::mfrm_batch_fit(
      data, person = "Person", facets = c("Rater", "Criterion"),
      score = "Score", score_matrix = matrix,
      model = model, method = method, person_score = person_score,
      step_facet = if (!shared_steps) "Criterion" else NULL,
      anchors = if(is.null(rater_anchors)) NULL else data.frame(Facet="Rater",Level=names(rater_anchors),Anchor=unname(rater_anchors)),
      population_formula = if (population_mode == "estimate") ~ 1 else NULL,
      rating_min = rating_min, rating_max = rating_max,
      threads = threads, return_fits = TRUE)
    design_observed <- observed[cell_index[[j]],,drop=FALSE]
    components <- rep(overview$Components[j], nsim)
    refit <- function(columns) {
      complete <- colSums(design_observed[, columns, drop = FALSE]) == nrow(design)
      if (all(complete)) return(engine(design, design_scores[, columns, drop = FALSE]))
      realized <- lapply(columns, function(i) {
        d <- design[design_observed[, i], , drop = FALSE]
        d$Score <- design_scores[design_observed[, i], i]
        d
      })
      for (b in which(!complete)) {
        d <- realized[[b]]
        components[columns[b]] <<- if (nrow(d)) {
          length(unique(audit_rating_design(d)$raters$Component))
        } else 0L
      }
      valid <- components[columns] > 0L &
        (components[columns] == 1L | !is.null(rater_anchors))
      out <- lapply(columns, function(i) structure(list(
        message = if (components[i] == 0L) "no_observed_ratings" else "observed_disconnected",
        call = NULL), class = c("mfrmplanr_design_error", "error", "condition")))
      if (any(valid)) {
        fitted <- if (all(complete[valid])) {
          engine(design, design_scores[, columns[valid], drop = FALSE])
        } else engine(realized[valid], NULL)
        out[valid] <- fitted
      }
      out
    }
    for (start in seq.int(1L, nsim, by = batch_size)) {
      indices <- seq.int(start, min(nsim, start + as.double(batch_size) - 1))
      fits <- tryCatch(refit(indices), error = identity)
      if (inherits(fits, "error")) {
        # Isolate failed replicates without discarding other fits in the batch.
        fits <- lapply(indices, function(i) tryCatch(refit(i)[[1L]], error = identity))
      }
      raters <- unique(design$Rater)
      true_raters <- rater_severity[raters]
      for (b in seq_along(indices)) {
        i <- indices[b]
        fit <- fits[[b]]
        ix <- (as.double(i) - 1) * length(people) + seq_along(people)
        indices_ci <- (as.double(i) - 1) * length(rater_contrasts) + seq_along(rater_contrasts)
        if(keep_diagnostics && inherits(fit,"error")) diagnostics[[i]] <-
          simulation_diagnostics(NULL,design,name,replicate_ids[i],
            if(inherits(fit,"mfrmplanr_design_error")) conditionMessage(fit) else "fit_error")
        obs <- design_observed[,i]
        person_observed <- people %in% design$Person[obs]
        rater_observed <- raters %in% design$Rater[obs]
        if (keep_scores) {
          saved_scores$Status[ix[!person_observed]] <- "not_observed"
          if (!is.null(reference_plan)) saved_scores$FairStatus[ix[!person_observed]] <- "not_observed"
        }
        results$ObservedRatingCells[i] <- sum(obs)
        results$ObservedPersons[i] <- length(unique(design$Person[obs]))
        results$ObservedRaters[i] <- length(unique(design$Rater[obs]))
        results$ObservedComponents[i] <- components[i]
        shift_i <- if(any(obs)) (if(is.null(rater_anchors)) mean(rater_severity[unique(design$Rater[obs])]) else 0) +
          mean(criterion_difficulty[unique(design$Criterion[obs])]) + mean(vapply(steps[unique(design$Criterion[obs])],mean,numeric(1))) else NA_real_
        results$TruthLocationShift[i] <- shift_i
        results$TruthPopulationMean[i] <- ability_mean-shift_i
        if(population_mode=="fixed_standard_normal") results$FixedPopulationMatchesTruth[i]<-is.finite(shift_i) && abs(ability_mean-shift_i)<1e-10 && abs(ability_sd-1)<1e-10
        if(inherits(fit,"mfrmplanr_design_error")) {
          results$Attempted[i]<-FALSE;results$Status[i]<-conditionMessage(fit)
          results$PersonStatus[i]<-results$RaterStatus[i]<-conditionMessage(fit)
          if(!is.null(intervals)) {
            intervals$Attempted[indices_ci] <- FALSE
            intervals$Status[indices_ci] <- conditionMessage(fit)
          }
          if (keep_scores) saved_scores$Status[ix[person_observed]] <- conditionMessage(fit)
          if(!is.null(reference_plan)) {
            results$FairStatus[i]<-conditionMessage(fit)
            if (keep_scores) saved_scores$FairStatus[ix[person_observed]] <- conditionMessage(fit)
          }
          next
        }
        results$MissingCategories[i] <- n_steps + 1L - length(unique(design_scores[obs, i]))
        results$MissingStepCategories[i] <- if (shared_steps) {
          results$MissingCategories[i]
        } else sum(vapply(criteria, function(id) n_steps + 1L -
          length(unique(design_scores[obs & design$Criterion == id, i])), integer(1)))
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
        if (method == "MML") {
          results$PopulationMean[i] <- if (population_mode == "fixed_standard_normal") 0 else
            unname(fit$population$coefficients["(Intercept)"])
          results$PopulationSD[i] <- fit$population$sigma
        }
        result <- summary(fit)
        results$Iterations[i] <- as.integer(result$overview$Iterations)
        results$Converged[i] <- isTRUE(result$overview$Converged)
        results$InferenceReady[i] <- isTRUE(result$readiness$ready)
        results$Status[i] <- result$readiness$status
        if(keep_diagnostics) diagnostics[[i]] <- simulation_diagnostics(fit,design,name,replicate_ids[i],results$Status[i])
        results$Reason[i] <- paste(result$readiness$reason_codes, collapse = ", ")
        if (results$MissingStepCategories[i] > 0L) {
          results$Reason[i] <- paste(c(result$readiness$reason_codes,
                                      "missing_step_categories"), collapse = ", ")
        }
        persons <- stats::coef(fit, type = "person")[paste0("Person:", people)]
        locations <- stats::coef(fit, type = "facets")[paste0("Rater:", raters)]
        gate <- if (!results$InferenceReady[i]) "inference_not_ready" else
          if (results$MissingStepCategories[i] > 0L) "missing_step_categories" else "ready"
        if (!is.null(intervals)) {
          intervals$Status[indices_ci] <- gate
          intervals$Reason[indices_ci] <- results$Reason[i]
          if (gate == "ready") {
            covariance <- tryCatch(stats::vcov(fit, facet="Rater", se_type="model"), error=identity)
            for (row in indices_ci) {
              w <- rater_contrasts[[intervals$Contrast[row]]]
              if (inherits(covariance,"error")) {
                intervals$Status[row] <- "covariance_error"
                intervals$Reason[row] <- conditionMessage(covariance)
              } else {
                ci <- rater_contrast_interval(stats::setNames(locations,raters), covariance,
                                              w, intervals$Truth[row], interval_level)
                for (column in names(ci)) intervals[row,column] <- ci[[column]]
              }
            }
          }
        }
        if (!is.null(reference_plan)) {
          results$FairStatus[i] <- gate
          if (gate == "ready") {
            fair <- tryCatch(mfrmr::fair_average_table(fit, reference_plan = reference_plan)$reference_scores,
                             error = identity)
            if (inherits(fair, "error")) {
              results$FairStatus[i] <- "fair_error"
              results$FairReason[i] <- conditionMessage(fair)
            } else {
              metrics <- fair_recovery(fair$Estimate[match(people, fair$Person)], fair_truth[, i])
              for (column in names(metrics)) results[i, column] <- metrics[[column]]
            }
          }
        }
        if (keep_scores) {
          saved_scores$Status[ix] <- ifelse(!person_observed, "not_observed",
            if (gate == "ready") ifelse(is.finite(persons), "evaluated", "nonfinite_score") else gate)
          if (gate=="ready") saved_scores$Estimate[ix] <- persons + shift_i
          if (!is.null(reference_plan)) {
            saved_scores$FairStatus[ix] <- ifelse(person_observed, results$FairStatus[i], "not_observed")
            if (gate=="ready" && !inherits(fair,"error")) {
              values <- fair$Estimate[match(people,fair$Person)]
              saved_scores$FairEstimate[ix] <- values
              saved_scores$FairStatus[ix] <- ifelse(!person_observed, "not_observed",
                ifelse(is.finite(values), "evaluated", "nonfinite_score"))
            }
          }
        }
        recovery <- rating_recovery(persons, ability[, i] - shift_i,
                                    locations, true_raters, gate, rater_observed)
        if(!is.null(rater_anchors)) {
          recovery$RaterRMSE<-NA_real_;recovery$RaterUsable<-FALSE
          recovery$RatersEvaluated<-0L;recovery$RaterStatus<-"fixed_calibration"
        }
        for (column in names(recovery)) results[i, column] <- recovery[[column]]
        if (gate == "ready" && !results$Usable[i]) {
          results$Reason[i] <- paste(c(result$readiness$reason_codes,
            if (any(!person_observed)) "unobserved_persons",
            if (any(person_observed & !is.finite(persons))) "nonfinite_person_scores"), collapse = ", ")
        }
      }
      rm(fits, fit)
    }
    list(metrics=results, intervals=intervals, scores=saved_scores, diagnostics=diagnostics)
  })
  diagnostic_results <- if(keep_diagnostics) {
    entries<-unlist(lapply(runs, `[[`, "diagnostics"),recursive=FALSE)
    list(measures=do.call(rbind,lapply(entries, `[[`, "measures")),
         reliability=do.call(rbind,lapply(entries, `[[`, "reliability")))
  } else NULL
  score_results <- do.call(rbind,lapply(runs, `[[`, "scores"))
  contrast_intervals <- do.call(rbind,lapply(runs, `[[`, "intervals"))
  runs <- lapply(runs, `[[`, "metrics")
  summaries <- do.call(rbind, lapply(runs, summarize_rating_simulation))
  if (!is.null(reference_plan)) summaries <- cbind(summaries,
    do.call(rbind, lapply(runs, summarize_fair_simulation)))
  fair_pairs <- if (!is.null(reference_plan)) do.call(rbind, lapply(runs[-1L], function(run) {
    delta <- run$FairRMSE - runs[[1L]]$FairRMSE
    data.frame(Design = run$Design[1L], Reference = runs[[1L]]$Design[1L],
               MatchedReplicates = sum(is.finite(delta)), MeanDifference = finite_mean(delta), MCSE = mcse(delta))
  })) else NULL
  pairs <- lapply(runs[-1L], function(run) {
    delta <- run$PersonRMSE - runs[[1L]]$PersonRMSE
    data.frame(Design = run$Design[1L], Reference = runs[[1L]]$Design[1L],
               MatchedReplicates = sum(is.finite(delta)),
               MeanDifference = finite_mean(delta), MCSE = mcse(delta))
  })

  output <- structure(list(schema_version = 1L, conditions = conditions, randomization = randomization,
       provenance = list(rng_kind = RNGkind(), rng_initial = rng_initial,
         rng_after_generation = rng_after_generation,
         draw_order = if (is.null(seed)) "canonical_ids_abilities_then_ratings_v1" else
           "lecuyer_replication_substreams_v1",
         pairing_scope = "within_result", R = R.version.string,
         platform = R.version$platform,
         mfrmplanr = as.character(utils::packageVersion("mfrmplanr")),
         mfrmr = if (any(eligible)) as.character(utils::packageVersion("mfrmr")) else NA_character_),
       diagnostics = diagnostic_results,
       scores = score_results,
       contrast_intervals = contrast_intervals,
       summary = summaries, paired_person_rmse = do.call(rbind, pairs),
       paired_fair_rmse = fair_pairs,
       replicates = do.call(rbind, runs),
       settings = list(model = model, method = method, person_score = score_method,
                       thresholds = thresholds, rater_severity = rater_severity,
                       criterion_difficulty = criterion_difficulty,
                       ability_sd = ability_sd, ability_mean = ability_mean,
                       mml_population = population_mode, rating_min = rating_min, nsim = nsim,
                       batch_size = batch_size, threads = threads, reference_plan = reference_plan,
                       seed = seed, replicate_ids = replicate_ids,
                       rater_contrasts = rater_contrasts, interval_level = interval_level,
                       keep_diagnostics = keep_diagnostics, keep_scores = keep_scores, cell_missing = cell_missing,
                       rater_dropout = rater_dropout, allow_partial = allow_partial,
                       rater_anchors = rater_anchors),
       comparison = comparison), class = "mfrmplanr_simulation")
  output$specification <- simulation_specification(output$settings, designs)
  output
}

# Counts of finite estimates describe availability, not permission for inference.
rating_recovery <- function(persons, true_persons, raters, true_raters, gate,
                            rater_observed = rep(TRUE, length(raters))) {
  finite <- is.finite(persons)
  finite_raters <- is.finite(raters)
  out <- list(PersonsFinite = sum(finite), RatersFinite = sum(finite_raters),
              PersonsEvaluated = 0L, RatersEvaluated = 0L,
              PartialPersonRMSE = NA_real_, PersonRMSE = NA_real_, RaterRMSE = NA_real_,
              Usable = FALSE, RaterUsable = FALSE,
              PersonStatus = gate, RaterStatus = gate)
  if (gate != "ready") return(out)
  out$PersonsEvaluated <- sum(finite)
  out$PersonStatus <- if (all(finite)) "all_scores" else
    if (any(finite)) "partial_scores" else "no_finite_scores"
  if (any(finite)) out$PartialPersonRMSE <- sqrt(mean((persons[finite] - true_persons[finite])^2))
  if (all(finite)) {
    out$Usable <- TRUE
    out$PersonRMSE <- out$PartialPersonRMSE
  }
  out$RaterStatus <- if (any(!rater_observed)) "unobserved_raters" else
    if (length(raters) < 2L) "single_rater" else
    if (!all(finite_raters)) "nonfinite_rater_estimates" else "all_raters"
  if (out$RaterStatus == "all_raters") {
    # Do not redefine the panel's estimand by dropping nonfinite raters.
    error <- raters - true_raters
    out$RaterRMSE <- sqrt(mean((error - mean(error))^2))
    out$RatersEvaluated <- length(raters)
    out$RaterUsable <- TRUE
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
  if (is.matrix(thresholds)) {
    n_steps <- ncol(thresholds)
    cumulative_steps <- thresholds
    if (n_steps > 1L) for (k in 2:n_steps) {
      cumulative_steps[, k] <- cumulative_steps[, k - 1L] + thresholds[, k]
    }
    log_weight <- outer(eta, 0:n_steps) - cbind(0, cumulative_steps)
  } else {
    n_steps <- length(thresholds)
    log_weight <- sweep(outer(eta, 0:n_steps), 2L,
                        c(0, cumsum(thresholds)), "-")
  }
  if (any(!is.finite(log_weight))) {
    stop("The generating parameters are too large for finite category logits.",
         call. = FALSE)
  }
  weights <- exp(log_weight - apply(log_weight, 1L, max))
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
    TruthPopulationMean = if(length(unique(run$TruthPopulationMean))==1L) run$TruthPopulationMean[1L] else NA_real_,
    TruthPopulationSD = run$TruthPopulationSD[1L],
    FixedPopulationMatchesTruth = if(length(unique(run$FixedPopulationMatchesTruth))==1L) run$FixedPopulationMatchesTruth[1L] else NA,
    Planned = nrow(run), Attempted = attempted,
    Converged = sum(run$Converged, na.rm = TRUE),
    InferenceReady = sum(run$InferenceReady, na.rm = TRUE),
    FullScaleObserved = sum(run$MissingCategories == 0L, na.rm = TRUE),
    FullStepSupport = sum(run$MissingStepCategories == 0L, na.rm = TRUE),
    Usable = usable, UsableRate = if (attempted) usable / attempted else NA_real_,
    UsableLower = interval[1L], UsableUpper = interval[2L],
    MeanPersonRMSE = finite_mean(run$PersonRMSE), PersonMCSE = mcse(run$PersonRMSE),
    PersonReplicates = sum(is.finite(run$PersonRMSE)),
    PartialPersonReplicates = sum(is.finite(run$PartialPersonRMSE)),
    MeanPartialPersonRMSE = finite_mean(run$PartialPersonRMSE),
    PartialPersonMCSE = mcse(run$PartialPersonRMSE),
    PlannedPersonScores = sum(as.double(run$PersonsPlanned)),
    AttemptedPersonScores = sum(as.double(run$PersonsPlanned[run$Attempted])),
    EvaluatedPersonScores = sum(as.double(run$PersonsEvaluated)),
    PersonEvaluationRate = sum(as.double(run$PersonsEvaluated)) / sum(as.double(run$PersonsPlanned)),
    PlannedRaterEstimates = sum(as.double(run$RatersPlanned)),
    EvaluatedRaterEstimates = sum(as.double(run$RatersEvaluated)),
    RaterUsableRate = if (attempted) sum(run$RaterUsable, na.rm = TRUE) / attempted else NA_real_,
    RaterReplicates = sum(is.finite(run$RaterRMSE)),
    MeanRaterRMSE = finite_mean(run$RaterRMSE), RaterMCSE = mcse(run$RaterRMSE)
  )
}
