check_normal_rng <- function(kind) {
  # The Box-Muller cached normal is not part of .Random.seed.
  if (identical(kind[2L], "Box-Muller"))
    stop("Exact simulation replay requires a restorable normal RNG; Box-Muller is unsupported. Use Inversion.", call. = FALSE)
}

# One stream per replication; one substream for ability and each rater x context block.
# Generate only a person's vector at a time, never a full dense array.
simulation_stream_draws <- function(cells, people, raters, criteria = NULL, ids, seed,
                                    ability_mean, ability_sd, severity, steps, rating_min,
                                    cell_missing = 0, rater_dropout = 0,
                                    context_keys = NULL, context_levels = NULL,
                                    step_owner_keys = NULL,
                                    bn_model = NULL, bn_risk = NULL,
                                    rater_panel = c("fixed", "random"),
                                    rater_mean = 0, rater_sd = NULL,
                                    context_severity = NULL, candidate_rows = NULL,
                                    legacy_cell_loss = FALSE, bias_target = NULL,
                                    omit_complete_observed = FALSE, person_anchors = NULL) {
  rater_panel <- match.arg(rater_panel)
  old_kind <- RNGkind()
  check_normal_rng(old_kind)
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
        rm(".Random.seed", envir = .GlobalEnv)
  })
  set.seed(seed, kind = "L'Ecuyer-CMRG", normal.kind = "Inversion", sample.kind = "Rejection")
  initial <- get(".Random.seed", envir = .GlobalEnv)
  stream <- initial
  streams <- vector("list", length(ids))
  ability <- matrix(NA_real_, length(people), length(ids), dimnames = list(people, NULL))
  rater_matrix <- if (rater_panel == "random") {
    matrix(NA_real_, length(raters), length(ids), dimnames = list(raters, NULL))
  } else NULL
  person_index <- match(cells$Person, people)
  rater_index <- match(cells$Rater, raters)

  if (is.null(context_levels)) {
    if (!is.null(criteria) && length(criteria)) {
      context_levels <- criteria
      context_keys <- cells$Criterion
    } else {
      context_levels <- ".holistic"
      context_keys <- rep(".holistic", nrow(cells))
    }
  }
  if (is.null(step_owner_keys)) {
    step_owner_keys <- if (!is.null(criteria) && length(criteria) && "Criterion" %in% names(cells)) {
      cells$Criterion
    } else {
      rep(rownames(steps)[1L], nrow(cells))
    }
  }

  n_ctx <- length(context_levels)
  n_blocks <- length(raters) * n_ctx
  block_id <- (rater_index - 1L) * n_ctx + match(context_keys, context_levels)
  groups <- split(seq_len(nrow(cells)), block_id)
  block_rows <- vector("list", n_blocks)
  block_pidx <- vector("list", n_blocks)
  block_steps <- vector("list", n_blocks)
  for (nm in names(groups)) {
    b_idx <- as.integer(nm)
    r_vec <- groups[[nm]]
    block_rows[[b_idx]] <- r_vec
    block_pidx[[b_idx]] <- person_index[r_vec]
    owners <- unique(step_owner_keys[r_vec])
    block_steps[[b_idx]] <- if (length(owners) == 1L) as.numeric(steps[owners, ]) else
      steps[step_owner_keys[r_vec], , drop = FALSE]
  }
  rm(groups, block_id)

  candidate_drift <- !is.null(candidate_rows) && !is.null(bn_model) &&
    (bn_model$spec$workload_drift != 0 || bn_model$spec$fatigue_noise_sd > 0)
  has_indep_loss <- cell_missing > 0 || rater_dropout > 0
  scores <- if (!candidate_drift) matrix(0L, nrow(cells), length(ids))
  observed <- if (is.null(bn_risk) && (!omit_complete_observed || has_indep_loss)) {
    matrix(TRUE, nrow(cells), length(ids))
  }
  union_mask <- is.null(candidate_rows)
  if (union_mask) candidate_rows <- list(seq_len(nrow(cells)))
  if (!is.null(bn_risk) || candidate_drift) {
    queues <- lapply(candidate_rows, function(i) rating_queue(cells[i, , drop = FALSE], raters))
  }
  candidate_observed <- candidate_scores <- cand_steps <- NULL
  dropped <- matrix(0L, length(candidate_rows), length(ids))
  if (!is.null(bn_risk)) {
    probs <- lapply(queues, bn_loss_probabilities, bn_risk = bn_risk,
                    cell_missing = cell_missing, rater_dropout = rater_dropout,
                    legacy_cell_loss = legacy_cell_loss)
    candidate_observed <- lapply(candidate_rows, function(i) matrix(TRUE, length(i), length(ids)))
  }
  if (candidate_drift) {
    drift <- bn_model$spec$workload_drift
    noise <- bn_model$spec$fatigue_noise_sd
    loads <- lapply(queues, function(q) q$position / bn_model$spec$workload_reference)
    bn_model$spec$workload_drift <- bn_model$spec$fatigue_noise_sd <- 0
    candidate_scores <- lapply(candidate_rows, function(i) matrix(0L, length(i), length(ids)))
    cand_steps <- lapply(candidate_rows, function(i) {
      owners <- unique(step_owner_keys[i])
      if (length(owners) == 1L) as.numeric(steps[owners, ]) else steps[step_owner_keys[i], , drop = FALSE]
    })
  }
  bias_null <- shifted <- NULL
  if (!is.null(bias_target)) {
    target <- cells$Rater == bias_target$rater & cells$Criterion == bias_target$criterion
    target_index <- cumsum(target)
    shifted <- matrix(0L, sum(target), length(ids))
    if (!is.null(bn_model)) bias_null <- matrix(0L, nrow(cells), length(ids))
  }
  previous <- 1L
  for (column in order(ids)) {
    # Advance only to requested streams; skipped replications are never fitted.
    if (ids[column] > previous) for (j in seq_len(ids[column] - previous))
      stream <- parallel::nextRNGStream(stream)
    previous <- ids[column]
    streams[[column]] <- stream
    assign(".Random.seed", stream, envir = .GlobalEnv)
    ability[, column] <- stats::rnorm(length(people), ability_mean, ability_sd)
    if (length(person_anchors)) ability[names(person_anchors), column] <- person_anchors
    substream <- stream

    # Optional random rater-panel draw from population N(rater_mean, rater_sd^2)
    sev_col <- severity
    if (rater_panel == "random") {
      substream <- parallel::nextRNGSubStream(substream)
      assign(".Random.seed", substream, envir = .GlobalEnv)
      r_draw <- stats::rnorm(length(raters), rater_mean, rater_sd)
      rater_matrix[, column] <- r_draw
      sev_col <- r_draw[rater_index] + (if (is.null(context_severity)) 0 else context_severity)
    }

    # Optional Bayesian network latent subskill / halo / drift offsets
    bn_offset <- NULL
    if (!is.null(bn_model)) {
      substream <- parallel::nextRNGSubStream(substream)
      assign(".Random.seed", substream, envir = .GlobalEnv)
      bn_draw <- draw_bn_generating_offsets(
        bn_model = bn_model,
        cells = cells,
        people = people,
        raters = raters,
        base_ability = ability[, column]
      )
      bn_offset <- bn_draw$cell_offset
      if (candidate_drift) {
        fatigue <- if (noise > 0) noise * stats::rnorm(nrow(cells)) else 0
        drift_effect <- rep_len(fatigue - drift, nrow(cells))
        shared_uniforms <- numeric(nrow(cells))
      }
    }

    for (block in seq_len(n_blocks)) {
      substream <- parallel::nextRNGSubStream(substream)
      rows <- block_rows[[block]]
      if (!length(rows)) next
      assign(".Random.seed", substream, envir = .GlobalEnv)
      uniforms <- stats::runif(length(people))
      p_idx <- block_pidx[[block]]
      u_rows <- uniforms[p_idx]
      st_block <- block_steps[[block]]
      eta_rows <- ability[p_idx, column] - sev_col[rows]
      # The screening experiment uses an additive null, including in BN stress scenarios.
      if (!is.null(bias_null)) {
        bias_null[rows, column] <- draw_rating_scale(eta_rows, st_block, u_rows) + rating_min
      }
      if (!is.null(bias_target) && target[rows[1L]]) {
        # Each block has a single rater and context. Reuse its uniforms.
        shifted[target_index[rows], column] <- draw_rating_scale(
          eta_rows - bias_target$shift, st_block, u_rows
        ) + rating_min
      }
      if (!is.null(bn_offset)) eta_rows <- eta_rows + bn_offset[rows]
      if (candidate_drift) {
        shared_uniforms[rows] <- u_rows
        next
      }
      scores[rows, column] <- draw_rating_scale(eta_rows, st_block, u_rows) + rating_min
    }

    if (candidate_drift) {
      eta <- ability[person_index, column] - sev_col + bn_offset
      for (j in seq_along(candidate_rows)) {
        i <- candidate_rows[[j]]
        candidate_eta <- eta[i] + drift_effect[i] * loads[[j]]
        candidate_scores[[j]][, column] <- draw_rating_scale(
          candidate_eta, cand_steps[[j]], shared_uniforms[i]
        ) + rating_min
      }
    }
    if (!is.null(bn_risk)) {
      substream <- parallel::nextRNGSubStream(substream)
      assign(".Random.seed", substream, envir = .GlobalEnv)
      rater_uniforms <- stats::runif(length(raters))
      cell_uniforms <- stats::runif(nrow(cells))
      for (j in seq_along(candidate_rows)) {
        present <- rater_uniforms >= probs[[j]]$drop
        q <- queues[[j]]
        dropped[j, column] <- sum(!present & q$loads > 0)
        candidate_observed[[j]][, column] <- present[q$rater] &
          cell_uniforms[candidate_rows[[j]]] >= probs[[j]]$cell
      }
    } else if (has_indep_loss) {
      for (block in seq_len(n_blocks)) {
        substream <- parallel::nextRNGSubStream(substream)
        rows <- block_rows[[block]]
        if (!length(rows)) next
        assign(".Random.seed", substream, envir = .GlobalEnv)
        observed[rows, column] <- stats::runif(length(people))[block_pidx[[block]]] >= cell_missing
      }
      substream <- parallel::nextRNGSubStream(substream)
      assign(".Random.seed", substream, envir = .GlobalEnv)
      present <- stats::runif(length(raters)) >= rater_dropout
      observed[, column] <- observed[, column] & present[rater_index]
      if (rater_dropout > 0) {
        dropped[, column] <- vapply(candidate_rows, function(i) sum(!present[unique(rater_index[i])]), integer(1))
      }
    }
  }
  if (union_mask && !is.null(bn_risk)) observed <- candidate_observed[[1L]]
  list(candidate_observed = candidate_observed, candidate_scores = candidate_scores,
       dropped = dropped, ability = ability, rater_matrix = rater_matrix,
       scores = scores, bias_null = bias_null, shifted = shifted, observed = observed,
       randomization = list(seed = seed, generator = "lecuyer_replication_substreams_v1",
         candidate_workload = !union_mask, independent_cell_loss = !legacy_cell_loss,
         rng_kind = c("L'Ecuyer-CMRG", "Inversion", "Rejection"),
         initial = initial, replicate_ids = ids, replicate_streams = streams,
         people = people, raters = raters,
         rater_panel = rater_panel,
         criteria = if (!is.null(criteria)) criteria else context_levels))
}
