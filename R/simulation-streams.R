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
                                    context_severity = NULL, bias_target = NULL) {
  rater_panel <- match.arg(rater_panel)
  old_kind <- RNGkind()
  # R does not serialize the cached Box-Muller normal in .Random.seed.
  if (old_kind[2L] == "Box-Muller") {
    stop("Explicit simulation seeds require a restorable normal RNG (for example, Inversion).",
         call. = FALSE)
  }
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
  scores <- matrix(0L, nrow(cells), length(ids))
  observed <- matrix(TRUE, nrow(cells), length(ids))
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
  groups <- split(
    seq_len(nrow(cells)),
    (rater_index - 1L) * n_ctx + match(context_keys, context_levels)
  )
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
    }

    for (block in seq_len(length(raters) * n_ctx)) {
      substream <- parallel::nextRNGSubStream(substream)
      rows <- groups[[as.character(block)]]
      if (!length(rows)) next
      assign(".Random.seed", substream, envir = .GlobalEnv)
      uniforms <- stats::runif(length(people))
      eta_rows <- ability[person_index[rows], column] - sev_col[rows]
      # The screening experiment uses an additive null, including in BN stress scenarios.
      if (!is.null(bias_null)) {
        bias_null[rows, column] <- draw_rating_scale(eta_rows, steps[step_owner_keys[rows], , drop = FALSE],
          uniforms[person_index[rows]]) + rating_min
      }
      if (!is.null(bias_target) && target[rows[1L]]) {
        # Each block has a single rater and context. Reuse its uniforms.
        shifted[target_index[rows], column] <- draw_rating_scale(eta_rows - bias_target$shift,
          steps[step_owner_keys[rows], , drop = FALSE], uniforms[person_index[rows]]) + rating_min
      }
      if (!is.null(bn_offset)) eta_rows <- eta_rows + bn_offset[rows]
      scores[rows, column] <- draw_rating_scale(
        eta_rows,
        steps[step_owner_keys[rows], , drop = FALSE],
        uniforms[person_index[rows]]
      ) + rating_min
    }

    if (!is.null(bn_risk)) {
      substream <- parallel::nextRNGSubStream(substream)
      assign(".Random.seed", substream, envir = .GlobalEnv)
      observed[, column] <- draw_bn_missingness_mask(
        bn_risk = bn_risk,
        cells = cells,
        people = people,
        raters = raters,
        base_cell_missing = cell_missing,
        base_rater_dropout = rater_dropout
      )
    } else if (cell_missing > 0 || rater_dropout > 0) {
      for (block in seq_len(length(raters) * n_ctx)) {
        substream <- parallel::nextRNGSubStream(substream)
        rows <- groups[[as.character(block)]]
        if (!length(rows)) next
        assign(".Random.seed", substream, envir = .GlobalEnv)
        observed[rows, column] <- stats::runif(length(people))[person_index[rows]] >= cell_missing
      }
      substream <- parallel::nextRNGSubStream(substream)
      assign(".Random.seed", substream, envir = .GlobalEnv)
      present <- stats::runif(length(raters)) >= rater_dropout
      observed[, column] <- observed[, column] & present[rater_index]
    }
  }
  list(ability = ability, rater_matrix = rater_matrix,
       scores = scores, bias_null = bias_null, shifted = shifted, observed = observed,
       randomization = list(seed = seed, generator = "lecuyer_replication_substreams_v1",
         rng_kind = c("L'Ecuyer-CMRG", "Inversion", "Rejection"),
         initial = initial, replicate_ids = ids, replicate_streams = streams,
         people = people, raters = raters,
         rater_panel = rater_panel,
         criteria = if (!is.null(criteria)) criteria else context_levels))
}
