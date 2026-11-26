# One stream per replication; one substream for ability and each rater/criterion.
# Generate only a person's vector at a time, never a full P x R x C array.
simulation_stream_draws <- function(cells, people, raters, criteria, ids, seed,
                                    ability_mean, ability_sd, severity, steps, rating_min,
                                    cell_missing = 0, rater_dropout = 0) {
  old_kind <- RNGkind()
  # R does not serialize the cached Box-Muller normal in .Random.seed.
  if (old_kind[2L] == "Box-Muller") {
    stop("Explicit simulation seeds require a restorable normal RNG (for example, Inversion).",
         call. = FALSE)
  }
  had_seed <- exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get('.Random.seed', envir = .GlobalEnv) else NULL
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign('.Random.seed', old_seed, envir = .GlobalEnv) else
      if (exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE))
        rm('.Random.seed', envir = .GlobalEnv)
  })
  set.seed(seed, kind = "L'Ecuyer-CMRG", normal.kind = "Inversion", sample.kind = "Rejection")
  initial <- get('.Random.seed', envir = .GlobalEnv)
  stream <- initial
  streams <- vector('list', length(ids))
  ability <- matrix(NA_real_, length(people), length(ids), dimnames = list(people, NULL))
  scores <- matrix(0L, nrow(cells), length(ids))
  observed <- matrix(TRUE,nrow(cells),length(ids))
  person_index <- match(cells$Person, people)
  groups <- split(seq_len(nrow(cells)),
    (match(cells$Rater, raters) - 1L) * length(criteria) + match(cells$Criterion, criteria))
  previous <- 1L
  for (column in order(ids)) {
    # Advance only to requested streams; skipped replications are never fitted.
    if (ids[column] > previous) for (j in seq_len(ids[column] - previous))
      stream <- parallel::nextRNGStream(stream)
    previous <- ids[column]
    streams[[column]] <- stream
    assign('.Random.seed', stream, envir = .GlobalEnv)
    ability[, column] <- stats::rnorm(length(people), ability_mean, ability_sd)
    substream <- stream
    for (block in seq_len(length(raters) * length(criteria))) {
      substream <- parallel::nextRNGSubStream(substream)
      rows <- groups[[as.character(block)]]
      if (!length(rows)) next
      assign('.Random.seed', substream, envir = .GlobalEnv)
      uniforms <- stats::runif(length(people))
      scores[rows, column] <- draw_rating_scale(
        ability[person_index[rows], column] - severity[rows],
        steps[cells$Criterion[rows], , drop = FALSE],
        uniforms[person_index[rows]]) + rating_min
    }
    if (cell_missing>0 || rater_dropout>0) {
      for (block in seq_len(length(raters)*length(criteria))) {
        substream<-parallel::nextRNGSubStream(substream)
        rows<-groups[[as.character(block)]]
        if (!length(rows)) next
        assign('.Random.seed',substream,envir=.GlobalEnv)
        observed[rows,column]<-stats::runif(length(people))[person_index[rows]] >= cell_missing
      }
      substream<-parallel::nextRNGSubStream(substream)
      assign('.Random.seed',substream,envir=.GlobalEnv)
      present<-stats::runif(length(raters))>=rater_dropout
      observed[,column]<-observed[,column] & present[match(cells$Rater,raters)]
    }
  }
  list(ability = ability, scores = scores, observed = observed,
       randomization = list(seed = seed, generator = 'lecuyer_replication_substreams_v1',
         rng_kind = c("L'Ecuyer-CMRG", 'Inversion', 'Rejection'),
         initial = initial, replicate_ids = ids, replicate_streams = streams,
         people = people, raters = raters, criteria = criteria))
}
