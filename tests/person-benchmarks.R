library(mfrmplanr)

scripts <- letters[1:8]
two <- data.frame(Person = scripts, Rater = rep(c("A", "B"), each = 4L))
target <- list(B_minus_A = c(A = -1, B = 1))
panels <- c(A = "West", B = "East")
plan <- function(ids) {
  theta <- stats::setNames(rep(0, length(ids)), scripts[ids])
  compare_rating_designs(list(two = two), person_anchors = theta,
                         rater_panels = panels, rater_contrasts = target)
}
plans <- lapply(list(5:8, c(1, 5:7), c(1, 2, 5, 6), 1:8), plan)
graph <- lapply(plans, function(p) p$audits$two$benchmarks$contrasts)
stopifnot(identical(vapply(graph, "[[", logical(1), "GraphEstimable"), c(FALSE, TRUE, TRUE, TRUE)),
          identical(graph[[2]]$CriticalIDs[[1]], "a"),
          all(vapply(plans, function(p) p$overview$Components == 2 && p$overview$SharedEssays == 0, TRUE)))
# One extra rating of the previously unscored benchmark can restore the target.
obs <- two[-1, ]
p <- plans[[2]]
rec <- suggest_bridge_assignments(p, obs, n_add = 1, rater_capacity = c(4, 4),
                                  criterion = "contrast_optimal")
stopifnot(is.na(rec$before$benchmark_variance), rec$recommendations$BenchmarkScript,
          rec$recommendations$Rater == "A", is.finite(rec$after$benchmark_variance))
progress <- audit_scoring_progress(p, obs)
stopifnot(!progress$contrasts$IdentifiedNow, progress$overview$ObservedBenchmarkScripts == 3L,
          audit_scoring_progress(p, rec$augmented_design)$contrasts$IdentifiedNow)
anonymous <- suggest_bridge_assignments(p, obs, n_add = 1, rater_capacity = c(4, 4),
                                        criterion = "contrast_optimal", contrast_weights = unname(target))
stopifnot(identical(rec$recommendations, anonymous$recommendations))
all_known <- plans[[4]]
rec <- suggest_bridge_assignments(all_known, obs, 1, criterion = "contrast_optimal")
stopifnot(all.equal(rec$after$benchmark_variance, 1/4 + 1/4), !rec$after$connected)
stopifnot(inherits(try(compare_rating_designs(list(two = two), person_anchors = c(other = 0)), silent = TRUE), "try-error"),
          inherits(try(screen_candidate_designs(p), silent = TRUE), "try-error"))

if (mfrmplanr:::engine_supports_person_anchors()) {
  simulate <- function(p, ...) simulate_rating_designs(p, 0, c(A = 0, B = 0), keep_scores = TRUE, ...)
  stopifnot(inherits(try(simulate(p, nsim = 1, method = "MML"), silent = TRUE), "try-error"))
  # The one binary score per free person contains no conditional rater information.
  # On the fixed scripts each rater needs both outcomes for a finite severity.
  for (i in seq_along(plans)) {
    sim <- simulate(plans[[i]], nsim = 16, seed = 24)
    tab <- summary(sim, type = "contrasts")
    stopifnot(tab$Planned == 16L, tab$Provided + tab$Unidentified + tab$NoFiniteMLE == 16L)
    if (i == 1) stopifnot(tab$Unidentified == 16L)
    if (i == 2) stopifnot(tab$NoFiniteMLE == 16L)
    for (r in 1:16) {
      fit <- fit_design_replicate(sim, "two", r)
      direct <- mfrmr::mfrm_contrasts(fit, target, "Rater")$estimates
      stored <- sim$contrast_intervals[r, ]
      stopifnot(identical(direct$Status, stored$Status),
                isTRUE(all.equal(direct$SE, stored$SE, tolerance = 1e-8)))
    }
    stopifnot(all(sim$replicates$PersonsPlanned == 8 - length(plans[[i]]$person_anchors)))
    if (i == 4) stopifnot(all(is.na(sim$replicates$PersonRMSE)),
      all(summary(sim, type = "decisions", cuts = 0)$Planned == 0),
      summary(sim, type = "precision", targets = 1)$Planned == 0)
  }
  # Nonzero values, missing benchmark rows, and both replay mechanisms.
  p <- compare_rating_designs(list(two = two), person_anchors = c(a = -.75, b = .25, e = .5, f = 1),
                              rater_contrasts = target)
  for (seed in list(37L, NULL)) {
    set.seed(501)
    sim <- simulate(p, nsim = 6L, seed = seed, cell_missing = if (is.null(seed)) 0 else .2)
    fixed <- subset(sim$scores, FixedAbility)
    stopifnot(all(fixed$Truth == p$person_anchors[fixed$Person]))
    path <- tempfile()
    saveRDS(sim, path)
    restored <- readRDS(path)
    for (r in 1:6) {
      fit <- fit_design_replicate(restored, "two", r)
      enc <- fit$encoding
      expected <- unname(p$person_anchors[enc$person_levels])
      actual <- if (is.null(enc$person_anchor)) rep(NA_real_, length(expected)) else enc$person_anchor
      stopifnot(isTRUE(all.equal(unname(actual), expected)),
                identical(mfrmr::mfrm_contrasts(fit, target, "Rater")$estimates$Status,
                          sim$contrast_intervals$Status[r]))
    }
    unlink(path)
  }
  pcm <- simulate_rating_designs(p, thresholds = list(A = c(-.5, .5), B = c(-1, 1)),
    rater_severity = c(A = 0, B = .4), model = "PCM", step_facet = "Rater",
    seed = 19, nsim = 4, keep_scores = TRUE)
  for (r in 1:4) {
    fit <- fit_design_replicate(pcm, "two", r)
    stopifnot(identical(fit$encoding$person_anchor, unname(p$person_anchors[fit$encoding$person_levels])))
    direct <- mfrmr::mfrm_contrasts(fit, target, "Rater")$estimates
    if (pcm$replicates$MissingStepCategories[r] == 0L)
      stopifnot(identical(direct$Status, pcm$contrast_intervals$Status[r]))
  }
  # A shared step with mean 0.5 moves fitted rater severity by +0.5
  # when the fixed script logits retain their original origin.
  args <- list(comparison = p, thresholds = .5, rater_severity = c(A = 0, B = .4),
               rater_anchors = c(A = .5), nsim = 2, seed = 44)
  mixed <- do.call(simulate_rating_designs, args)
  stopifnot(all(mixed$replicates$TruthLocationShift == 0))
  args$rater_anchors <- c(A = 0)
  stopifnot(inherits(try(do.call(simulate_rating_designs, args), silent = TRUE), "try-error"))
} else if (requireNamespace("mfrmr", quietly = TRUE)) {
  err <- tryCatch(simulate_rating_designs(plans[[4]], thresholds = 0,
    rater_severity = c(A = 0, B = 0), nsim = 1), error = identity)
  stopifnot(inherits(err, "error"), grepl("0.4.0-fixed-abilities", conditionMessage(err), fixed = TRUE))
}
