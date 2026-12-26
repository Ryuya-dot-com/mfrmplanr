library(mfrmplanr)

if (requireNamespace("mfrmr", quietly = TRUE)) {
  comparison <- compare_rating_designs(list(crossed =
    create_rating_design(40, 4, c("A", "B", "C"), topology = "crossed")))
  args <- list(comparison = comparison, thresholds = c(-1, 0, 1),
    criterion_difficulty = c(A = -.3, B = 0, C = .3),
    rater_severity = c(r1 = -.6, r2 = -.2, r3 = .2, r4 = .6),
    seed = 42, nsim = 5L, method = "MML")
  run <- function(a) do.call(simulate_rating_designs, a)
  p <- run(c(args, list(rater_dropout = .35, residual_pca = "both")))
  pc <- subset(summary(p, type = "residual_pca"), Facet == "Rater")
  rows <- subset(p$diagnostics$residual_pca, Facet == "Rater")
  stopifnot(pc$Planned == 5, pc$Computed == 4, pc$FullPanel == 2, pc$ReadyFullPanel == 2,
    identical(rows$Levels[[3L]], c("r2","r4")), rows$PCAReason[5L] == "no_observed_ratings",
    identical(summary(p, type = "residual_pca"), summary(unserialize(serialize(p, NULL)), type = "residual_pca")))
  balanced <- fit_design_replicate(p)
  orig <- mfrmr::diagnose_mfrm(balanced, residual_pca = "both")
  prob <- fitted(balanced, type = "probs")
  expected <- drop(prob %*% (0:3))
  variance <- drop(prob %*% (0:3)^2) - expected^2
  ratings <- balanced$encoding$retained_data
  residual <- (ratings$Score - expected) / sqrt(variance)
  criterion_means <- tapply(residual, ratings[c("Person", "Criterion")], mean)
  eigenvalues <- eigen(cor(criterion_means), symmetric = TRUE, only.values = TRUE)$values
  stopifnot(isTRUE(all.equal(orig$residual_pca_by_facet$Criterion$pca$values, eigenvalues)))
  stopifnot(all.equal(rows$FirstEigenvalue[1L], orig$residual_pca_by_facet$Rater$pca$values[1L]),
    any(p$diagnostics$residual_pca$Scope == "overall"))

  local({
    old <- RNGkind()
    on.exit(do.call(RNGkind, as.list(old)))
    args$seed <- NULL
    RNGkind(normal.kind = "Box-Muller")
    set.seed(123)
    invisible(rnorm(1))
    saved <- .Random.seed
    error <- try(run(args), silent = TRUE)
    stopifnot(inherits(error, "try-error"), grepl("Box-Muller", error), identical(.Random.seed, saved))
    RNGkind(normal.kind = "Inversion")
    legacy <- run(args)
    normal <- fit_design_replicate(legacy)
    stopifnot(inherits(normal, "mfrm_fit"))
    legacy$provenance$rng_kind[2L] <- "Box-Muller"
    error <- try(fit_design_replicate(legacy), silent = TRUE)
    stopifnot(inherits(error, "try-error"), grepl("Box-Muller", error))
  })

  a <- args
  a$comparison <- compare_rating_designs(list(crossed =
    create_rating_design(120, 4, c("A", "B", "C"), topology = "crossed")))
  a$nsim <- 2L
  a$method <- "JML"
  a$model <- "PCM"
  a$step_facet <- "Rater"
  delta <- c(r1 = -1.2, r2 = -.8, r3 = .8, r4 = 1.2)
  a$thresholds <- lapply(delta, function(d) c(-1, 0, 1))
  a$rater_contrasts <- list(between = c(r1 = -.5, r2 = -.5, r3 = .5, r4 = .5))
  b <- a
  b$rater_severity <- a$rater_severity + delta
  b$thresholds <- Map(function(s, d) s - d, a$thresholds, delta)
  metrics <- c("RaterRMSE", "ScaleRatio", "TruthLocationShift", "PersonRMSE")
  for (anchors in list(NULL, c(r1 = -.6), c(r1 = -.35, r4 = .85))) {
    a$rater_anchors <- b$rater_anchors <- anchors
    x <- run(a)
    y <- run(b)
    fit <- fit_design_replicate(x)
    free <- setdiff(names(a$rater_severity), names(anchors))
    err <- coef(fit, type = "facets")[paste0("Rater:", free)] - a$rater_severity[free]
    err <- if (length(anchors)) err + unname(a$rater_severity[names(anchors)[1L]] - anchors[1L]) else err - mean(err)
    stopifnot(abs(x$replicates$RaterRMSE[1L] - sqrt(mean(err^2))) < 1e-8)
    stopifnot(all(is.finite(x$replicates$RaterRMSE)), isTRUE(all.equal(x$replicates[metrics], y$replicates[metrics])),
      identical(x$replicates$RaterUsable, y$replicates$RaterUsable),
      isTRUE(all.equal(x$contrast_intervals, y$contrast_intervals, tolerance = 1e-8)))
  }
  b$rater_anchors <- c(r1 = -.6, r4 = 1.6)
  stopifnot(inherits(try(run(b), silent = TRUE), "try-error"))

  d <- comparison$designs[[1L]]
  id <- sort(unique(d$Person))
  subset_args <- args
  subset_args$comparison <- compare_rating_designs(list(full = d, three = subset(d, Rater != "r4")))
  subset_args$keep_diagnostics <- TRUE
  screen <- summary(run(subset_args), type = "fit_screen", rater = "r4")
  outside <- subset(screen, Design == "three" & Scope == "target_rater")
  stopifnot(nrow(outside) > 0, !any(outside$TargetScheduled), all(is.na(outside$FlaggedPerPlanned)),
            all(outside$Planned == args$nsim), all(outside$Unit == "replication"))
  paired <- d[(d$Person %in% id[1:20]) == (d$Rater %in% c("r1","r2")), ]
  a <- args
  a$comparison <- compare_rating_designs(list(separate = paired))
  a$rater_panel <- "random"
  a$rater_severity <- .6
  a$rater_contrasts <- b$rater_contrasts
  a$method <- "MML"
  # A separate covariance path still skips the disconnected schedule.
  empty <- run(c(a, list(se_type = "sandwich")))
  stopifnot(!any(empty$contrast_intervals$Attempted), all(is.na(empty$contrast_intervals$Truth)))
  single <- run(a)
  a$method <- c("JML", "MML")
  x <- run(a)
  j <- subset(x$contrast_intervals, Design == "separate [JML]")
  m <- subset(x$contrast_intervals, Design == "separate [MML]")
  stopifnot(all(j$Attempted), all(m$Attempted), identical(j$Truth, m$Truth), any(j$Truth != 0),
            identical(m$Truth, single$contrast_intervals$Truth),
            !any(m$Provided), !any(m$WithinPersonSupport),
            summary(single, type = "contrasts")$PopulationLinked == args$nsim)
  a <- args
  a$method <- "JML"
  a$rater_contrasts <- b$rater_contrasts
  res <- run(a)
  s <- summary(res, type = "contrasts")
  width <- summary(res, type = "precision", targets = 1, metric = "contrast_width")
  expected <- if ("mfrm_contrasts" %in% getNamespaceExports("mfrmr")) "target_specific_JML" else "legacy_JML_covariance_only"
  stopifnot(all(s$IntervalBasis == expected), all(width$IntervalBasis == expected))
  res$contrast_intervals$IntervalBasis <- NULL
  stopifnot(identical(summary(res, type = "contrasts"), s))
}
