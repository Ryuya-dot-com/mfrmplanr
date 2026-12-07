library(mfrmplanr)
if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  criteria <- c("A", "B", "C")
  design <- create_rating_design(60, 4, criteria, 2)
  comparison <- compare_rating_designs(list(planned = design))
  target <- list(rater = "r2", criterion = "B", shift = .9)
  args <- list(comparison = comparison, thresholds = c(-.8,.8),
    rater_severity = c(r1=-.45,r2=-.15,r3=.15,r4=.45), criterion_difficulty = c(A=-.3,B=0,C=.3),
    nsim = 3L, bias_target = target)
  # Reproduce both sequential arms by direct inverse-CDF simulation and the public engine.
  set.seed(424)
  x <- do.call(simulate_rating_designs, args)
  d <- design[do.call(order, c(design, list(method="radix"))), ]
  set.seed(424)
  people <- sort(unique(d$Person), method = "radix")
  theta <- matrix(rnorm(3*length(people)), nrow = length(people))
  target_rows <- d$Rater == target$rater & d$Criterion == target$criterion
  for (i in 1:3) {
    u <- runif(nrow(d))
    for (shift in c(0,target$shift)) {
      eta <- theta[match(d$Person, people),i] - args$rater_severity[d$Rater] -
        args$criterion_difficulty[d$Criterion] - shift*target_rows
      weights <- cbind(1, exp(eta+.8), exp(2*eta))
      cumulative <- t(apply(weights/rowSums(weights),1,cumsum))
      d$Score <- rowSums(u >= cumulative[,1:2])
      f <- suppressWarnings(mfrmr::fit_mfrm(d,"Person",c("Rater","Criterion"),"Score",
        method="MML",population_sd=1,rating_min=0,rating_max=2))
      b <- mfrmr::estimate_bias(f,"Rater","Criterion")$table
      sel <- b$LevelA==target$rater & b$LevelB==target$criterion
      adj <- p.adjust(b$pValue, "holm")
      expected <- if (shift==0) min(adj) else adj[sel]
      actual <- if (shift==0) x$bias_screen$NullMinHolm[i] else x$bias_screen$TargetHolm[i]
      raw <- if (shift==0) min(b$pValue) else b$pValue[sel]
      raw_report <- if (shift==0) x$bias_screen$NullMinP[i] else x$bias_screen$TargetP[i]
      stopifnot(isTRUE(all.equal(expected, actual, tolerance=1e-7)),
                isTRUE(all.equal(raw, raw_report, tolerance=1e-7)))
    }
  }
  args$seed <- 123L
  args$replicate_ids <- c(11L,4L,8L)
  y <- do.call(simulate_rating_designs,args)
  plain <- args; plain$bias_target <- NULL
  stopifnot(identical(y$replicates,do.call(simulate_rating_designs,plain)$replicates))
  piece <- args; piece$nsim <- 1L; piece$replicate_ids <- 4L
  z <- do.call(simulate_rating_designs,piece)
  stopifnot(isTRUE(all.equal(y$bias_screen[2,],z$bias_screen,check.attributes=FALSE)))
  # Both paired arms use additive scores, even if the primary study includes halo and drift.
  for (intensity in c(.3,1.1)) {
    args$bn_model <- bn_generating_model(halo_sd=intensity, workload_drift=intensity)
    z <- do.call(simulate_rating_designs,args)
    stopifnot(all(is.finite(z$bias_screen$TargetP)))
    if (intensity==.3) mild <- z else stopifnot(identical(mild$bias_screen,z$bias_screen),
      !identical(mild$replicates$PersonRMSE,z$replicates$PersonRMSE))
  }
  # A partial last batch and partial observation retain the original replicate IDs
  # for the observed masks and the same paired null and alternative scores.
  partial <- args
  partial$cell_missing <- .08
  full_batch <- do.call(simulate_rating_designs, partial)
  partial$batch_size <- 2L
  split_batch <- do.call(simulate_rating_designs, partial)
  stopifnot(identical(split_batch$bias_screen, full_batch$bias_screen),
            identical(split_batch$replicates, full_batch$replicates))
  args$cell_missing <- 1
  none <- summary(do.call(simulate_rating_designs,args),type="bias")
  stopifnot(none$PlannedReplicates==3, none$TargetEvaluable==0, none$NullEvaluable==0,
            is.na(none$DetectionRate), is.na(none$FamilywiseError),none$DetectedPerPlanned==0)
  args$bias_target$criterion <- "absent"
  stopifnot(inherits(try(do.call(simulate_rating_designs,args),silent=TRUE),"try-error"))
  # A planned cell lost from a realized fit leaves the complete family unavailable.
  family <- unique(d[c("Rater", "Criterion")])
  family <- rbind(family, data.frame(Rater="unobserved", Criterion="A"))
  fc <- suppressWarnings(mfrmr::mfrm_batch_fit(d, "Person", c("Rater","Criterion"), "Score",
    score_matrix=matrix(d$Score,ncol=1), method="MML", bias_facets=c("Rater","Criterion")))[[1]]
  incomplete <- mfrmplanr:::screen_bias_cells(fc, 0, family, target)
  stopifnot(incomplete$status == "incomplete_test_family", is.na(incomplete$min_p))
  # Compare the embedded cell test with the public post-fit table on PCM as well.
  for (method in c("MML", "JML", "CML", "JML_jeffreys")) {
    fit <- suppressWarnings(mfrmr::mfrm_batch_fit(d, "Person", c("Rater","Criterion"), "Score",
      score_matrix=matrix(d$Score,ncol=1), model="PCM", step_facet="Criterion", method=method,
      bias_facets=c("Rater","Criterion")))[[1]]
    cell <- mfrmplanr:::screen_bias_cells(fit, 0, unique(d[c("Rater","Criterion")]), target)
    direct <- mfrmr::estimate_bias(fit, "Rater", "Criterion")$table
    key <- direct$LevelA == target$rater & direct$LevelB == target$criterion
    stopifnot(isTRUE(all.equal(cell$target_p,direct$pValue[key])),
              isTRUE(all.equal(cell$min_holm,min(direct$pAdj))))
    if (isTRUE(fit$readiness$ready)) stopifnot(cell$status == "complete") else
      stopifnot(cell$status == "inference_not_ready", is.na(cell$target_p))
  }
  # Independent denominators for designs where only some families were evaluable.
  y$bias_screen$TargetHolm <- c(.03, .05, NA)
  y$bias_screen$NullMinHolm <- c(NA,.04,NA)
  s <- summary(y,type="bias")
  stopifnot(s$DetectionRate==.5,s$TargetEvaluable==2,s$FamilywiseError==1,s$NullEvaluable==1,
            s$FalseFlagPerPlanned==1/3,s$DetectionLower < .5, s$DetectionUpper > .5)
  # fit_design_replicate() preserves local_bias across multi-facet designs when bias_target was set:
  d4f <- create_rating_design(20, 4, criteria = c("A", "B", "C"), extra_facets = list(Task = c("T1", "T2")))
  s4f <- simulate_rating_designs(
    compare_rating_designs(list(D = d4f)),
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.3, r2 = -0.1, r3 = 0.1, r4 = 0.3),
    facet_effects = list(Criterion = c(A = -0.2, B = 0, C = 0.2), Task = c(T1 = -0.1, T2 = 0.1)),
    bias_target = list(rater = "r1", criterion = "A", shift = 0.5),
    nsim = 1L, seed = 42L
  )
  fit_4f <- fit_design_replicate(s4f, "D", 1L)
  stopifnot(!is.null(fit_4f$local_bias), nrow(fit_4f$local_bias$table) == 12L || nrow(fit_4f$local_bias) == 12L)
}
