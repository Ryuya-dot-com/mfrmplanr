library(mfrmplanr)

criteria <- c("Content", "Delivery")
linked <- data.frame(Person = c("01", " 1", "NA", "01", "1", "NA"),
                     Rater = c("r1", "r1", "r2", "r2", "r3", "r3"))
split <- data.frame(Person = c("01", "1", "NA", "01", "1", "NA"),
                    Rater = c("r1", "r1", "r3", "r2", "r2", "r4"))
rubric <- function(pairs) {
  merge(pairs, data.frame(Criterion = criteria), by = NULL)
}
complete <- rubric(linked)
partial <- complete[-1L, ]
comparison <- compare_rating_designs(list(linked = complete, split = rubric(split),
                                          partial = partial),
                                     budget = 12, max_essays_per_rater = 2)
overview <- summary(comparison)
stopifnot(identical(overview$RatingCells, c(12L, 12L, 11L)),
          identical(overview$EssayAssignments, c(6L, 6L, 6L)),
          identical(overview$Components, c(1L, 2L, 1L)),
          identical(overview$SharedEssays, c(3L, 3L, 3L)),
          identical(overview$IncompleteAssignments, c(0L, 0L, 1L)),
          all(overview$WithinBudget & overview$WithinRaterLimit),
          identical(unique(comparison$designs$linked$Person), c("01", "1", "NA")),
          identical(comparison$audits$split$raters$Component, c(1L, 2L, 1L, 2L)))

invalid <- list(rbind(complete, complete[1L, ]),
                transform(complete, Person = NA_character_),
                transform(complete, Person = NaN))
for (plan in invalid) {
  stopifnot(inherits(try(compare_rating_designs(list(bad = plan)), silent = TRUE),
                     "try-error"))
}

eta <- rep(c(-2, -0.7, 0.4, 2), each = 20L)
thresholds <- c(-0.5, 0.3, 1.4)
set.seed(31)
uniform <- runif(length(eta))
expected <- vapply(seq_along(eta), function(i) {
  weights <- c(1, cumprod(exp(eta[i] - thresholds)))
  sum(uniform[i] >= cumsum(weights)[seq_along(thresholds)] / sum(weights))
}, integer(1))
set.seed(31)
stopifnot(identical(mfrmplanr:::draw_rating_scale(eta, thresholds), expected))

if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.3.2") {
  full <- expand.grid(Person = paste0("e", 1:30), Rater = c("r1", "r2"),
                      Criterion = criteria)
  alone <- subset(full, (Person == "e30") == (Rater == "r2"))
  designs <- compare_rating_designs(list(full = full, same = full,
                                       split = alone, partial = full[-1L, ]))
  set.seed(13)
  sim <- simulate_rating_designs(designs, c(-1, 0, 1),
                                 c(r1 = -0.4, r2 = 0.4),
                                 c(Content = -0.2, Delivery = 0.2), nsim = 4)
  stopifnot(identical(sim$summary$Attempted, c(4L, 4L, 0L, 0L)),
            all(sim$summary$Usable[1:2] > 0L),
            identical(unique(sim$replicates$Status[!sim$replicates$Attempted]),
                      c("disconnected", "incomplete_rubric")),
            isTRUE(all.equal(sim$paired_person_rmse$MeanDifference[1L], 0,
                             tolerance = 1e-12)))

  # Anchored disconnected plans with incomplete rubric assignments report incomplete_rubric
  disc_incomp <- compare_rating_designs(list(split_partial = alone[-1L, ], split_ok = alone))
  sim_anc <- simulate_rating_designs(disc_incomp, c(-1, 0, 1),
                                     c(r1 = -0.4, r2 = 0.4),
                                     c(Content = -0.2, Delivery = 0.2),
                                     rater_anchors = c(r1 = -0.4, r2 = 0.4), nsim = 2)
  stopifnot(identical(sim_anc$summary$Attempted, c(0L, 2L)),
            all(sim_anc$replicates$Status[sim_anc$replicates$Design == "split_partial"] == "incomplete_rubric"))
  sim_both <- simulate_rating_designs(disc_incomp, c(-1, 0, 1),
                                      c(r1 = -0.4, r2 = 0.4),
                                      c(Content = -0.2, Delivery = 0.2), nsim = 2)
  stopifnot(all(sim_both$replicates$Status[sim_both$replicates$Design == "split_partial"] ==
                "disconnected_and_incomplete_rubric"))

  set.seed(13)
  chunked <- simulate_rating_designs(designs, c(-1, 0, 1),
                                     c(r1 = -0.4, r2 = 0.4),
                                     c(Content = -0.2, Delivery = 0.2), nsim = 4,
                                     batch_size = 1L, threads = 1L)
  stopifnot(isTRUE(all.equal(sim$replicates, chunked$replicates, tolerance = 1e-8)),
            identical(sim$summary$Attempted, chunked$summary$Attempted))
  set.seed(13)
  parallel <- simulate_rating_designs(designs, c(-1, 0, 1),
                                      c(r1 = -0.4, r2 = 0.4),
                                      c(Content = -0.2, Delivery = 0.2), nsim = 4,
                                      batch_size = 2L, threads = 2L)
  stopifnot(isTRUE(all.equal(sim$replicates, parallel$replicates, tolerance = 1e-8)))
  for (arg in c("batch_size", "threads")) {
    bad <- list(comparison=designs, thresholds=c(-1,0,1),
                rater_severity=c(r1=-.4,r2=.4),
                criterion_difficulty=c(Content=-.2,Delivery=.2), nsim=1)
    bad[[arg]] <- 0
    stopifnot(inherits(try(do.call(simulate_rating_designs,bad),silent=TRUE),'try-error'))
  }

  set.seed(13)
  sparse <- simulate_rating_designs(designs, c(-1, 0, 1000),
                                    c(r1 = -0.4, r2 = 0.4),
                                    c(Content = -0.2, Delivery = 0.2), nsim = 2)
  stopifnot(all(sparse$replicates$MissingCategories[sparse$replicates$Attempted] > 0L),
            all(sparse$summary$Usable == 0L), all(is.na(sparse$replicates$PersonRMSE)),
            sparse$summary$UsableUpper[1L] > 0)

  scored <- designs$designs$full[-1L, ]
  scored$Score <- rep(0:3, length.out = nrow(scored))
  analysis <- mfrmr::mfrm_analysis(scored, "Person", c("Rater", "Criterion"), "Score",
                                  rating_min = 0, rating_max = 3,
                                  expected_design = designs$designs$full)
  coverage <- summary(analysis)$planned_coverage
  stopifnot(identical(coverage$MissingExpectedCells, 1L),
            identical(coverage$UnexpectedObservedCells, 0L))
}

if (requireNamespace("mfrmr", quietly = TRUE) &&
    "classification_table" %in% getNamespaceExports("mfrmr") &&
    "additional_plan" %in% names(formals(mfrmr::classification_table))) {
  d <- mfrmr::load_mfrmr_data("example_core")
  fit <- mfrmr::fit_mfrm(d, "Person", c("Rater", "Criterion"), "Score", method = "MML")
  a <- unique(d[d$Rater == "R01", c("Rater", "Criterion")])
  b <- transform(a, Rater = "R04")
  x <- merge(data.frame(Person = 1:4), a)
  full <- rbind(x, merge(data.frame(Person = 1:4), b))
  half <- rbind(x, merge(data.frame(Person = 1:2), b))
  plans <- compare_rating_designs(list(initial = x, all = full, half = half), network = FALSE)
  th <- c(-1, 0, 1)
  z <- summary(plans, type = "additional", reference = "initial", fit = fit,
               theta = th, theta_weights = c(1, 2, 1))
  expected <- mfrmr::classification_table(fit, a, theta = th, theta_weights = c(1, 2, 1),
    additional_plan = b)$additional$marginal
  stopifnot(identical(z$AdditionalPersons, c(4L, 2L)), all(z$AdditionalRatings == c(16, 8)),
            all(abs(z$ErrorReduction - c(1, .5) * expected$ErrorReduction) < 1e-12),
            all(abs(z$ExpectedChanges - c(4, 2) * expected$Changed) < 1e-12),
            inherits(try(summary(plans, type = "additional", reference = "all", fit = fit,
                         theta = th, theta_weights = rep(1, 3)), silent = TRUE), "try-error"))
  stopifnot(!"SharedFraction" %in% names(z),
    inherits(try(summary(plans, shared_fraction = .5), silent = TRUE), "try-error"))
  paired <- function(...) summary(plans, type = "additional", reference = "initial",
                                  fit = fit, theta_weights = "fitted", ...)
  stopifnot(inherits(try(summary(plans, severity_shift = .1), silent = TRUE), "try-error"))
  if ("severity_shift" %in% names(formals(mfrmr::classification_table))) {
    h <- c(additional = -.8)
    changed <- paired(severity_shift = h, shared_fraction = .5, theta = th)
    check <- mfrmr::classification_table(fit, a, additional_plan = b, theta = th,
        theta_weights = "fitted", severity_shift = h, shared_fraction = .5)$additional$marginal
    stopifnot(all(changed$InitialSeverityShift == 0), all(changed$AdditionalSeverityShift == -.8),
        all(abs(changed$ErrorReduction - c(1,.5)*check$ErrorReduction)<1e-12),
        all(abs(changed$OverReduction - c(1,.5)*(check$OverBefore-check$OverAfter))<1e-12),
        all(abs(changed$OverReduction + changed$UnderReduction - changed$ErrorReduction)<1e-12),
        inherits(try(paired(severity_shift = c(foo = .1)), silent = TRUE), "try-error"))
  } else {
    stopifnot(inherits(try(paired(severity_shift = -.8), silent = TRUE), "try-error"))
  }
  if ("shared_fraction" %in% names(formals(mfrmr::classification_table))) {
    s <- paired(shared_fraction = .5)
    target <- mfrmr::classification_table(fit, a, additional_plan = b,
        theta_weights = "fitted", shared_fraction = .5)$additional$marginal
    stopifnot(all(s$SharedFraction == .5),
      all(abs(s$ErrorReduction - c(1, .5) * target$ErrorReduction) < 1e-12),
      all(abs(s$ExpectedNewErrors - c(4, 2) * target$Worsened) < 1e-12),
      inherits(try(paired(shared_fraction = 2), silent = TRUE), "try-error"))
  } else {
    stopifnot(inherits(try(paired(shared_fraction = .5), silent = TRUE), "try-error"))
  }

  extra <- transform(b, Rater = "R02")
  other <- rbind(x, merge(data.frame(Person = 1:4), extra))
  candidates <- compare_rating_designs(list(initial = x, A = other, B = full,
    shuffled = full[nrow(full):1, ], partial = half), network = FALSE)
  compare <- function(pair, reps = 0L, seed = NULL, object = candidates, pilot = fit)
    summary(object, type = "additional", reference = "initial", fit = pilot, pair = pair,
            theta = th, theta_weights = c(1, 2, 1), calibration_reps = reps, calibration_seed = seed)
  ab <- c("A", "B")
  point <- compare(ab)
  stopifnot(identical(compare(NULL, object = plans), z), is.null(point$paired),
            identical(point$plans$Design, ab),
            abs(point$contrast$Difference + diff(point$plans$ErrorReduction)) < 1e-14,
            compare(c("B", "B"))$contrast$Difference == 0,
            inherits(try(summary(plans, pair = ab), silent = TRUE), "try-error"))
  for (bad in list("A", c("A", "initial"), c("A", "partial"), c("B", NA), c("B", "unknown")))
    stopifnot(inherits(try(compare(bad), silent = TRUE), "try-error"))
  for (bad in list(-1L, NULL, TRUE, 1.5, Inf, NA_real_, 2^31, 1:2))
    stopifnot(inherits(try(compare(ab, bad), silent = TRUE), "try-error"))
  if (all(c("calibration_reps", "calibration_seed") %in% names(formals(mfrmr::classification_table)))) {
    set.seed(232)
    state <- .Random.seed
    warned <- character()
    res <- withCallingHandlers(compare(ab, 39L, 41L), warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    stopifnot(identical(state, .Random.seed), length(warned) == 1L,
              grepl("less than 95%", warned), identical(res$calibration_seed, 41L))
    reversed <- suppressWarnings(compare(rev(ab), 39L, 41L))
    tied <- suppressWarnings(compare(c("B", "shuffled"), 39L, 41L))
    u <- res$contrast
    v <- reversed$contrast
    av <- res$replicates$A$ErrorReduction
    bv <- res$replicates$B$ErrorReduction
    stopifnot(identical(res$paired$Difference, av - bv), u$Usable == 39L,
              u$Difference == -v$Difference, u$BootstrapSE == v$BootstrapSE,
              abs(u$Lower95 + v$Upper95) < 1e-12, abs(u$Upper95 + v$Lower95) < 1e-12,
              abs(u$BootstrapSE^2 - var(av) - var(bv) + 2 * cov(av, bv)) < 1e-12,
              u$Positive == v$Negative, u$FractionNegative == mean(av < bv),
              all(res$plans$FractionWorse == c(mean(av < 0), mean(bv < 0))),
              tied$contrast$Zero == 39L, tied$contrast$BootstrapSE == 0,
              tied$contrast$Lower95 == 0, tied$contrast$Upper95 == 0)
    path <- tempfile()
    saveRDS(res, path)
    stopifnot(identical(readRDS(path), res))
    unlink(path)

    single <- compare_rating_designs(list(initial = x, B = full), network = FALSE)
    one <- suppressWarnings(compare(NULL, 4L, object = single))
    direct <- suppressWarnings(mfrmr::classification_table(fit, a, theta = th,
      theta_weights = c(1, 2, 1), additional_plan = b, calibration_reps = 4L,
      calibration_seed = one$calibration_seed)$additional$calibration)
    stopifnot(is.null(one$contrast), is.na(one$plans$Lower95),
              grepl("39 usable", one$plans$Reason),
              abs(one$plans$BootstrapSE - direct$summary$BootstrapSE) < 1e-12,
              max(abs(one$replicates$B$ErrorReduction - direct$replicates$ErrorReduction)) < 1e-12)

    # Two different assignments, one unchanged person, one fixed benchmark.
    mixed <- rbind(x, merge(data.frame(Person = 1), extra), merge(data.frame(Person = 2:3), b))
    fixed <- compare_rating_designs(list(initial = x, A = mixed,
      B = rbind(x, merge(data.frame(Person = 1:3), b))), person_anchors = c("3" = 0), network = FALSE)
    m <- suppressWarnings(compare(ab, 4L, 41L, fixed))
    stopifnot(all(m$plans$Persons == 3L), all(m$plans$TotalAdditionalRatings == 12L),
              all(m$plans$AdditionalRatings == 8L), all(m$plans$AdditionalPersons == 2L),
              abs(m$contrast$Difference - u$Difference / 3) < 1e-12,
              max(abs(m$paired$Difference - (av - bv)[1:4] / 3)) < 1e-12)
    jml <- mfrmr::fit_mfrm(d, "Person", c("Rater", "Criterion"), "Score", method = "JML")
    held <- suppressWarnings(compare(ab, 2L, 41L, pilot = jml))
    stopifnot(is.finite(held$contrast$Difference), held$contrast$Attempted == 0L,
              held$contrast$Usable == 0L, is.na(held$contrast$BootstrapSE),
              grepl("MML", held$contrast$Reason))
  } else {
    stopifnot(inherits(try(compare(ab, 1L, 42L), silent = TRUE), "try-error"))
  }
}

# Match by pilot ID even with missing, shuffled and failed refits.
draws <- function(id, value) mfrmplanr:::calibration_draws(list(replicates =
  data.frame(Replicate = id, Converged = is.finite(value), Ready = is.finite(value),
             ErrorReduction = value, Reason = ifelse(is.finite(value), "", "failed"), Warning = "")), 5L)
first <- draws(c(4, 1, 3, 5), c(.2, .1, NA, NA))
second <- draws(c(3, 2, 5, 4), c(.1, .2, NA, .1))
both <- mfrmplanr:::combine_calibrations(first, second, subtract = TRUE)
common <- mfrmplanr:::calibration_summary(both)
stopifnot(identical(both$Difference, c(NA, NA, NA, .1, NA)),
          common$Requested == 5L, common$Attempted == 3L, common$Converged == 1L,
          common$Usable == 1L, is.na(common$BootstrapSE), is.na(common$Lower95),
          mfrmplanr:::calibration_summary(first)$Usable == 2L,
          mfrmplanr:::calibration_summary(second)$Usable == 3L,
          all(nzchar(both$Reason[-4L])),
          inherits(try(draws(c(1, 1), c(0, 1)), silent = TRUE), "try-error"))
