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
