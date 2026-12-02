library(mfrmplanr)

# Independent adjacent-probability calculation for criterion-specific steps.
eta <- c(-1.2, 0.4, 1.7, -0.3)
steps <- rbind(c(-1, 0, 1), c(-0.3, 0.2, 1.4), c(-2, 0, 2), c(1, -1, 0))
set.seed(5)
u <- runif(length(eta))
expected <- vapply(seq_along(eta), function(i) {
  w <- c(1, cumprod(exp(eta[i] - steps[i, ])))
  sum(u[i] >= head(cumsum(w) / sum(w), -1L))
}, integer(1))
set.seed(5)
stopifnot(identical(mfrmplanr:::draw_rating_scale(eta, steps), expected))

plan <- expand.grid(Person = paste0('p', 1:30), Rater = paste0('r', 1:3),
                    Criterion = c('A', 'B', 'C'))
x <- compare_rating_designs(list(full = plan, same = plan))
args <- list(comparison = x, thresholds = c(-1, 0, 1),
             rater_severity = c(r1 = -.4, r2 = 0, r3 = .4),
             criterion_difficulty = c(A = -.2, B = 0, C = .2), nsim = 2L)
for (bad in list(list(method = 'JML', person_score = 'WLE'),
                 list(method = 'CML', person_score = 'EAP'),
                 list(model = 'PCM'),
                 list(model = 'PCM', thresholds = list(A = 0, B = 0, C = c(-1,1))),
                 list(model = 'PCM', thresholds = list(A = 0, B = 0, D = 0)))) {
  stopifnot(inherits(try(do.call(simulate_rating_designs, modifyList(args, bad)),
                        silent = TRUE), 'try-error'))
}

if (requireNamespace('mfrmr', quietly = TRUE) &&
    utils::packageVersion('mfrmr') >= '0.3.2') {
  for (model in c('RSM', 'PCM')) {
    a <- args
    a$model <- model
    if (model == 'PCM') a$thresholds <- list(A = c(-1,0,1),
                                            B = c(-.5,0,.5), C = c(-2,0,2))
    for (method in c('MML', 'JML', 'CML', 'JML_jeffreys')) {
      a$method <- method
      set.seed(15)
      out <- do.call(simulate_rating_designs, a)
      stopifnot(all(out$summary$Attempted == 2L), all(out$summary$Usable > 0L),
                out$paired_person_rmse$MeanDifference == 0,
                out$settings$person_score == switch(method, MML='EAP', CML='WLE', method))
      # Transfer criterion locations into steps without changing probabilities.
      if (model == 'PCM') {
        shifted <- a
        shifted$thresholds <- Map(function(t, b) t + b, a$thresholds,
                                   a$criterion_difficulty)
        shifted$criterion_difficulty[] <- 0
        set.seed(15)
        other <- do.call(simulate_rating_designs, shifted)
        stopifnot(isTRUE(all.equal(out$replicates, other$replicates, tolerance=1e-8)))
      }
    }
  }
  # Check RMSE against independently generated ratings and direct engine output
  # with nonzero facet/step means (the true origin must be transformed).
  a <- args
  a$comparison <- compare_rating_designs(list(full = plan))
  a$nsim <- 1L
  a$rater_severity <- a$rater_severity + .2
  a$criterion_difficulty <- a$criterion_difficulty + .1
  a$thresholds <- a$thresholds + .3
  set.seed(19)
  out <- do.call(simulate_rating_designs, a)
  d <- a$comparison$designs$full
  d <- d[order(as.character(d$Person), as.character(d$Rater),
                  as.character(d$Criterion), method="radix"), ]
  d[] <- lapply(d, as.character)
  people <- sort(unique(as.character(d$Person)), method="radix")
  set.seed(19)
  theta <- setNames(rnorm(length(people)), people)
  u <- runif(nrow(d))
  d$Score <- vapply(seq_len(nrow(d)), function(i) {
    eta <- theta[d$Person[i]] - a$rater_severity[d$Rater[i]] -
      a$criterion_difficulty[d$Criterion[i]]
    w <- c(1, cumprod(exp(eta - a$thresholds)))
    sum(u[i] >= head(cumsum(w)/sum(w), -1L))
  }, integer(1))
  f <- mfrmr::mfrm_batch_fit(list(d), 'Person', c('Rater','Criterion'),
                            'Score', method='MML', population_sd=1, rating_min=0, rating_max=3)[[1L]]
  recovered <- coef(f, type='person')[paste0('Person:', people)]
  stopifnot(out$summary$Usable == 1L,
            abs(out$replicates$TruthLocationShift - .6) < 1e-12,
            isTRUE(all.equal(out$replicates$PersonRMSE,
                             sqrt(mean((recovered - (theta - .6))^2)),
                             tolerance=1e-8, check.attributes=FALSE)))
  set.seed(15)
  wle <- do.call(simulate_rating_designs, c(args, list(person_score='WLE')))
  stopifnot(wle$settings$person_score == 'WLE', all(wle$summary$Usable > 0L))

  # Global category use cannot rescue an unsupported PCM criterion.
  a <- args
  a$model <- 'PCM'
  a$thresholds <- list(A=c(-1,0,1), B=c(-1,0,1000), C=c(-1,0,1))
  set.seed(15)
  out <- do.call(simulate_rating_designs, a)
  stopifnot(all(out$replicates$MissingCategories == 0L),
            all(out$replicates$MissingStepCategories > 0L),
            all(out$summary$Usable == 0L))
}

# A batch failure must not erase attempted counts or manufacture convergence.
if (requireNamespace('mfrmr', quietly = TRUE) &&
    utils::packageVersion('mfrmr') >= '0.3.2') {
  local({
    trace('mfrm_batch_fit', where=asNamespace('mfrmr'),
          tracer=quote(stop('injected engine failure')), print=FALSE)
    on.exit(untrace('mfrm_batch_fit', where=asNamespace('mfrmr')))
    set.seed(15)
    failed <- do.call(simulate_rating_designs, args)
    stopifnot(all(failed$summary$Attempted == 2L),
              all(failed$summary$Usable == 0L),
              all(failed$replicates$Status == 'fit_error'),
              all(is.na(failed$replicates$Converged)),
              all(grepl('injected engine failure', failed$replicates$Reason)))
  })
}
