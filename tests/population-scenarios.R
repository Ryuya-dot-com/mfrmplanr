library(mfrmplanr)
d <- expand.grid(Person=paste0('p',1:40),Rater=paste0('r',1:4),Criterion=c('A','B','C'))
a <- list(comparison=compare_rating_designs(list(full=d)),thresholds=c(-1,0,1),
          rater_severity=c(r1=-.6,r2=-.2,r3=.2,r4=.6),
          criterion_difficulty=c(A=-.3,B=0,C=.3),nsim=3L)
for(method in c('JML','CML','JML_jeffreys')) {
  stopifnot(inherits(try(do.call(simulate_rating_designs,
    c(a,list(method=method,mml_population='estimate'))),silent=TRUE),'try-error'))
}
for(value in list(NA_real_,Inf,c(0,1))) {
  stopifnot(inherits(try(do.call(simulate_rating_designs,
    c(a,list(ability_mean=value))),silent=TRUE),'try-error'))
}
if(requireNamespace('mfrmr',quietly=TRUE) && packageVersion('mfrmr') >= '0.3.2') {
  run <- function(args) {set.seed(281); do.call(simulate_rating_designs,args)}
  fixed <- run(a)
  stopifnot(all(fixed$replicates$FixedPopulationMatchesTruth),
            all(fixed$replicates$PopulationMean==0),all(fixed$replicates$PopulationSD==1))
  a$mml_population <- 'estimate'
  estimated <- run(a)
  stopifnot(any(estimated$replicates$Usable),
            all(is.na(estimated$replicates$FixedPopulationMatchesTruth)),
            all(is.finite(estimated$replicates$PopulationMean)))
  moved <- a; moved$ability_mean <- 1.25; moved$rater_severity <- a$rater_severity+1.25
  moved_result <- run(moved)
  columns <- setdiff(names(estimated$replicates),'TruthLocationShift')
  stopifnot(isTRUE(all.equal(estimated$replicates[columns],moved_result$replicates[columns],tolerance=1e-8)))
  label <- a; label$rating_min <- 1L
  chunk <- a; chunk$batch_size <- 1L
  parallel <- a; parallel$batch_size <- 2L; parallel$threads <- 2L
  for(other in list(label,chunk,parallel)) {
    stopifnot(isTRUE(all.equal(estimated$replicates,run(other)$replicates,tolerance=1e-8)))
  }
  reordered <- a
  reordered$comparison <- compare_rating_designs(list(full=d,reordered=d[nrow(d):1L,]))
  stopifnot(abs(run(reordered)$paired_person_rmse$MeanDifference)<1e-10)

  pcm <- a; pcm$model <- 'PCM'
  pcm$thresholds <- list(A=c(-1,0,1),B=c(-.5,0,.5),C=c(-2,0,2))
  pcma <- run(pcm)
  pcm$thresholds <- Map(function(t,b)t+b,pcm$thresholds,pcm$criterion_difficulty)
  pcm$criterion_difficulty[] <- 0
  stopifnot(isTRUE(all.equal(pcma$replicates,run(pcm)$replicates,tolerance=1e-8)))

  # Compare the wrapper with independently generated probabilities and a direct
  # public engine call, including a shifted and wider generating population.
  a$ability_mean <- .4; a$ability_sd <- 1.4; a$thresholds <- c(1,2,3)
  x <- run(a)
  d <- a$comparison$designs$full; d <- d[order(as.character(d$Person), as.character(d$Rater),
                  as.character(d$Criterion), method="radix"), ]
  d[] <- lapply(d, as.character)
  people <- sort(unique(as.character(d$Person)), method="radix")
  set.seed(281)
  theta <- matrix(rnorm(length(people)*a$nsim,mean=.4,sd=1.4),nrow=length(people))
  scores <- matrix(0L,nrow(d),a$nsim)
  for(i in seq_len(a$nsim)) {
    u <- runif(nrow(d))
    scores[,i] <- vapply(seq_len(nrow(d)),function(j) {
      eta <- theta[match(d$Person[j],people),i]-a$rater_severity[d$Rater[j]]-
        a$criterion_difficulty[d$Criterion[j]]
      w <- c(1,cumprod(exp(eta-a$thresholds)))
      sum(u[j]>=head(cumsum(w)/sum(w),-1L))
    },integer(1))
  }
  fits <- mfrmr::mfrm_batch_fit(d,'Person',c('Rater','Criterion'),'Score',
                              score_matrix=scores,model='RSM',method='MML',
                              population_formula=~1,rating_min=0,rating_max=3)
  for(i in seq_along(fits)) {
    f <- fits[[i]]
    stopifnot(isTRUE(all.equal(x$replicates$PopulationSD[i],f$population$sigma)),
              isTRUE(all.equal(x$replicates$PopulationMean[i],
                               unname(f$population$coefficients['(Intercept)']))))
    if(isTRUE(x$replicates$Usable[i])) {
      expected <- sqrt(mean((coef(f,type='person')[paste0('Person:',people)]-(theta[,i]-2))^2))
      stopifnot(isTRUE(all.equal(x$replicates$PersonRMSE[i],expected,tolerance=1e-8)))
    }
  }
  a$mml_population <- 'fixed_standard_normal'
  stopifnot(all(!run(a)$replicates$FixedPopulationMatchesTruth))
  # Compare all new restrictions on the same independently generated score matrix.
  for (mode in c("fixed_normal", "estimate_mean", "estimate_sd")) {
    spec <- a
    spec$mml_population <- mode
    fixed_sd <- if (mode != "estimate_sd") 0.7
    spec$mml_fixed_sd <- fixed_sd
    x <- run(spec)
    formula <- switch(mode, estimate_mean = ~1, estimate_sd = ~0, NULL)
    direct <- mfrmr::mfrm_batch_fit(d, "Person", c("Rater","Criterion"), "Score",
      score_matrix = scores, model = "RSM", method = "MML", population_formula = formula,
      population_sd = fixed_sd, rating_min = 0, rating_max = 3)
    for (i in seq_along(direct)) {
      pop <- direct[[i]]$population
      mu <- if (mode == "estimate_mean") unname(pop$coefficients["(Intercept)"]) else 0
      stopifnot(isTRUE(all.equal(x$replicates$PopulationMean[i], mu)),
                isTRUE(all.equal(x$replicates$PopulationSD[i], pop$sigma)))
    }
    if (!is.null(fixed_sd)) stopifnot(all(x$replicates$PopulationSD == fixed_sd))
  }
  a$seed <- 281L
  a$mml_population <- "fixed_normal"
  a$mml_fixed_sd <- .7
  x <- run(a)
  stopifnot(all(x$replicates$PopulationMean == 0), !any(x$replicates$FixedPopulationMatchesTruth),
            fit_design_replicate(x, replicate = 1L)$population$sigma == .7)
  for (bad in list(0, Inf, NA_real_, -1, c(1, 2))) {
    a$mml_fixed_sd <- bad
    stopifnot(inherits(try(run(a), silent = TRUE), "try-error"))
  }
  a$mml_fixed_sd <- .7
  for (mode in c("estimate", "estimate_sd", "fixed_standard_normal")) {
    a$mml_population <- mode
    stopifnot(inherits(try(run(a), silent = TRUE), "try-error"))
  }
  # Cohort mixture records marginal TruthPopulationSD = sqrt(2) alongside TruthWithinPersonSD = 1:
  mix <- a
  mix$mml_population <- "estimate"
  mix$mml_fixed_sd <- NULL
  mix$ability_sd <- 1
  mix$ability_mean <- stats::setNames(rep(c(-1, 1), each = 20), paste0("p", 1:40))
  x_mix <- run(mix)
  stopifnot(
    abs(x_mix$summary$TruthPopulationSD - sqrt(2)) < 1e-12,
    abs(x_mix$summary$TruthWithinPersonSD - 1) < 1e-12
  )
}
