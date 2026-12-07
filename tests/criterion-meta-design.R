library(mfrmplanr)
if (requireNamespace("mfrmr",quietly=TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  d <- expand.grid(Person=paste0("p",1:40),Rater=c("a","b","c"),Criterion=c("A","B"))
  args <- list(comparison=compare_rating_designs(list(full=d)),
    rater_severity=c(a=-.3,b=0,c=.3),criterion_difficulty=c(A=.2,B=-.2),
    rater_contrasts=list(r=c(a=1,b=-1)),criterion_contrasts=list(ac=c(A=1,B=-1)),
    step_facet="Criterion",model="PCM",method=c("JML","MML"),nsim=2L,seed=90,
    thresholds=list(A=c(-1,0,1)+.1,B=c(-1,0,1)-.1))
  x <- do.call(simulate_rating_designs,args)
  ci <- subset(x$contrast_intervals,Facet=="Criterion")
  stopifnot(nrow(ci)==4L,all(abs(ci$Truth-.6)<1e-12),all(ci$Provided))
  full <- summary(x,type="precision",metric="contrast_width",targets=1)
  half <- summary(x,type="precision",metric="contrast_half_width",targets=.5)
  stopifnot(identical(full$Met,half$Met), all(half$Planned==2L))
  study <- data.frame(persons=c(16L,24L,32L,40L),raters=4L,raters_per_response=2L)
  set.seed(47)
  before <- .Random.seed
  out <- simulate_meta_design(study,2L,3L,seed=57)
  stopifnot(identical(before,.Random.seed),all(out$summary$Planned==2),
    all(out$replicates$Status=="provided"),all(out$summary$Provided==2L),
    identical(is.finite(out$studies$IPD_subset_study_mean),out$studies$IPD),
    identical(is.finite(out$studies$AD_subset_study_mean),out$studies$IPD),
    all(out$studies$Pairs == rep(study$persons*study$raters_per_response,2)))
  # No IPD subset selection when all studies provide data.
  all_ipd <- simulate_meta_design(study,1L,seed=57)
  stopifnot(all_ipd$paired$MuDifference[1L]==0,
            identical(all_ipd$studies$Estimate,out$studies$Estimate[1:4]),
            all(is.na(all_ipd$summary$ProvisionMCSE)),
            all(is.na(all_ipd$summary$CoverageMCSE)))
  s <- out$studies[1:3,]
  grid <- mfrmplanr:::meta_grid(c(-1,0,1),.04,c(3.2,2.4,6.4))
  original <- mfrmplanr:::meta_posterior(s,"IPD",grid,c(1,.5),.95)
  tn <- paste0("t",0:6)
  s$BTotal <- drop(as.matrix(s[tn]) %*% (0:6))-s$BTotal
  reversed <- mfrmplanr:::meta_posterior(s,"IPD",grid,c(1,.5),.95)
  stopifnot(isTRUE(all.equal(original$mu,-reversed$mu[c(1,3,2)],tolerance=1e-9)),
            isTRUE(all.equal(original$study,-reversed$study,tolerance=1e-9)))
  s$SE[1L] <- NA_real_
  s$InformativePairs[2L] <- 0L
  stopifnot(mfrmplanr:::meta_posterior(s,"AD",grid,c(1,.5),.95)$status=="unavailable_study_AD",
            mfrmplanr:::meta_posterior(s,"IPD",grid,c(1,.5),.95)$status=="uninformative_study_IPD")
}
