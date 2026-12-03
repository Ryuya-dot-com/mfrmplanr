library(mfrmplanr)
truth <- getFromNamespace('true_fair_average','mfrmplanr')
validate <- getFromNamespace('validate_reference_plan','mfrmplanr')
recover <- getFromNamespace('fair_recovery','mfrmplanr')
plan <- data.frame(Rater=c('r1','r2'),Criterion=c('A','B'),Weight=c(.25,.75))
theta <- c(-1,0,2)
severity <- c(r1=-.3,r2=.7); difficulty <- c(A=.2,B=-.2)
steps <- list(A=.4,B=-.5)
expected <- .25*plogis(theta+.3-.2-.4)+.75*plogis(theta-.7+.2+.5)
stopifnot(isTRUE(all.equal(truth(theta,plan,severity,difficulty,steps,0),expected)))
steps <- list(A=c(-1,.2),B=c(-.5,1))
manual <- vapply(theta,function(t) sum(vapply(1:2,function(j) {
 eta <- t-severity[plan$Rater[j]]-difficulty[plan$Criterion[j]]
 w <- c(1,cumprod(exp(eta-steps[[plan$Criterion[j]]])))
 plan$Weight[j]*sum((0:2)*w/sum(w))
},numeric(1))),numeric(1))
stopifnot(isTRUE(all.equal(truth(theta,plan,severity,difficulty,steps,0),manual)),
          isTRUE(all.equal(truth(theta+4,plan,severity+4,difficulty,steps,1),manual+1)))
a <- recover(c(1,NA,4),c(0,2,2))
stopifnot(a$FairEvaluated==2L,is.na(a$FairRMSE),a$PartialFairRMSE==sqrt(2.5))
d <- create_rating_design(40,4,c('A','B','C'))
p <- data.frame(Rater=c('r1','r2'),Criterion=c('A','C'),Weight=c(1,3))
stopifnot(isTRUE(all.equal(validate(p,list(d)),transform(p,Weight=c(.25,.75)))))
for (bad in list(transform(p,Rater='unknown'),transform(p,Weight=0),rbind(p,p),
                 transform(p,Weight=Inf))) {
 stopifnot(inherits(try(validate(bad,list(d)),silent=TRUE),'try-error'))
}
if (requireNamespace('mfrmr',quietly=TRUE) && packageVersion('mfrmr')>='0.3.2') {
 args <- list(comparison=compare_rating_designs(list(first=d,second=d[nrow(d):1,])),
              thresholds=c(-1,0,1),rater_severity=c(r1=-.6,r2=-.2,r3=.2,r4=.6),
              criterion_difficulty=c(A=-.3,B=0,C=.3),nsim=3,mml_population='estimate')
 run <- function(a) {set.seed(42);do.call(simulate_rating_designs,a)}
 base <- run(args);args$reference_plan <- p;x <- run(args)
 stopifnot(identical(base$replicates,x$replicates[names(base$replicates)]),
           all(x$summary$FairReplicates>0),
           abs(x$paired_fair_rmse$MeanDifference)<1e-8)
 changed <- args; changed$reference_plan$Weight <- changed$reference_plan$Weight*10
 stopifnot(isTRUE(all.equal(x$replicates,run(changed)$replicates)))
 changed <- args;changed$rating_min <- 1L
 stopifnot(isTRUE(all.equal(x$replicates,run(changed)$replicates,tolerance=1e-8)))
 changed <- args;changed$ability_mean <- 2;changed$rater_severity<-args$rater_severity+2
 cols <- setdiff(names(x$replicates),'TruthLocationShift')
 stopifnot(isTRUE(all.equal(x$replicates[cols],run(changed)$replicates[cols],tolerance=1e-8)))
 # Independently generate the same scores and call the public fitting and
 # Fair Average APIs directly to verify person-ID and replication alignment.
 set.seed(42)
 d <- d[order(as.character(d$Person), as.character(d$Rater),
                  as.character(d$Criterion), method="radix"), ]
  d[] <- lapply(d, as.character)
  people <- sort(unique(as.character(d$Person)), method="radix")
 theta <- matrix(rnorm(length(people)*3),nrow=length(people))
 scores <- matrix(0L,nrow(d),3)
 for (i in 1:3) {
   u <- runif(nrow(d))
   scores[,i] <- vapply(seq_len(nrow(d)),function(j) {
     eta <- theta[match(d$Person[j],people),i]-args$rater_severity[d$Rater[j]]-
       args$criterion_difficulty[d$Criterion[j]]
     w <- c(1,cumprod(exp(eta-args$thresholds)))
     sum(u[j]>=head(cumsum(w)/sum(w),-1L))
   },integer(1))
 }
 fits <- mfrmr::mfrm_batch_fit(d,'Person',c('Rater','Criterion'),'Score',
   score_matrix=scores,model='RSM',method='MML',population_formula=~1,
   rating_min=0,rating_max=3)
 for (i in 1:3) {
   actual <- mfrmr::fair_average_table(fits[[i]],reference_plan=p)$reference_scores
   target <- vapply(theta[,i],function(t) sum(vapply(1:nrow(p),function(j) {
     eta <- t-args$rater_severity[p$Rater[j]]-args$criterion_difficulty[p$Criterion[j]]
     w<-c(1,cumprod(exp(eta-args$thresholds)))
     (p$Weight[j]/sum(p$Weight))*sum((0:3)*w/sum(w))
   },numeric(1))),numeric(1))
   err <- actual$Estimate[match(people,actual$Person)]-target
   stopifnot(isTRUE(all.equal(x$replicates$FairRMSE[i],sqrt(mean(err^2)),tolerance=1e-8)),
             isTRUE(all.equal(x$replicates$FairBias[i],mean(err),tolerance=1e-8)))
 }
 pcm<-args;pcm$model<-'PCM'
 pcm$thresholds<-list(A=c(-1,0,1),B=c(-.5,0,.5),C=c(-1.5,0,1.5))
 stopifnot(any(is.finite(run(pcm)$replicates$FairRMSE)))
 if (requireNamespace('ggplot2',quietly=TRUE)) {
   g <- plot(x, type="error")
   stopifnot(nrow(g$data)==2L,identical(g$data$Value,x$summary$MeanFairRMSE))
   ggplot2::ggplot_build(g)
   tmp<-tempfile();saveRDS(x,tmp);restored<-readRDS(tmp);unlink(tmp)
   stopifnot(identical(plot(restored,type="error")$data,g$data))
 }
}
disconnected <- create_rating_design(40,4,c('A','B','C'),1,connected=FALSE)
unattempted <- simulate_rating_designs(compare_rating_designs(list(no=disconnected)),c(-1,0,1),
 c(r1=-.6,r2=-.2,r3=.2,r4=.6),c(A=-.3,B=0,C=.3),nsim=2,reference_plan=p)
stopifnot(unattempted$summary$FairCompleteRate==0,
          unattempted$summary$FairEvaluationRate==0,
          all(unattempted$replicates$FairStatus=='not_attempted'),
          is.na(unattempted$summary$MeanFairRMSE))
unavailable <- summary(unattempted, type = "fair_average")
stopifnot(unavailable$IntervalsProvided == 0, unavailable$AttemptedReplicates == 0,
          unavailable$PlannedScores == 80, is.na(unavailable$ConditionalCoverage),
          unavailable$ProvidedAndCoveredRate == 0)
if (requireNamespace('mfrmr',quietly=TRUE) && packageVersion('mfrmr')>='0.3.2') {
 local({
  trace('fair_average_table',where=asNamespace('mfrmr'),
        tracer=quote(stop('injected scoring failure')),print=FALSE)
  on.exit(untrace('fair_average_table',where=asNamespace('mfrmr')))
  failed <- run(args)
  stopifnot(any(is.finite(failed$replicates$PersonRMSE)),
            all(failed$replicates$FairStatus=='fair_error'),
            all(failed$replicates$FairEvaluated==0L),
            all(grepl('injected scoring failure',failed$replicates$FairReason)))
 })
}

# Common cells are intersected jointly across candidates and weighted once.
design_a <- data.frame(Person = c("p1","p2","p1"), Rater = c("r1","r1","r2"), Task = c("a","a","b"))
design_b <- transform(design_a, Task = c("a","b","a"))
ref <- mfrmplanr:::validate_reference_plan("equal_common", list(design_a, design_b))
stopifnot(nrow(ref)==1,ref$Rater=="r1",ref$Task=="a",ref$Weight==1)
rep <- data.frame(Design="p", Attempted=c(TRUE,FALSE), Converged=c(TRUE,NA), PersonsPlanned=c(3L,3L), FairIntervalsEvaluated=c(2L,0L),
  FairIntervalsCovered=c(1L,0L), FairMeanWidth=c(.3,NA), FairCoverage=c(.5,NA))
stub <- structure(list(replicates=rep, settings=list(reference_plan=ref, interval_level=.95),
  summary=data.frame(Design="p", FairReplicates=0L, FairEvaluatedScores=2L, MeanFairRMSE=NA_real_,
                     FairMCSE=NA_real_, MeanFairBias=NA_real_)),class="mfrmplanr_simulation")
x <- summary(stub,type="fair_average")
stopifnot(x$ConditionalCoverage==.5,x$ProvidedAndCoveredRate==1/6,x$IntervalAvailability==2/6,
          is.na(x$CoverageMCSE), x$MeanIntervalWidth == .3,
          isTRUE(all.equal(x$ProvidedAndCoveredMCSE, 1/6)))
stub$replicates$FairIntervalsCovered <- NULL
stopifnot(identical(x,summary(stub,type="fair_average")))
