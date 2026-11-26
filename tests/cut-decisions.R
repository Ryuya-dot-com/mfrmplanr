library(mfrmplanr)
# Ten planned replications do not provide replication of one evaluated dataset.
one <- structure(list(scores = data.frame(Design = 'one',
  Replicate = rep(1:10, each = 2), Truth = 1,
  Estimate = c(1, -1, rep(NA_real_, 18)))), class = 'mfrmplanr_simulation')
s <- summary(one, type = 'decisions', cuts = 0)
stopifnot(s$Accuracy == .5, is.na(s$AccuracyMCSE),
          s$FalseNegativeRate == .5, is.na(s$FalseNegativeRateMCSE),
          abs(s$EvaluatedAndCorrectRateMCSE - .05) < 1e-12)
one$scores$Truth[1:2] <- -1
s <- summary(one, type = 'decisions', cuts = 0, stratify = 'truth', breaks = 0)
stopifnot(s$ReplicatesWithPlanned[1] == 1, s$Accuracy[1] == .5,
          is.na(s$AccuracyMCSE[1]), is.na(s$EvaluationRateMCSE[1]))
# Hand calculation: residuals .5, -.5, 0; rate 1/4, MCSE sqrt(3)/8.
stopifnot(isTRUE(all.equal(mfrmplanr:::replication_ratio(c(1, 0, 0), c(2, 2, 0)),
                          c(.25, sqrt(3) / 8))))
for (type in c('overview', 'targets', 'conditions', 'specification', 'contrasts')) {
  stopifnot(inherits(try(summary(one, type = type, cuts = 0), silent = TRUE), 'try-error'),
            inherits(try(summary(one, type = type, targets = .3), silent = TRUE), 'try-error'))
}
pass<-mfrmplanr:::cut_pass
stopifnot(identical(pass(c(.1+.2,.3,.3-1e-10,NA,Inf),.3,TRUE,8*.Machine$double.eps)$pass,c(TRUE,TRUE,FALSE,NA,NA)),
 identical(pass(c(.1+.2,.3,.3+1e-10),.3,FALSE,8*.Machine$double.eps)$pass,c(FALSE,FALSE,TRUE)),
 pass(.1+.2,.3,FALSE,0)$pass)
r<-data.frame(Design='d',Replicate=rep(1:2,each=4),Person=rep(letters[1:4],2),
 Truth=rep(c(-1,1,-1,1),2),Estimate=c(-1,1,1,-1,NA,1,NA,NA))
x<-structure(list(scores=r),class='mfrmplanr_simulation')
s<-summary(x,type='decisions',cuts=0)
stopifnot(s$Planned==8,s$Evaluated==5,s$TruePositive==2,s$FalsePositive==1,
 s$FalseNegative==1,s$Accuracy==3/5,s$FalsePositiveRate==1/2,s$FalseNegativeRate==1/3,
 s$EvaluatedAndCorrectRate==3/8,s$EvaluationRate==5/8)
stopifnot(nrow(summary(x,type='decisions',cuts=c(-1,0,1),by_replicate=TRUE))==6)
x$scores$Estimate<-NA_real_;s<-summary(x,type='decisions',cuts=0)
stopifnot(is.na(s$Accuracy),s$EvaluationRate==0,s$EvaluatedAndCorrectRate==0)
for(cuts in list(NA,c(1,1),Inf,numeric(0)))
 stopifnot(inherits(try(summary(x,type='decisions',cuts=cuts),silent=TRUE),'try-error'))
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 d<-expand.grid(Person=paste0('p',1:30),Rater=c('a','b'),Criterion=c('A','B'))
 a<-list(comparison=compare_rating_designs(list(full=d)),thresholds=c(-1,0,1),
 rater_severity=c(a=.2,b=.8),criterion_difficulty=c(A=.1,B=.3),nsim=2L,seed=80,
 method='MML',keep_scores=TRUE,reference_plan=expand.grid(Rater=c('a','b'),Criterion=c('A','B')))
 x<-do.call(simulate_rating_designs,a)
 stopifnot(nrow(x$scores)==60,nrow(summary(x,type='decisions',cuts=c(-.5,0,.5)))==3,
 nrow(summary(x,type='decisions',cuts=c(1,2),scale='fair'))==2)
 # Undoing the fitted origin is essential for cross-panel cut comparisons.
 err<-x$scores$Estimate-x$scores$Truth
 for(i in 1:2) if(x$replicates$Usable[i])
   stopifnot(abs(sqrt(mean(err[x$scores$Replicate==i]^2))-x$replicates$PersonRMSE[i])<1e-12)
 a$keep_scores<-FALSE;y<-do.call(simulate_rating_designs,a)
 stopifnot(identical(x$replicates,y$replicates),is.null(y$scores),
 inherits(try(summary(y,type='decisions',cuts=0),silent=TRUE),'try-error'))
 f<-tempfile();saveRDS(x,f);restored<-readRDS(f);unlink(f)
 stopifnot(identical(summary(x,type='decisions',cuts=.2),summary(restored,type='decisions',cuts=.2)))
}
