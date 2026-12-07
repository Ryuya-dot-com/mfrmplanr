library(mfrmplanr)
# Hand-counted full, partial, failed and unattempted replications.
r <- data.frame(Design='a',Replicate=1:4,Attempted=c(TRUE,TRUE,TRUE,FALSE),
 PersonsPlanned=3L,RatersPlanned=2L,PersonsEvaluated=c(3,2,0,0),RatersEvaluated=c(2,2,0,0),
 PersonRMSE=c(1,NA,NA,NA),PartialPersonRMSE=c(1,3,NA,NA),RaterRMSE=c(2,4,NA,NA),
 FairEvaluated=c(3,1,0,0),FairRMSE=c(.2,NA,NA,NA),PartialFairRMSE=c(.2,.6,NA,NA))
s <- structure(list(replicates=r,summary=data.frame(Design='a')),class='mfrmplanr_simulation')
t <- summary(s,type='targets')
stopifnot(nrow(t)==5L,all(t$PlannedReplicates==4),all(t$AttemptedReplicates==3),
 t$PlannedEstimates[1]==12,t$PlannedEstimates[3]==8,
 identical(t$ContributingEstimates,c(3,5,4,3,4)),
 identical(t$AvailableEstimates,c(5,5,4,4,4)),
 t$MeanRMSE[1]==1,t$MeanRMSE[2]==2,t$MCSE[2]==1,is.na(t$MCSE[1]))
# Include a completely unavailable design and maintain its planned denominator.
r2<-r;r2$Design<-'b';r2$Attempted<-FALSE
r2[c('PersonsEvaluated','RatersEvaluated','FairEvaluated')]<-0
r2[c('PersonRMSE','PartialPersonRMSE','RaterRMSE','FairRMSE','PartialFairRMSE')]<-NA_real_
s$replicates<-rbind(r,r2);t<-summary(s,type='targets')
stopifnot(all(is.na(t$MeanRMSE[t$Design=='b'])),all(t$EvaluatedReplicates[t$Design=='b']==0))
old<-s;old$replicates$PersonsEvaluated<-NULL
stopifnot(inherits(try(summary(old,type='targets'),silent=TRUE),'try-error'),
 inherits(try(summary(old,type='specification'),silent=TRUE),'try-error'))
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 d<-expand.grid(Person=paste0('p',1:24),Rater=c('a','b'),Criterion=c('A','B'))
 a<-list(comparison=compare_rating_designs(list(full=d)),thresholds=c(-1,0,1),
  rater_severity=c(a=-.2,b=.2),criterion_difficulty=c(A=0,B=0),nsim=2,seed=72)
 x<-do.call(simulate_rating_designs,a)
 stopifnot(identical(summary(x),x$summary),identical(summary(x,type='conditions'),x$conditions),
  summary(x,type='specification')$estimation$person_score=='EAP')
 a$rater_severity<-a$rater_severity[2:1];a$batch_size<-1L
 y<-do.call(simulate_rating_designs,a)
 stopifnot(identical(summary(x,type='specification'),summary(y,type='specification')))
 a$ability_sd<-2;z<-do.call(simulate_rating_designs,a)
 stopifnot(!identical(summary(x,type='specification'),summary(z,type='specification')))
 f1<-do.call(simulate_rating_designs,c(a,list(mml_population='fixed_normal',mml_fixed_sd=0.7)))
 f2<-do.call(simulate_rating_designs,c(a,list(mml_population='fixed_normal',mml_fixed_sd=1.5)))
 stopifnot(!identical(summary(f1,type='specification'),summary(f2,type='specification')))
 f<-tempfile();saveRDS(x,f);restored<-readRDS(f);unlink(f)
 stopifnot(identical(summary(restored,type='targets'),summary(x,type='targets')))
 invisible(capture.output(stopifnot(identical(print(x),x))))
}
