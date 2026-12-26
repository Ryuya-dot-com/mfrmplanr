library(mfrmplanr)
ci <- mfrmplanr:::rater_contrast_interval
v <- matrix(c(.09,-.02,-.02,.16),2,dimnames=list(c('a','b'),c('a','b')))
x <- ci(c(a=.4,b=-.1),v,c(a=1,b=-1),.5,.95)
stopifnot(x$Provided,x$Covered,abs(x$SE-sqrt(.29))<1e-12,
 abs(x$Lower-(.5-qnorm(.975)*sqrt(.29)))<1e-12)
stopifnot(!ci(c(a=.4,b=-.1),v*NA,c(a=1,b=-1),.5,.95)$Provided)
r <- data.frame(Design='d',Contrast='ab',Level=.95,Attempted=c(TRUE,TRUE,TRUE,FALSE),
 Provided=c(TRUE,TRUE,FALSE,FALSE),Covered=c(TRUE,FALSE,NA,NA),Lower=c(0,1,NA,NA),Upper=c(1,3,NA,NA))
s <- mfrmplanr:::summarize_rater_contrasts(r)
stopifnot(s$Planned==4,s$Provided==2,s$ConditionalCoverage==.5,s$ProvidedAndCoveredRate==.25,s$MeanWidth==1.5)
cases <- data.frame(Design = "d", Contrast = "gap", Level = .95, Attempted = TRUE,
  Estimate = 0, SE = 1, Truth = 0, Covered = FALSE,
  Provided = c(rep(TRUE, 6), FALSE, FALSE), Status = c(rep("provided", 6), "fixed_by_design", "provided"),
  Lower = c(-.2, .4, .41, -.5, .6, .7, 0, 0), Upper = c(.4, .5, .5, -.3, NA, .1, 0, 0))
saved <- structure(list(contrast_intervals = cases), class = "mfrmplanr_simulation")
zones <- summary(saved, type = "contrasts", tolerance = c(-.2, .4))
stopifnot(identical(unname(unlist(zones[c("Equivalent", "SignalPositive", "SignalNegative", "Hold")])),
                    c(1L, 1L, 1L, 5L)), zones$HoldRate == 5/8, zones$Provided == 4, is.na(zones$Tolerance),
          zones$ToleranceLower == -.2, zones$ToleranceUpper == .4)
r$Provided<-FALSE;r$Covered<-NA;r$Lower<-r$Upper<-NA_real_
s<-mfrmplanr:::summarize_rater_contrasts(r)
stopifnot(is.na(s$ConditionalCoverage),s$ProvidedAndCoveredRate==0,is.na(s$MeanWidth))
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 d<-expand.grid(Person=paste0('p',1:40),Rater=c('a','b','c'),Criterion=c('A','B'))
 a<-list(comparison=compare_rating_designs(list(full=d)),thresholds=c(-1,0,1),
 rater_severity=c(a=-.3,b=0,c=.3),criterion_difficulty=c(A=-.1,B=.1),
 nsim=2L,seed=92,rater_contrasts=list(ab=c(a=1,b=-1)))
 for (method in c('JML','MML','CML','JML_jeffreys')) {
   a$method<-method;x<-do.call(simulate_rating_designs,a)
   stopifnot(nrow(x$contrast_intervals)==2L,all(x$contrast_intervals$Truth==-.3),
     all(x$contrast_intervals$Provided),all(x$contrast_intervals$SE>0))
   # Capture the public engine output once to independently check c'Vc.
   local({
     store <- new.env(parent = emptyenv())
     trace('mfrm_batch_fit', where=asNamespace('mfrmr'),
       exit=substitute(assign('fits', returnValue(), envir=STORE), list(STORE=store)),
       print=FALSE)
     on.exit(untrace('mfrm_batch_fit',where=asNamespace('mfrmr')))
     z<-do.call(simulate_rating_designs,a)
     f<-store$fits[[1L]]
     V<-vcov(f,facet='Rater');b<-coef(f,type='facets')
     se<-sqrt(V['a','a']+V['b','b']-2*V['a','b'])
     stopifnot(abs(z$contrast_intervals$SE[1]-se)<1e-10,
       abs(z$contrast_intervals$Estimate[1]-(b['Rater:a']-b['Rater:b']))<1e-10)
   })
 }
 a$thresholds<-c(-1,0,1000);z<-do.call(simulate_rating_designs,a)
 stopifnot(all(!z$contrast_intervals$Provided),all(is.na(z$contrast_intervals$Covered)))
 a$rater_contrasts<-list(bad=c(a=1,b=1))
 stopifnot(inherits(try(do.call(simulate_rating_designs,a),silent=TRUE),'try-error'))
 f<-tempfile();saveRDS(x,f);y<-readRDS(f);unlink(f)
 stopifnot(identical(summary(x,type='contrasts'),summary(y,type='contrasts')))
}
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 a$rater_contrasts<-list(ab=c(a=1,b=-1));a$method<-'MML';a$model<-'PCM'
 a$thresholds<-list(A=c(-1,0,1),B=c(-.5,0,.5))
 x<-do.call(simulate_rating_designs,a)
 stopifnot(all(x$contrast_intervals$Provided))
 disconnected<-d[as.character(d$Rater)==rep(c('a','b','c'),length.out=40)[match(d$Person,unique(d$Person))],]
 a$comparison<-compare_rating_designs(list(disconnected=disconnected))
 x<-do.call(simulate_rating_designs,a)
 stopifnot(all(!x$contrast_intervals$Provided), all(!x$replicates$Usable),
  summary(x,type='contrasts')$Planned==2,summary(x,type='contrasts')$Attempted==2,
  is.na(summary(x,type='contrasts')$ConditionalCoverage))
}
