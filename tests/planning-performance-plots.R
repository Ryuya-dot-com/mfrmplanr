library(mfrmplanr)
if (requireNamespace('ggplot2', quietly=TRUE) &&
    requireNamespace('mfrmr', quietly=TRUE) &&
    utils::packageVersion('mfrmr') >= '0.3.2') {
 a<-create_rating_design(24,3,c('A','B'),2);b<-create_rating_design(24,3,c('A','B'),3)
 args<-list(comparison=compare_rating_designs(list(two=a,three=b)),thresholds=c(-1,0,1),
  rater_severity=c(r1=-.3,r2=0,r3=.3),criterion_difficulty=c(A=-.2,B=.2),nsim=3L,seed=89,
  reference_plan=expand.grid(Rater=paste0('r',1:3),Criterion=c('A','B')),
  rater_contrasts=list(difference=c(r1=1,r3=-1)))
 x<-do.call(simulate_rating_designs,args)
 for(metric in c('person','fair','rater','contrast_width','person_available','fair_available')) for(type in c('precision','availability')) {
  p<-plot(x,type=type,metric=metric,x_axis='rating_cells',target=if(type=='availability') .9 else .5)
  stopifnot(inherits(p,'ggplot'),identical(p$data$RatingCells,c(96L,144L)),nrow(p$data)==2,
    all(p$data$Available<=p$data$Planned),is.null(p$labels$title))
  ggplot2::ggplot_build(p)
  f<-tempfile();saveRDS(x,f);stopifnot(identical(plot(readRDS(f),type=type,metric=metric,x_axis='rating_cells',target=if(type=='availability') .9 else .5)$data,p$data));unlink(f)
 }
 p<-plot(x);stopifnot(isTRUE(all.equal(p$data$Value,x$summary$MeanPersonRMSE)))
 # Explicitly select partial-score performance without changing the full-person target.
 partial <- x
 partial$replicates$PersonRMSE <- NA_real_
 partial$replicates$PartialPersonRMSE <- rep(c(0, 0, 1), 2)
 partial$replicates$PersonsEvaluated <- 1L
 stopifnot(all(is.na(plot(partial)$data$Value)))
 p <- plot(partial, metric='person_available')
 stopifnot(all(abs(p$data$Value - 1/3) < 1e-12), all(p$data$Lower == 0),
           all(p$data$ContributingEstimates == 3), all(p$data$EvaluatedReplicates == 3),
           all(plot(partial, type='availability', metric='person_available')$data$Value == 1/24))
 # Known missingness: all planned scores stay in the denominator; RMSE is NA, not zero.
 args$cell_missing<-1;z<-do.call(simulate_rating_designs,args)
 p<-plot(z,type='availability');stopifnot(all(p$data$Value==0),all(p$data$Planned==72))
 p<-plot(z);stopifnot(all(is.na(p$data$Value)),all(p$data$State=='unavailable'))
 ggplot2::ggplot_build(p)
 stopifnot(inherits(try(plot(x,type='availability',target=1.1),silent=TRUE),'try-error'))
 same<-x;same$comparison$overview$RatingCells<-96L
 stopifnot(inherits(try(plot(same,x_axis='rating_cells'),silent=TRUE),'try-error'))
 # Interval widths preserve both contrast identity and non-provision counts.
 p<-plot(x,metric='contrast_width',contrast='difference');ci<-summary(x,type='contrasts')
 stopifnot(identical(p$data$Available,ci$Provided),identical(p$data$Value,ci$MeanWidth),
  inherits(try(plot(x,metric='contrast_width',contrast='unknown'),silent=TRUE),'try-error'))
}
