plot_planning_performance <- function(x, type, metric, x_axis, target, contrast) {
  if(!is.null(target)&&(!is.numeric(target)||length(target)!=1L||!is.finite(target)||target<0||
     (type=='availability'&&target>1))) stop('`target` must be a nonnegative finite scalar (at most 1 for availability).',call.=FALSE)
  info<-x$comparison$overview
  if(metric=='contrast_width') {
    ci<-summary(x,type='contrasts')
    ids<-unique(ci$Contrast)
    if(is.null(contrast)) {
      if(length(ids)!=1L) stop('Choose one `contrast` for this plot.',call.=FALSE)
      contrast<-ids
    }
    if(!is.character(contrast)||length(contrast)!=1L||!contrast %in% ids) stop('Unknown `contrast`.',call.=FALSE)
    ci<-ci[ci$Contrast==contrast,]
    d<-data.frame(Design=ci$Design,Value=ci$MeanWidth,MCSE=ci$WidthMCSE,
      PlannedReplicates=ci$Planned,EvaluatedReplicates=ci$Provided,
      Available=ci$Provided,Planned=ci$Planned)
    ylabel<-paste0('Mean interval width: ',contrast,' (logits)')
    available_label<-'Contrast interval availability'
  } else {
    if(!is.null(contrast)) stop('`contrast` applies only to contrast_width.',call.=FALSE)
    id<-switch(metric,person='person_all',fair='fair_all',rater='rater_panel',
      person_available='person_available',fair_available='fair_available')
    t<-summary(x,type='targets');t<-t[t$Target==id,]
    if(!nrow(t)) stop('This evaluation target is not stored in the result.',call.=FALSE)
    d<-data.frame(Design=t$Design,Value=t$MeanRMSE,MCSE=t$MCSE,
      PlannedReplicates=t$PlannedReplicates,EvaluatedReplicates=t$EvaluatedReplicates,
      Available=t$AvailableEstimates,Planned=t$PlannedEstimates)
    d$ContributingEstimates <- t$ContributingEstimates
    ylabel<-switch(metric,person='Person RMSE (logits)',fair='Fair Average RMSE (rating units)',
      rater='Rater severity RMSE (logits)',person_available='Available-person RMSE (logits)',
      fair_available='Available-person Fair Average RMSE (rating units)')
    available_label<-switch(metric,person='Person score availability',fair='Fair Average availability',
      rater='Rater estimate availability',person_available='Person score availability',
      fair_available='Fair Average availability')
  }
  d$Target<-metric
  d$Contrast<-if(metric=="contrast_width") contrast else NA_character_
  d$RatingCells<-info$RatingCells[match(d$Design,info$Design)]
  d$Availability<-ifelse(d$Planned>0,d$Available/d$Planned,NA_real_)
  if(type=='availability') { d$Value<-d$Availability;d$MCSE<-NA_real_;ylabel<-available_label }
  d$Lower<-pmax(0,d$Value-1.96*d$MCSE);d$Upper<-d$Value+1.96*d$MCSE
  d$State<-ifelse(is.finite(d$Value),'available','unavailable')
  if(x_axis=='rating_cells') {
    if(anyDuplicated(d$RatingCells)) stop("Equal-workload candidates need x_axis = 'design'.",call.=FALSE)
    d<-d[order(d$RatingCells),];d$Axis<-d$RatingCells;xlabel<-'Planned criterion ratings'
  } else {d$Axis<-factor(d$Design,levels=info$Design);xlabel<-'Assignment design'}
  cap_width<-if(x_axis=='design') .15 else .025*diff(range(d$RatingCells))
  p<-ggplot2::ggplot(d,ggplot2::aes(x=Axis,y=Value))
  if(!is.null(target)) p<-p+ggplot2::geom_hline(yintercept=target,linetype=2,colour='#666666')
  if(type=='precision') p<-p+ggplot2::geom_errorbar(ggplot2::aes(ymin=Lower,ymax=Upper),width=cap_width,colour='#0072B2',na.rm=TRUE)
  p<-p+ggplot2::geom_point(colour='#0072B2',size=2.2,na.rm=TRUE)+
    ggplot2::geom_text(data=d[d$State=='unavailable',,drop=FALSE],ggplot2::aes(x=Axis),y=0,label='Unavailable',inherit.aes=FALSE,vjust=-.5,size=3)+
    ggplot2::labs(x=xlabel,y=ylabel)+ggplot2::theme_bw()+
    ggplot2::theme(panel.grid.minor=ggplot2::element_blank())
  if(x_axis=='rating_cells') p<-p+ggplot2::scale_x_continuous(breaks=d$RatingCells)
  if(type=='availability') p<-p+ggplot2::scale_y_continuous(limits=c(0,1),labels=function(v) paste0(round(100*v),'%')) else
    p<-p+ggplot2::expand_limits(y=0)
  attr(p,'mfrmplanr_notes')<-c(
    if(type=='precision') 'Bars are approximate 95% Monte Carlo intervals (mean +/- 1.96 MCSE), not person or parameter confidence intervals. Unavailable MCSEs have no bars.' else 'Availability uses all planned scores or intervals; no sampling confidence intervals are drawn.',
    if (metric %in% c('person_available','fair_available'))
      'Precision uses available persons within each contributing replication. Membership can differ across runs and candidates; this is not full-population performance.' else
      'Precision uses complete target sets per replication; inspect availability alongside precision. Candidate contributing sets can differ.',
    'Displayed Monte Carlo lower limits for nonnegative metrics are truncated at zero.',
    'Only evaluated candidate points are shown; no interpolation, minimum sample size or optimal design is inferred.',
    if(is.null(target)) 'No performance target was specified.' else paste('Dashed line: user-specified target',target),
    'Counts and evaluation states remain in plot$data. Numerical readiness is not a guarantee of calibrated coverage or diagnostic thresholds.')
  p
}
utils::globalVariables(c('Axis'))
