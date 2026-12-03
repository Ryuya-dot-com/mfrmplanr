library(mfrmplanr)
if (requireNamespace('ggplot2',quietly=TRUE)) {
 d <- create_rating_design(4,2,'A',2)
 no <- create_rating_design(4,2,'A',1,connected=FALSE)
 comparison <- compare_rating_designs(list(two=d,none=no))
 s <- data.frame(Design=c('two','none'),Planned=20,Attempted=c(20,0),
   FairEvaluatedScores=c(79,0),PlannedPersonScores=80,FairReplicates=c(19,0),
   MeanFairRMSE=c(.2,NA),FairMCSE=c(.03,NA))
 x <- structure(list(summary=s,comparison=comparison,
   settings=list(reference_plan=data.frame(Rater='r1',Criterion='A'),
     rating_min=1,thresholds=c(-1,0,1)),
   paired_fair_rmse=data.frame(Design='none',Reference='two',MatchedReplicates=0,
     MeanDifference=NA_real_,MCSE=NA_real_)),class='mfrmplanr_simulation')
 p <- plot(x,type="overview")
 stopifnot(identical(p$data$Value,c(8,4,98.75,NA,.2,NA)),
   identical(p$data$Numerator,c(8,4,79,0,19,0)),
   grepl('79 / 80',p$data$Label[3]),grepl('19 / 20',p$data$Label[3]),
   p$data$Label[4]=='Not evaluated: disconnected', p$data$Label[6]=='\u2014',
   !grepl('19 / 20', p$data$Label[5]), p$data$Denominator[5] == 20)
 notes <- attr(p, "mfrmplanr_notes")
 stopifnot(any(grepl('4 examinees', notes)), any(grepl('20 simulated datasets', notes)),
   any(grepl('50.0% fewer ratings', notes, fixed = TRUE)),
   any(grepl('no jointly complete datasets', notes)),
   any(grepl('do not select a preferred plan', notes)))
 labelled <- p + ggplot2::labs(title = "Study A", subtitle = "Two plans", caption = "Pilot")
 stopifnot(identical(labelled$labels$title, "Study A"),
   identical(labelled$labels$subtitle, "Two plans"), identical(labelled$labels$caption, "Pilot"))
 if (requireNamespace("plotly", quietly = TRUE)) {
   w <- plot(x, type = "overview", interactive = TRUE)
   stopifnot(is.null(w$x$layout$title), identical(attr(w, "mfrmplanr_notes"), notes))
 }
 p <- plot(x,type='error')
 stopifnot(p$data$Lower[1]==.17,p$data$Upper[1]==.23,
   p$data$Label[2]=='Not evaluated: disconnected',grepl('1\u20134',p$labels$x))
 # Anchored disconnected plan excluded by incomplete rubric displays incomplete rubric reason
 no_part <- rbind(transform(no, Criterion = 'A'), transform(no[-1L, ], Criterion = 'B'))
 two_ab <- rbind(transform(d, Criterion = 'A'), transform(d, Criterion = 'B'))
 x_anc <- x
 x_anc$comparison <- compare_rating_designs(list(two = two_ab, none = no_part))
 x_anc$settings$rater_anchors <- c(r1 = 0, r2 = 0)
 p_anc <- plot(x_anc, type = 'error')
 stopifnot(p_anc$data$Label[2] == 'Not evaluated: incomplete rubric')
 # Attempted but unsuccessful fits are distinct from skipped designs.
 x$summary$Attempted[2]<-20
 p<-plot(x,type='error');stopifnot(p$data$Label[2]=='No complete-score runs')
 for (type in c('overview','error','difference')) {
   for (arguments in list(list(metric='rater'), list(x_axis='design'), list(target=.5), list(contrast='ab'))) {
     stopifnot(inherits(try(do.call(plot, c(list(x=x, type=type), arguments)), silent=TRUE), 'try-error'))
   }
   p<-plot(x,type=type);ggplot2::ggplot_build(p)
   stopifnot(is.null(p$labels$title), is.null(p$labels$subtitle), is.null(p$labels$caption))
   tmp<-tempfile();saveRDS(x,tmp);r<-readRDS(tmp);unlink(tmp)
   stopifnot(identical(plot(r,type=type)$data,p$data))
 }
 x$summary$EvaluatedPersonScores<-c(79,0);x$summary$Usable<-c(19,0)
 x$settings$reference_plan<-NULL
 x$summary$MeanPersonRMSE <- c(.3, NA_real_)
 x$summary$PersonMCSE <- c(.1, NA_real_)
 p <- plot(x, type='overview')
 stopifnot(identical(p$data$Value[p$data$Column == 3L], c(.3, NA_real_)))
 ggplot2::ggplot_build(plot(x,type="overview"))
 stopifnot(inherits(try(plot(x,type='error'),silent=TRUE),'try-error'))
 x$settings$reference_plan <- data.frame(Rater='r1',Criterion='A')
 x$summary$FairMCSE[1] <- 1
 stopifnot(plot(x, type='error')$data$Lower[1] == 0)
 x$paired_fair_rmse$MeanDifference <- -.2
 x$paired_fair_rmse$MCSE <- .3
 stopifnot(plot(x, type='difference')$data$Lower == -.5)
}
