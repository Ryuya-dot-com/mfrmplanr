library(mfrmplanr)
recover <- getFromNamespace('rating_recovery','mfrmplanr')
summarize <- getFromNamespace('summarize_rating_simulation','mfrmplanr')
# Person errors 1 and -2; rater errors 1 and 3 (centered errors -1, 1).
x <- recover(c(1,NA,0),c(0,1,2),c(1,5),c(0,2),'ready')
stopifnot(x$PersonsFinite==2L,x$PersonsEvaluated==2L,!x$Usable,
          is.na(x$PersonRMSE),x$PartialPersonRMSE==sqrt(2.5),
          x$RaterUsable,x$RaterRMSE==1,x$RatersEvaluated==2L,
          x$PersonStatus=='partial_scores',x$RaterStatus=='all_raters')
y <- recover(c(NA,Inf),c(1,2),c(1,5),c(0,2),'ready')
stopifnot(y$PersonsEvaluated==0L,is.na(y$PartialPersonRMSE),y$RaterRMSE==1)
z <- recover(c(1,2),c(0,2),c(NA,5),c(0,2),'ready')
stopifnot(z$Usable,z$PersonRMSE==sqrt(.5),!z$RaterUsable,
          is.na(z$RaterRMSE),z$RatersEvaluated==0L)
single <- recover(1,0,2,0,'ready')
stopifnot(single$RaterStatus=='single_rater',is.na(single$RaterRMSE))
absent <- recover(c(1, NA), c(0, 1), c(1, NA), c(0, 2), 'ready', c(TRUE, FALSE))
stopifnot(absent$RaterStatus == 'unobserved_raters', !absent$RaterUsable,
          absent$RatersEvaluated == 0L, is.na(absent$RaterRMSE),
          z$RaterStatus == 'nonfinite_rater_estimates')
for (gate in c('inference_not_ready','missing_step_categories')) {
  blocked <- recover(c(1,2),c(0,2),c(1,5),c(0,2),gate)
  stopifnot(blocked$PersonsFinite==2L,blocked$PersonsEvaluated==0L,
            !blocked$Usable,!blocked$RaterUsable,is.na(blocked$RaterRMSE))
}
# Summary must retain failures in the planned denominator, not count only
# replicates with any finite error. No binomial CI across dependent person scores.
run <- data.frame(Design='x',PopulationMode='estimate',TruthPopulationMean=0,
 TruthPopulationSD=1,FixedPopulationMatchesTruth=NA,Attempted=c(TRUE,TRUE,FALSE),
 Converged=c(TRUE,FALSE,NA),InferenceReady=c(TRUE,FALSE,NA),
 MissingCategories=c(0,NA,NA),MissingStepCategories=c(0,NA,NA),
 Usable=c(FALSE,FALSE,NA),PersonRMSE=NA_real_,PartialPersonRMSE=c(sqrt(2.5),NA,NA),
 RaterRMSE=c(1,NA,NA),RaterUsable=c(TRUE,FALSE,NA),
 PersonsPlanned=3L,PersonsEvaluated=c(2L,0L,0L),RatersPlanned=2L,RatersEvaluated=c(2L,0L,0L))
s <- summarize(run)
stopifnot(s$PlannedPersonScores==9,s$AttemptedPersonScores==6,
          s$EvaluatedPersonScores==2,s$PersonEvaluationRate==2/9,
          s$RaterReplicates==1,s$RaterUsableRate==.5,
          s$PersonReplicates==0,s$PartialPersonReplicates==1,
          is.na(s$PartialPersonMCSE))

if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.0") {
  g <- create_candidate_grid(80, 6, topology = "spiral", raters_per_examinee = 2)
  p <- make_planning_parameters(g, n_cat = 3)
  partial <- simulate_rating_designs(g, p$thresholds, p$rater_severity, nsim = 20,
    seed = 2026L, rating_min = p$rating_min, method = "MML", cell_missing = .35)
  r <- summary(partial, type = "ranking", min_person_r2 = .2, min_usable_rate = NULL)
  stopifnot(partial$summary$Usable == 0, partial$summary$MeanPartialPersonR2 > .2,
            is.na(r$MeanPersonR2), r$Tier == "Shortfall")
}
