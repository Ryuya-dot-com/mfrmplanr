library(mfrmplanr)
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 d<-expand.grid(Person=paste0('p',1:40),Rater=c('a','b','c'),Criterion=c('A','B'))
 a<-list(comparison=compare_rating_designs(list(full=d)),thresholds=c(-1,0,1),
 rater_severity=c(a=-.4,b=0,c=.4),criterion_difficulty=c(A=-.2,B=.2),nsim=3L,
 seed=77,method='MML',keep_scores=TRUE)
 run<-function(a) do.call(simulate_rating_designs,a)
 x<-run(a);a$cell_missing<-.2;y<-run(a)
 stopifnot(all(y$replicates$ObservedRatingCells<nrow(d)),all(y$replicates$PersonsPlanned==40),
 nrow(y$scores)==120,identical(x$scores$Truth,y$scores$Truth))
 a$batch_size<-1L;z<-run(a);stopifnot(identical(y$replicates,z$replicates))
 a$cell_missing<-1;z<-run(a)
 stopifnot(all(!z$replicates$Attempted),all(z$replicates$ObservedRatingCells==0),
 all(z$replicates$Status=='no_observed_ratings'),z$summary$PlannedPersonScores==120)
 a$cell_missing<-0;a$rater_dropout<-1;z<-run(a)
 stopifnot(all(!z$replicates$Attempted))
 a$rater_dropout<-0;a$allow_partial<-TRUE;a$comparison<-compare_rating_designs(list(partial=d[-1,]))
 z<-run(a);stopifnot(all(z$replicates$Attempted),all(z$replicates$ObservedRatingCells==nrow(d)-1))
}
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 d<-expand.grid(Person=paste0('p',1:60),Rater=c('a','b','c'),Criterion=c('A','B'))
 d<-d[as.character(d$Rater)==rep(c('a','b','c'),each=20)[match(d$Person,unique(d$Person))],]
 a<-list(comparison=compare_rating_designs(list(split=d)),thresholds=c(-1,0,1),
 rater_severity=c(a=.2,b=.4,c=.6),criterion_difficulty=c(A=-.2,B=.2),nsim=2L,
 seed=79,method='MML',keep_scores=TRUE)
 no<-do.call(simulate_rating_designs,a)
 a$rater_anchors<-a$rater_severity
 anchored<-do.call(simulate_rating_designs,a)
 stopifnot(all(!no$replicates$Attempted),all(anchored$replicates$Attempted),
 all(anchored$replicates$Usable),all(anchored$replicates$TruthLocationShift==0),
 all(anchored$replicates$RaterStatus=='fixed_calibration'),all(is.na(anchored$replicates$RaterRMSE)))
}
# Reconstruct retained cells independently from documented substreams.
cells<-expand.grid(Person=c('p1','p2','p3'),Rater=c('a','b'),Criterion=c('A','B'),stringsAsFactors=FALSE)
x<-mfrmplanr:::simulation_stream_draws(cells,c('p1','p2','p3'),c('a','b'),c('A','B'),1L,17,
 0,1,rep(0,nrow(cells)),rbind(A=c(-1,0,1),B=c(-1,0,1)),0,.3,.2)
old<-RNGkind();had_seed<-exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
saved<-if(had_seed) get(".Random.seed",envir=.GlobalEnv) else NULL
s<-x$randomization$replicate_streams[[1]]
for(i in 1:4) s<-parallel::nextRNGSubStream(s)
expected<-rep(FALSE,nrow(cells))
for(r in c('a','b')) for(c in c('A','B')) {
 s<-parallel::nextRNGSubStream(s);assign('.Random.seed',s,envir=.GlobalEnv)
 retain<-runif(3)>=.3;k<-cells$Rater==r&cells$Criterion==c
 expected[k]<-retain[match(cells$Person[k],c('p1','p2','p3'))]
}
s<-parallel::nextRNGSubStream(s);assign('.Random.seed',s,envir=.GlobalEnv)
retain_rater<-runif(2)>=.2;expected<-expected&retain_rater[match(cells$Rater,c('a','b'))]
do.call(RNGkind,as.list(old))
if(had_seed) assign(".Random.seed",saved,envir=.GlobalEnv) else rm(".Random.seed",envir=.GlobalEnv)
stopifnot(identical(as.vector(x$observed),expected))
