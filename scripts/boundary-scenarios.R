# Explicit planning probe, excluded from routine package checks.
# Rscript scripts/boundary-scenarios.R /path/to/output [--run]
# Without --run, construct and audit inputs only; no fitting is performed.
library(mfrmplanr)
args <- commandArgs(trailingOnly=TRUE)
if (!length(args)) stop('Supply an output directory; add --run to simulate.')
out <- args[1L]
dir.create(out, recursive=TRUE, showWarnings=FALSE)
if (length(list.files(out, pattern='^b[0-9].*[.]rds$'))) {
  stop('This directory already contains simulation results; use a new directory.')
}
criteria <- c('Content','Organization','Language')
rubric <- function(pairs) merge(pairs, data.frame(Criterion=criteria), by=NULL)
full <- expand.grid(Person=sprintf('p%02d',1:40), Rater=paste0('r',1:4),
                    Criterion=criteria, stringsAsFactors=FALSE)
base <- list(thresholds=c(-1,0,1), rater_severity=c(r1=-.6,r2=-.2,r3=.2,r4=.6),
             criterion_difficulty=c(Content=-.3,Organization=0,Language=.3),
             nsim=20L, batch_size=5L, threads=1L)
case <- function(id,question,expected,design=full,...) {
  settings <- modifyList(base,list(...))
  settings$rater_severity <- settings$rater_severity[unique(design$Rater)]
  settings$comparison <- compare_rating_designs(setNames(list(design),id),
                                                max_essays_per_rater=25L)
  list(id=id,seed=261200L+as.integer(sub('b','',id)),
       question=question,expected=expected,args=settings)
}
# All examinees receive two ratings; only the cross-panel placement changes.
people <- sprintf('p%02d',1:40)
first <- ifelse(seq_along(people)<=20,'r1','r3')
second <- ifelse(seq_along(people)<=20,'r2','r4')
bridge <- function(indices,replacements) {
  r <- second; r[indices] <- replacements
  rubric(data.frame(Person=rep(people,2),Rater=c(first,r)))
}
one <- bridge(1L,'r3')
four <- bridge(c(1L,2L,21L,22L),c('r3','r4','r1','r2'))
dropped <- subset(one,!(Person=='p01' & Rater=='r3'))
unbalanced <- rubric(data.frame(Person=rep(people,2),
                                Rater=c(rep('r1',40),rep(c('r2','r3','r4'),c(36,2,2)))))
cases <- list(
 case('b01','Reference: complete four-category design',
      'Reference, not a universal success requirement'),
 case('b02','Only eight examinees for calibration',
      'Measure failure and uncertainty; small N need not fail',
      design=subset(full,Person %in% sprintf('p%02d',1:8))),
 case('b03','Restricted ability range: SD 0.15',
      'Check population boundary/readiness; low RMSE alone is misleading',ability_sd=.15),
 case('b04','Wide ability range: SD 3',
      'Check extreme scores and finite-person scoring',ability_sd=3),
 case('b05','Floor targeting: steps 2,3,4',
      'Possible rare upper categories; record support rather than assume absence',thresholds=c(2,3,4)),
 case('b06','Ceiling targeting: steps -4,-3,-2',
      'Possible rare lower categories; record support rather than assume absence',thresholds=c(-4,-3,-2)),
 case('b07','Only one rater',
      'No between-rater contrast: rater RMSE must be NA',
      design=subset(full,Rater=='r1')),
 case('b08','PCM rare highest category in one criterion',
      'Criterion-specific support may fail even if global support passes',model='PCM',
      thresholds=list(Content=c(-1,0,1),Organization=c(-1,0,1),Language=c(-1,0,4))),
 case('b09','PCM disordered adjacent steps',
      'Valid PCM probabilities: must not reject solely for disorder',model='PCM',
      thresholds=list(Content=c(1,-1,0),Organization=c(-1,0,1),Language=c(.8,-.8,0))),
 case('b10','Unequal workloads: 40/36/2/2 essays per rater',
      'Connected but imprecise sparse raters; workload limit is separate',design=unbalanced),
 case('b11','Two panels connected by one cross-panel assignment',
      'Connected, but precision is not guaranteed',design=one),
 case('b12','Four cross-panel assignments at the same budget',
      'Compare with b11; do not presume a precision advantage',design=four),
 case('b13','The sole cross-panel assignment is missing',
      'Two components: unattempted, not failed estimation',design=dropped),
 case('b14','One criterion rating omitted from one assignment',
      'Current complete-rubric policy: unattempted, not a mathematical impossibility',design=full[-1L,]),
 case('b15','Binary rubric',
      'One adjacent step is valid; check score bounds and recovery',thresholds=0)
)
names(cases) <- vapply(cases, `[[`, character(1),'id')
# b11/b12 run together, sharing latent abilities and identical-cell draws.
bridge_args <- base
bridge_args$comparison <- compare_rating_designs(list(b11=one,b12=four),
                                                 max_essays_per_rater=25L)
manifest <- do.call(rbind,lapply(cases,function(x) {
  a<-x$args
  cbind(Scenario=x$id,Question=x$question,Expected=x$expected,
        Model=if(is.null(a$model))'RSM' else a$model,AbilitySD=if(is.null(a$ability_sd))1 else a$ability_sd,
        summary(a$comparison))
}))
stopifnot(nrow(manifest)==15L,
          manifest$Components[manifest$Scenario=='b13']==2L,
          manifest$IncompleteAssignments[manifest$Scenario=='b14']==1L,
          all(manifest$Components[manifest$Scenario %in% c('b11','b12')]==1L),
          length(unique(manifest$RatingCells[manifest$Scenario %in% c('b11','b12')]))==1L,
          identical(sort(cases$b10$args$comparison$audits$b10$raters$Essays),c(2L,2L,36L,40L)))
saveRDS(list(cases=cases,bridge_args=bridge_args,bridge_seed=261211L),file.path(out,'inputs.rds'))
write.csv(manifest,file.path(out,'scenarios.csv'),row.names=FALSE)
print(manifest[c('Scenario','Examinees','Raters','RatingCells','Components','IncompleteAssignments')],row.names=FALSE)
if ('--run' %in% args) {
  jobs <- lapply(cases[!names(cases)%in%c('b11','b12')],function(x) list(id=x$id,seed=x$seed,args=x$args))
  jobs$bridges <- list(id='b11-b12',seed=261211L,args=bridge_args)
  for(job in jobs) {
    destination<-file.path(out,paste0(job$id,'.rds'))
    if(file.exists(destination)) stop('Existing result: ',destination,'. Use a new output directory.')
    set.seed(job$seed); warnings<-character()
    elapsed<-system.time(result<-tryCatch(withCallingHandlers(
      do.call(simulate_rating_designs,job$args),warning=function(w) {
        warnings<<-c(warnings,conditionMessage(w));invokeRestart('muffleWarning')
      }),error=identity))['elapsed']
    saveRDS(list(job=job,result=result,warnings=warnings,elapsed=elapsed),destination)
  }
  capture.output(sessionInfo(),file=file.path(out,'session-info.txt'))
}
