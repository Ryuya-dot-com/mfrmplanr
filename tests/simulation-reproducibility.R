library(mfrmplanr)
if (requireNamespace('mfrmr', quietly=TRUE) && utils::packageVersion('mfrmr') >= '0.3.2') {
  full <- expand.grid(Person=paste0('p',1:24), Rater=c('r1','r2','r3'), Criterion=c('A','B'))
  sparse <- full[!(full$Rater == 'r3' & full$Person %in% paste0('p',1:12)), ]
  args <- list(comparison=compare_rating_designs(list(full=full,sparse=sparse)),
    thresholds=c(-1,0,1), rater_severity=c(r1=-.4,r2=0,r3=.4),
    criterion_difficulty=c(A=-.2,B=.2), nsim=2L, method='JML')
  run <- function(a) {set.seed(923);do.call(simulate_rating_designs,a)}
  x <- run(args)
  altered <- args
  altered$comparison <- compare_rating_designs(list(sparse=sparse[nrow(sparse):1,],
                                                    full=full[nrow(full):1,]))
  altered$batch_size <- 1L
  altered$threads <- 2L
  y <- run(altered)
  canonical <- function(d) {
    d <- d[order(d$Design,d$Replicate),];rownames(d)<-NULL;d
  }
  stopifnot(isTRUE(all.equal(canonical(x$replicates),canonical(y$replicates),tolerance=1e-8)),
    identical(x$provenance$rng_initial,y$provenance$rng_initial),
    identical(x$provenance$rng_after_generation,y$provenance$rng_after_generation),
    identical(x$conditions$RatingCells,c(nrow(full),nrow(sparse))),
    all(x$conditions$MaxRatersPerEssay==3L))
  # Adding a duplicate candidate cannot change the union of cells or input draws.
  altered <- args
  altered$comparison <- compare_rating_designs(list(copy=full,full=full,sparse=sparse))
  z <- run(altered)
  stopifnot(identical(canonical(x$replicates),canonical(z$replicates[z$replicates$Design!='copy',])))
  file <- tempfile(fileext='.rds');saveRDS(x,file);restored<-readRDS(file);unlink(file)
  stopifnot(identical(x,restored),restored$schema_version==1L,
    identical(restored$provenance$pairing_scope,'within_result'))
  # Restore the saved state, not a seed guessed from the output.
  assign('.Random.seed',restored$provenance$rng_initial,envir=.GlobalEnv)
  replay <- do.call(simulate_rating_designs,args)
  stopifnot(identical(replay$replicates,x$replicates))
}
