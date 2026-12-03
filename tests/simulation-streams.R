library(mfrmplanr)
# Independent probabilities from specified standard R streams (no refitting).
cells <- expand.grid(Person=c('p1','p2'), Rater=c('r1','r2'), Criterion=c('A','B'), stringsAsFactors=FALSE)
steps <- rbind(A=c(-1,1), B=c(-.5,.5))
args <- list(cells=cells, people=c('p1','p2'), raters=c('r1','r2'), criteria=c('A','B'),
  ids=c(3L,1L), seed=71L, ability_mean=.2, ability_sd=1.1,
  severity=rep(.3,nrow(cells)), steps=steps, rating_min=1L)
set.seed(321)
before <- .Random.seed; kind <- RNGkind()
x <- do.call(mfrmplanr:::simulation_stream_draws,args)
stopifnot(identical(before,.Random.seed),identical(kind,RNGkind()))
local({
 old <- .Random.seed; old_kind <- RNGkind()
 on.exit({do.call(RNGkind,as.list(old_kind));assign('.Random.seed',old,envir=.GlobalEnv)})
 set.seed(71,kind="L'Ecuyer-CMRG",normal.kind='Inversion',sample.kind='Rejection')
 first <- .Random.seed
 for (col in seq_along(args$ids)) {
   state <- first
   if(args$ids[col]>1L) for(i in seq_len(args$ids[col]-1L)) state<-parallel::nextRNGStream(state)
   assign('.Random.seed',state,envir=.GlobalEnv)
   theta<-rnorm(2,.2,1.1)
   stopifnot(identical(unname(x$ability[,col]),theta))
   for(r in args$raters) for(c in args$criteria) {
     state<-parallel::nextRNGSubStream(state)
     assign('.Random.seed',state,envir=.GlobalEnv); u<-runif(2)
     for(p in 1:2) {
       w<-c(1,cumprod(exp(theta[p]-.3-steps[c,])))
       expected<-1L+sum(u[p]>=head(cumsum(w)/sum(w),-1L))
       row<-which(cells$Person==args$people[p]&cells$Rater==r&cells$Criterion==c)
       stopifnot(x$scores[row,col]==expected)
     }
   }
 }
})
# Restoration also holds when category logits are rejected.
bad<-args;bad$steps[,]<-1e308
stopifnot(inherits(try(do.call(mfrmplanr:::simulation_stream_draws,bad),silent=TRUE),'try-error'),
          identical(before,.Random.seed))
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 full<-expand.grid(Person=paste0('p',1:24),Rater=c('r1','r2','r3'),Criterion=c('A','B'))
 sparse<-full[!(full$Rater=='r3'&full$Person %in% paste0('p',1:12)),]
 a<-list(comparison=compare_rating_designs(list(sparse=sparse)), thresholds=c(-1,0,1),
   rater_severity=c(r1=-.4,r2=0,r3=.4),criterion_difficulty=c(A=-.2,B=.2),
   nsim=2L,method='JML',seed=71L)
 run<-function(a) do.call(simulate_rating_designs,a)
 x<-run(a)
 b<-a;b$comparison<-compare_rating_designs(list(full=full,sparse=sparse));b$nsim<-4L
 b$threads<-2L;b$batch_size<-1L
 y<-run(b)
 normalize<-function(d) {rownames(d)<-NULL;d}
 stopifnot(isTRUE(all.equal(x$replicates,normalize(subset(y$replicates,Design=='sparse'&Replicate<=2)),tolerance=1e-8)))
 b<-a;b$nsim<-1L;b$replicate_ids<-2L
 z<-run(b)
 stopifnot(identical(z$replicates,normalize(x$replicates[2,])),
   identical(z$randomization$replicate_streams[[1]],x$randomization$replicate_streams[[2]]))
 b<-a;b$replicate_ids<-c(2L,1L);z<-run(b)
 stopifnot(identical(normalize(z$replicates[2:1,]),x$replicates))
 for(change in list(list(seed=-1),list(seed=NA),list(replicate_ids=c(1,1)),
                    list(replicate_ids=c(1,1.5)),list(replicate_ids=3L))) {
   stopifnot(inherits(try(run(modifyList(a,change)),silent=TRUE),'try-error'))
 }
 b<-a;b$seed<-NULL;b$replicate_ids<-c(2L,3L)
 stopifnot(inherits(try(run(b),silent=TRUE),'try-error'))
 file<-tempfile();saveRDS(y,file);restored<-readRDS(file);unlink(file)
 stopifnot(identical(y,restored))
}

# The column-wise category sampler preserves boundaries, row-specific steps and extreme logits.
local({
  draw <- mfrmplanr:::draw_rating_scale
  stopifnot(identical(draw(rep(0, 5), c(0, 0, 0), c(0, .25, .5, .75, 1)),
                      c(0L, 1L, 2L, 3L, 3L)))
  eta <- c(-800, -.7, 0, .9, 800)
  steps <- cbind(seq(-1, 1, length.out = 5), c(-.3, 0, .1, .6, 1))
  u <- c(.99, .36, .72, .21, .01)
  reference <- vapply(seq_along(eta), function(i) {
    logits <- (0:2) * eta[i] - c(0, cumsum(steps[i, ]))
    mass <- exp(logits - max(logits))
    sum(u[i] >= cumsum(mass)[1:2] / sum(mass))
  }, integer(1))
  stopifnot(identical(draw(eta, steps, u), reference),
            identical(draw(0, matrix(0, 1, 1), .5), 1L),
            identical(draw(numeric(), matrix(numeric(), 0, 2), numeric()), integer()),
            inherits(try(draw(eta, steps[-1, ], u), silent = TRUE), "try-error"))
})
