library(mfrmplanr)
# Independent reachability, rather than the package's union-find audit.
connected_graph <- function(d) {
  p <- paste0('P:',d$Person); r <- paste0('R:',d$Rater)
  seen <- p[1L]
  repeat {
    expanded <- unique(c(seen,r[p %in% seen],p[r %in% seen]))
    if (length(expanded)==length(seen)) break
    seen <- expanded
  }
  length(seen)==length(unique(c(p,r)))
}
for (np in 1:10) for (nr in 1:9) for (k in seq_len(nr)) {
  feasible <- np*k >= nr && np*(k-1) >= nr-1
  if (!feasible) {
    stopifnot(inherits(try(create_rating_design(np,nr,c('A','B'),k),silent=TRUE),'try-error'))
    next
  }
  d <- create_rating_design(np,nr,c('A','B'),k)
  pairs <- unique(d[c('Person','Rater')])
  load <- table(pairs$Rater)
  stopifnot(nrow(d)==np*k*2L, !anyDuplicated(d),
            length(unique(d$Person))==np,length(load)==nr,
            all(table(pairs$Person)==k),diff(range(load))<=1,
            all(table(interaction(d$Person,d$Rater,drop=TRUE))==2L),
            connected_graph(d))
}
criteria <- c('Content','Organization','Language')
x <- create_rating_design(120,30,criteria,max_essays_per_rater=8,budget=720)
y <- create_rating_design(120,10,criteria,max_essays_per_rater=24,budget=720)
s <- summary(compare_rating_designs(list(thirty=x,ten=y)))
stopifnot(all(s$RatingCells==720L),all(s$Components==1L),
          identical(s$MaxEssaysPerRater,c(8L,24L)))
for (bad in list(list(n_examinees=120,n_raters=10,max_essays_per_rater=12),
                 list(n_examinees=120,n_raters=30,budget=719),
                 list(n_examinees=1,n_raters=5,connected=FALSE),
                 list(n_examinees=10,n_raters=3,raters_per_examinee=4),
                 list(n_examinees=10,n_raters=3,connected=NA),
                 list(n_examinees=10,n_raters=3,criteria=c('A',' A')))) {
  stopifnot(inherits(try(do.call(create_rating_design,modifyList(list(criteria=criteria),bad)),
                        silent=TRUE),'try-error'))
}
single <- create_rating_design(20,4,criteria,raters_per_examinee=1,connected=FALSE)
stopifnot(!connected_graph(single),summary(compare_rating_designs(list(single=single)))$Components==4L)
# Many initial components must join without sacrificing exact workload balance.
large <- create_rating_design(5000, 1000, 'A', 2, max_essays_per_rater = 10)
stopifnot(connected_graph(large), all(table(large$Rater) == 10L),
          all(table(large$Person) == 2L), !anyDuplicated(large))
# CSV round trip is the field-work handoff; preserve IDs and complete rubrics.
tmp <- tempfile(fileext='.csv');write.csv(x,tmp,row.names=FALSE)
reread <- read.csv(tmp,colClasses='character');unlink(tmp)
stopifnot(identical(x,reread))
if (requireNamespace('mfrmr',quietly=TRUE) && packageVersion('mfrmr') >= '0.3.2') {
  d <- create_rating_design(30,3,criteria,raters_per_examinee=2)
  set.seed(23)
  fit <- simulate_rating_designs(compare_rating_designs(list(generated=d)),c(-1,0,1),
                                c(r1=-.4,r2=0,r3=.4),
                                c(Content=-.2,Organization=0,Language=.2),
                                nsim=3,mml_population='estimate')
  stopifnot(fit$summary$Attempted==3L,fit$summary$Usable>0L)
}
