library(mfrmplanr)
if (requireNamespace('ggplot2', quietly=TRUE)) {
  pairs <- data.frame(Person=c('p1','p1','p2','p2','p3'),Rater=c('a','b','a','b','c'))
  d <- merge(pairs,data.frame(Criterion=c('A','B')))
  d <- d[!(d$Person=='p2' & d$Rater=='b' & d$Criterion=='B'),]
  x <- compare_rating_designs(list(test=d),max_essays_per_rater=1)
  a <- plot(x); s <- plot(x,type='shared'); w <- plot(x,type='workload')
  stopifnot(nrow(a$data)==5L,sum(a$data$Rubric=='Partial')==1L,
            sum(a$data$Criteria)==9L,nrow(s$data)==2L,all(s$data$Shared==2L),
            sum(w$data$Essays)==5L,length(unique(x$audits$test$raters$Component))==2L)
  for (type in c('assignment','shared','workload')) {
    p <- plot(x,type=type,order='component')
    stopifnot(inherits(ggplot2::ggplot_build(p),'ggplot_built'))
    tmp <- tempfile();saveRDS(p,tmp);q <- readRDS(tmp);unlink(tmp)
    stopifnot(identical(q$data,p$data),identical(attr(q,'mfrmplanr_notes'),attr(p,'mfrmplanr_notes')))
    ggplot2::ggplot_build(q)
  }
  single <- compare_rating_designs(list(one=create_rating_design(2,1,'A',1)))
  p <- plot(single,type='shared')
  stopifnot(nrow(p$data)==0L)
  ggplot2::ggplot_build(p)
  stopifnot(inherits(try(plot(x,design='missing'),silent=TRUE),'try-error'))
}
