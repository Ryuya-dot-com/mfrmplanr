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
  disjoint <- compare_rating_designs(list(two=data.frame(Person=c("p1","p2"), Rater=c("A","B"))),
                                    person_anchors=c(p1=0,p2=0), rater_panels=c(A="West",B="East"),
                                    rater_contrasts=list(gap=c(A=-1,B=1)))
  for (comparison in list(single, disjoint)) {
    ids <- unique(comparison$designs[[1L]]$Rater)
    empty <- plot(comparison, type="shared")
    notes <- attr(empty, "mfrmplanr_notes")
    stopifnot(is.null(empty$labels$title), is.null(empty$labels$subtitle), is.null(empty$labels$caption),
              "No examinees are assigned to more than one rater." %in% notes)
    local <- empty + ggplot2::labs(x="Scorer", y="Second scorer", caption="No common scripts")
    panel <- ggplot2::ggplot_build(local)$layout$panel_params[[1L]]
    stopifnot(nrow(local$data)==0L, identical(panel$x$get_labels(),ids),
              identical(panel$y$get_labels(),rev(ids)), identical(local$labels$caption,"No common scripts"))
    if (requireNamespace("plotly",quietly=TRUE)) {
      w <- plot(comparison,type="shared",interactive=TRUE)
      stopifnot(identical(attr(w,"mfrmplanr_notes"),notes), is.null(w$append))
      widget <- plotly::plotly_build(w)
      stopifnot(identical(as.character(widget$x$layout$xaxis$ticktext),ids),
                identical(as.character(widget$x$layout$yaxis$ticktext),rev(ids)),
                !length(widget$x$layout$annotations))
    }
  }
  stopifnot(disjoint$audits$two$benchmarks$contrasts$GraphEstimable)
  stopifnot(inherits(try(plot(x,design='missing'),silent=TRUE),'try-error'))
}
