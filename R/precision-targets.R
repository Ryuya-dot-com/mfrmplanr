summary_precision <- function(object, targets, metric=c("person_error","fair_error","contrast_width","contrast_half_width"),
                              tolerance=8*.Machine$double.eps) {
  metric<-match.arg(metric)
  if(!is.numeric(targets)||!is.null(dim(targets))||!length(targets)||any(!is.finite(targets))||any(targets<0)||anyDuplicated(targets))
    stop("`targets` must be distinct finite nonnegative tolerances.",call.=FALSE)
  if(!is.numeric(tolerance)||length(tolerance)!=1L||!is.finite(tolerance)||tolerance<0||tolerance>=1)
    stop("`tolerance` must be in [0, 1).",call.=FALSE)
  if(metric %in% c("contrast_width","contrast_half_width")) {
    r<-contrast_rows_with_basis(object)
    if(is.null(r)) stop("No contrast intervals are stored.",call.=FALSE)
    r$Value<-r$Upper-r$Lower;r$Target<-r$Contrast
    if (metric == "contrast_half_width") r$Value <- r$Value / 2
  } else {
    r<-object$scores
    if(is.null(r)) stop("Use `keep_scores = TRUE` during simulation.",call.=FALSE)
    cols<-if(metric=="person_error") c("Estimate","Truth") else c("FairEstimate","FairTruth")
    if(!all(cols %in% names(r))) stop("Fair evaluation needs a common reference plan.",call.=FALSE)
    r$Value<-abs(r[[cols[1]]]-r[[cols[2]]]);r$Target<-metric
  }
  groups <- simulation_groups(r, c("Design", "Target"))
  out <- lapply(groups, function(indices) {
    x <- r[indices, , drop = FALSE]
    do.call(rbind, lapply(targets, function(goal) {
    planned <- rep(TRUE, nrow(x))
    if (!is.null(x$FixedAbility)) planned <- !x$FixedAbility
    available<-planned & is.finite(x$Value)
    hit<-available & !cut_pass(x$Value,goal,FALSE,tolerance)$pass
    hit[is.na(hit)]<-FALSE
    counts<-lapply(split(seq_len(nrow(x)),x$Replicate),function(k)c(Planned=sum(planned[k]),Available=sum(available[k]),Met=sum(hit[k])))
    counts<-do.call(rbind,counts)
    conditional<-replication_ratio(counts[,"Met"],counts[,"Available"])
    overall<-replication_ratio(counts[,"Met"],counts[,"Planned"])
    data.frame(Design=x$Design[1L],Target=x$Target[1L],Metric=metric,Goal=goal,Tolerance=tolerance,
      Planned=sum(counts[,"Planned"]),Available=sum(counts[,"Available"]),Met=sum(counts[,"Met"]),
      ConditionalRate=conditional[1],ConditionalMCSE=conditional[2],
      AvailableAndMetRate=overall[1],AvailableAndMetMCSE=overall[2])
    }))
  })
  out <- do.call(rbind, out)
  if (!is.null(r$IntervalBasis))
    out$IntervalBasis <- r$IntervalBasis[match(out$Design, r$Design)]
  rownames(out) <- NULL
  out
}
