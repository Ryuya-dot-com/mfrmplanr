cut_pass <- function(x, cut, inclusive, tolerance) {
  valid <- is.finite(x)
  tie <- valid & abs(x-cut) <= tolerance*pmax(1,abs(x),abs(cut))
  pass <- rep(NA,length(x))
  pass[valid] <- x[valid]>cut
  pass[tie] <- inclusive
  list(pass=pass,tie=tie)
}

summarize_cut_decisions <- function(object, cuts, scale=c("person","fair"),
                                    inclusive=TRUE, tolerance=8*.Machine$double.eps,
                                    by_replicate=FALSE, stratify=c("none","truth","distance"),
                                    breaks=NULL) {
  scale <- match.arg(scale)
  stratify <- match.arg(stratify)
  if (stratify == "none" && !is.null(breaks))
    stop("Specify `stratify` when supplying `breaks`.",call.=FALSE)
  if (stratify != "none" && (!is.numeric(breaks) || !is.null(dim(breaks)) ||
      !length(breaks) || any(!is.finite(breaks)) || any(diff(breaks)<=0)))
    stop("`breaks` must be strictly increasing finite interior boundaries.",call.=FALSE)
  if (!is.numeric(cuts) || !is.null(dim(cuts)) || !length(cuts) ||
      any(!is.finite(cuts)) || anyDuplicated(cuts))
    stop("`cuts` must contain distinct finite numbers.",call.=FALSE)
  for (flag in list(inclusive,by_replicate))
    if (!is.logical(flag) || length(flag)!=1L || is.na(flag))
      stop("`inclusive` and `by_replicate` must be TRUE or FALSE.",call.=FALSE)
  if (!is.numeric(tolerance) || length(tolerance)!=1L || !is.finite(tolerance) || tolerance<0 || tolerance>=1)
    stop("`tolerance` must be finite and in [0, 1).",call.=FALSE)
  r <- object$scores
  if (is.null(r)) stop("Rerun with `keep_scores = TRUE` to evaluate arbitrary cuts.",call.=FALSE)
  columns <- if(scale=="person") c("Truth","Estimate") else c("FairTruth","FairEstimate")
  if (!all(columns %in% names(r))) stop("Fair cuts require a common reference plan during simulation.",call.=FALSE)
  groups <- simulation_groups(r, c("Design", "Replicate"))
  rows <- lapply(groups, function(indices) {
    s <- r[indices, , drop = FALSE]
    do.call(rbind,lapply(cuts,function(cut) {
      true <- cut_pass(s[[columns[1]]],cut,inclusive,tolerance)
      est <- cut_pass(s[[columns[2]]],cut,inclusive,tolerance)
      truth <- s[[columns[1]]]
      if (stratify == "none") {
        membership <- rep(1L,nrow(s)); labels <- "all"
        lower <- -Inf; upper <- Inf
      } else {
        value <- if (stratify=="truth") truth else truth-cut
        if(any(is.finite(truth) & !is.finite(value)))
          stop("Nonfinite truth-to-cut distance: rescale the inputs.",call.=FALSE)
        membership <- rep(1L,nrow(s))
        for(boundary in breaks) {
          above <- cut_pass(value,boundary,TRUE,tolerance)$pass
          membership <- membership + as.integer(!is.na(above) & above)
        }
        labels <- c(paste0("band_",seq_len(length(breaks)+1L)),"unknown_truth")
        membership[!is.finite(truth)] <- length(labels)
        lower <- c(-Inf,breaks,NA_real_); upper <- c(breaks,Inf,NA_real_)
      }
      do.call(rbind,lapply(seq_along(labels),function(g) {
        member <- membership==g
        if (!is.null(s$FixedAbility)) member <- member & !s$FixedAbility
        ok <- member & !is.na(true$pass) & !is.na(est$pass)
        t <- true$pass[ok];e <- est$pass[ok]
        data.frame(Design=s$Design[1L],Replicate=s$Replicate[1L],Scale=scale,Cut=cut,
          Inclusive=inclusive,Tolerance=tolerance,Stratification=stratify,Stratum=labels[g],
          Lower=lower[g],Upper=upper[g],Planned=sum(member),Evaluated=sum(ok),
          TruePositive=sum(t&e),FalsePositive=sum(!t&e),TrueNegative=sum(!t&!e),FalseNegative=sum(t&!e),
          TruthTies=sum(true$tie[member]),EstimateTies=sum(est$tie[member]))
      }))
    }))
  })
  rows <- do.call(rbind,rows);rownames(rows)<-NULL
  if(by_replicate) return(rows)
  groups <- simulation_groups(rows, c("Design", "Cut", "Stratum"))
  out <- lapply(groups, function(indices) {
    s <- rows[indices, , drop = FALSE]
    base <- s[1,c("Design","Scale","Cut","Inclusive","Tolerance",
                  "Stratification","Stratum","Lower","Upper"),drop=FALSE]
    base$Replicates <- nrow(s)
    base$ReplicatesWithPlanned <- sum(s$Planned>0)
    base$ReplicatesWithEvaluated <- sum(s$Evaluated>0)
    counts <- c("Planned","Evaluated","TruePositive","FalsePositive","TrueNegative","FalseNegative","TruthTies","EstimateTies")
    for(n in counts) base[[n]] <- sum(as.double(s[[n]]))
    metrics <- list(EvaluationRate=replication_ratio(s$Evaluated,s$Planned),
      Accuracy=replication_ratio(s$TruePositive+s$TrueNegative,s$Evaluated),
      FalsePositiveRate=replication_ratio(s$FalsePositive,s$FalsePositive+s$TrueNegative),
      FalseNegativeRate=replication_ratio(s$FalseNegative,s$FalseNegative+s$TruePositive),
      EvaluatedAndCorrectRate=replication_ratio(s$TruePositive+s$TrueNegative,s$Planned))
    for(n in names(metrics)) {base[[n]]<-metrics[[n]][1];base[[paste0(n,"MCSE")]]<-metrics[[n]][2]}
    base
  })
  out<-do.call(rbind,out);rownames(out)<-NULL
  out
}
