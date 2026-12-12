library(mfrmplanr)
if (requireNamespace("mfrmr",quietly=TRUE) &&
    "mfrm_change_design" %in% getNamespaceExports("mfrmr")) {
  d <- expand.grid(tape=letters[1:4],judge=1:2,visit=c("T1","T2"))
  s <- mfrmr::mfrm_change_design(d,"judge","tape","visit",c("T1","T2"))
  tab <- audit_change_design(s,list(full=rep(TRUE,nrow(d)),lost=d$judge==1,
                                    none=rep(FALSE,nrow(d))))
  stopifnot(all(tab$Estimable[tab$Scenario=="full"]),
            identical(tab$Estimable[tab$Scenario=="lost"],c(TRUE,FALSE,FALSE)),
            all(tab$Status[tab$Scenario=="none"]=="unobserved_contrast_level"))
  free <- mfrmr::mfrm_change_design(d,"judge","tape","visit",c("T1","T2"),reference_by_occasion=TRUE)
  stopifnot(all(audit_change_design(free)$Status=="unidentified_contrast"))
}
