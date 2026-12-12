library(mfrmplanr)
ids <- paste0("s", 1:5)
truth <- cbind(A=c(.03,.01,-.03,.04,.02), B=c(.01,.05,-.01,.04,.03), Skip=0)
rownames(truth) <- ids
dec <- cbind(point=c("A","A","Skip",NA,NA), low=c("B",NA,"A","B",NA), none=NA_character_)
rownames(dec) <- ids
why <- matrix(NA_character_,5,3,dimnames=dimnames(dec))
why[4,1] <- "failed fit"
z <- evaluate_rating_choices(dec, truth[5:1,], .025, why)
s <- z$summary
p <- z$paired
stopifnot(identical(s$Selected,c(3L,3L,0L)), all(s$Withheld == c(2,2,5)),
          identical(z$trials$Loss[1:5], c(0,.04,0,NA,NA)),
          isTRUE(all.equal(s$MeanLoss[1],.04/3)), s$Worse[2]==1, s$LargeLoss[2]==1,
          is.na(s$MeanLoss[3]), is.na(s$LossP95[3]), is.na(s$WorseRate[3]),
          p$Both[1]==2, p$OnlyA[1]==1, p$OnlyB[1]==1, p$Neither[1]==1,
          abs(p$MeanLossDifference[1]+.025)<1e-12, abs(p$MCSE[1]-.005)<1e-12,
          p$Both[2]==0, is.na(p$MeanLossDifference[2]), is.na(p$MCSE[2]),
          z$trials$Reason[4]=="failed fit", z$trials$Reason[5]=="unspecified")
single <- evaluate_rating_choices(dec[1,1,drop=FALSE],truth[1,,drop=FALSE],0)
stopifnot(is.null(single$paired),is.na(single$summary$LossMCSE))
no_skip <- evaluate_rating_choices(dec[,2,drop=FALSE],truth[,1:2],.01)
stopifnot(abs(no_skip$trials$Loss[3]-.02)<1e-12)
fails <- function(...) inherits(try(evaluate_rating_choices(...),silent=TRUE),"try-error")
stopifnot(fails(dec,truth[,1:2],0), fails(dec,truth[-1,],0), fails(dec,unname(truth),0),
          fails(dec,truth,NA_real_), fails(dec,truth,-.1), fails(dec,truth,0,replace(why,1,"x")),
          fails(dec,replace(truth,1,Inf),0),fails(dec,replace(truth,1,NA_real_),0),
          fails(dec[,c(1,1)],truth,.01),fails(dec,truth[,c(1,2,2,3)],0))
