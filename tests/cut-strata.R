library(mfrmplanr)
r<-data.frame(Design='a',Replicate=rep(1:2,each=5),Person=rep(letters[1:5],2),
 Truth=rep(c(-1,-.25,0,.25,1),2),Estimate=c(-1,1,0,-1,1,NA,-1,1,.25,NA))
x<-structure(list(scores=r),class='mfrmplanr_simulation')
s<-summary(x,type='decisions',cuts=0,stratify='distance',breaks=c(-.25,.25))
stopifnot(identical(s$Planned,c(2,4,4,0)),s$Evaluated[1]==1,
 s$TruePositive[2]==2,s$FalsePositive[2]==1,s$FalseNegative[3]==1,
 is.na(s$Accuracy[4]),s$EvaluationRate[1]==.5)
# Every count partitions the unstratified result, including partial evaluation.
all<-summary(x,type='decisions',cuts=0)
for(n in c('Planned','Evaluated','TruePositive','FalsePositive','TrueNegative','FalseNegative','TruthTies','EstimateTies'))
 stopifnot(sum(s[[n]])==all[[n]])
# Two candidates and multiple cuts must not mix groups or replication denominators.
r2<-r;r2$Design<-'b';x$scores<-rbind(r,r2)
s<-summary(x,type='decisions',cuts=c(0,.5),stratify='truth',breaks=c(-2,0,2),by_replicate=TRUE)
stopifnot(nrow(s)==40,all(s$Planned[s$Stratum=='band_1']==0))
x$scores<-data.frame(Design='d',Replicate=1,Person=letters[1:4],
 Truth=c(.1+.2,.3,.3-1e-10,NA),Estimate=c(.3,.3,.3,1))
s<-summary(x,type='decisions',cuts=.3,stratify='truth',breaks=.3)
stopifnot(identical(s$Planned,c(1,2,1)),s$Evaluated[3]==0,all(is.na(s$AccuracyMCSE)))
# Group membership uses truth, even when estimates are shifted to another band.
y<-x;y$scores$Estimate<-100
stopifnot(identical(summary(y,type='decisions',cuts=.3,stratify='truth',breaks=.3)$Planned,s$Planned))
for(b in list(NULL,c(1,1),c(1,0),NA,Inf))
 stopifnot(inherits(try(summary(x,type='decisions',cuts=0,stratify='truth',breaks=b),silent=TRUE),'try-error'))
stopifnot(inherits(try(summary(x,type='decisions',cuts=0,breaks=0),silent=TRUE),'try-error'))
f<-tempfile();saveRDS(x,f);z<-readRDS(f);unlink(f)
stopifnot(identical(summary(z,type='decisions',cuts=.3,stratify='truth',breaks=.3),s))
