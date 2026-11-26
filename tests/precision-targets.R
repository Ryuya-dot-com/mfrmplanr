library(mfrmplanr)
x<-structure(list(scores=data.frame(Design='a',Replicate=c(1,1,2,2),Truth=0,
 Estimate=c(.1+.2,.4,NA,.2))),class='mfrmplanr_simulation')
s<-summary(x,type='precision',targets=c(.3,.5))
stopifnot(s$Planned[1]==4,s$Available[1]==3,s$Met[1]==2,s$ConditionalRate[1]==2/3,
 s$AvailableAndMetRate[1]==.5,s$Met[2]==3)
x$contrast_intervals<-data.frame(Design='a',Replicate=1:2,Contrast='ab',Lower=c(-.1,NA),Upper=c(.1,NA))
s<-summary(x,type='precision',metric='contrast_width',targets=.2)
stopifnot(s$Available==1,s$Met==1,s$AvailableAndMetRate==.5,
          is.na(s$ConditionalMCSE), s$AvailableAndMetMCSE == .5)
one <- structure(list(scores = data.frame(Design = 'one',
  Replicate = rep(1:10, each = 2), Truth = 1,
  Estimate = c(1, -1, rep(NA_real_, 18)))), class = 'mfrmplanr_simulation')
s <- summary(one, type = 'precision', targets = 1)
stopifnot(s$ConditionalRate == .5, is.na(s$ConditionalMCSE),
          abs(s$AvailableAndMetMCSE - .05) < 1e-12)
one$scores$Estimate[] <- NA_real_
s <- summary(one, type = 'precision', targets = 1)
stopifnot(is.na(s$ConditionalRate), is.na(s$ConditionalMCSE),
          s$AvailableAndMetRate == 0, s$AvailableAndMetMCSE == 0)
