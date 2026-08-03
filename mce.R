#making 100n sets.

n <- 100 #number of observations per simulated dataset
bboot <- 1000 #bootstrap replications
sims <- 1000 #number of datasets
probs <- c(.025, .975)#simple percentile approach

#data1k is 1000 samples of the normal distribution with mean = .2, sd = 1.
#each row is a single sample of 100. there are 1000 rows = 1000 samples
set.seed(1337)
data1k <- matrix(rnorm(n=n*sims, mean = .2, sd = 1),ncol=n)
#chidat is sampled from chisquare distribution
chidat <- matrix(rchisq(n=n*sims, df = 1), ncol = n)
#chi2 mean is 1 so we subtract one to look for a mean difference from 0
chidat2<-chidat-1

#install.packages("e1071")
library(e1071)
library(boot)

#boot mean function
meanBoot<-function(data,indices){
  mean(data[indices],na.rm=TRUE)
}
#boostrap iterator. outputs mean, lci, uci for each run
mcBooter<-function(x,meanBoot,nboot,reps){
  bmean <- vector()
  bLCI <- vector()
  bUCI <- vector()
  for (i in 1:reps){
    b1 <- boot::boot(x,meanBoot,R=nboot)
    bmean[i] <- b1$t0
    bLCI[i] <- unlist(boot.ci(b1,type="perc"))$percent4
    bUCI[i] <- unlist(boot.ci(b1,type="perc"))$percent5
  }
  out <- data.frame(bmean,bLCI,bUCI)
}

t.test(data1k[62,])
t.test(data1k[74,])
t.test(chidat2[790,])

set.seed(1337)
#dataset 1
mc05h1 <- mcBooter(data1k[62,],meanBoot,nboot=100,reps=100)
mc05k1 <- mcBooter(data1k[62,],meanBoot,nboot=1000,reps=100)
mc05k5 <- mcBooter(data1k[62,],meanBoot,nboot=5000,reps=100)
mc05k10 <- mcBooter(data1k[62,],meanBoot,nboot=10000,reps=100)
mc05k100 <- mcBooter(data1k[62,],meanBoot,nboot=100000,reps=100)
#dataset 2
mc06h1 <- mcBooter(data1k[74,],meanBoot,nboot=100,reps=100)
mc06k1 <- mcBooter(data1k[74,],meanBoot,nboot=1000,reps=100)
mc06k5 <- mcBooter(data1k[74,],meanBoot,nboot=5000,reps=100)
mc06k10 <- mcBooter(data1k[74,],meanBoot,nboot=10000,reps=100)
mc06k100 <- mcBooter(data1k[74,],meanBoot,nboot=100000,reps=100)
#dataset 3
mc04h1 <- mcBooter(chidat2[790,],meanBoot,nboot=100,reps=100)
mc04k1 <- mcBooter(chidat2[790,],meanBoot,nboot=1000,reps=100)
mc04k5 <- mcBooter(chidat2[790,],meanBoot,nboot=5000,reps=100)
mc04k10 <- mcBooter(chidat2[790,],meanBoot,nboot=10000,reps=100)
mc04k100 <- mcBooter(chidat2[790,],meanBoot,nboot=100000,reps=100)

dir<-"G:/My Drive/BOOTS/appendix/strapData"
setwd(dir)
#dataset 4
ph1 <- read.csv("out100.csv")[,2:3]
pk1 <- read.csv("out1k.csv")[,2:3]
pk5 <- read.csv("out5k.csv")[,2:3]
pk10 <- read.csv("out10k.csv")[,2:3]
pk100 <- read.csv("out100k.csv")[,2:3]

pmat1<-data.frame(mc05h1$bLCI,mc05k1$bLCI,mc05k5$bLCI,mc05k10$bLCI,mc05k100$bLCI)
pmat2<-data.frame(mc06h1$bLCI,mc06k1$bLCI,mc06k5$bLCI,mc06k10$bLCI,mc06k100$bLCI)
pmat3<-data.frame(mc04h1$bUCI,mc04k1$bUCI,mc04k5$bUCI,mc04k10$bUCI,mc04k100$bUCI)
pmat4<-data.frame(ph1$Lower,pk1$Lower,pk5$Lower,pk10$Lower,pk100$Lower)

xlabs <- c("100","1,000","5,000","10,000","100,000")



#sds=monte carlo error
sds<-c(
  apply(as.matrix(pmat1),2,sd),
  apply(as.matrix(pmat2),2,sd),
  apply(as.matrix(pmat3),2,sd),
  apply(as.matrix(pmat4),2,sd)
)

replev<-rep(c(100,1000,5000,10000,100000),times=4)
summary(lm(log(sds)~log(replev)))#log log regression 

#library(e1071)
describer<-function(x,i){
  minCI<-min(x[,i])
  medCI<-median(x[,i])
  meanCI<-mean(x[,i])
  maxCI<-max(x[,i])
  widCI<-max(x[,i])-min(x[,i])
  skewCI<-skewness(x[,i])
  kurtCI<-kurtosis(x[,i])
  sdCI<-sd(x[,i])
  ratio<-abs(sdCI/medCI)
  tab<-table(sign(x[,i]))
  agree<-max(tab)/sum(tab)
  out<-data.frame(minCI,medCI,meanCI,maxCI,widCI,skewCI,kurtCI,sdCI,ratio,agree)
  return(out)
}

cns<-c("Min","Median","Mean","Max","Width","Skew","Kurt","SD","d","agree")
d1<-describer(pmat1,1)
d2<-describer(pmat1,2)
d3<-describer(pmat1,3)
d4<-describer(pmat1,4)
d5<-describer(pmat1,5)
desc1<-(rbind(d1,d2,d3,d4,d5))
colnames(desc1)<-cns
desc1


d1<-describer(pmat2,1)
d2<-describer(pmat2,2)
d3<-describer(pmat2,3)
d4<-describer(pmat2,4)
d5<-describer(pmat2,5)
desc2<-(rbind(d1,d2,d3,d4,d5))
colnames(desc2)<-cns
desc2

d1<-describer(pmat3,1)
d2<-describer(pmat3,2)
d3<-describer(pmat3,3)
d4<-describer(pmat3,4)
d5<-describer(pmat3,5)
desc3<-(rbind(d1,d2,d3,d4,d5))
colnames(desc3)<-cns
desc3

d1<-describer(pmat4,1)
d2<-describer(pmat4,2)
d3<-describer(pmat4,3)
d4<-describer(pmat4,4)
d5<-describer(pmat4,5)
desc4<-(rbind(d1,d2,d3,d4,d5))
colnames(desc4)<-cns
desc4
setwd("G:/My Drive/BOOTS/NewJournal/Figures")
write.csv(desc1,"desc1.csv",row.names = FALSE)
write.csv(desc2,"desc2.csv",row.names = FALSE)
write.csv(desc3,"desc3.csv",row.names = FALSE)
write.csv(desc4,"desc4.csv",row.names = FALSE)

recFunc<-function(dcheck,meanBoot,nboot,reps){
  output<-matrix(nrow=length(dcheck),ncol=7)
  for (i in seq_along(dcheck)){
    ci<-mcBooter(data1k[dcheck[i],],meanBoot,nboot,reps)
    ci$pCI <- pmin(abs(ci$bUCI), abs(ci$bLCI))
    ci$sigCheck<-sign(ci$bLCI*ci$bUCI)
    sigsum<-sum(ci$sigCheck==1)
    nonsum<-sum(ci$sigCheck==-1)
    mPCI<-median(ci$pCI)
    MCe<-sd(ci$pCI)
    d<-MCe/mPCI
    consensus<-abs(mean(ci$sigCheck))
    bt<-nboot*(MCe/(.3*mPCI))^2
    output[i,]<-c(mPCI,MCe,d,sigsum,nonsum,consensus,bt)
  }
  return(output)
}
dcheck<-1:1000
#analyze<-recFunc(dcheck,meanBoot,nboot=1000,reps=25)
#colnames(analyze)<-c("medpCI","MCe","d","sigsum","nonsum","consensus","Brec")
#analyze<-data.frame(analyze)
#head(analyze)
#analyze<-analyze[order(analyze$consensus),]
#wd<-"G:/My Drive/BOOTS/NewJournal/Figures"
#setwd(wd)
#write.csv(analyze,"analyze.csv")
analyze<-read.csv("G:/My Drive/BOOTS/NewJournal/Figures/analyze.csv")

### finding an appropriate d ###
fit <- glm(
  cbind(pmax(sigsum, nonsum), pmin(sigsum, nonsum)) ~ d,
  family = binomial,
  data = analyze
)
summary(fit)
b<-coef(fit)
target<-.95
d95<-(qlogis(target)-b[1])/b[2]
d95
targets<-c(.9,.95,.99)
dts<-(qlogis(targets)-b[1])/b[2]

data1<-data1k[62,]
data2<-data1k[74,]
data3<-chidat2[790,]

recommender1<-function(x,dt,b0,reps,prob){
  bLCI <- vector()
  bUCI <- vector()
  pCI <- vector()
  for (i in 1:reps){
    b1 <- boot::boot(x,meanBoot,R=b0)
    bLCI[i] <- unlist(boot.ci(b1,type="perc"))$percent4
    bUCI[i] <- unlist(boot.ci(b1,type="perc"))$percent5
    pCI[i] <- pmin(abs(bUCI[i]), abs(bLCI[i]))
  }
  MCE<-sd(pCI)
  mpCI<-quantile(pCI,probs=prob)
  d<-MCE/mpCI
  bt<-b0*(MCE/(dt*abs(mpCI)))^2
  return(bt)
}


dts
set.seed(1337)
d1rec<-rbind(
  rec90d1<-recommender1(x=data1,dt=dts[1],b0=1000,reps=25,prob=c(.5,.25,.1)),
  rec95d1<-recommender1(x=data1,dt=dts[2],b0=1000,reps=25,prob=c(.5,.25,.1)),
  rec99d1<-recommender1(x=data1,dt=dts[3],b0=1000,reps=25,prob=c(.5,.25,.1))
)

d2rec<-rbind(
  rec90d2<-recommender1(x=data2,dt=dts[1],b0=1000,reps=25,prob=c(.5,.25,.1)),
  rec95d2<-recommender1(x=data2,dt=dts[2],b0=1000,reps=25,prob=c(.5,.25,.1)),
  rec99d2<-recommender1(x=data2,dt=dts[3],b0=1000,reps=25,prob=c(.5,.25,.1))
)

d3rec<-rbind(
  rec90d3<-recommender1(x=data3,dt=dts[1],b0=1000,reps=25,prob=c(.5,.25,.1)),
  rec95d3<-recommender1(x=data3,dt=dts[2],b0=1000,reps=25,prob=c(.5,.25,.1)),
  rec99d3<-recommender1(x=data3,dt=dts[3],b0=1000,reps=25,prob=c(.5,.25,.1))
)

floor(t(d1rec))
floor(t(d2rec))
floor(t(d3rec))



booterv<-function(x,rec,reps){
  bLCI <- vector()
  bUCI <- vector()
  for(i in 1:reps){
    br1 <- boot::boot(x,meanBoot,R=floor(rec))
    bLCI[i] <- unlist(boot.ci(br1,type="perc"))$percent4
    bUCI[i] <- unlist(boot.ci(br1,type="perc"))$percent5
  }
  sigCheck<-sign(bLCI*bUCI)
  out<-data.frame(bLCI,bUCI,sigCheck)
}

set.seed(1337)
d1b<-booterv(data1,rec=floor(d1rec[3,2]),reps=25)
d2b<-booterv(data2,rec=floor(d2rec[3,2]),reps=25)
d3b<-booterv(data3,rec=floor(d3rec[3,2]),reps=25)

max(table(d1b[3]))/sum(table(d1b[3]))
max(table(d2b[3]))/sum(table(d2b[3]))
max(table(d3b[3]))/sum(table(d3b[3]))

d1rec[3,2]
d2rec[3,2]
d3rec[3,2]

figdir<-"G:/My Drive/BOOTS/NewJournal/Figures"
setwd(figdir)

tiff("Figure1.tiff", width = 6, height = 4, units = "in", res = 300)

par(mar=c(4,4,2,1))


boxplot(pmat1[,2:5],col="white", axes = FALSE, 
        xlab = "Replications", ylab = "95% CI Lower Endpoint",
        main = "Dataset 1",lwd=.7,cex=1.3,medlwd=.7)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-.06,.05,.01),
     sub("^(-?)0.", "\\1.", sprintf("%.2f", seq(-.06,.05,.01))),
     las=2)
box()
dev.off()


tiff("Figure2.tiff", width = 6, height = 4, units = "in", res = 300)

par(mar=c(4,4,2,1))
boxplot(pmat2[,2:5],col="white", axes = FALSE,
        xlab = "Replications", ylab = "95% CI Lower Endpoint",
        main = "Dataset 2",lwd=.7,cex=1.3,medlwd=.7)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-.09,.06,.01),
     sub("^(-?)0.", "\\1.", sprintf("%.2f", seq(-.09,.06,.01))),
     las=2)
box()
dev.off()



tiff("Figure3.tiff", width = 6, height = 4, units = "in", res = 300)

par(mar=c(4,4,2,1))
boxplot(pmat3[,2:5],col="white", axes = FALSE,
        xlab = "Replications", ylab = "95% CI Lower Endpoint",
        main = "Dataset 3",lwd=.7,cex=1.3,medlwd=.7)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-.04,.03,.01),
     sub("^(-?)0.", "\\1.", sprintf("%.2f", seq(-.04,.03,.01))),
     las=2)
box()

dev.off()

#plot 4

tiff("Figure4.tiff", width = 6, height = 4, units = "in", res = 300)

par(mar=c(4,4,2,1))

boxplot(pmat4[,2:5],col="white", 
        xlab = "Replications", ylab = "95% CI Lower Endpoint",axes = FALSE,
        main = "Dataset 4",lwd=.7,medlwd=.7,cex=1.3)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-3,3,.2),
     sub("^(-?)0.", "\\1.", sprintf("%.1f", seq(-3,3,.2))),
     las=2)
box()

dev.off()