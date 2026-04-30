#install.packages("e1071")
library(e1071)
#install.packages("boot")
library(boot)

n <- 100 #number of observations per simulated dataset
bboot <- 1000 #bootstrap replications
sims <- 1000
probs <- c(.025, .975)

set.seed(1337)
data1k <- matrix(rnorm(n=n*sims, mean = .2, sd = 1),ncol=n)
chidat <- matrix(rchisq(n=n*sims, df =1), ncol = n)

chidat2<-chidat-1


p05s<-data1k[which(ps > .045 & ps < .055),]
p06s<-data1k[which(ps > .06 & ps < .07),]


#boot mean function
meanBoot<-function(data,indices){
  mean(data[indices],na.rm=TRUE)
}
#runs bootstrap and extracts the ci endpoints 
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

set.seed(1337)

mc0505h1 <- mcBooter(p05s[5,],meanBoot,nboot=100,reps=100)
mc0505k1 <- mcBooter(p05s[5,],meanBoot,nboot=1000,reps=100)
mc0505k5 <- mcBooter(p05s[5,],meanBoot,nboot=5000,reps=100)
mc0505k10 <- mcBooter(p05s[5,],meanBoot,nboot=10000,reps=100)
mc0505k100 <- mcBooter(p05s[5,],meanBoot,nboot=100000,reps=100)

mc0602h1 <- mcBooter(p06s[2,],meanBoot,nboot=100,reps=100)
mc0602k1 <- mcBooter(p06s[2,],meanBoot,nboot=1000,reps=100)
mc0602k5 <- mcBooter(p06s[2,],meanBoot,nboot=5000,reps=100)
mc0602k10 <- mcBooter(p06s[2,],meanBoot,nboot=10000,reps=100)
mc0602k100 <- mcBooter(p06s[2,],meanBoot,nboot=100000,reps=100)

mcCHIh1 <- mcBooter(chidat2[515,],meanBoot,nboot=100,reps=100)
mcCHIk1 <- mcBooter(chidat2[515,],meanBoot,nboot=1000,reps=100)
mcCHIk5 <- mcBooter(chidat2[515,],meanBoot,nboot=5000,reps=100)
mcCHIk10 <- mcBooter(chidat2[515,],meanBoot,nboot=10000,reps=100)
mcCHIk100 <- mcBooter(chidat2[515,],meanBoot,nboot=100000,reps=100)

#dir<-""   Directory where empirical data was saved
setwd(dir)

ph1 <- read.csv("out100.csv")[,2:3]
pk1 <- read.csv("out1k.csv")[,2:3]
pk5 <- read.csv("out5k.csv")[,2:3]
pk10 <- read.csv("out10k.csv")[,2:3]
pk100 <- read.csv("out100k.csv")[,2:3]

pmat1 <- data.frame(mc0505h1$bLCI,mc0505k1$bLCI,mc0505k5$bLCI,mc0505k10$bLCI,mc0505k100$bLCI)
pmat2 <- data.frame(mc0602h1$bLCI,mc0602k1$bLCI,mc0602k5$bLCI,mc0602k10$bLCI,mc0602k100$bLCI)
pmat3 <- data.frame(mcCHIh1$bLCI,mcCHIk1$bLCI,mcCHIk5$bLCI,mcCHIk10$bLCI,mcCHIk100$bLCI)
pmat4 <- data.frame(ph1$Lower,pk1$Lower,pk5$Lower,pk10$Lower,pk100$Lower)

xlabs <- c("100","1,000","5,000","10,000","100,000")


#figdir<-""    destination folder for images
setwd(figdir)

tiff("three_panel.tiff", width = 7, height = 7.5, units = "in", res = 300)

par(mfrow=c(3,1), mar=c(4,4,2,1))  # mar helps spacing consistency
# plot1

boxplot(pmat1[,2:5],col="white", axes = FALSE, 
        xlab = "Replications", ylab = "95% CI Lower Endpoint",
        main = "p = .049 Dataset",lwd=.3)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-.06,.05,.01),
     sub("^(-?)0.", "\\1.", sprintf("%.2f", seq(-.06,.05,.01))),
     las=2)
#points(x=jitter(rep(1,times=100)),pmat1[,2],pch=19,cex=.5)
#points(x=jitter(rep(2,times=100)),pmat1[,3],pch=19,cex=.5)
#points(x=jitter(rep(3,times=100)),pmat1[,4],pch=19,cex=.5)
#points(x=jitter(rep(4,times=100)),pmat1[,5],pch=19,cex=.5)
box()
#plot 2
boxplot(pmat2[,2:5],col="white", axes = FALSE,
        xlab = "Replications", ylab = "95% CI Lower Endpoint",
        main = "p = .062 Dataset",lwd=.3)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-.09,.06,.01),
     sub("^(-?)0.", "\\1.", sprintf("%.2f", seq(-.09,.06,.01))),
     las=2)
#points(x=jitter(rep(1,times=100)),pmat2[,2],pch=19,cex=.5)
#points(x=jitter(rep(2,times=100)),pmat2[,3],pch=19,cex=.5)
#points(x=jitter(rep(3,times=100)),pmat2[,4],pch=19,cex=.5)
#points(x=jitter(rep(4,times=100)),pmat2[,5],pch=19,cex=.5)
box()
# plot 3
boxplot(pmat3[,2:5],col="white", axes = FALSE,
        xlab = "Replications", ylab = "95% CI Lower Endpoint",
        main = "p = .072 Dataset",lwd=.3)
abline(h=0,lty=3)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-.09,.04,.01),
     sub("^(-?)0.", "\\1.", sprintf("%.2f", seq(-.09,.04,.01))),
     las=2)
#points(x=jitter(rep(1,times=100)),pmat3[,2],pch=19,cex=.5)
#points(x=jitter(rep(2,times=100)),pmat3[,3],pch=19,cex=.5)
#points(x=jitter(rep(3,times=100)),pmat3[,4],pch=19,cex=.5)
#points(x=jitter(rep(4,times=100)),pmat3[,5],pch=19,cex=.5)
box()

dev.off()

#plot 4

tiff("single_panel.tiff", width = 7, height = 4, units = "in", res = 300)

par(mar=c(4,4,2,1))

boxplot(pmat4[,2:5],col="white", 
        xlab = "Replications", ylab = "95% CI Lower Endpoint",axes = FALSE,
        main = "Empirical Dataset",lwd=.3)
abline(h=0,lty=3)
#points(x=jitter(rep(1,times=100)),pmat4[,2],pch=19,cex=.5)
#points(x=jitter(rep(2,times=100)),pmat4[,3],pch=19,cex=.5)
#points(x=jitter(rep(3,times=100)),pmat4[,4],pch=19,cex=.5)
#points(x=jitter(rep(4,times=100)),pmat4[,5],pch=19,cex=.5)
axis(side = 1, at=c(1:4), labels = xlabs[2:5])
axis(side = 2, at = seq(-3,3,.2),
     sub("^(-?)0.", "\\1.", sprintf("%.1f", seq(-3,3,.2))),
     las=2)
box()

dev.off()

#extract some descriptives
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
  sigAg<-table(sign(x[,i]))[1]/100
  out<-data.frame(minCI,medCI,meanCI,maxCI,widCI,skewCI,kurtCI,sdCI,ratio,sigAg)
  return(out)
}

cns<-c("Min","Median","Mean","Max","Width","Skew","Kurt","SD","Ratio","%Non-Sig")
d1<-describer(pmat1,1)
d2<-describer(pmat1,2)
d3<-describer(pmat1,3)
d4<-describer(pmat1,4)
d5<-describer(pmat1,5)
desc05<-(rbind(d1,d2,d3,d4,d5))
desc05[5,10]<-0
desc05
colnames(desc05)<-cns

d1<-describer(pmat2,1)
d2<-describer(pmat2,2)
d3<-describer(pmat2,3)
d4<-describer(pmat2,4)
d5<-describer(pmat2,5)
desc06<-(rbind(d1,d2,d3,d4,d5))
desc06
colnames(desc06)<-cns

d1<-describer(pmat3,1)
d2<-describer(pmat3,2)
d3<-describer(pmat3,3)
d4<-describer(pmat3,4)
d5<-describer(pmat3,5)
desc07<-(rbind(d1,d2,d3,d4,d5))
desc07
colnames(desc07)<-cns


d1<-describer(pmat4,1)
d2<-describer(pmat4,2)
d3<-describer(pmat4,3)
d4<-describer(pmat4,4)
d5<-describer(pmat4,5)
descEM<-(rbind(d1,d2,d3,d4,d5))
descEM
colnames(descEM)<-cns


#wd<-"" Destination Directory
setwd(wd)
write.csv(round(desc05,digits=4),"desc05.csv",row.names = FALSE)
write.csv(round(desc06,digits=4),"desc06.csv",row.names = FALSE)
write.csv(round(desc07,digits=4),"desc07.csv",row.names = FALSE)
write.csv(round(descEM,digits=4),"descEM.csv",row.names = FALSE)

#made some adjustments in excel
#descs<-read.csv("G:/My Drive/BOOTS/RR/Figures/descSets.csv")  directory where it was saved

#log-log regression show B^-1/2 relationship
summary(lm(log(descs$SD)~log(descs$Reps)))

