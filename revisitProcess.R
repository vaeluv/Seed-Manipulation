wd<-"G:/My Drive/BOOTS/"
filePath<-"G:/My Drive/Seed Manipulation/Ozdil/Data-200.csv"

### Single Run ####

pisa<-read.csv(filePath)
boot<-100 #comment out line 595 in the process.R script to allow < 1000 reps
seed<-1337
model<-4
bc<-0
data<-pisa

#process mediaion model 4
save3<-process(data=data,y="PVORT",x="DISCLIMA",m="ANXMAT",total=1,normal=1,
               effsize=1,boot=boot,model=model,seed=seed,bc=bc,outscreen=0,save=3)

#precentile ci endpoints
percu<-save3[[2]][13,3:4] #unstandardized
percs<-save3[[2]][15,3:4] #standardized

#process mediaion model 4
bc<-1
save3<-process(data=data,y="PVORT",x="DISCLIMA",m="ANXMAT",total=1,normal=1,
               effsize=1,boot=boot,model=model,seed=seed,bc=bc,outscreen=0,save=3)

#bc ci endpoints
bcuu<-save3[[2]][13,3:4] #unstandardized
bcs<-save3[[2]][15,3:4] #standardized

### Serial Function = SLOW ###

booter<-function(boot,seeds){
  percu<-matrix(nrow=length(seeds),ncol=2)
  percs<-matrix(nrow=length(seeds),ncol=2)
  bcu<-matrix(nrow=length(seeds),ncol=2)
  bcs<-matrix(nrow=length(seeds),ncol=2)
  for (i in seeds){
    seed<-i
    
    #process mediaion model 4 - percentile intervals
    save3<-process(data=data,y="PVORT",x="DISCLIMA",m="ANXMAT",
                   total=1,normal=1,effsize=1,boot=boot,model=model,
                   seed=seed,bc=0,outscreen=0,save=3)
    
    #precentile ci endpoints
    percu[i,]<-save3[[2]][13,3:4] #unstandardized
    percs[i,]<-save3[[2]][15,3:4] #standardized
    
    #process mediaion model 4 - bc intervals
    save3<-process(data=data,y="PVORT",x="DISCLIMA",m="ANXMAT",
                   total=1,normal=1,effsize=1,boot=boot,model=model,
                   seed=seed,bc=1,outscreen=0,save=3)
    #bc ci endpoints
    bcu[i,]<-save3[[2]][13,3:4] #unstandardized
    bcs[i,]<-save3[[2]][15,3:4] #standardized
  }
  output<-data.frame(cbind(percu,percs,bcu,bcs))
  colnames(output)<-c("percLCI","percUCI","percLCIs","percUCIs",
                      "bcLCI","bcUCI","bcLCIs","bcUCIs")
  
  return(output)
}

boot<-100
seeds<-1:100
model<-4
data<-pisa

emp100s<-booter(boot,seeds)
colnames(emp100s)<-c("percLCI","percUCI","percLCIs","percUCIs",
                     "bcLCI","bcUCI","bcLCIs","bcUCIs")
head(emp100s)

### parallel function FASTER (still takes a long time for 100000 reps) ###

booterParallel <- function(boot, seeds, data, model, 
                           nCores = parallel::detectCores() - 1) {

  # Helper function for one seed
  oneSeed <- function(seed) {
    # percentile intervals
    save3 <- process(
      data = data, y = "PVORT", x = "DISCLIMA", m = "ANXMAT",
      total = 1, normal = 1, effsize = 1, boot = boot, model = model,
      seed = seed, bc = 0, outscreen = 0, save = 3
    )
    
    percu <- save3[[2]][13, 3:4]  # unstandardized
    percs <- save3[[2]][15, 3:4]  # standardized
    
    # bias-corrected intervals
    save3 <- process(
      data = data, y = "PVORT", x = "DISCLIMA", m = "ANXMAT",
      total = 1, normal = 1, effsize = 1, boot = boot, model = model,
      seed = seed, bc = 1, outscreen = 0, save = 3
    )
    
    bcu <- save3[[2]][13, 3:4]  # unstandardized
    bcs <- save3[[2]][15, 3:4]  # standardized
    
    c(percu, percs, bcu, bcs)
  }
  
  cl <- parallel::makeCluster(nCores)
  parallel::clusterEvalQ(cl, {
    source("G:/My Drive/BOOTS/process.R")
    NULL
  })
  
  
  on.exit(parallel::stopCluster(cl), add = TRUE)
  
  parallel::clusterExport(
    cl,
    varlist = c("data", "model", "boot"),
    envir = environment()
  )
  
  results <- parallel::parLapply(cl, seeds, oneSeed)
  
  output <- do.call(rbind, results)
  output <- as.data.frame(output)
  
  colnames(output) <- c(
    "percLCI", "percUCI",
    "percLCIs", "percUCIs",
    "bcLCI", "bcUCI",
    "bcLCIs", "bcUCIs"
  )
  
  rownames(output) <- seeds
  output
}

## run at varying replication levels

out100 <- booterParallel(boot = 100, seeds = 1:100, 
                      data = data, model = model,
                      nCores = parallel::detectCores() - 2)

out1k <- booterParallel(boot = 1000, seeds = 1:100, 
                         data = data, model = model,
                        nCores = parallel::detectCores() - 2)

out5k <- booterParallel(boot = 5000, seeds = 1:100, 
                        data = data, model = model,
                        nCores = parallel::detectCores() - 2) 

out10k <- booterParallel(boot = 10000, seeds = 1:100, 
                        data = data, model = model,
                        nCores = parallel::detectCores() - 2)

out100k <- booterParallel(boot = 100000, seeds = 1:100, 
                         data = data, model = model,
                         nCores = parallel::detectCores() - 2) 

setwd(wd)
#write.csv(out100,"emp100.csv",row.names = FALSE)
#write.csv(out1k,"emp1k.csv",row.names = FALSE)
#write.csv(out5k,"emp5k.csv",row.names = FALSE)
#write.csv(out10k,"emp10k.csv",row.names = FALSE)
#write.csv(out100k,"emp100k.csv",row.names = FALSE)



b0<-1000
prob<-.5
dt<-.27
seeds<-1:25

preco<-function(data,dt,b0,seeds,prob){

  pred1 <- booterParallel(boot = b0, seeds = seeds, 
                         data = data, model = model,
                         nCores = parallel::detectCores() - 2)
  
  MCE<-sd(pred1$percLCI)
  mpCI<-quantile(abs(pred1$percLCI),probs=prob)
  d<-MCE/mpCI
  bt<-b0*(MCE/(dt*abs(mpCI)))^2
  return(bt)
}

preco2<-function(data,dt,b0,seeds,opCI){
  
  pred1 <- booterParallel(boot = b0, seeds = seeds, 
                          data = data, model = model,
                          nCores = parallel::detectCores() - 2)
  
  MCE<-sd(pred1$percLCI)
  mpCI<-opCI
  d<-MCE/mpCI
  bt<-b0*(MCE/(dt*abs(mpCI)))^2
  return(bt)
}

set.seed(1337)
model<-4
b0<-1000
pisaRec74<-preco(data,dt=.74,b0,seeds=sample(1:9999999,size=25,replace=FALSE),prob=c(.1,.25,.5))
pisaRec59<-preco(data,dt=.59,b0,seeds=sample(1:9999999,size=25,replace=FALSE),prob=c(.1,.25,.5))
pisaRec27<-preco(data,dt=.27,b0,seeds=sample(1:9999999,size=25,replace=FALSE),prob=c(.1,.25,.5))
pisaoRec74<-preco2(data,dt=.74,b0,seeds=sample(1:9999999,size=25,replace=FALSE),opCI=.026)
pisaoRec59<-preco2(data,dt=.59,b0,seeds=sample(1:9999999,size=25,replace=FALSE),opCI=.026)
pisaoRec27<-preco2(data,dt=.27,b0,seeds=sample(1:9999999,size=25,replace=FALSE),opCI=.026)

floor(pisaRec74)
floor(pisaRec59)
floor(pisaRec27)
pisaoRec74
pisaoRec59
pisaoRec27

# 99% projected agreement, 25%ile pci
pisaRec27[2]

set.seed(1337)
d4test <- booterParallel(boot = 128634, 
                        seeds = sample(1:9999999,size=25,replace=FALSE), 
                        data = data, model = model,
                        nCores = parallel::detectCores() - 2)



max(table(sign(d4test$bcLCIs)))/sum(table(sign(d4test$bcLCIs)))


