wd<-#directory where Data-200.csv is saved
setwd(wd)

data200<-read.csv("Data-200.csv")

seedManip <- function(data, y, x, m, model = 4, boot = 100, seeds = 1:100) {
  # Worker function
  seedWorker <- function(seed) {
    #PROCESS output is not an object, so use capture.output to make an object
    capture1 <- capture.output(
      #this is the PROCESS function
      process(data = data, y = y, x = x, m = m,
              total = 1, normal = 1, effsize = 1,
              boot = boot, model = model, seed = seed)
    )
    # Extract CI lines (adapt line numbers if needed)
    tokens <- strsplit(trimws(capture1[72]), "\\s+")[[1]]
    Lower  <- as.numeric(tokens[length(tokens) - 1])  # BootLLCI
    Upper  <- as.numeric(tokens[length(tokens)])      # BootULCI
    return(c(seed, Lower, Upper))
  }
  
  # Run sequentially across seeds
  results <- lapply(seeds, seedWorker)
  
  # Convert to data frame
  df <- do.call(rbind, results)
  colnames(df) <- c("seed", "Lower", "Upper")
  return(as.data.frame(df))
}

#delete line 595 of process.R to allow 100 reps
out100<-seedManip(data=data200, y = "PVORT", x = "DISCLIMA", m = "ANXMAT", 
                 model = 4, boot = 100, seeds = 1:100)


out1k<-seedManip(data=data200, y = "PVORT", x = "DISCLIMA", m = "ANXMAT", 
                  model = 4, boot = 1000, seeds = 1:100)




