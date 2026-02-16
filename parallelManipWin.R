seedManip <- function(data, y, x, m,
                      model = 4, boot = 100000, seeds = 1:100,
                      cores = max(1, parallel::detectCores() - 1),
                      process_file) {

  cl <- parallel::makeCluster(cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  
  # Make the file path available on each worker under BOTH names:
  #   process_file (our variable)
  #   process.R    (for when PROCESS calls it)
  parallel::clusterExport(cl, "process_file", envir = environment())
  parallel::clusterEvalQ(cl, {
    process.R <- process_file
    source(process_file)
    NULL
  })
  
  seedWorker <- function(seed) {
    capture1 <- capture.output(
      process(data = data, y = y, x = x, m = m,
              total = 1, normal = 1, effsize = 1,
              boot = boot, model = model, seed = seed)
    )
    
    tokens <- strsplit(trimws(capture1[72]), "\\s+")[[1]]
    Lower  <- as.numeric(tokens[length(tokens) - 1])  # BootLLCI
    Upper  <- as.numeric(tokens[length(tokens)])      # BootULCI
    
    c(seed = seed, Lower = Lower, Upper = Upper)
  }
  
  parallel::clusterExport(
    cl,
    varlist = c("data", "y", "x", "m", "boot", "model", "seedWorker"),
    envir = environment()
  )
  
  results <- parallel::parLapply(cl, seeds, seedWorker)
  
  df <- as.data.frame(do.call(rbind, results))
  rownames(df) <- NULL
  df
}


procPath<-#"file path including filename of process.R in quotes"

#delete or comment out line 595 of process.R before running to allow 100 reps
out100 <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 100,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out100)

out1k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 1000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out1k)

out5k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 5000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out5k)

out10k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 10000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out10k)

out15k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 15000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out15k)

out20k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 20000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out20k)

out25k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 25000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out25k)

out50k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 50000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out50k)

out75k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 75000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out75k)

out100k <- seedManip(
  data = data200,
  y = "PVORT",
  x = "DISCLIMA",
  m = "ANXMAT",
  boot = 100000,
  seeds = 1:100,
  cores = 22,
  process_file = procPath
)
head(out100k)



