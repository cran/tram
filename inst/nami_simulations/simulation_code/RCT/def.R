current <- as.integer(Sys.time()) 
REGISTRY <- paste("registry", current, sep = "_")
LAMBDALIST <- -exp(qlogis(c(0, 0.3^2, 0.6^2, 0.9^2))/2)
PLIST <- c(1L, 5L, 15L)
TAULIST <- c(0, 0.5)
SEED <- 2908L
CORES <- 200L
RESNAME <- paste0("results/res_", current, ".rds")
if (TESTONLY) {
   REPL <- 3L
} else {
   REPL <- 10000L
}
