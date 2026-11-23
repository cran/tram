####### RUNTIME EXPERIMENTS
####### REPL = 10L, only P, only N, rest fixed 

current <- as.integer(Sys.time()) 
REGISTRY <- paste("registry", current, sep = "_")
LAMBDALIST <- -exp(qlogis(c(0.6^2))/2)
TAULIST <- c(0.5)
SEED <- 2908L
PISETUP <- c("C")
CORES <- 1L
RESNAME <- paste0("results/res_", current, ".rds")
if (TESTONLY) {
    REPL <- 1L
    PLIST <- c(2L, 5L)  
    NLIST <- c(150L)
} else {
    REPL <- 10L
    PLIST <- c(2L, 5L, 15L)
    NLIST <- c(150L, 500L, 2500L)
} 
#----
# 0) Setup
#----
PROBNAM <- "runtime"
source("../../../helpers.R")

set.seed(SEED)
setups <- expand.grid(repl = seq(1, REPL), N = NLIST, P = PLIST, 
                      truetau = TAULIST, pisetup = PISETUP, lambda = LAMBDALIST)
setups$seed <- round(runif(nrow(setups)) * 1e8)

#----
# 1) Load helper functions & libraries
#----
pkgs <- c("tram", "batchtools", "multcomp", "randomForest", "tmle", "WeightIt", "tictoc")
get_packages(pkgs)

generate_data <- function(...) generate_bin(..., RCT = FALSE)

#----
# 2) Define extra methods 
#----

fun_polr_cw <- function(instance, ...) {
  fun_cw(instance, FUN = Polr, ...)
}

fun_polr_ipw <- function(instance, ...) {
  fun_ipw(instance, FUN = Polr, ...)
}

fun_tmle <- function(instance, ...) {
   xnnames <- names(instance)[grep("x", names(instance))]
   Y <- (0:1)[instance$y]
   X <- as.matrix(instance[, xnnames]) 
   formstringY <- paste0("Y ~ A + ", paste(xnnames, collapse = " + "))
   formstringW <- paste0("A ~ ", paste(xnnames, collapse = " + "))
   m <- tmle(Y = Y, A = (0:1)[instance$w], W = X, family = "binomial", 
       Qform = formstringY, gform = formstringW)
   mres <- m$estimate$OR
   list(tau = mres$log.psi, 
	se = sqrt(mres$var.log.psi), 
        lambda = NA, 
        wald = log(mres$CI), 
        pvalue = mres$pvalue
   )
}

SL.library <- c("SL.gam", "SL.earth")

fun_tmle_super <- function(instance, ...) {
   xnnames <- names(instance)[grep("x", names(instance))]
   Y <- (0:1)[instance$y]
   X <- as.matrix(instance[, xnnames]) 
   formstringY <- paste0("Y ~ A + ", paste(xnnames, collapse = " + "))
   formstringW <- paste0("A ~ ", paste(xnnames, collapse = " + "))
   m <- tmle(Y = Y, A = (0:1)[instance$w], W = X, family = "binomial", 
       Q.SL.library=SL.library, g.SL.library=SL.library)
       
   mres <- m$estimate$OR
   list(tau = mres$log.psi, 
	se = sqrt(mres$var.log.psi), 
        lambda = NA, 
        wald = log(mres$CI), 
        pvalue = mres$pvalue
   )
}

methods <- list("polr_w" = fun_polr_w,
                "polr_cw" = fun_polr_cw,
                "polr_ipw" = fun_polr_ipw, 
                "polr_wx" = fun_polr_wx,
                "mmlt_polr" = fun_mmlt_polr,
                "tmle" = fun_tmle,
                "tmle_super" = fun_tmle_super)

prob.designs <- list(setups)

dtimes <- data.frame()
                  
for (rowid in seq(1, nrow(setups))) {
  print(paste("iteration", rowid, "out of", nrow(setups)))
  d <- fun(job     = rowid, 
           P       = setups[rowid, "P"], 
           lambda  = setups[rowid, "lambda"], 
           seed    = setups[rowid, "seed"], 
           N       = setups[rowid, "N"], 
           truetau = setups[rowid, "truetau"], 
           pisetup = setups[rowid, "pisetup"])
           

  times <- lapply(methods, function(f) {
             tic()
             tryCatch({
                 f(d)
             }, error = function(msg){
                 return(NULL)
             })
             t <- toc()
             return(t$toc - t$tic)
         }
  )    
  dtimes <- rbind(dtimes, data.frame(c(id = rowid, setups[rowid,], unlist(times))))
}

dir.create("results", showWarnings = FALSE)
saveRDS(dtimes, file = "results/runtimes.rds") 
