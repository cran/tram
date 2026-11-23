############# Experiments CONTINUOUS

#----
# 0) Setup
#----
source("../def.R")
PROBNAM <- "continuous"
source("../../../helpers.R")

set.seed(SEED)
setups <- expand.grid(repl = seq(1, REPL), N = NLIST, P = PLIST, truetau = TAULIST, lambda = LAMBDALIST, 
    pisetup = PISETUP)
setups$seed <- round(runif(nrow(setups)) * 1e8)

#----
# 1) Load helper functions & libraries
#----
pkgs <- c("tram", "batchtools", "multcomp", "randomForest", "WeightIt")
get_packages(pkgs)

generate_data <- function(...) generate_cont(..., RCT = FALSE)

#----
# 2) Define methods 
#----

fun_linear_cw <- function(instance, ...) {
  fun_cw(instance, FUN = Lm, ...)
}

fun_linear_ipw <- function(instance, ...) {
  fun_ipw(instance, FUN = Lm, ...)
}

fun_linear_ipw_oracle <- function(instance, ...) {
  fun_ipw_oracle(instance, FUN = Lm, ...) 
}

fun_mmlt_linear_ipw <- function(instance, ...) {
  fun_mmlt_ipw(instance, FUN = Lm, ...)
}

fun_mmlt_linear_ipw_oracle <- function(instance, ...) {
  fun_mmlt_ipw_oracle(instance, FUN = Lm, ...) 
}

fun_mmlt_linear_cw <- function(instance, ...) {
  fun_mmlt_cw(instance, FUN = Lm, ...)
}

fun_mmlt_linear_cw_oracle <- function(instance, ...) {
  fun_mmlt_cw_oracle(instance, FUN = Lm, ...)
}


methods <- list("linear_w" = fun_linear_w,
                "linear_cw" = fun_linear_cw,
		"linear_ipw" = fun_linear_ipw,
                "linear_wx" = fun_linear_wx,
                "mmlt_linear" = fun_mmlt_linear)

if (TESTONLY) {
   d <- fun(1, 100, 5, truetau = 0.5, lambda = 1, pisetup = "D", 19724948)
   print(lapply(methods, function(f) f(d)))
} else {
   source("../../../run_experiments.R")
}
  
