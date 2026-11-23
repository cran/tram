############# Experiments SURVIVAL

#----
# 0) Setup
#----
source("../def.R")
### censoring prob = .5
BETACENSLIST <- qlogis(.5)
PROBNAM <- "survival"
source("../../../helpers.R")

set.seed(SEED)
setups <- expand.grid(repl = seq(1, REPL), N = NLIST, P = PLIST, 
    truetau = TAULIST, lambda = LAMBDALIST, betacens = BETACENSLIST,
    pisetup = PISETUP)
setups$seed <- round(runif(nrow(setups)) * 1e8)

#----
# 1) Load helper functions & libraries
#----
pkgs <- c("tram", "batchtools", "multcomp", "randomForest", "survival", "WeightIt", 
          "concrete", "data.table", "SuperLearner", "gam", "randomForest")
get_packages(pkgs)

generate_data <- function(...) generate_surv(..., RCT = FALSE)

fun <- function(job, N, P, truetau, lambda, betacens, pisetup, seed, ...) {
  d <- generate_data(N = N, P = P, parm = c(truetau = truetau, lambda = lambda, betacens = betacens), 
                     pisetup, seed = seed)
  return(d)
}

if (FALSE){
   d <- generate_data(N = 100L, P = 2L, parm = c(truetau = 0.5, lambda = 0, betacens = 0), seed = 1234L)
   t <- d$y[,1]
   cind <- d$y[,2]
   sf <- survfit(Surv(t) ~ cind)
   plot(sf, lty = 2:1)
   # lower values of betacens --> more censoring!!
   table(cind)
}


#----
# 2) Define extra methods 
#----

fun_coxph_cw <- function(instance, ...) {
  fun_cw(instance, FUN = Coxph, ...)
}

fun_coxph_ipw <- function(instance, ...) {
  fun_ipw(instance, FUN = Coxph) 
}

fun_tmle_super <- function(instance, ...) {
  data.table::setDTthreads(1)

  d <- instance
  d$A <- (0:1)[d$w]
  d$w <- NULL
  d$Y     <- d$y[, "time"]
  d$event <- d$y[, "status"]
  d$y <- NULL

  n <- nrow(d)
  
  #### newly added 
  min_frac <- 0.05

  # latest time at which each arm still has >= min_frac of its subjects at risk
  t_max_arm <- sapply(split(d$Y, d$A), function(y) {
    y <- sort(y)
    y[floor((1 - min_frac) * length(y))]
  })
  t_max <- min(t_max_arm)

  # specify evaluation grid 
  t_grid <- unique(unname(quantile(d$Y[d$event == 1 & d$Y <= t_max],
                                   probs = seq(0.1, 0.9, length.out = 10))))
  n_times <- length(t_grid)

  xnames <- grep("^x", names(d), value = TRUE)
  d <- d[, c("Y", "event", "A", xnames)]   # drop any other columns

  rhs_lin <- paste("A +", paste(xnames, collapse = " + "))
  rhs_spl <- paste("A +", paste0("pspline(", xnames, ", theta = 0.05)", collapse = " + "))

  model <- list(
    "A" = c("SL.gam"),
    "0" = list("cens1" = as.formula(paste("Surv(Y, event == 0) ~", rhs_lin)),
               "cens2" = as.formula(paste("Surv(Y, event == 0) ~", rhs_spl)),
               "cens3" = "coxnet"),
    "1" = list("haz1"  = as.formula(paste("Surv(Y, event == 1) ~", rhs_lin)),
               "haz2"  = as.formula(paste("Surv(Y, event == 1) ~", rhs_spl)),
               "haz3"  = "coxnet")
  )

  args <- formatArguments(
    DataTable    = d,
    EventTime    = "Y",
    EventType    = "event",
    Treatment    = "A",
    MaxUpdateIter = 100L,     # Default is 500L
    TargetTime   = t_grid,
    #MinNuisance  = 0.05,
    TargetEvent  = 1,
    Intervention = makeITT(),
    CVArg        = list(V = 5),
    Model        = model,
    ReturnModels  = FALSE,        # don't store fitted models → big memory saving
    Verbose       = FALSE,        # less log output per job
    RenameCovs   = FALSE      # keep the name "W" so the formulas work
  )
  est <- doConcrete(args)
  a1 <- names(est)[1]
  a0 <- names(est)[2]
  out  <- data.frame(getOutput(est, Estimand = "Risk", Simultaneous = FALSE))
  risk <- out[out$Estimator == "tmle" & out$Event == 1, ]

  # survtmle estimates cumulative incidence not survival
  # So we have to compute 1 - their estimate
  s1_vec <- 1 - risk[risk$Intervention == a1, "Pt.Est"]
  s0_vec <- 1 - risk[risk$Intervention == a0, "Pt.Est"]

  # Extract influence curves for S_a(t)
  ic_matrix <- function(a) {
    ic <- as.data.frame(est[[a]]$IC)[c("ID", "Time", "IC")]
    reshape(ic[order(ic$Time, ic$ID), ], 
            idvar = "ID", timevar = "Time", direction = "wide")[-1]
  }
  ic_s1_mat <- -ic_matrix(a1)
  ic_s0_mat <- -ic_matrix(a0)
  stopifnot(ncol(ic_s1_mat) == n_times, nrow(ic_s1_mat) == n)

  # theta(t) = log(log(S_1(t)) / log(S_0(t)))
  theta_vec <- log(log(s1_vec) / log(s0_vec))

  # Delta method:
  # d/dS [log(-log(S))] = 1 / (S * log(S))
  grad_s1 <-  1 / (s1_vec * log(s1_vec))
  grad_s0 <- -1 / (s0_vec * log(s0_vec))
                
  ic_theta_mat <- as.matrix(ic_s1_mat * rep(grad_s1, each = nrow(ic_s1_mat)) +
                            ic_s0_mat * rep(grad_s0, each = nrow(ic_s0_mat))
  )

  # Asymptotic variance: sigma^2(t) = P_n (D_theta^*(t))^2
  sigma2_vec <- colMeans(ic_theta_mat^2)

  # Inverse-variance weighting: w(t) = (1 / sigma^2(t)) / sum(1 / sigma^2)
  w <- (1 / sigma2_vec) / sum(1 / sigma2_vec)

  # Pooled influence curve: D_Theta^* = sum_t w(t) * D_theta^*(t)
  theta_pool <- sum(w * theta_vec)
  ic_pool <- as.vector(ic_theta_mat %*% w)
  se_pool <- sqrt(var(ic_pool) / n)

  # 95% Confidence Interval for Theta
  ci <- theta_pool + c(-1.96, 1.96) * se_pool
  
  out <- list(tau = theta_pool, 
       se = se_pool, 
       lambda = NA, 
       wald = ci, 
       pvalue = NA
  )

  rm(est, args, d, ic_pool, ic_theta_mat, ic_s1_mat, ic_s0_mat)
  gc()
  return(out)

}

methods <- list("coxph_w" = fun_coxph_w,
                "coxph_cw" = fun_coxph_cw,
                "coxph_ipw" = fun_coxph_ipw,
                "coxph_wx" = fun_coxph_wx,
                "mmlt_coxph" = fun_mmlt_coxph,
                "tmle_super" = fun_tmle_super)


if (TESTONLY) {
   d <- fun(1, 300, 2, truetau = 0.5, lambda = 0.5, betacens = qlogis(.5), pisetup = "D", seed = 1)
   print(lapply(methods, function(f) f(d)))
} else {
   source("../../../run_experiments.R")
}

