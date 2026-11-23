############ CODE IS BASED ON the code underlying 
#### Source: https://github.com/rje42/causl/blob/main/vignettes/Comparison.Rmd
# Packages -----
# remotes::install_github("rje42/causl")
library(causl)
library(survey)
#library(dplyr)
library(tram)


# Setup -----
set.seed(234)

forms <- list(L ~ A0, 
              list(A0 ~ 1, A1 ~ A0*L),
              Y ~ A0*A1, 
              ~ A0)
fam <- list(3,c(5,5),1,1)
pars <- list(A0 = list(beta = 0),
             L = list(beta = c(0.3,-0.2), phi=1),
             A1 = list(beta = c(-0.3,0.4,0.3,0)),
             Y = list(beta = c(-0.5,0.2,0.3,0), phi=1),
             cop = list(beta = c(1,0.5)))

n <- 250
if (TESTONLY) {
  N <- 1
} else {
  N <- 1000
}

out <- matrix(NA, N, 4)
colnames(out) <- c("lm", "ipw", "mle", "nami")
cf_out <- out
se_out <- out
parm <- "A1"

# Run study ----
for (i in seq_len(N)) {
  print(i)
  dat <- causalSamp(n, formulas = forms, pars = pars, family = fam)
  
  ## get naive estimates
  lm_or <- summary(svyglm(Y ~ A0*A1, design=svydesign(~1, weights = rep(1,nrow(dat)), data=dat)))
  
  cf_out[i,"lm"] <- lm_or$coef[parm, 1]
  se_out[i, "lm"] <- lm_or$coef[parm, 2]
  
  ## get weights for IPW
  glmA1 <- glm(A1 ~ A0*L, family=binomial, data=dat)
  tmp <- fitted(glmA1)
  wts <- dat$A1/tmp + (1-dat$A1)/(1-tmp)
  
  ## get IPW estimates
  lm_ipw <- summary(svyglm(Y ~ A0*A1, design=svydesign(~1, weights=wts, data=dat)))
  cf_out[i,"ipw"] <- lm_ipw$coef[parm,1]
  se_out[i,"ipw"] <- lm_ipw$coef[parm,2]
  
  ## get MLEs
  tmp <- fit_causl(dat, formulas = forms[-2], family = fam[-2])
  cf_out[i,"mle"] <- tmp$pars$Y$beta[parm]
  se_out[i,"mle"] <- tmp$pars$Y$beta_sandwich[parm]
  
  ## get mmlt 
  dat$A0 <- as.factor(dat$A0)
  m0 <- Lm(Y ~ A1, data = dat) 
  mL <- BoxCox(L ~ 1, data = dat)
  m1 <- Polr(A0 ~ 1, data = dat)
  m <- Mmlt(mL, m1, m0, data = dat)
  scalem <- 1/coef(m, with_baseline = TRUE)["Y.Y"]
  parnam <- paste0("Y.", parm)
  cf_out[i, "nami"] <- coef(m)[parnam] * scalem 
  se_out[i, "nami"] <- sqrt(diag(vcov(m))[parnam]) ### Cohen's d, nicht ATE
}

# Save results ----
save(cf_out, se_out, file = paste0("out_se_N_", N, "_n_", n, ".Rda"))
print(cf_out) 
