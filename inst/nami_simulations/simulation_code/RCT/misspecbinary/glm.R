
library("tram")
library("speff2trial")
library("multcomp")
library("tmle")

set.seed(290875)

if (TESTONLY) {
    REPL <- 1L
} else {
    REPL <- 10000L
}
N <- 161
# tau <- .5
w <- gl(2, N)
eta <- 1 
theta <- c(1, 4)

p <- cf <- matrix(0, ncol = 6, nrow = REPL)
colnames(p) <- colnames(cf) <- c("NAMI", "MI", "LTM", "YSTD", "TMLEGLM", "TMLE")
### CL: 10.1093/biomet/asad045

for (i in 1:nrow(p)) {

print(i)

X <- rnorm(length(w))
lp <- c(0, tau)[w] + X^2

U <- runif(length(w))
Y <- factor(rbinom(length(w), prob = plogis(lp), size = 1))

tryCatch({
    summary(m <- Polr(Y ~ w + X))
    p[i,"LTM"] <- summary(m)$test$test$pvalues["w2"]
    cf[i, "LTM"] <- coef(m)["w2"]
}, error = function(e) NULL)

tryCatch({
    cf[i, "MI"] <- coef(mYw <- Polr(Y ~ w))
    p[i, "MI"] <- summary(mYw)$p.value
}, error = function(e) NULL)

tryCatch({
    mX <- BoxCox(X ~ 1)
    cf[i, "NAMI"] <- coef(mmYw <- Mmlt(mYw, mX))["Y.w2"]
    cc <- glht(mmYw, linfct = "Y.w2 = 0", coef. = function(x) coef(x, fixed = FALSE))
    p[i, "NAMI"] <- summary(cc)$test$pvalues
}, error = function(e) NULL)

d <- data.frame(Y01 = (0:1)[Y], w01 = (0:1)[w], X = X)
fm <- Y01 ~ X
tryCatch({
    m <- speff(fm, data = d, trt.id = "w01", endpoint = "dichotomous")
    tauhat <- m$coef["Speff","Treat Effect"]
    se <- sqrt(m$varbeta)["Speff"]
    cf[i, "YSTD"] <- tauhat
    p[i, "YSTD"] <- 2 * pnorm(abs(tauhat / se), lower = FALSE)
}, error = function(e) NULL)

tryCatch({
    tmglm <- tmle(Y = d$Y01, A = d$w01, W = data.frame(X = d$X), family = "binomial",
          Qform = "Y ~ A + X", g1W = rep(0.5, nrow(d)))
    mres <- tmglm$estimate$OR
    cf[i, "TMLEGLM"] <- mres$log.psi
    p[i, "TMLEGLM"] <- mres$pvalue
}, error = function(e) NULL)

tryCatch({
    tm <- tmle(Y = d$Y01, A = d$w01, W = data.frame(d$X), family = "binomial",
          Q.SL.library="SL.xgboost", g1W = rep(0.5, nrow(d)))
    mres <- tm$estimate$OR
    cf[i, "TMLE"] <- mres$log.psi
    p[i, "TMLE"] <- mres$pvalue
}, error = function(e) NULL)

}

layout(matrix(1:2, nrow = 1))
boxplot(p)
boxplot(cf)
colMeans(p < .05)
