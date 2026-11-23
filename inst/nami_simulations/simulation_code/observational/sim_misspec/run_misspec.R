if (TESTONLY) {
    R <- 1
    SL.library <- c("SL.gam")
} else {
    R <- 1000
    SL.library <- c("SL.glm","SL.step","SL.step.interaction","SL.glm.interaction",
                "SL.gam","SL.randomForest","SL.glmnet")
} 

SIMVERSION <- "A" 
source("tmle_experiment.R") 
saveRDS(res, file = "res_tmle_misspec_A.Rds") 

SIMVERSION <- "B" 
source("tmle_experiment.R") 
saveRDS(res, file = "res_tmle_misspec_B.Rds") 

