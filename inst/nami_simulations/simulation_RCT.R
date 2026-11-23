# Per default a test setup is run
# Behavior can be changed by setting the following to FALSE
TESTONLY <- TRUE

## All required packages available? 
pkgs <- c("tram", "multcomp", "speff2trial", "tmle", 
"survival", "RobinCar", "speff2trial", "xgboost", "batchtools")
rpkgs <- sapply(pkgs, require, character.only = TRUE)
if (!all(rpkgs)) sapply(pkgs[!rpkgs], install.packages)
rpkgs <- sapply(pkgs, require, character.only = TRUE)
if (!all(rpkgs)) stop("could not attach all required packages")

## Continuous
source("simulation_code/RCT/continuous/experiments.R", chdir = TRUE)

## Binary 
source("simulation_code/RCT/binary/experiments.R", chdir = TRUE)

## Survival
source("simulation_code/RCT/survival/experiments.R", chdir = TRUE)

## Misspecified marginal model survival 
source("simulation_code/RCT/misspec/misspec.R", chdir = TRUE) 

## Misspecified copula binary 
source("simulation_code/RCT/misspecbinary/misspecbinary.R", chdir = TRUE) 
