### Simulation code for empirical results in
###
###	(1) Nonparanormal Adjusted Marginal Inference 
###
###	(2) Randomization-Based Nonparanormal Adjusted Marginal Inference
### 
###     (3) Causal Nonparanormal Adjusted Marginal Inference in the Presence of Confounding

(1) Nonparanormal Adjusted Marginal Inference (https://doi.org/10.1093/biomtc/ujag065)
by Susanne Dandl, Torsten Hothorn
The core R file is: 
* `simulation_RCT.R`: the code for the empirical evaluation based on simulation studies

(2) Randomization-Based Nonparanormal Adjusted Marginal Inference 
by Leticia Wuethrich, Mark Baillie, Susanne Dandl
The core R file is:  
* `simulation_RCT_permtest.R`: the code for the empirical evaluation based on simulation studies

(3) Causal Nonparanormal Adjusted Marginal Inference in the Presence of Confounding
by Susanne Dandl, Torsten Hothorn, Elise Dumas
The core R file is: 
* `simulation_observational.R`: the code for the empirical evaluation based on simulation studies

NOTE:  
Since reproducing all experiments of the simulation study takes considerable time, 
per default only a few experiments are conducted when running the respective 
`simulation_[RCT|RCT_permtest|observational].R` files. 
(this can be changed by setting TESTONLY = FALSE in the respective `.R` files).




