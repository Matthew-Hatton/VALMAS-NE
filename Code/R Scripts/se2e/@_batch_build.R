## Full build of every model: every decade x forcing x SSP
## Full run of every model: every decade x forcing x SSP
rm(list = ls())

library(tidyverse)
library(MiMeMo.tools)
library(furrr)
library(StrathE2E2)

source("./Code/R Scripts/helper/HelperFunctions.R")

# Do they all build?
build_all(n_workers = 30)

# Do they all run?
run_all(models = "North_Sea",nyears = 50,n_workers = 30) # defaults to the new combinations
