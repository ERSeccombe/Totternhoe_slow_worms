# Open spatially-explicit capture-recapture post-model fit analysis of
# Totternhoe slow worms
# 31.07.2026 Emily Seccombe
# This code analyses open spatially explicit capture-recapture models on slow
# worm capture data provided by Bedfordshire, Cambridgshire and Nottinghamshire
# Wildlife Trust. Specifically, it compares a model with season as predictors
# of phi and f with a model with season + year as predictors of phi and f.
# This is currently used just for testing and is not included in final
# manuscript (see end of Supp.Mat.3)

# 1. Citations ----
# Dataset:
# Copyright Bedfordshire, Cambridgshire and Northamptonshire Wildlife Trust.
#
# Citations for R and packages used: 
# R version 4.5.2 (2025-10-31 ucrt)"
# R Core Team (2025). _R: A Language and Environment for Statistical
# Computing_. R Foundation for Statistical Computing, Vienna, Austria.
# <https://www.R-project.org/>.
#
# opencr:
# Efford, M. G. (2024). openCR: Open population capture-recapture models.
# R package version 2.2.7. https://CRAN.R-project.org/package=openCR/
#


# 2a. Prep: Install packages ----
desired_packages <- c("openCR")

for (pkg in desired_packages) {
  if(!require(pkg, character.only = TRUE)){
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  } else {
    library(pkg, character.only = TRUE)
  }
}

# Load models
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/more_occasions_slow_worms/final_hex_cl_phi_f_model_mask20_200.RData")
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/more_occasions_slow_worms/final_plus_year_cont.RData")

# Fit code comparison
season_fit <- final_hex_cl_phi_f_model_mask20_200$fit
year_cont_fit <- final_plus_year_cont_model$fit

# AIC comparison
aic_comp <- AIC(final_hex_cl_phi_f_model_mask20_200,
                final_plus_year_cont_model)

# Predicted output
pred_season <- predict(final_hex_cl_phi_f_model_mask20_200)
pred_year_cont <- predict(final_plus_year_cont_model)

# Derived output
der_season <- derived(final_hex_cl_phi_f_model_mask20_200)
der_year_cont <- derived(final_plus_year_cont_model)
