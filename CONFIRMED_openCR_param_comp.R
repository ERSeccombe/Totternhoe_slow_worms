# Open spatially-explicit capture-recapture preparation of Totternhoe slow worms 
# 2.9.2026 Emily Seccombe
# Parameter Comparison
# This code runs prepares a capture history object in advance of open spatially
# explicit capture-recapture modelling on slow worm capture data provided by
# Bedfordshire, Cambridgeshire and Northamptonshire Wildlife Trust.
# See README.md file for further details on what this code takes and creates.

# 1. Citations ----
# Dataset:
# Copyright Bedfordshire, Cambridgeshire and Northamptonshire Wildlife Trust.
#
# Citations for R and packages used: 
# R version 4.5.2 (2025-10-31 ucrt)"
# R Core Team (2025). _R: A Language and Environment for Statistical
# Computing_. R Foundation for Statistical Computing, Vienna, Austria.
# <https://www.R-project.org/>.
#
# dplyr
# Wickham H, François R, Henry L, Müller K, Vaughan D (2023). _dplyr:
#   A Grammar of Data Manipulation_. doi:10.32614/CRAN.package.dplyr
# <https://doi.org/10.32614/CRAN.package.dplyr>, R package version
# 1.1.4, <https://CRAN.R-project.org/package=dplyr>.
#
# opencr:
# Efford, M. G. (2024). openCR: Open population capture-recapture models.
# R package version 2.2.7. https://CRAN.R-project.org/package=openCR/
#

# 2. Prep ----
# 2a. Install packages ----
desired_packages <- c("openCR", "dplyr")

for (pkg in desired_packages) {
  if(!require(pkg, character.only = TRUE)){
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  } else {
    library(pkg, character.only = TRUE)
  }
}

# 2b. Load models ----
location_root <- "/home/users/mi826415/complete_slow_worms/"
load(paste0(location_root, "final_hex_workspace_CL_simple_mask20_200.RData"))
#final_hex_cl_simple_model_mask20_200
load(paste0(location_root, "final_hex_cl_phi_model_mask20_200.RData"))
# This creates final_hex_cl_phi_model_mask20_200
load(paste0(location_root, "final_hex_cl_f_model_mask20_200.RData"))
# This creates final_hex_cl_f_model_mask20_200
load(paste0(location_root, "final_hex_cl_lambda0_model_mask20_200.RData"))
# This creates final_hex_cl_lambda0_model_mask20_200
load(paste0(location_root, "final_hex_cl_sigma_model_mask20_200.RData"))
# This creates final_hex_cl_sigma_model_mask20_200
load(paste0(location_root, "final_hex_cl_sigma_f_model_mask20_200.RData"))
# This  creates final_hex_cl_sigma_f_model_mask20_200
load(paste0(location_root, "final_hex_cl_lambda0_f_model_mask20_200.RData"))
# This creates final_hex_cl_lambda0_f_model_mask20_200
load(paste0(location_root, "final_hex_cl_phi_f_model_mask20_200.RData"))
# This creates final_hex_cl_phi_f_model_mask20_200
load(paste0(location_root, "final_hex_cl_phi_sigma_model_mask20_200.RData"))
# This creates final_hex_cl_phi_sigma_model_mask20_200
load(paste0(location_root, "final_hex_cl_phi_lambda0_model_mask20_200.RData"))
# This creates final_hex_cl_phi_lambda0_model_mask20_200
load(paste0(location_root, "final_hex_cl_f_phi_lambda0_model_mask20_200.RData"))
# This creates final_hex_cl_f_phi_lambda0_model_mask20_200
load(paste0(location_root,
            "final_hex_cl_phi_sigma_lambda0_model_mask20_200.RData"))
# This creates final_hex_cl_phi_sigma_lambda0_model_mask20_200
load(paste0(location_root,
            "final_hex_cl_f_sigma_lambda0_model_mask20_200.RData"))
# This creates final_hex_cl_f_sigma_lambda0_model_mask20_200
load(paste0(location_root,
            "final_hex_cl_sigma_lambda0_model_mask20_200.RData"))
# This creates final_hex_cl_sigma_lambda0_model_mask20_200
load(paste0(location_root, "final_hex_cl_phi_sigma_f_model_mask20_200.RData"))
# This creates final_hex_cl_phi_sigma_f_model_mask20_200
load(paste0(location_root, "final_hex_workspace_CL_all_mask20_200.RData"))
# This creates final_hex_cl_all_model_mask20_200

# 2c. Set output file ----
time_date <- as.character(format(Sys.time(), "%Y-%m-%d_%H-%M"))
file_location_final <- paste(location_root,
                             "CONFIRMED_final_opencr_postmodel_param_aic",
                             sep="")
output_file_final <- paste(file_location_final, time_date, ".txt", sep="")

writeLines(
  c("AIC comparison of slow Worm openCR models with different parameters\n", 
             paste("Generated on:", Sys.time()), 
             "\n-----------------------------------\n"), 
           output_file_final
  )
options(width=200)

# 3. Generate model AIC, fit and summary information ----
write("
      Parameters AIC output:
      ", output_file_final, append = T)
param_aic <- AIC(
  final_hex_cl_simple_model_mask20_200, # no parameters
  final_hex_cl_phi_model_mask20_200, # phi~season 6c
  final_hex_cl_f_model_mask20_200, # f~season 6b
  final_hex_cl_lambda0_model_mask20_200, # lambda0~season 6d
  final_hex_cl_sigma_model_mask20_200, # sigma~season 6e
  final_hex_cl_sigma_f_model_mask20_200, #sigma~season, f~season 6h
  final_hex_cl_lambda0_f_model_mask20_200, # lambda0~season, f~season 6g
  final_hex_cl_phi_f_model_mask20_200, # phi~season, f~season 6f
  final_hex_cl_phi_sigma_model_mask20_200, # phi~season, sigma~season 6k
  final_hex_cl_phi_lambda0_model_mask20_200, # phi~season, lambda0~season 6j
  final_hex_cl_sigma_lambda0_model_mask20_200, # sigma~season, lambda0~season 6i
  final_hex_cl_f_phi_lambda0_model_mask20_200, 
    # f~season, phi~season, lambda0~season 6o
  final_hex_cl_phi_sigma_lambda0_model_mask20_200, 
    # phi~season, sigma~season, lambda0~season 6m
  final_hex_cl_f_sigma_lambda0_model_mask20_200, 
    # f~season, sigma~season, lambda0~season 6n
  final_hex_cl_phi_sigma_f_model_mask20_200,  
    # phi~season, sigma~season, f~season 6l
  final_hex_cl_all_model_mask20_200 
    # phi~season, sigma~season, lambda0~season, f~season 6a
)
write(capture.output(param_aic), output_file_final, append=T)

param_models <- list(
  final_hex_cl_simple_model_mask20_200, # no parameters
  final_hex_cl_phi_model_mask20_200, # phi~season
  final_hex_cl_f_model_mask20_200, # f~season
  final_hex_cl_lambda0_model_mask20_200, # lambda0~season
  final_hex_cl_sigma_model_mask20_200, # sigma~season
  final_hex_cl_sigma_f_model_mask20_200, #sigma~season, f~season
  final_hex_cl_lambda0_f_model_mask20_200, # lambda0~season, f~season
  final_hex_cl_phi_f_model_mask20_200, # phi~season, f~season
  final_hex_cl_phi_sigma_model_mask20_200, # phi~season, sigma~season
  final_hex_cl_phi_lambda0_model_mask20_200, # phi~season, lambda0~season
  final_hex_cl_sigma_lambda0_model_mask20_200, # sigma~season, lambda0~season
  final_hex_cl_f_phi_lambda0_model_mask20_200, 
    # f~season, phi~season, lambda0~season
  final_hex_cl_phi_sigma_lambda0_model_mask20_200,
    # phi~season, sigma~season, lambda0~season
  final_hex_cl_f_sigma_lambda0_model_mask20_200, 
    # f~season, sigma~season, lambda0~season
  final_hex_cl_phi_sigma_f_model_mask20_200,  
    # phi~season, sigma~season, f~season
  final_hex_cl_all_model_mask20_200 
    # phi~season, sigma~season, lambda0~season, f~season
)

for (model in param_models){
  model_summary <- capture.output(summary(model))
  write(model_summary, output_file_final, append=T)
  model_fit <- capture.output(model$fit)
  write(model_fit, output_file_final, append=T)
}

model_fit_list <- list()
model_summary_list <- list()
for (model in param_models){
  model_fit_list <- append(model_fit_list, list(model$fit))
  model_summary <- summary(model)
  model_summary_list <- append(model_summary_list, list(model_summary))
}

# 4. Save AIC, fit and summary information to RData file----
save(param_aic,
     model_fit_list,
     model_summary_list,
     file="CONFIRMED_param_AIC.RData")
