# Open spatially-explicit capture-recapture post-model fit analysis of
# Totternhoe slow worms
# 31.07.2026 Emily Seccombe
# This code analyses open spatially explicit capture-recapture models on slow
# worm capture data provided by Bedfordshire, Cambridgshire and Nottinghamshire
# Wildlife Trust
# See README.md file for further details on what this code takes and creates.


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
# dplyr:
# Wickham H, François R, Henry L, Müller K, Vaughan D (2023). _dplyr: A Grammar
# of Data Manipulation_. doi:10.32614/CRAN.package.dplyr
# <https://doi.org/10.32614/CRAN.package.dplyr>, R package version 1.1.4,
# <https://CRAN.R-project.org/package=dplyr>.
# 
# tidyr:
# Wickham H, Vaughan D, Girlich M (2025). _tidyr: Tidy Messy Data_. 
# doi:10.32614/CRAN.package.tidyr <https://doi.org/10.32614/CRAN.package.tidyr>,
# R package version 1.3.2, <https://CRAN.R-project.org/package=tidyr>.
#
# clipr:
# Lincoln M (2026). _clipr: Read and Write from the System Clipboard_. 
# doi:10.32614/CRAN.package.clipr <https://doi.org/10.32614/CRAN.package.clipr>,
# R package version 0.8.1, <https://CRAN.R-project.org/package=clipr>.
#

# 2a. Prep: Install packages ----
desired_packages <- c("openCR", "dplyr", "tidyr", "clipr")

for (pkg in desired_packages) {
  if(!require(pkg, character.only = TRUE)){
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  } else {
    library(pkg, character.only = TRUE)
  }
}
# 2b. Prep: Create output file ----
location_root <- 
  "C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/"

time_date <- as.character(format(Sys.time(), "%Y-%m-%d_%H-%M"))
file_location_final <- paste(location_root,
                             "complete_opencr_model_comparison",
                             sep="")
output_file_final <- paste(file_location_final, time_date, ".txt", sep="")

writeLines(c("Final Slow Worm openCR Model Comparison\n", 
             paste("Generated on:", Sys.time()), 
             "\n-----------------------------------\n"), 
           output_file_final)
options(width=200)

# 3. Compare detection functions ----
load(paste0(location_root, "final_hhn_workspace_CL_simple_mask20_200.RData"))
# This creates final_hhn_cl_simple_model_mask20_200
load(paste0(location_root, "final_hex_workspace_CL_simple_mask20_200.RData"))
# This creates final_hex_cl_simple_model_mask20_200

# 3a. Check fit codes ----
write("
Compare Detection Functions:
  Compare Fit Codes:
      ", output_file_final, append = T)
write("
    HEX Fit output:
    ",  output_file_final, append = T)
hex_fit <- capture.output(final_hex_cl_simple_model_mask20_200$fit)
write(hex_fit, output_file_final, append=T)
write("
      HHN Fit output:
      ",output_file_final, append = T)
hhn_fit <- capture.output(final_hhn_cl_simple_model_mask20_200$fit)
write(hhn_fit, output_file_final, append=T)

# 3b. Compare AIC output from HEX and HHN ----
write("
  Detection function AIC output:
      ", output_file_final, append = T)
dtcn_fn_aic <- capture.output(AIC(final_hhn_cl_simple_model_mask20_200,
                                  final_hex_cl_simple_model_mask20_200))
write(dtcn_fn_aic, output_file_final, append=T)

# Create df to be able to copy to Excel 
dtcn_aic <- AIC(final_hhn_cl_simple_model_mask20_200,
                final_hex_cl_simple_model_mask20_200)

dtcn_fit_aic_df <- bind_rows(
  data.frame(gradients= paste(final_hex_cl_simple_model_mask20_200$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask20_200$fit$code,
             logl=dtcn_aic$logLik[1],
             npar=dtcn_aic$npar[1],
             aic=dtcn_aic$AIC[1],
             daic=dtcn_aic$dAIC[1],
             Dataset = "HEX"),
  data.frame(gradients= paste(final_hhn_cl_simple_model_mask20_200$fit$gradient,
                                          collapse = ", "),
             fit=final_hhn_cl_simple_model_mask20_200$fit$code,
             logl=dtcn_aic$logLik[2],
             npar=dtcn_aic$npar[2],
             aic=dtcn_aic$AIC[2],
             daic=dtcn_aic$dAIC[2],
             Dataset = "HHN")
)

write_clip(dtcn_fit_aic_df)


# 3c. Compare model output ----
pred_hhn <- predict(final_hhn_cl_simple_model_mask20_200)
pred_hex <- predict(final_hex_cl_simple_model_mask20_200)
write("
  Predicted values for detection function models:
      ", output_file_final, append=T)
write("
      Predicted values for HHN:
      ", output_file_final, append=T)
write(capture.output(pred_hhn), output_file_final, append = T)
write("
      Predicted values for HEX:
      ", output_file_final, append=T)
write(capture.output(pred_hex), output_file_final, append = T)

# Create df to be able to copy to Excel 
dtcn_pred_df <- bind_rows(
  data.frame(session= pred_hex$lambda0$session,
             lambda0 = pred_hex$lambda0$estimate,
             lambda0_se = pred_hex$lambda0$SE.estimate,
             phi=pred_hex$phi$estimate,
             phi_se = pred_hex$phi$SE.estimate,
             f=pred_hex$f$estimate,
             f_se = pred_hex$f$SE.estimate,
             sigma=pred_hex$sigma$estimate,
             sigma_se = pred_hex$sigma$SE.estimate,
             Dataset = "HEX"),
  data.frame(session= pred_hhn$lambda0$session,
             lambda0 = pred_hhn$lambda0$estimate,
             lambda0_se = pred_hhn$lambda0$SE.estimate,
             phi=pred_hhn$phi$estimate,
             phi_se=pred_hhn$phi$SE.estimate,
             f=pred_hhn$f$estimate,
             f_se=pred_hhn$f$SE.estimate,
             sigma=pred_hhn$sigma$estimate,
             sigma_se=pred_hhn$sigma$SE.estimate,
             Dataset = "HHN")
)

dtcn_pred_df_wide <- dtcn_pred_df |>
  pivot_wider(
    names_from = Dataset,
    values_from = c(lambda0, lambda0_se, phi, phi_se, f, f_se, sigma, sigma_se),
    names_glue = "{.value}.{Dataset}"
  )
write_clip(dtcn_pred_df_wide)


derived_hhn <- derived(final_hhn_cl_simple_model_mask20_200)
derived_hex <- derived(final_hex_cl_simple_model_mask20_200)
write("
  Derived values for detection function models:
      ", output_file_final, append=T)

write("
      Derived values for HHN:
      ", output_file_final, append=T)
write(capture.output(derived_hhn), output_file_final, append = T)
write("
      Derived values for HEX:
      ", output_file_final, append=T)
write(capture.output(derived_hex), output_file_final, append = T)

# Create df to be able to copy to Excel 
dtcn_der_df <- bind_rows(
  data.frame(time = derived_hex$estimates$time,
             b = derived_hex$estimates$b,
             lambda=derived_hex$estimates$lambda,
             gamma=derived_hex$estimates$gamma,
             D=derived_hex$estimates$D,
             Dataset = "HEX"),
  data.frame(time = derived_hhn$estimates$time,
             b = derived_hhn$estimates$b,
             lambda=derived_hhn$estimates$lambda,
             gamma=derived_hhn$estimates$gamma,
             D=derived_hhn$estimates$D,
             Dataset = "HHN")
)

dtcn_der_df_wide <- dtcn_der_df |>
  pivot_wider(
    names_from = Dataset,
    values_from = c(b, lambda, gamma, D),
    names_glue = "{.value}.{Dataset}"
  )
write_clip(dtcn_der_df_wide)

# Remove models that do not use in subsequent stages 
rm(final_hhn_cl_simple_model_mask20_200)

# 4. Check CL vs full likelihood ----
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_workspace_full_simple_mask20_200.RData")
# This creates final_hex_full_simple_model_mask20_200

# 4a. Compare fit and AIC
write("
Comparison of full vs conditional likelihood
  Full Fit output:
      ",
      output_file_final, append = T)
full_fit <- capture.output(final_hex_full_simple_model_mask20_200$fit)
write(full_fit, output_file_final, append=T)
write("
  CL Fit output:
      ",
      output_file_final, append = T)
write(hex_fit, output_file_final, append=T)

write("
  Full vs CL AIC output:
      ", output_file_final, append = T)
full_cl_aic <- capture.output(AIC(final_hex_cl_simple_model_mask20_200,
                                  final_hex_full_simple_model_mask20_200))
write(full_cl_aic, output_file_final, append=T)


# Create df to be able to copy to Excel 
lik_aic <- AIC(final_hex_cl_simple_model_mask20_200,
               final_hex_full_simple_model_mask20_200)

lik_fit_aic_df <- bind_rows(
  data.frame(gradients= paste(final_hex_cl_simple_model_mask20_200$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask20_200$fit$code,
             logl=lik_aic$logLik[1],
             npar=lik_aic$npar[1],
             aic=lik_aic$AIC[1],
             daic=lik_aic$dAIC[1],
             Dataset = "Simple"),
  data.frame(gradients= paste(final_hex_full_simple_model_mask20_200$fit$gradient,
                              collapse = ", "),
             fit=final_hex_full_simple_model_mask20_200$fit$code,
             logl=lik_aic$logLik[2],
             npar=lik_aic$npar[2],
             aic=lik_aic$AIC[2],
             daic=lik_aic$dAIC[2],
             Dataset = "Full")
)

write_clip(lik_fit_aic_df)

# 4b. Compare predicted values
write("
  Predicted full values:
      ", output_file_final, append = T)
pred_hex_fl <- predict(final_hex_full_simple_model_mask20_200)
write(capture.output(pred_hex_fl), output_file_final, append = T)
write("
  Predicted CL values:
      ", output_file_final, append = T)
write(capture.output(pred_hex), output_file_final, append = T)

# Create df to be able to copy to Excel 
likelihood_pred_df <- bind_rows(
  data.frame(time = pred_hex_fl$lambda0$session,
             lambda0_estimate = pred_hex_fl$lambda0$estimate,
             lambda0_SE = pred_hex_fl$lambda0$SE.estimate,
             phi_estimate = pred_hex_fl$phi$estimate,
             phi_SE = pred_hex_fl$phi$SE.estimate,
             f_estimate = pred_hex_fl$f$estimate,
             f_SE = pred_hex_fl$f$SE.estimate,
             sigma_estimate = pred_hex_fl$sigma$estimate,
             sigma_SE = pred_hex_fl$sigma$SE.estimate,
             likelihood = "Full"),
  data.frame(time = pred_hex$lambda0$session,
             lambda0_estimate = pred_hex$lambda0$estimate,
             lambda0_SE = pred_hex$lambda0$SE.estimate,
             phi_estimate = pred_hex$phi$estimate,
             phi_SE = pred_hex$phi$SE.estimate,
             f_estimate = pred_hex$f$estimate,
             f_SE = pred_hex$f$SE.estimate,
             sigma_estimate = pred_hex$sigma$estimate,
             sigma_SE = pred_hex$sigma$SE.estimate,
             likelihood = "Conditional"))

likelihood_pred_df_wide <- likelihood_pred_df |>
  pivot_wider(
    names_from = likelihood,
    values_from = c(lambda0_estimate, lambda0_SE, phi_estimate, phi_SE,
                    f_estimate, f_SE, sigma_estimate, sigma_SE),
    names_glue = "{.value}.{likelihood}"
  )
write_clip(likelihood_pred_df_wide)

# 4c. Compare derived values
write("
  Derived full values:
      ", output_file_final, append = T)
der_hex_fl <- derived(final_hex_full_simple_model_mask20_200)
write(capture.output(der_hex_fl), output_file_final, append = T)
write("
  Derived CL values:
      ", output_file_final, append = T)
write(capture.output(derived_hex), output_file_final, append = T)

# Create df to be able to copy to Excel 
likelihood_df <- bind_rows(
  data.frame(time = der_hex_fl$estimates$time,
             b = der_hex_fl$estimates$b,
             lambda=der_hex_fl$estimates$lambda,
             gamma=der_hex_fl$estimates$gamma,
             D=der_hex_fl$estimates$D,
             likelihood = "Full"),
  data.frame(time = derived_hex$estimates$time,
             b = derived_hex$estimates$b,
             lambda=derived_hex$estimates$lambda,
             gamma=derived_hex$estimates$gamma,
             D=derived_hex$estimates$D,
             likelihood = "Conditional")
)

likelihood_df_wide <- likelihood_df |>
  pivot_wider(
    names_from = likelihood,
    values_from = c(b, lambda, gamma, D),
    names_glue = "{.value}.{likelihood}"
  )
write_clip(likelihood_df_wide)


# Remove models that do not use in subsequent stages 
rm(final_hex_full_simple_model_mask20_200)

# 5. Test mask spacing and buffers ----
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/capt_hist_workspace_ready_for_modelling_final.RData")
# 5a. Check if masks have at least 1000 points ----
mask_list <- list(
  m10b100 = summary(mask10_100_new),
  m20b100 = summary(mask20_100_new),
  m10b200 = summary(mask10_200_new),
  m20b200 = summary(mask20_200_new),
  m25b200 = summary(mask25_200_new),
  m35b200 = summary(mask35_200_new),
  m40b200 = summary(mask40_200_new),
  m20b300 = summary(mask20_300_new),
  m25b300 = summary(mask25_300_new),
  m35b300 = summary(mask35_300_new),
  m40b300 = summary(mask40_300_new)
)

mask_table <- data.frame(
  nmaskpoints = sapply(mask_list, function(x) x$nmaskpoints),
  call_area_ha = sapply(mask_list, function(x) x$cellarea),
  total_mask_ha = sapply(mask_list, function(x) (x$cellarea * x$nmaskpoints))
)

write_clip(mask_table)

write("
Comparison of masks:
      Mask summaries:
      ", output_file_final, append = T)
write(capture.output(mask_table), output_file_final, append = T)
write("
Masks of 35 or 40 have too few points.
Masks of 10 have >4000 - likely to be more time consuming.
Exclude masks of 10, 35 or 40 for reasons given above (also to avoid memory
and storage issues).
      ", output_file_final, append=T)

# 5b. Compare AIC output of models using different masks ----
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_workspace_cl_simple_mask20_100.RData")
# This creates new_hex_cl_simple_model_mask20_100
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_workspace_CL_simple_mask25_200.RData")
# This creates new_hex_cl_simple_model_mask25_200
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_workspace_cl_simple_mask20_300.RData")
# This creates new_hex_cl_simple_model_mask20_300
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_workspace_cl_simple_mask25_300.RData")
# This creates new_hex_cl_simple_model_mask25_300

write("
      Mask AIC output:
      ", output_file_final, append = T)
mask_aic <- capture.output(AIC(final_hex_cl_simple_model_mask25_200,
                               final_hex_cl_simple_model_mask20_100,
                               final_hex_cl_simple_model_mask20_200,
                               final_hex_cl_simple_model_mask20_300,
                               final_hex_cl_simple_model_mask25_300
))
write(mask_aic, output_file_final, append=T)

write("
      m20b200 (original) output:
      ",
      output_file_final, append = T)
m20b200_og_fit <- capture.output(final_hex_cl_simple_model_mask20_200$fit)
write(m20b200_og_fit, output_file_final, append=T)
write("
      m20b100 output:
      ",
      output_file_final, append = T)
m20b100_fit <- capture.output(final_hex_cl_simple_model_mask20_100$fit)
write(m20b100_fit, output_file_final, append=T)
write("
      m25b200 output:
      ",
      output_file_final, append = T)
m25b200_fit <- capture.output(final_hex_cl_simple_model_mask25_200$fit)
write(m25b200_fit, output_file_final, append=T)
write("
      m20b300 output:
      ",
      output_file_final, append = T)
m20b300_fit <- capture.output(final_hex_cl_simple_model_mask20_300$fit)
write(m20b300_fit, output_file_final, append=T)
write("
      m25b300 output:
      ",
      output_file_final, append = T)
m25b300_fit <- capture.output(final_hex_cl_simple_model_mask25_300$fit)
write(m25b300_fit, output_file_final, append=T)

# Create df to be able to copy to Excel 
mask_aic <- AIC(final_hex_cl_simple_model_mask20_100,
                final_hex_cl_simple_model_mask20_200,
                final_hex_cl_simple_model_mask25_200,
                final_hex_cl_simple_model_mask20_300,
                final_hex_cl_simple_model_mask25_300)

mask_fit_aic_df <- bind_rows(
  data.frame(gradients= paste(final_hex_cl_simple_model_mask20_100$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask20_100$fit$code,
             logl=mask_aic$logLik[1],
             npar=mask_aic$npar[1],
             aic=mask_aic$AIC[1],
             daic=mask_aic$dAIC[1],
             Dataset = "mask20_100"),
  data.frame(gradients= paste(final_hex_cl_simple_model_mask20_200$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask20_200$fit$code,
             logl=mask_aic$logLik[2],
             npar=mask_aic$npar[2],
             aic=mask_aic$AIC[2],
             daic=mask_aic$dAIC[2],
             Dataset = "mask20_200"),
  data.frame(gradients= paste(final_hex_cl_simple_model_mask25_200$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask25_200$fit$code,
             logl=mask_aic$logLik[3],
             npar=mask_aic$npar[3],
             aic=mask_aic$AIC[3],
             daic=mask_aic$dAIC[3],
             Dataset = "mask25_200"),
  data.frame(gradients= paste(final_hex_cl_simple_model_mask20_300$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask20_300$fit$code,
             logl=mask_aic$logLik[4],
             npar=mask_aic$npar[4],
             aic=mask_aic$AIC[4],
             daic=mask_aic$dAIC[4],
             Dataset = "mask20_300"),
  data.frame(gradients= paste(final_hex_cl_simple_model_mask25_300$fit$gradient,
                              collapse = ", "),
             fit=final_hex_cl_simple_model_mask25_300$fit$code,
             logl=mask_aic$logLik[5],
             npar=mask_aic$npar[5],
             aic=mask_aic$AIC[5],
             daic=mask_aic$dAIC[5],
             Dataset = "mask25_300")
)

write_clip(mask_fit_aic_df)

# Remove models that do not use in subsequent stages 
rm(final_hex_cl_simple_model_mask25_200)
rm(final_hex_cl_simple_model_mask20_100)
rm(final_hex_cl_simple_model_mask20_300)
rm(final_hex_cl_simple_model_mask25_300)

# 6. Parameters ----
# We do not load all the different parameter models locally due to memory
# limitations, therefore we import the AIC file that is created by 
# CONFIRMED_openCR_param_comp.R 
load(paste0(location_root, "CONFIRMED_param_AIC.RData"))

# 6a. Model fit outputs and AIC ----

param_fit_aic_df <- param_aic %>%
  select(-"model", -"rank", -"AICc", -"AICwt")

# Get the gradient and fit codes from the model outputs:
param_models_order <- list(
  "final_hex_cl_simple_model_mask20_200", # no parameters
  "final_hex_cl_phi_model_mask20_200", # phi~season
  "final_hex_cl_f_model_mask20_200", # f~season
  "final_hex_cl_lambda0_model_mask20_200", # lambda0~season
  "final_hex_cl_sigma_model_mask20_200", # sigma~season
  "final_hex_cl_sigma_f_model_mask20_200", #sigma~season, f~season
  "final_hex_cl_lambda0_f_model_mask20_200", # lambda0~season, f~season
  "final_hex_cl_phi_f_model_mask20_200", # phi~season, f~season
  "final_hex_cl_phi_sigma_model_mask20_200", # phi~season, sigma~season
  "final_hex_cl_phi_lambda0_model_mask20_200", # phi~season, lambda0~season
  "final_hex_cl_sigma_lambda0_model_mask20_200", # sigma~season, lambda0~season
  "final_hex_cl_f_phi_lambda0_model_mask20_200", 
    # f~season, phi~season, lambda0~season
  "final_hex_cl_phi_sigma_lambda0_model_mask20_200", 
    # phi~season, sigma~season, lambda0~season
  "final_hex_cl_f_sigma_lambda0_model_mask20_200", 
    # f~season, sigma~season, lambda0~season
  "final_hex_cl_phi_sigma_f_model_mask20_200",  
    # phi~season, sigma~season, f~season
  "final_hex_cl_all_model_mask20_200" 
    # phi~season, sigma~season, lambda0~season, f~season
)

codes <- setNames(
  sapply(model_fit_list, \(x) x$code),
  unlist(param_models_order)
)

gradients <- setNames(
  sapply(model_fit_list,
         \(x) paste(format(signif(x$gradient, 3),
                           scientific=TRUE),
                    collapse = ", ")),
  unlist(param_models_order)
)

param_fit_aic_df$code <- codes[rownames(param_fit_aic_df)]
param_fit_aic_df$gradients <- gradients[rownames(param_fit_aic_df)]
write_clip(param_fit_aic_df)

write("
      Parameters AIC and fit output:
      ", output_file_final, append = T)
write(capture.output(param_fit_aic_df), output_file_final, append=T)

# 6b. Load top 5 models
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_cl_phi_f_model_mask20_200.RData")
# final_hex_cl_phi_f_model_mask20_200
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_cl_f_phi_lambda0_model_mask20_200.RData")
# final_hex_cl_f_phi_lambda0_mask20_200
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_cl_phi_model_mask20_200.RData")
# final_hex_cl_phi_model_mask20_200
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_cl_phi_sigma_model_mask20_200.RData")
# final_hex_cl_phi_sigma_model_mask20_200
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/complete_slow_worms/final_hex_cl_phi_lambda0_model_mask20_200.RData")
# final_hex_cl_phi_lambda0_model_mask20_200

# 6c. Write predicted values to table for copying, and to file
pred_phi_f <- predict(final_hex_cl_phi_f_model_mask20_200)
pred_f_phi_lambda0 <- predict(final_hex_cl_f_phi_lambda0_model_mask20_200)
pred_phi <- predict(final_hex_cl_phi_model_mask20_200)
pred_phi_sigma <- predict(final_hex_cl_phi_sigma_model_mask20_200)
pred_phi_lambda0 <- predict(final_hex_cl_phi_lambda0_model_mask20_200)

param_df <- bind_rows(
  data.frame(time = pred_phi_f$lambda0$session,
             lambda0_estimate = pred_phi_f$lambda0$estimate,
             lambda0_SE = pred_phi_f$lambda0$SE.estimate,
             phi_estimate = pred_phi_f$phi$estimate,
             phi_SE = pred_phi_f$phi$SE.estimate,
             f_estimate = pred_phi_f$f$estimate,
             f_SE = pred_phi_f$f$SE.estimate,
             sigma_estimate = pred_phi_f$sigma$estimate,
             sigma_SE = pred_phi_f$sigma$SE.estimate,
             model = "phi_f"),
  data.frame(time = pred_f_phi_lambda0$lambda0$session,
             lambda0_estimate = pred_f_phi_lambda0$lambda0$estimate,
             lambda0_SE = pred_f_phi_lambda0$lambda0$SE.estimate,
             phi_estimate = pred_f_phi_lambda0$phi$estimate,
             phi_SE = pred_f_phi_lambda0$phi$SE.estimate,
             f_estimate = pred_f_phi_lambda0$f$estimate,
             f_SE = pred_f_phi_lambda0$f$SE.estimate,
             sigma_estimate = pred_f_phi_lambda0$sigma$estimate,
             sigma_SE = pred_f_phi_lambda0$sigma$SE.estimate,
             model = "f_phi_lambda0"),
  data.frame(time = pred_phi$lambda0$session,
             lambda0_estimate = pred_phi$lambda0$estimate,
             lambda0_SE = pred_phi$lambda0$SE.estimate,
             phi_estimate = pred_phi$phi$estimate,
             phi_SE = pred_phi$phi$SE.estimate,
             f_estimate = pred_phi$f$estimate,
             f_SE = pred_phi$f$SE.estimate,
             sigma_estimate = pred_phi$sigma$estimate,
             sigma_SE = pred_phi$sigma$SE.estimate,
             model = "phi"),
  data.frame(time = pred_phi_sigma$lambda0$session,
             lambda0_estimate = pred_phi_sigma$lambda0$estimate,
             lambda0_SE = pred_phi_sigma$lambda0$SE.estimate,
             phi_estimate = pred_phi_sigma$phi$estimate,
             phi_SE = pred_phi_sigma$phi$SE.estimate,
             f_estimate = pred_phi_sigma$f$estimate,
             f_SE = pred_phi_sigma$f$SE.estimate,
             sigma_estimate = pred_phi_sigma$sigma$estimate,
             sigma_SE = pred_phi_sigma$sigma$SE.estimate,
             model = "phi_sigma"),
  data.frame(time = pred_phi_lambda0$lambda0$session,
             lambda0_estimate = pred_phi_lambda0$lambda0$estimate,
             lambda0_SE = pred_phi_lambda0$lambda0$SE.estimate,
             phi_estimate = pred_phi_lambda0$phi$estimate,
             phi_SE = pred_phi_lambda0$phi$SE.estimate,
             f_estimate = pred_phi_lambda0$f$estimate,
             f_SE = pred_phi_lambda0$f$SE.estimate,
             sigma_estimate = pred_phi_lambda0$sigma$estimate,
             sigma_SE = pred_phi_lambda0$sigma$SE.estimate,
             model = "phi_lambda0")
)

param_df_wide <- param_df |>
  pivot_wider(
    names_from = model,
    values_from = c(lambda0_estimate, lambda0_SE, phi_estimate, phi_SE,
                    f_estimate, f_SE, sigma_estimate, sigma_SE),
    names_glue = "{.value}.{model}"
  )
write_clip(param_df)
write_clip(param_df_wide)


# Write predicted values to file
write("
      Predicted parameter model values:
      ", output_file_final, append = T)
      
write("
      Predicted values phi f:
      ", output_file_final, append = T)
write(capture.output(pred_phi_f), output_file_final, append = T)

write("
      Predicted values f phi lambda0:
      ", output_file_final, append = T)
write(capture.output(pred_f_phi_lambda0), output_file_final, append = T)

write("
      Predicted values phi:
      ", output_file_final, append = T)
write(capture.output(pred_phi), output_file_final, append = T)

write("
      Predicted values sigma phi:
      ", output_file_final, append = T)
write(capture.output(pred_phi_sigma), output_file_final, append = T)

write("
      Predicted values phi lambda0:
      ", output_file_final, append = T)
write(capture.output(pred_phi_lambda0), output_file_final, append = T)

# 6d. Write derived files to table for copying, and to file
der_phi_f <- derived(final_hex_cl_phi_f_model_mask20_200)
der_f_phi_lambda0 <- derived(final_hex_cl_f_phi_lambda0_model_mask20_200)
der_phi <- derived(final_hex_cl_phi_model_mask20_200)
der_phi_sigma <- derived(final_hex_cl_phi_sigma_model_mask20_200)
der_phi_lambda0 <- derived(final_hex_cl_phi_lambda0_model_mask20_200)

param_der_df <- bind_rows(
  data.frame(time = der_phi_f$estimates$time,
             b = der_phi_f$estimates$b,
             lambda = der_phi_f$estimates$lambda,
             gamma = der_phi_f$estimates$gamma,
             D = der_phi_f$estimates$D,
             model = "phi_f"),
  data.frame(time = der_f_phi_lambda0$estimates$time,
             b = der_f_phi_lambda0$estimates$b,
             lambda = der_f_phi_lambda0$estimates$lambda,
             gamma = der_f_phi_lambda0$estimates$gamma,
             D = der_f_phi_lambda0$estimates$D,
             model = "f_phi_lambda0"),
  data.frame(time = der_phi_sigma$estimates$time,
             b = der_phi_sigma$estimates$b,
             lambda = der_phi_sigma$estimates$lambda,
             gamma = der_phi_sigma$estimates$gamma,
             D = der_phi_sigma$estimates$D,
             model = "phi_sigma"),
  data.frame(time = der_phi$estimates$time,
             b = der_phi$estimates$b,
             lambda = der_phi$estimates$lambda,
             gamma = der_phi$estimates$gamma,
             D = der_phi$estimates$D,
             model = "phi"),
  data.frame(time = der_phi_lambda0$estimates$time,
             b = der_phi_lambda0$estimates$b,
             lambda = der_phi_lambda0$estimates$lambda,
             gamma = der_phi_lambda0$estimates$gamma,
             D = der_phi_lambda0$estimates$D,
             model = "phi_lambda0")
)

param_der_df_wide <- param_der_df |>
  pivot_wider(
    names_from = model,
    values_from = c(b, lambda, gamma, D),
    names_glue = "{.value}.{model}"
  )
write_clip(param_der_df_wide)

# Write derived values to file
write("
      Derived parameter model values:
      ", output_file_final, append = T)
      
write("
      Derived values phi sigma:
      ", output_file_final, append = T)
write(capture.output(der_phi_sigma), output_file_final, append = T)

write("
      Derived values phi:
      ", output_file_final, append = T)
write(capture.output(der_phi), output_file_final, append = T)

write("
      Derived values f phi lambda0:
      ", output_file_final, append = T)
write(capture.output(der_f_phi_lambda0), output_file_final, append = T)

write("
      Derived values f phi:
      ", output_file_final, append = T)
write(capture.output(der_phi_f), output_file_final, append = T)

write("
      Derived values phi lambda0:
      ", output_file_final, append = T)
write(capture.output(der_phi_lambda0), output_file_final, append = T)
