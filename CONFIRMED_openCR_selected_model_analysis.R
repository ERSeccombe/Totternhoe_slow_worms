# Open spatially-explicit capture-recapture post-model selection - Totternhoe
# slow worms
# 2.9.2026 Emily Seccombe
# This code analyses the selected openCR model on slow worm capture data 
# provided by Bedfordshire, Cambridgshire and Nottinghamshire Wildlife Trust
# See README.md file for further details on what this code takes and creates.


# 1. Citations ----
# Dataset:
# Copyright Bedfordshire, Cambridgshire and Nottinghamshire Wildlife Trust.
#
# Citations for R and packages used: 
# R version 4.5.2 (2025-10-31 ucrt)"
# R Core Team (2025). _R: A Language and Environment for Statistical
# Computing_. R Foundation for Statistical Computing, Vienna, Austria.
# <https://www.R-project.org/>.
#
# sf:
# Pebesma, E., & Bivand, R. (2023). Spatial Data Science: With Applications in
# R. Chapman and # Hall/CRC. https://doi.org/10.1201/9780429459016
# 
# Pebesma, E., 2018. Simple Features for R: Standardized Support for Spatial
# Vector Data. The R # Journal 10 (1), 439-446, 
# https://doi.org/10.32614/RJ-2018-009
# 
# prettymapr:
# Dunnington D (2024). _prettymapr: Scale Bar, North Arrow, and Pretty Margins
# in R_. doi:10.32614/CRAN.package.prettymapr
# <https://doi.org/10.32614/CRAN.package.prettymapr>, R package version 0.2.5,
# <https://CRAN.R-project.org/package=prettymapr>.
#
# opencr:
# Efford, M. G. (2024). openCR: Open population capture-recapture models.
# R package version 2.2.7. https://CRAN.R-project.org/package=openCR/
#
# dplyr
# Wickham H, François R, Henry L, Müller K, Vaughan D (2023). _dplyr:
#   A Grammar of Data Manipulation_. doi:10.32614/CRAN.package.dplyr
# <https://doi.org/10.32614/CRAN.package.dplyr>, R package version
# 1.1.4, <https://CRAN.R-project.org/package=dplyr>.
#
# clipr:
# Lincoln M (2026). _clipr: Read and Write from the System Clipboard_. 
# doi:10.32614/CRAN.package.clipr <https://doi.org/10.32614/CRAN.package.clipr>,
# R package version 0.8.1, <https://CRAN.R-project.org/package=clipr>.
# 
# ggplot2:
# H. Wickham. ggplot2: Elegant Graphics for Data Analysis. Springer-Verlag New 
# York, 2016.
# 
# patchwork:
# Pedersen T (2025). _patchwork: The Composer of Plots_. 
# doi:10.32614/CRAN.package.patchwork 
# <https://doi.org/10.32614/CRAN.package.patchwork>, R package
# version 1.3.2, <https://CRAN.R-project.org/package=patchwork>.
# 
# lmtest:
# Achim Zeileis, Torsten Hothorn (2002). Diagnostic Checking in Regression 
# Relationships. R News 2(3), 7-10. URL https://CRAN.R-project.org/doc/Rnews/
#   
  
# 2a. Prep: Install packages ----
desired_packages <- c("sf", "prettymapr", "openCR", "dplyr",
                      "clipr", "ggplot2", "patchwork", "lmtest")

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
  "C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/more_occasions_slow_worms/"
time_date_selection <- as.character(format(Sys.time(), "%Y-%m-%d_%H-%M"))
file_location_final_selection <- paste(location_root,
                                       "CONFIRMED_selected_model_analysis",
                                       sep="")
output_file_final_selection <- paste(file_location_final_selection,
                                     time_date_selection, ".txt", sep="")

writeLines(c("CONFIRMED Analysis of selected openCR model\n", 
             paste("Generated on:", Sys.time()), 
             "\n-----------------------------------\n"), 
           output_file_final_selection)
options(width=200)

# 2c. Prep: Define functions ----
add_prefix <- function(df, string) {
  names(df)[names(df) != "session"] <-
    paste0(string, names(df)[names(df) != "session"])
  df
}
swap_session_for_index <- function(df) {
  df$session <- as.factor(seq_len(nrow(df)))
  df
}

# 2d. Prep: Load selected model ----
load("C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/more_occasions_slow_worms/final_hex_cl_phi_f_model_mask20_200.RData")
# This creates final_hex_cl_phi_f_model_mask20_200 

# 3. Report output of chosen model ----
chosen_model <- final_hex_cl_phi_f_model_mask20_200

# Report model summary, derived estimates and predicted estimates
write(capture.output(summary(chosen_model)),
      output_file_final_selection,
      append = T) 
chosen_model_pred <- predict(chosen_model)
chosen_model_der <- derived(chosen_model)
write("
  Selected model derived estimates:
      ", output_file_final_selection, append = T)
write(capture.output(print(chosen_model_der, legend = TRUE)),
      output_file_final_selection,
      append = T) 
write("
  Selected model predicted estimates:
      ", output_file_final_selection, append = T)
write(capture.output(chosen_model_pred),
      output_file_final_selection,
      append = T) 

# Plot detection function using lambda0 and sigma estimates
distance_steps <- seq(0, 100, by=0.1)
sigma_est <- chosen_model_pred[[4]]$estimate[[4]]
# Lambda0 is the number of encounters of animal X expected when distance from 
# its AC to the detector is 0
lam0_est <- chosen_model_pred[[1]]$estimate[[1]]
# Lambda is the number of encounters of animal X expected when distance from 
# its AC to the detector increases
lam <- lam0_est * exp(-distance_steps / sigma_est)
plot(distance_steps,
     lam,
     type="l", #Plot line
     xlab="Distance (m)",
     ylab = "Encounter rate")

# Create dataframe of predicted and derived values
chosen_model_der_est <- chosen_model_der$estimates
chosen_model_der_est <- add_prefix(chosen_model_der_est, "der_")

chosen_model_pred <- lapply(chosen_model_pred, add_prefix, "pred_")
chosen_model_pred <- lapply(chosen_model_pred, swap_session_for_index)

chosen_model_pred$phi <- add_prefix(chosen_model_pred$phi, "phi_")
chosen_model_pred$lambda0 <- add_prefix(chosen_model_pred$lambda0, "lambda0_")
chosen_model_pred$sigma <- add_prefix(chosen_model_pred$sigma, "sigma_")
chosen_model_pred$f <- add_prefix(chosen_model_pred$f, "f_")

chosen_model_combined <- left_join(chosen_model_der_est,
                                   chosen_model_pred$phi,
                                   by ="session")
chosen_model_combined <- left_join(chosen_model_combined,
                                   chosen_model_pred$lambda0,
                                   by ="session")
chosen_model_combined <- left_join(chosen_model_combined,
                                   chosen_model_pred$sigma,
                                   by ="session")
chosen_model_combined <- left_join(chosen_model_combined,
                                   chosen_model_pred$f,
                                   by ="session")


# Copy version with NA as string rather than empty:
chosen_model_combined_nas <- chosen_model_combined
chosen_model_combined_nas[is.na(chosen_model_combined_nas)] <- "NA"

write_clip(chosen_model_combined_nas)

# 4. Plot predicted values ----
# Plot phi by season:
phi_plot <- ggplot(chosen_model_combined,
                   aes(x = der_season,
                       y = phi_pred_estimate,
                       colour = factor(der_season))) +
  geom_point()+
  geom_errorbar(aes(ymin = phi_pred_lcl, ymax = phi_pred_ucl)) +
  labs(x= NULL,
       y = paste0("Survival (", "\u03D5", ")"),
       title = "C)",
       colour="Season") +
  coord_cartesian(ylim = c(0, 1))

# Plot lambda0 (without y 0-1 because of small size of SE)
lambda0_plot_no_y_scaling <- ggplot(chosen_model_combined,
                       aes(x = der_stratum,
                           y = lambda0_pred_estimate)) +
  geom_point()+
  geom_errorbar(aes(ymin = lambda0_pred_lcl, ymax = lambda0_pred_ucl)) +
  labs(x = NULL,
       y = expression("Baseline detection (" * lambda[0] * ")"),
       title = "B)")  + theme(
         axis.text.x = element_blank(),
         axis.ticks.x = element_blank()
       )  + coord_cartesian(ylim = c(0, 0.05))


# Plot f by season:
f_plot <- ggplot(chosen_model_combined,
                 aes(x = der_season,
                     y = f_pred_estimate,
                     colour = factor(der_season))) +
  geom_point()+
  geom_errorbar(aes(ymin = f_pred_lcl, ymax = f_pred_ucl)) +
  labs(x=NULL,
       y = "Recruitment (f)",
       title = "D)",
       colour = "Season") +
  coord_cartesian(ylim = c(0, 1))

# Plot sigma:
sigma_plot <- ggplot(chosen_model_combined,
                     aes(x = der_stratum,
                         y = sigma_pred_estimate
                         )) +
  geom_point()+
  geom_errorbar(aes(ymin = sigma_pred_lcl, ymax = sigma_pred_ucl)) +
  labs(x= NULL,
       y = expression("Detection function scale (" * sigma * ")"),
       title = "A)") +
  ylim(5,10) + theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )


# Plot phi by season as plot A):
phi_plot <- ggplot(chosen_model_combined,
                   aes(x = der_season,
                       y = phi_pred_estimate,
                       colour = factor(der_season))) +
  geom_point()+
  geom_errorbar(aes(ymin = phi_pred_lcl, ymax = phi_pred_ucl)) +
  labs(x= NULL,
       y = paste0("Survival (", "\u03D5", ")"),
       title = "A)",
       colour="Season") +
  coord_cartesian(ylim = c(0, 1))

# Plot f by season as plot B):
f_plot <- ggplot(chosen_model_combined,
                 aes(x = der_season,
                     y = f_pred_estimate,
                     colour = factor(der_season))) +
  geom_point()+
  geom_errorbar(aes(ymin = f_pred_lcl, ymax = f_pred_ucl)) +
  labs(x=NULL,
       y = "Recruitment (f)",
       title = "B)",
       colour = "Season") +
  coord_cartesian(ylim = c(0, 1))

# Create 2x1 plot of phi and f and save to file
size <- dev.size()
png("complete_phi_f.png",
    width = size[1], height = size[2], units= "in", res=300)
(phi_plot + f_plot) +
  plot_layout(guides = "collect") &
  theme(legend.position="bottom")
dev.off()

# Create 2x2 plot of sigma, baseline detection, phi and f
(sigma_plot + lambda0_plot_no_y_scaling) / (phi_plot + f_plot) +
  plot_layout(guides = "collect") &
  theme(legend.position="bottom")

# 5. Plot derived values ----
# Plot gamma over time, coloured by season:
gamma_plot <- ggplot(chosen_model_combined,
                     aes(x = der_time,
                         y = der_gamma,
                         colour = factor(der_season))) +
  geom_point(size = 2)+
  labs(x = "Year",
       y = expression("Seniority (" * gamma * ")"),
       title = "C)",
       colour = "Season") +
  theme(panel.grid.minor.x = element_blank())+
  ylim(0,1)+
  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  )

# Plot density over time, coloured by season:
density_plot <- ggplot(chosen_model_combined,
                       aes(x = der_time,
                           y = der_D,
                           colour = der_season)) +
  geom_point(size = 2)+
  labs(x = "Year",
       y = "Density (D, animals per ha)",
       title = "A)",
       colour = "Season") +
  theme(panel.grid.minor.x = element_blank())+
  ylim(0,120)+
  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  )

# Plot lambda over time, coloured by season:
lambda_plot <- ggplot(chosen_model_combined,
                      aes(x = der_time,
                          y = der_lambda,
                          colour = der_season)) +
  geom_point(size = 2)+
  labs(x = "Year",
       y = expression("Growth rate (" * lambda * ")"),
       title = "D)",
       colour = "Season")+
  theme(panel.grid.minor.x = element_blank())+
  ylim(0,2)+
  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  )


# Plot b over time, coloured by season:
b_plot <- ggplot(chosen_model_combined,
                 aes(x = der_time,
                     y = der_b,
                     colour = der_season)) +
  geom_point(size = 2)+
  labs(x = "Year",
       y = "Entry probability (b)",
       title = "B)",
       colour = "Season")+
  theme(panel.grid.minor.x = element_blank())+
  ylim(0,1)+
  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  )

# Create 2x2 plot of density, b, gamma and lambda and save to file
der_plot <- (density_plot + b_plot) / (gamma_plot + lambda_plot) +
  plot_layout(guides = "collect") &
  theme(legend.position="bottom")
size <- dev.size()
png("complete_der_plots.png",
    width = size[1], height = size[2], units= "in", res=300)
der_plot
dev.off()


# 6. Model density over time ----
density_lm <- lm(der_D ~ der_time,
                 data = chosen_model_combined)
lm_summ <- summary(density_lm)
write_clip(capture.output(lm_summ))
write("
  Linear model summary:
      ", output_file_final_selection, append = T)
write(capture.output(lm_summ),
      output_file_final_selection,
      append = T) 

density_qm <- lm(der_D ~ poly(der_time, 2),
                 data = chosen_model_combined)
qm_summ <- summary(density_qm)
write_clip(capture.output(qm_summ))
write("
  Quadratic model summary:
      ", output_file_final_selection, append = T)
write(capture.output(qm_summ),
      output_file_final_selection,
      append = T) 

# Compare AIC of linear and quadratic models
AIC_lm_qm <- AIC(density_lm, density_qm)
write("
  AIC comparison of Linear and Quadratic models:
      ", output_file_final_selection, append = T)
write(capture.output(AIC_lm_qm), output_file_final_selection, append = T)
write_clip(AIC_lm_qm)

anova_lm_qm <- anova(density_lm, density_qm)
write("
  ANOVA comparison of Linear and Quadratic models:
      ", output_file_final_selection, append = T)
write(capture.output(anova_lm_qm),
      output_file_final_selection,
      append = T)
write_clip(anova_lm_qm)


# 7. Plot time-density models ----
# Plot both a quadratic and linear model in one plot
density_qm_lm_plot <- ggplot(chosen_model_combined,
                             aes(der_time, der_D)) +
  geom_smooth(aes(linetype = "Quadratic"),
              color = "#7CAE00",
              fill = "#D9EFB3",
              method = "lm",
              formula = y ~ x + I(x^2),
              se = TRUE,
              alpha=0.5) +
  geom_smooth(aes(linetype = "Linear"),
              color = "#C77CFF",
              fill = "#E9D5FF",
              method = "lm",
              formula = y ~ x,
              se = TRUE,
              alpha=0.5) +
  geom_point(aes(color = der_season), size = 3) + 
  labs(x = "Year",
       y = "Density (animals per ha)",
       colour = "Season",
       linetype = "Model") +
  coord_cartesian(ylim = c(0, 120))+
  theme_minimal()+
  scale_color_manual(values = c("spring" = "#00BFC4", "autumn" = "#F8766D"))+
  scale_linetype_manual(values = c("Linear" = "solid", "Quadratic" = "solid"))+
  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  ) +
  theme(panel.grid.minor.x = element_blank())

density_qm_lm_plot

# Plot just the linear model for subsequent use in a 1x2 grid
density_lm_plot <- ggplot(chosen_model_combined,
                             aes(der_time, der_D)) +
  geom_smooth(aes(linetype = "Linear, with 95% CIs"),
              color = "#C77CFF",
              fill = "#E9D5FF",
              method = "lm",
              formula = y ~ x,
              se = TRUE,
              alpha=0.5) +
  geom_point(aes(color = der_season), size = 3) + 
  labs(x = NULL,
       y = "Density (animals per ha)",
       colour = "Season",
       title = "A)",
       linetype = "Model") +
  coord_cartesian(ylim = c(0, 120))+
  theme_minimal()+
  scale_color_manual(values = c("spring" = "#00BFC4", "autumn" = "#F8766D"),
                     drop = F)+
  scale_linetype_manual(
    name = "Model",
    limits = c("Linear, with 95% CIs"),
    values = c(
      "Linear, with 95% CIs" = "solid"
    )
  )+  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  ) +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "bottom") +
  guides(
    colour = guide_legend(order = 1),
    linetype = guide_legend(order = 2)
  )
density_lm_plot

# Plot just the quadratic model for subsequent use in a 1x2 grid
density_qm_plot <- ggplot(chosen_model_combined,
                             aes(der_time, der_D)) +
  geom_smooth(aes(linetype = "Quadratic, with 95% CIs"),
              color = "#7CAE00",
              fill = "#D9EFB3",
              method = "lm",
              formula = y ~ x + I(x^2),
              se = TRUE,
              alpha=0.5) +
  geom_point(aes(color = der_season), size = 3) + 
  labs(x = "Year",
       y = "Density (animals per ha)",
       colour = "Season",
       title = "B)",
       linetype = "Model") +
  coord_cartesian(ylim = c(0, 120))+
  theme_minimal()+
  scale_color_manual(values = c("spring" = "#00BFC4", "autumn" = "#F8766D"),
                     drop = F)+
  scale_linetype_manual(
    name = "Model",
    limits = c("Quadratic, with 95% CIs"),
    values = c(
      "Quadratic, with 95% CIs" = "solid"
    )
  )+  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  ) +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "bottom") +
  guides(
    colour = guide_legend(order = 1),
    linetype = guide_legend(order = 2)
  )
density_qm_plot

# Plot linear and quadratic models in 1x2 grid
(density_lm_plot / density_qm_plot) +
  plot_layout(guides = "collect") &
  theme(legend.position="bottom", 
        legend.box = "vertical")

# Plot the quadratic model in a standalone plot and save to file
density_qm_plot_stand_alone <- ggplot(chosen_model_combined,
                          aes(der_time, der_D)) +
  geom_smooth(aes(linetype = "Quadratic, with 95% CIs"),
              color = "#7CAE00",
              fill = "#D9EFB3",
              method = "lm",
              formula = y ~ x + I(x^2),
              se = TRUE) +
  geom_point(aes(color = der_season), size = 3) + 
  labs(x = "Year",
       y = "Density (animals per ha)",
       colour = "Season",
       linetype = "Model") +
  coord_cartesian(ylim = c(0, 110))+
  theme_minimal()+
  scale_color_manual(values = c("spring" = "#00BFC4", "autumn" = "#F8766D"),
                     drop = F)+
  scale_linetype_manual(
    name = "Model",
    limits = c("Quadratic, with 95% CIs"),
    values = c(
      "Quadratic, with 95% CIs" = "solid"
    )
  )+  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  ) + scale_y_continuous(breaks = seq(0,110, by=10)) +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "bottom")
density_qm_plot_stand_alone

size <- dev.size()
png("complete_density_qm_standalone.png",
    width = size[1], height = size[2], units= "in", res=300)
density_qm_plot_stand_alone
dev.off()

# 8. Check if models meet assumptions ----
# Plot quadratic model diagnostics
size <- dev.size()
png("complete_qm_checks.png",
    width = size[1], height = size[2], units= "in", res=300)
par(mfrow=c(2,2))
plot(density_qm)
dev.off()
plot(density_qm)

# Run Shapiro-Wilk Test on quadratic model 
qm_shapiro <- shapiro.test(residuals(density_qm))
write_clip(capture.output(qm_shapiro))
write("
  Diagnostic plots and test of normality of residuals for quadratic model:
      ", output_file_final_selection, append = T)
write(capture.output(qm_shapiro), output_file_final_selection, append = T)

# Run Breusch-Pagan Test on quadratic model 
qm_bp <- bptest(density_qm)
write_clip(capture.output(qm_bp))
write(capture.output(qm_bp), output_file_final_selection, append = T)

# Check Cook's Distances in quadratic model 
write(capture.output(cooks.distance(density_qm),
                     output_file_final_selection,
                     append = T))
write_clip(cooks.distance(density_qm))

write("
  QQ plot and Shapiro-Wilk test results suggest no deviations of residuals from
  normality. Note small sample size means test is likely to pass.
  Plot of residuals vs fitted looks: model underpredicts at mid-low fitted
  values and overpredicts at high and low fitted values.)
  The Breusch-Pagan test suggests no eveidence of heteroscedasticity.
  The Residuals vs Leverage plot shows no overly influential points, except
  perhaps point 13, which has a cook's distance of >0.5 so may be influential.
  Therefore, we repeat the model with this point excluded.
      ", output_file_final_selection, append = T)

# Repeat all of the above but with model excluding final point
chosen_model_excl_13 <- chosen_model_combined[-13,]
density_qm_excl_13 <- lm(
  der_D ~ poly(der_time, 2),
  data = chosen_model_excl_13
  )
write("
  New quadratic model excluding final datapoint:
      ", output_file_final_selection, append = T)
qm_ex_summ <- summary(density_qm_excl_13)
write(capture.output(qm_ex_summ), output_file_final_selection, append = T)
write_clip(capture.output(qm_ex_summ))

write("
  Diagnostic plots and test of normality of residuals for quadratic model
  excluding final datapoint:
      ", output_file_final_selection, append = T)
par(mfrow=c(2,2))
plot(density_qm_excl_13)
qm_ex_shap <- shapiro.test(residuals(density_qm_excl_13))
write(capture.output(qm_ex_shap),
      output_file_final_selection,
      append = T)
write_clip(capture.output(qm_ex_shap))

qm_ex_bp <- bptest(density_qm_excl_13)
write(capture.output(qm_ex_bp),
      output_file_final_selection,
      append = T)
write_clip(capture.output(qm_ex_bp))

write(capture.output(cooks.distance(density_qm_excl_13),
                     output_file_final_selection,
                     append = T))
write_clip(cooks.distance(density_qm_excl_13))
write("
  QQ plot and Shapiro-Wilk test results suggest deviation of residuals from
  normality. 
  Residuals vs fitted plot suggests smaller fitted values have higher residuals.
  QQ plots looks worse than original quadratic model.
  We conclude not to use this model due to the increased deviation from normal.
      ", output_file_final_selection, append = T)

# 9. Predict values of density and population size ----

# List of potential areas to use, in ha
buffer_area <- 71.146 # Mask area used in model (very large!)
reserve_area <- 34.185 # Entire Totternhoe reserve (too large)
reserve_within_area <- 27.484 # Area of Totternhoe reserve within mask
release_area <- 4.419 # Area into which slow worms released
release_area_20m_buffer <- 6.64958 # Area into which slow worms released plus
# extra buffer to allow for some dispersal

# Create dataframe of density estimates for each time interval, with CIs
all_time_intervals <- data.frame(der_time= seq(from = 0, to = 10.5, by = 0.5))
pred_density <- predict(density_qm, all_time_intervals, interval = "confidence")
pred_density_over_time <- cbind(all_time_intervals, pred_density)

pred_density_over_time <- pred_density_over_time %>%
  rename(density = fit,
         dens_lwr = lwr,
         dens_upr = upr) %>%
  mutate(
    pop_size_rla_buf = density * release_area_20m_buffer,
    pop_size_rla_buf_lwr = dens_lwr * release_area_20m_buffer,
    pop_size_rla_buf_upr = dens_upr * release_area_20m_buffer,
    pop_size_rwa = density * reserve_within_area,
    pop_size_rwa_lwr = dens_lwr * reserve_within_area,
    pop_size_rwa_upr = dens_upr * reserve_within_area,
    pop_size_ra = density * reserve_area,
    pop_size_ra_lwr = dens_lwr * reserve_area,
    pop_size_ra_upr = dens_upr * reserve_area,
    pop_size_ba = density * buffer_area,
    pop_size_ba_lwr = dens_lwr * buffer_area,
    pop_size_ba_upr = dens_upr * buffer_area,
    pop_size_rla = density * release_area,
    pop_size_rla_lwr = dens_lwr * release_area,
    pop_size_rla_upr = dens_upr * release_area
  )

write_clip(pred_density_over_time)

# Plot estimated population size based on release area and release area with
# 20m buffer
pop_size_rla_and_rla_buf <- ggplot(pred_density_over_time, aes(x = der_time)) +
    geom_point(aes(y = pop_size_rla,
                   colour = "Population size using release area"),
               size = 3) +
    geom_errorbar(aes(
      colour = "Population size using release area",
      ymin = pop_size_rla_lwr,
      ymax = pop_size_rla_upr),
      width = 0.2) +
    geom_point(aes(y = pop_size_rla_buf,
                   colour = "Population size using release area plus 20m buffer"),
               size = 3) +
    geom_errorbar(aes(
      colour = "Population size using release area plus 20m buffer",
      ymin = pop_size_rla_buf_lwr,
      ymax = pop_size_rla_buf_upr),
      width = 0.2) +
    theme_minimal() +
    labs(
      x = "Year",
      colour = "",
      y = "Estimated Slow Worm Population"
    )+  scale_x_continuous(
      breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
      labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
                 "2019", "2020", "2021")
    ) + 
    geom_segment(
      aes(
        x = 0, xend = 11,
        y = 902, yend = 902,
        colour = "Original translocated population size"
      ),
      linewidth = 1,
      linetype = "dashed"
    ) +
    theme(legend.position = "bottom")+
    guides(
      colour = guide_legend(ncol = 1)
    ) + scale_y_continuous(
      limits = c(0,1000),
      breaks = seq(0,1000, by=100),
      expand = c(0,0))
pop_size_rla_and_rla_buf

# Save to file
size <- dev.size()
png("complete_pop_size_rla_and_rla_buf.png",
    width = size[1], height = size[2], units= "in", res=300)
pop_size_rla_and_rla_buf
dev.off()

# Plot estimated population size based on release area with 20m buffer
pop_size_rla_buf <- ggplot(pred_density_over_time, aes(x = der_time)) +
  geom_point(aes(y = pop_size_rla_buf,
                 colour = "Population size using release area plus 20m buffer"),
             size = 3) +
  geom_errorbar(aes(
    colour = "Population size using release area plus 20m buffer",
    ymin = pop_size_rla_buf_lwr,
    ymax = pop_size_rla_buf_upr),
    width = 0.2) +
  theme_minimal() +
  labs(
    x = "Year",
    colour = "",
    y = "Estimated Slow Worm Population"
  )+  scale_x_continuous(
    breaks=c(0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0),
    labels = c("2011","2012", "2013", "2014", "2015", "2016", "2017", "2018",
               "2019", "2020", "2021")
  ) + 
  geom_segment(
    aes(
      x = 0, xend = 11,
      y = 902, yend = 902,
      colour = "Original translocated population size"
    ),
    linewidth = 1,
    linetype = "dashed"
  ) +
  theme(legend.position = "bottom")+
  guides(
    colour = guide_legend(ncol = 1)
  ) + scale_y_continuous(
    limits = c(0,1000),
    breaks = seq(0,1000, by=100),
    expand = c(0,0))
pop_size_rla_buf

# Save to file
size <- dev.size()
png("complete_pop_size_rla_buf.png",
    width = size[1], height = size[2], units= "in", res=300)
pop_size_rla_buf
dev.off()

# 10. Generate SEs for Density ----
load(paste0(location_root,
            "full_model_with_start_vector.RData"))
full_model_with_start_vector_pred <- predict(full_model_with_start_vector)
full_model_with_start_vector_der <- derived(full_model_with_start_vector)
# Estimates are very close to chosen model so could use these ouptuts instead
# have the advantage of smaller SEs too
full_model_with_start_vector$beta.vcv
# TO DO - use this model's variance covariance matrix to generate SEs.

