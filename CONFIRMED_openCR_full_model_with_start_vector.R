# Open spatially-explicit capture-recapture modelling of Totternhoe slow worms -
# full model using start vectors to generate density SEs.
# This code runs an open spatially explicit capture-recapture model on slow worm
# capture data provided by Bedfordshire, Cambridgeshire and Northamptonshire
# Wildlife Trust.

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
# opencr:
# Efford, M. G. (2024). openCR: Open population capture-recapture models.
# R package version 2.2.7. https://CRAN.R-project.org/package=openCR/


# 2. Install packages ----
desired_packages <- c("openCR")

for (pkg in desired_packages) {
  library(pkg, character.only = TRUE)
}

# 3. Load RData files ----
# 3a. Load selected model
linux_location_root <- "/home/users/mi826415/more_occasions_slow_worms/"
load(paste0(linux_location_root,"full_final_params.RData"))
####want to swap this to the full version with final params when done so it has the superD param
chosen_model <- hex_full_mask20_200_final_params
print(chosen_model)
# 3b. Load capture history for use in creating new model
load(paste0(linux_location_root,
            "capt_hist_workspace_ready_for_modelling_final.RData"))

# 4. Obtained derived parameter estimates ----
chosen_model_der <- derived(chosen_model)

# 5. Assemble a start vector on the link scale(s) for an equivalent 
# full-likelihood openCR.fit model that includes the derived density ----
betas <- chosen_model$fit$estimate
names(betas) <- chosen_model$betanames
logD <- log(chosen_model_der$estimates$D)
names(logD) <- c("D", paste0("D.t", 2:length(logD)))

sessioncovariates <- data.frame(
  season = factor(c("spring","autumn","spring","spring","autumn",
                    "spring","autumn","spring","autumn","spring","autumn",
                    "spring","autumn"))
)
print(names(betas))
print(betas)
names(sessioncovariates)
str(sessioncovariates)
nrow(sessioncovariates)
table(sessioncovariates$season)
class(sessioncovariates$season)
covariates(capture_hist_object_correct_order)
print(sessioncovariates)
full_model_with_start_vector <- openCR.fit(capture_hist_object_correct_order,
                                           type = "JSSAsecrf",
                                           method = "none", 
                                           model = list(phi ~ season,
                                                        f ~ season),
                                           start=c(betas, logD), 
                                           sessioncov=sessioncovariates,
                                           mask = mask20_200_new,
                                           detectfn = "HEX",
                                           trace = TRUE,
                                           ncores = 12)


# 6. Save fitted model
save(full_model_with_start_vector,
     file = "full_model_with_start_vector.RData")


