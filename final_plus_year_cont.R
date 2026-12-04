# Open spatially-explicit capture-recapture modelling of Totternhoe slow worms -
# different parameters
# This code runs an open spatially explicit capture-recapture model on slow worm
# capture data provided by Bedfordshire, Cambridgeshire and Northamptonshire
# Wildlife Trust, testing different parameters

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

# 3. Load capthist and masks
linux_location_root <- "/home/users/mi826415/more_occasions_slow_worms/"

load(paste0(linux_location_root,
            "capt_hist_workspace_ready_for_modelling_final.RData"))

# 4. Fit model
sessioncovariates <- data.frame(
  season = factor(c("spring","autumn","spring","spring","autumn",
                    "spring","autumn","spring","autumn","spring","autumn",
                    "spring","autumn")),
  year = c(2011, 2011, 2012, 2015, 2015, 2016, 2016, 2018, 2018, 2019, 2019, 2021, 2021))


final_plus_year_cont_model <- openCR.fit(capture_hist_object_correct_order,
                                                  type = "JSSAsecrfCL",
                                                  model = list(phi ~ season + year,
                                                               f~season + year),
                                                  sessioncov=sessioncovariates,
                                                  mask = mask20_200_new,
                                                  detectfn = "HEX",
                                                  trace = TRUE,
                                                  ncores = 64
)

# 5. Save fitted model
save(final_plus_year_cont_model,
     file = "final_plus_year_cont.RData")

