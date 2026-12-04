# SLow worm monitoring requirements calculation using secrdesign
# 27.10.2026 Emily Seccombe
# This code calculates likely outcomes from different monitoring setups.


# 1. Citations ----
# Citations for R and packages used: 
# R version 4.5.2 (2025-10-31 ucrt)"
# R Core Team (2025). _R: A Language and Environment for Statistical
# Computing_. R Foundation for Statistical Computing, Vienna, Austria.
# <https://www.R-project.org/>.
#
# secrdesign:
# Efford, M. G. (2026). secrdesign: Sampling Design for Spatially Explicit 
# Capture-Recapture. R package version 2.10.3.
# https://CRAN.R-project.org/package=secrdesign
#
# ggplot2:
# H. Wickham. ggplot2: Elegant Graphics for Data Analysis. Springer-Verlag New
# York, 2016.
#
# dyplr:
# Wickham H, François R, Henry L, Müller K, Vaughan D (2026).
# _dplyr: A Grammar of Data Manipulation_.
# doi:10.32614/CRAN.package.dplyr
# <https://doi.org/10.32614/CRAN.package.dplyr>, R package version
# 1.2.1, <https://CRAN.R-project.org/package=dplyr>.
#
# ggrepel:
# Slowikowski K (2026). _ggrepel: Automatically Position
# Non-Overlapping Text Labels with 'ggplot2'_.
# doi:10.32614/CRAN.package.ggrepel
# <https://doi.org/10.32614/CRAN.package.ggrepel>, R package
# version 0.9.8, <https://CRAN.R-project.org/package=ggrepel>.
#
# Wickham H, Hester J, Bryan J (2026). _readr: Read Rectangular Text Data_.
# doi:10.32614/CRAN.package.readr
# <https://doi.org/10.32614/CRAN.package.readr>, R package version 2.2.0,
# <https://CRAN.R-project.org/package=readr>.

# 2a. Prep: Install packages ----
desired_packages <- c("secrdesign", "ggplot2", "dplyr", "ggrepel", "patchwork",
                      "tidyr", "readr")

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
  paste0("C:/Users/mi826415/OneDrive - University of Reading/Documents/",
         "GitHub/more_occasions_slow_worms/")
time <- as.character(format(Sys.time(), "%Y-%m-%d_%H-%M"))
file_location <- paste(location_root, "moni_recs", sep="")
output_file <- paste(file_location, time, ".txt", sep="")

# Clear or create the file
writeLines(c("Monitoring recommendations\n", 
             paste("Generated on:", Sys.time()), 
             "\n-----------------------------------\n"), 
           output_file)

# 3. Create different scenarios
tnr_density <- 73.2
tnr_sigma <- 7.06
tnr_lambda0 <- 0.03 
write("Parameter values from the selected openCR model based on Totternhoe
  Nature Reserve slow worm population:", output_file, append = T)
write(paste0("Density (slow worms per hectare, based on mean across all season's
      density estimates):", tnr_density), output_file, append = T)
write(paste0("Sigma (spatial scale of detection, in m):", tnr_sigma),
      output_file, append = T)
write(paste0("Lambda0 (baseline detection rate):", tnr_lambda0),
      output_file, append = T)

num_detectors_in_grid_width <- seq(5, 20, 5)
# This at minimum creates a 5x5 grid of detectors (ie 25 detectors) and at max
# a 20 x 20 grid (ie 400 detectors)

# Let's assume a fixed area of interest of 200m x 200m
# We want the detectors to be spaced out along this 200m width and height
grids <- lapply(num_detectors_in_grid_width, function(n) {
  
  spacing <- 200 / (n - 1) # Work out the spacing between detectors based on
  # the number of detectors and the width of the area
  
  make.grid(
    nx = n,
    ny = n,
    spacing = spacing,
    detector = "proximity"
  )
})

names(grids) <- paste0(num_detectors_in_grid_width,
                       "x", num_detectors_in_grid_width)
write(paste0("Set of possible detector grids (number of detectors in x and y axis): ",
      paste(names(grids), collapse=", ")), output_file, append = T)

possible_num_occasions <- seq(10, 100, 10)
write(paste0("Set of possible number of survey occasions: ",
             paste(possible_num_occasions, collapse=", ")),
      output_file, append = T)

# Calculate En, Er and Em for each combination of grid and number of occasions
results <- lapply(grids, function(g){
  # Mask area is 200m x 200m grid plus a buffer of 4*sigma  on each side
  msk <- make.mask(
    g,
    buffer = 4 * tnr_sigma
  )
  # Calculate En, Er and Em for each combination
  lapply(possible_num_occasions, function(nocc){
    out <- Enrm(
      g,
      msk,
      detectfn = "HEX",
      D= tnr_density,
      detectpar = list(lambda0 = tnr_lambda0, sigma = tnr_sigma),
      noccasions = nocc
    )
    # Identify grid width for use in grid_id label
    width = sqrt(nrow(g))
    data.frame(
      ndetectors = nrow(g),
      grid_id = paste0(width * width, " tiles"),
      num_occ = nocc,
      En = out[[1]],
      Er = out[[2]],
      Em = out[[3]]
    )
  })
})
# Turn results into a single dataframe
res_df <- do.call(rbind, unlist(results, recursive = F))

# Note that we are considering the population in an area of width 200m plus
# a buffer of 4*sigma on each side (ie 28.24m on each side) ie a total
# width of 256.48m, which gives an area of 6.58ha. 
width_of_area_of_interest <- 200 + (2 * (4 * tnr_sigma))
area_of_interest_m2 <- width_of_area_of_interest ^ 2
area_of_interest_ha <- area_of_interest_m2 / 10000
area_of_interest_ha
write(paste0("Area over which density is considered: ",
             round(area_of_interest_ha, digits = 2), "ha, to 2d.p. This comes from a 200m x200m grid plus a buffer of 4*sigma on each side."),
      output_file, append = T)
# With a density of 73.2 slow worms per ha, the total population would be c. 482
expected_population <- area_of_interest_ha * tnr_density
expected_population
write(paste0("Using this area and the density stated above, this gives an expected total population of: ",
             round(expected_population, digits = 0), " individual slow worms, to the nearest whole number."),
      output_file, append = T)
  
# Create a version of the df with just the last points (largest number
# of occasions per grid layout) to use to label lines
label_df <- res_df %>%
  group_by(grid_id) %>%
  filter(num_occ == max(num_occ))

# Plot En against number of occasions, for each grid layout
en_plot <- ggplot(data = res_df, aes(num_occ, En, colour = grid_id))+
  geom_point() +
  geom_line() +
  labs(x="Number of survey occasions",
       y="Expected number of detected individuals",
       colour = "Grid layout (m)") +
  geom_text(
    data = label_df,
    aes(label = grid_id),
    hjust = -0.1,
    show.legend = FALSE
  ) +
  scale_x_continuous(n.breaks = 10,
                     expand = expansion(mult = c(0.02, 0.10))) +
  scale_y_continuous(n.breaks = 10) +
  theme(legend.position = "none")

# Plot Er against number of occasions, for each grid layout
er_plot <- ggplot(data = res_df, aes(num_occ, Er, colour = grid_id))+
  geom_point() +
  geom_line() +
  labs(x="Number of survey occasions",
       y="Expected number of recapture events",
       colour = "Grid layout (m)") +
  geom_text(
    data = label_df,
    aes(label = grid_id),
    hjust = -0.1,
    show.legend = FALSE
  ) +
  scale_x_continuous(n.breaks = 10,
                     expand = expansion(mult = c(0.02, 0.10))) +
  scale_y_continuous(n.breaks = 10) +
  theme(legend.position = "none")

# Plot Em against number of occasions, for each grid layout
em_plot <- ggplot(data = res_df, aes(num_occ, Em, colour = grid_id))+
  geom_point() +
  geom_line() +
  labs(x="Number of survey occasions",
       y="Expected number of movements",
       colour = "Grid layout (m)") +
  geom_text(
    data = label_df,
    aes(label = grid_id),
    hjust = -0.1,
    show.legend = FALSE
  ) +
  scale_x_continuous(n.breaks = 10,
                     expand = expansion(mult = c(0.02, 0.10))) +
  scale_y_continuous(n.breaks = 10) +
  theme(legend.position = "none")

# Calculate Er:En ratio 
res_df$Er_to_En <- res_df$Er / res_df$En
clipr::write_clip(res_df)

# Calculate spacing in terms of sigma units
res_df$width = 200 / sqrt(res_df$ndetectors)
res_df$width_sigma_units = res_df$width / tnr_sigma

# For one value of nocc, plot the spacing and En and Er
# Plot Em against number of occasions, for each grid layout
res_df_70_occs_df <- res_df %>%
  filter(num_occ == 70)
ggplot(data = res_df_70_occs_df, aes(width_sigma_units))+
  geom_point(aes(y= En, colour="E(n)")) +
  geom_line(aes(y= En, colour="E(n)")) + 
  geom_point(aes(y= Er, colour="E(r)")) +
  geom_line(aes(y= Er, colour="E(r)")) + 
  geom_point(aes(y= ndetectors, colour="Number of detectors")) +
  geom_line(aes(y= ndetectors, colour="Number of detectors")) + 
  labs(x=expression("Spacing - " * sigma * " units"),
       y="Number",
       colour = "") +
  theme(legend.position = "bottom") +
  scale_x_continuous(n.breaks = 10) +
  scale_y_continuous(n.breaks = 10)
# This plot shows: given the D, lambda0 and sigma values, and a fixed area of
# 200m x 200m, and 70 survey occasions, as you increase the spacing between
# detectors (from a grid of 5 x 5 detectors, spread across the survey area, to
# a grid of 15 x 15 detectors), the number of expected individuals captured
# falls steadily, whilst the number of recaptures falls rapidly. The number
# of detectors is plotted for reference - it determines the spacing.

res_df_70_occs_df <- res_df %>%
  filter(num_occ == 70)

en_er_plot <- ggplot(data = res_df_70_occs_df, aes(ndetectors))+
  geom_point(aes(y= En, colour="Expected number of detected individuals")) +
  geom_line(aes(y= En, colour="Expected number of detected individuals")) + 
  geom_point(aes(y= Er, colour="Expected number of recapture events")) +
  geom_line(aes(y= Er, colour="Expected number of recapture events")) + 
  labs(x="Number of detectors within fixed area",
       y="Expected captures",
       colour = "") +
  theme(legend.position = "bottom", legend.box.spacing = unit(-2,"pt")) +
  scale_x_continuous(n.breaks = 10) +
  scale_y_continuous(n.breaks = 10)

en_er_plot
# This plot shows: given the D, lambda0 and sigma values, and a fixed area of
# 200m x 200m, and 70 survey occasions, as you increase the number of detectors
# (from a grid of 5 x 5 detectors, spread across the survey area, a grid of 
# 15 x 15 detectors), the number of expected individuals captured increases to
# a plateau whilst the number of recaptures increases rapidly. 


(er_plot | em_plot) / (en_plot | en_er_plot)

# To plot En and Er against ndetectors, over multiple numbers of surveys we 
#  pivot the df and filter to only 3 values of num_occ
plot_df_less_occ_options <- res_df %>%
  pivot_longer(
    cols = c(En, Er),
    names_to = "metric",
    values_to = "value"
  ) %>%
  filter(num_occ == 30 | num_occ == 60 | num_occ == 90)


# Plot where En and Er intersect for 30, 60 and 90 survey occassions
ggplot(
  plot_df_less_occ_options,
  aes(
    x = ndetectors,
    y = value,
    colour = factor(num_occ),
    shape = metric,
    linetype = metric,
    group = interaction(metric, num_occ)
  )
) +
  geom_point(size = 3) +
  geom_line() +
  scale_shape_manual(
    values = c(En = 17, Er = 16),
    labels = c(
      En = "Expected number of detected individuals",
      Er = "Expected number of recapture events"
    )) +
  scale_linetype_manual(
    values = c(En = "dashed", Er = "solid"),
    labels = c(
      En = "Expected number of detected individuals",
      Er = "Expected number of recapture events"
    )
    ) +
  labs(
    x = "Number of detectors within fixed area",
    y = "Expected captures",
    colour = "Survey occasions",
    shape = "",
    linetype = ""
  ) +
  theme(
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm"),
    legend.box.spacing = unit(-2, "pt")
  ) +
  scale_x_continuous(n.breaks = 10) +
  scale_y_continuous(n.breaks = 10)

# Identify intersection points:
add_diffs <- plot_df_less_occ_options %>%
  select(ndetectors, num_occ, metric, value) %>%
  pivot_wider(
    names_from = metric,
    values_from = value
  ) %>%
  mutate(diff = En - Er)

add_intersections <- add_diffs %>%
  group_by(num_occ) %>%
  mutate(
    x1 = ndetectors,
    x2 = lead(ndetectors),
    d1 = diff,
    d2 = lead(diff),
    sign_change = d1 * d2 <= 0
  ) %>%
  filter(sign_change) %>%
  mutate(
    x_intersect = x1 - d1 * (x2 - x1) / (d2 - d1)
  )
write(paste0("Intersection of En and Er for 30 surveys: \n", 
             round(add_intersections$x_intersect[add_intersections$num_occ == 30], digits = 0),
             "\nIntersection of En and Er for 60 surveys: \n",
             round(add_intersections$x_intersect[add_intersections$num_occ == 60], digits = 0),
             "\nIntersection of En and Er for 60 surveys: \n",
             round(add_intersections$x_intersect[add_intersections$num_occ == 90], digits = 0)),
      output_file, append = T)

# Import RSE calculated in secrdesignapp
rse_from_secrdesignapp <- read_csv(
  "~/GitHub/more_occasions_slow_worms/rse_from_secrdesignapp.csv")

# Plot RSE(D) for 10-100 survey occasions with 25, 100, 225 and 400 survey tiles
ggplot(
  rse_from_secrdesignapp,
  aes(
    x = num_survey_occs,
    y = rse,
    colour = factor(num_tiles)
  )
) +
  geom_point(size = 3) +
  geom_line() +
  labs(
    x = "Number of survey occasions",
    y = expression(RSE(hat(D))),
    colour = "Number of survey tiles"
    
  ) +
  theme(
    legend.position = "bottom"
  ) +
  scale_x_continuous(n.breaks = 10) +
  scale_y_continuous(n.breaks = 10) +
  geom_hline(yintercept = 15,
             colour = "black",
             linewidth = 0.5) +
  annotate("text", x = Inf, y = 15, label = "15%", hjust=-0.2) +
  coord_cartesian(clip = "off") +
  theme(plot.margin = margin(r=30))
