# Open spatially-explicit capture-recapture preparation of Totternhoe slow worms 
# 2.9.2026 Emily Seccombe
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
# rnrfa:
# Vitolo, Claudia, Fry, Matthew, Buytaert, Wouter (2016). “rnrfa: an
# R package to retrieve, filter and visualize data from the UK
# National River Flow Archive.” _The R Journal_, *8*(2), 102-116.
# <https://journal.r-project.org/archive/2016/RJ-2016-036/index.html>.
#
# readr:
# Wickham H, Hester J, Bryan J (2025). _readr: Read Rectangular Text
# Data_. doi:10.32614/CRAN.package.readr
# <https://doi.org/10.32614/CRAN.package.readr>, R package version 2.1.6,
# <https://CRAN.R-project.org/package=readr>.
#
# lubridate:
# Garrett Grolemund, Hadley Wickham (2011). Dates and Times Made Easy with
# lubridate. Journal of Statistical Software, 40(3), 1-25. URL
# https://www.jstatsoft.org/v40/i03/.
#
# tidyr:
# Wickham H, Vaughan D, Girlich M (2025). _tidyr: Tidy Messy Data_.
# doi:10.32614/CRAN.package.tidyr
# <https://doi.org/10.32614/CRAN.package.tidyr>, R package version 1.3.2,
# <https://CRAN.R-project.org/package=tidyr>.
# 
# secr:
# Efford, M. G. (2026). secr: Spatially explicit capture-recapture models.
# R package version 5.4.1. https://CRAN.R-project.org/package=secr
# 
# asserthat:
# Wickham H (2019). _assertthat: Easy Pre and Post Assertions_. 
# doi:10.32614/CRAN.package.assertthat
# <https://doi.org/10.32614/CRAN.package.assertthat>, R package version 0.2.1,
# <https://CRAN.R-project.org/package=assertthat>.
#
# opencr:
# Efford, M. G. (2024). openCR: Open population capture-recapture models.
# R package version 2.2.7. https://CRAN.R-project.org/package=openCR/
#
# sf:
# Pebesma, E., & Bivand, R. (2023). Spatial Data Science: With Applications in
# R. Chapman and # Hall/CRC. https://doi.org/10.1201/9780429459016
# 
# Pebesma, E., 2018. Simple Features for R: Standardized Support for Spatial
# Vector Data. The R # Journal 10 (1), 439-446, 
# https://doi.org/10.32614/RJ-2018-009
# 
# randomcoloR:
# Ammar R (2019). _randomcoloR: Generate Attractive Random Colors_. 
# doi:10.32614/CRAN.package.randomcoloR
# <https://doi.org/10.32614/CRAN.package.randomcoloR>, R package version 
# 1.1.0.1, <https://CRAN.R-project.org/package=randomcoloR>.
# 
# prettymapr:
# Dunnington D (2024). _prettymapr: Scale Bar, North Arrow, and Pretty Margins
# in R_. doi:10.32614/CRAN.package.prettymapr
# <https://doi.org/10.32614/CRAN.package.prettymapr>, R package version 0.2.5, 
# <https://CRAN.R-project.org/package=prettymapr>.
#
# ggplot2:
# H. Wickham. ggplot2: Elegant Graphics for Data Analysis. Springer-Verlag New
# York, 2016.
#
# clipr:
# Lincoln M (2026). _clipr: Read and Write from the System Clipboard_.
# doi:10.32614/CRAN.package.clipr <https://doi.org/10.32614/CRAN.package.clipr>,
# R package version 0.8.1, <https://CRAN.R-project.org/package=clipr>.
#
# stringr:
# Wickham H (2025). _stringr: Simple, Consistent Wrappers for Common String 
# Operations_. doi:10.32614/CRAN.package.stringr
# <https://doi.org/10.32614/CRAN.package.stringr>, R package version 1.6.0, 
# <https://CRAN.R-project.org/package=stringr>.

# 2a. Install packages ----
desired_packages <- c("dplyr", "rnrfa", "readr", "lubridate", "tidyr", "secr",
                      "assertthat", "openCR", "sf", "randomcoloR", "prettymapr",
                      "ggplot2", "clipr", "stringr", "devtools")

for (pkg in desired_packages) {
  if(!require(pkg, character.only = TRUE)){
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  } else {
    library(pkg, character.only = TRUE)
  }
}
devtools::install_github("red-list-ecosystem/redlistr", force = TRUE)
library("redlistr", character.only = TRUE)

# 2b. Define file location ----
local_location_root <- 
  "C:/Users/mi826415/OneDrive - University of Reading/Documents/GitHub/more_occasions_slow_worms/"
chosen_root <- local_location_root

# 2c. Define output file ----
time <- as.character(format(Sys.time(), "%Y-%m-%d_%H-%M"))
file_location <- paste(chosen_root,
                       "complete_slow_worms_secr_results",
                       sep="")
output_file <- paste(file_location, time, ".txt", sep="")

# Clear or create the file
writeLines(c("More occasions - Slow Worm openCR Results\n", 
             paste("Generated on:", Sys.time()), 
             "\n-----------------------------------\n"), 
           output_file)


# 2d. Define functions ----
# Standard error calculator
se <- function(x) {
  sqrt(var(x)/length(x))
}

# 3a. Bring in locations of survey tiles ----
# 2019-2021 tile location list
tile_locations_2019_2021 <- read_csv(
  paste0(chosen_root, "2019_2021_tile_locations.csv"))

# 2019-2021 tile location list
tile_locations_2010_2018 <- read_csv(
  paste0(chosen_root, "2010_2018_tile_locations.csv"))


# Convert 2019-2021 data from grid references to lat, long
eastings_northings <- osg_parse(tile_locations_2019_2021$grid_ref)
tile_locations_2019_2021$easting = eastings_northings[[1]]
tile_locations_2019_2021$northing = eastings_northings[[2]]
tile_locations_2019_2021 <- tile_locations_2019_2021 %>%
  select(-grid_ref)

# Combine lists, keeping all values
combined_tile_locations <- 
  bind_rows(tile_locations_2010_2018, tile_locations_2019_2021)


# When tile location given for both spring and autumn in 1 year, make both lines
tile_locations_both <- 
  combined_tile_locations[combined_tile_locations$season == "both",]
tile_locations_season_already_specified <- 
  combined_tile_locations[combined_tile_locations$season != "both",]
spring_version_of_both_labelled_rows <- tile_locations_both
spring_version_of_both_labelled_rows$season <- "spring"
autumn_version_of_both_labelled_rows <- tile_locations_both
autumn_version_of_both_labelled_rows$season <- "autumn"
combined_tile_locations <- rbind(tile_locations_season_already_specified,
                                 spring_version_of_both_labelled_rows,
                                 autumn_version_of_both_labelled_rows)

# Add session to aid with pairing captures with tile locations
combined_tile_locations$session <- 
  paste(combined_tile_locations$year, combined_tile_locations$season, sep = "")

# Remove the few duplicates where there is >1 tile in exactly the same grid ref
# in one survey season
combined_tile_locations <-
  combined_tile_locations[!(combined_tile_locations$tile_number == "32" 
                            & combined_tile_locations$session == "2015autumn"),]
combined_tile_locations <-
  combined_tile_locations[!(combined_tile_locations$tile_number == "330 26" 
                            & combined_tile_locations$session == "2015autumn"),]
combined_tile_locations <-
  combined_tile_locations[!(combined_tile_locations$tile_number == "14" 
                            & combined_tile_locations$session == "2015autumn"),]

# Remove the 5 Spring 2015 survey tiles that we are excluding from the study
# on the basis of only being used once, in a separate area, and no slow worms
# being found there. Keeping them may distort the model so they have been
# removed from here and from the shapefile used in mask creation.
combined_tile_locations <- 
  combined_tile_locations[!(combined_tile_locations$tile_number
                            %in% c("5 221", "6", "7", "8", "9")
                          & combined_tile_locations$session == "2015spring"),]


# 3b. Bring in slow worm detection data ----
totternhoe_slow_worm_captures <- 
  read_csv(paste0(chosen_root, "totternhoe_capture_data.csv"))

# Remove columns not of interest
totternhoe_slow_worm_captures <- 
  totternhoe_slow_worm_captures %>% select(-c(10:16))

# Remove capitals from season to make consistent with tile location seasons
totternhoe_slow_worm_captures$Season <- 
  tolower(totternhoe_slow_worm_captures$Season)

# Session will be combination of year and season
totternhoe_slow_worm_captures$session <- 
  paste(totternhoe_slow_worm_captures$Year,
        totternhoe_slow_worm_captures$Season,
        sep="")

# Change records at 331 in Autumn 2015 to 5 (both have same grid refs)
totternhoe_slow_worm_captures$
  `Refuge Number`[totternhoe_slow_worm_captures$session == "2015autumn" &
                  totternhoe_slow_worm_captures$`Refuge Number` == "331"] <- "5"


# Convert survey date to datetime format from character format
totternhoe_slow_worm_captures$Date <- 
  dmy(totternhoe_slow_worm_captures$Date)

# Detector will be a code for each survey tile's location
# Create a detector code, which is an integer, by finding unique pairs of
# eastings and northings that exist in the combined_tile_locations df.
combined_tile_locations$detector_code <- 
  as.integer(factor(interaction(combined_tile_locations$easting,
                                combined_tile_locations$northing,
                                drop = TRUE)))

# For individuals seen more than once, need to bring in data from repeat
# capture spreadsheet
# Import tiles as character data
totternhoe_repeat_captures <- read_csv(
  paste0(chosen_root, "totternhoe_repeat_captures_edited.csv"),
  col_types = cols(
    .default = col_guess(),
    first_sighting_tile  = col_character(),
    second_sighting_tile = col_character(),
    third_sighting_tile  = col_character(),
    fourth_sighting_tile = col_character(),
    fifth_sighting_tile  = col_character(),
    sixth_sighting_tile  = col_character()
  )
)

# Need to convert this so one row per sighting of these slow worms
totternhoe_repeat_captures <- totternhoe_repeat_captures %>% 
  pivot_longer(
    cols=c(contains("_sighting_")),
    names_to=c("sighting", ".value"),
    names_pattern=
      "^(first|second|third|fourth|fifth|sixth)_sighting_(date|tile)$",
    values_drop_na = TRUE
  )


# 4. Connect detection data with tile locations ----
totternhoe_slow_worm_captures <- rename(
  totternhoe_slow_worm_captures, tile_number = `Refuge Number`)

# Create session-tile number column
totternhoe_slow_worm_captures$session_tile_combo <-
  paste(totternhoe_slow_worm_captures$session,
        totternhoe_slow_worm_captures$tile_number,
        sep="")

combined_tile_locations$session_tile_combo <-
  paste(combined_tile_locations$session,
        combined_tile_locations$tile_number,
        sep="")

# Use session-tile number column to get the correct tile for that session
# This is necessary because tiles with a certain number are used in 
# different locations between sessions.
totternhoe_slow_worm_captures <-
  left_join(totternhoe_slow_worm_captures, combined_tile_locations,
            by = c("session_tile_combo"))


# Add detector codes to repeat sightings.
# First, add season, then session
totternhoe_repeat_captures$date <- 
  dmy(totternhoe_repeat_captures$date)
totternhoe_repeat_captures$year <-
  year(totternhoe_repeat_captures$date)
totternhoe_repeat_captures$season <-
  ifelse(month(totternhoe_repeat_captures$date) > 7,
         "autumn", "spring")
totternhoe_repeat_captures$session <-
  paste(totternhoe_repeat_captures$year,
        totternhoe_repeat_captures$season,
        sep = "")
totternhoe_repeat_captures$session_tile_combo <-
  paste(totternhoe_repeat_captures$session,
        totternhoe_repeat_captures$tile,
        sep = "")

# Change records at 331 in Autumn 2015 to 5 (both have same grid refs)
totternhoe_repeat_captures$
  tile[totternhoe_repeat_captures$session == "2015autumn" &
       totternhoe_repeat_captures$tile == "331"] <- "5"

# Remove tile location 331
combined_tile_locations <-
  combined_tile_locations[!(combined_tile_locations$tile_number == "331" 
                            & combined_tile_locations$session == "2015autumn"),]

totternhoe_repeat_captures <-
  left_join(totternhoe_repeat_captures, combined_tile_locations,
            by = c("session_tile_combo"))


# 5. Create individual IDs ----

# Turn slow_worm_captures into dataframe of just slow worms captured once, and
# add a newly created id 
totternhoe_slow_worm_captured_once <- totternhoe_slow_worm_captures
# If Times seen is recorded as ? or n/a, replace with 1 as these are not on the
# repeat capture list
totternhoe_slow_worm_captured_once$`Times seen` <- 
  gsub("\\?", "1", totternhoe_slow_worm_captured_once$`Times seen`)
totternhoe_slow_worm_captured_once$`Times seen` <- 
  gsub("n/a", "1", totternhoe_slow_worm_captured_once$`Times seen`)
totternhoe_slow_worm_captured_once <- 
  filter(totternhoe_slow_worm_captured_once, `Times seen` == 1)
# Start IDs from 82 as repeat captured slow worms are identified as T01 to T81.
totternhoe_slow_worm_captured_once$sw_id <- 
  paste0("T", seq(from=82, length.out=nrow(totternhoe_slow_worm_captured_once)))

# Check that no slow worms appear in >1 group category
check_for_same_id_diff_sw_group <- totternhoe_repeat_captures %>%
  group_by(sw_id) %>%
  summarise(n_B = n_distinct(sw_group)) %>%
  filter(n_B > 1)

assert_that(length(check_for_same_id_diff_sw_group$sw_id) == 0,
            msg= "Some slow worms allocated to >1 age/sex group")

# 6. Simplify both capture dataframes and combine ----
totternhoe_repeat_captures_simple <- totternhoe_repeat_captures %>%
  select(-times_seen, -sighting, -year.x, -tile_number, -season.x, 
         -session_tile_combo, -year.y,-season.y, -notes,
         -session.y) %>%
  rename_at('session.x', ~'session')

totternhoe_captured_once_simple <- totternhoe_slow_worm_captured_once %>%
  select(-`Times seen`, -Year, -Week, -Season, -session_tile_combo,
         -tile_number.y, -season, -year, -notes, 
         -session.y) %>%
  rename_at('session.x', ~'session') %>%
  rename_at('tile_number.x', ~'tile') %>%
  rename_at('Date', ~'date')

totternhoe_captures_with_age_group <-
  full_join(totternhoe_captured_once_simple, totternhoe_repeat_captures_simple)

# Delete one record of Sw T23 because this was not recorded on a proper survey
# occasion
totternhoe_captures_with_age_group <- totternhoe_captures_with_age_group[!(
  totternhoe_captures_with_age_group$sw_id == "T23" & 
    totternhoe_captures_with_age_group$session == "2018spring"), ]

# Create new 'occasion' column that numbers the survey occasions within
# that session based on the date
totternhoe_captures_with_age_group <- totternhoe_captures_with_age_group %>%
  arrange(session, date) %>% # Orders rows by session then by date
  group_by(session) %>% # For next step, do for each session
  mutate(occasion = dense_rank(date)) %>% #Create an occasion based on the date
  ungroup()

# Remove NAs - these have been identified as slow worms recorded as at a tile
# for which no tile is recorded in that survey season.
# We expect 4 - these are due to data entry mistakes.
length_w_nas <- length(totternhoe_captures_with_age_group$sw_id)
totternhoe_captures_with_age_group_wo_nas <- 
  totternhoe_captures_with_age_group %>%
    filter(!is.na(date), !is.na(tile), !is.na(session), !is.na(detector_code),
           !is.na(sw_id), !is.na(occasion))
length_wo_nas <- length(totternhoe_captures_with_age_group_wo_nas$sw_id)
num_nas <- sum(is.na(totternhoe_captures_with_age_group))

assert_that((length_w_nas - length_wo_nas) == 4,
            msg= "More NA rows than expected")

# Create slow worm demographic group column
totternhoe_captures_with_age_group_wo_nas <- 
  totternhoe_captures_with_age_group_wo_nas %>%
    mutate(
      sw_group = case_when(
        is.na(sw_group) & `Adult Males`   == 1 ~ "Male",
        is.na(sw_group) & `Adult Females` == 1 ~ "Female",
        is.na(sw_group) & `Juveniles`     == 1 ~ "Juvenile",
        sw_group == 'Juv/Male' ~ "Juvenile",
        TRUE ~ sw_group
      )
    )

# Check if any slow worms are ever categories into >1 group 
captures_with_group_count <- totternhoe_captures_with_age_group_wo_nas %>%
  group_by(sw_id) %>%
  mutate(
    group_count = n_distinct(sw_group)) %>%
  ungroup()
assert_that(length(captures_with_group_count$group_count) ==
              sum(captures_with_group_count$group_count),
            msg= "There is >1 group per individual for 1 or more individuals")

# Check gaps between detections for individuals
gaps <- totternhoe_captures_with_age_group_wo_nas %>%
  group_by(sw_id) %>%
  summarise(
    first_detection=min(date),
    last_detection=max(date),
    gap_d =as.numeric(last_detection - first_detection)
  ) %>%
  filter(gap_d >0)

quantile(gaps$gap_d,
         probs = seq(0.1, 1, by = 0.01),
         na.rm=T)
# This shows that 98% of individuals were seen <860.76 days apart.
# 90% were seen <283.60 days apart.
# <50% were seen >20 days apart.



# Identify individual slow worms by demographic group to use for demographic
# analysis
unique_totternhoe_captures_with_age_group <- 
  totternhoe_captures_with_age_group_wo_nas %>%
    distinct(sw_id, .keep_all = TRUE)

sw_group_tab <- table(unique_totternhoe_captures_with_age_group$sw_group,
                      useNA = "ifany")
write_clip(sw_group_tab)

# Identify individual slow worms PER SESSION by demographic group to use for 
# demographic analysis
unique_per_occasion_totternhoe_captures_with_age_group <- 
  totternhoe_captures_with_age_group_wo_nas %>%
    distinct(sw_id, session, .keep_all = TRUE)

sw_group_tab_per_occ <- 
  table(unique_per_occasion_totternhoe_captures_with_age_group$sw_group,
        unique_per_occasion_totternhoe_captures_with_age_group$session,
        useNA = "ifany")

sw_group_tab_per_occ_wide <- as.data.frame(sw_group_tab_per_occ) %>%
  pivot_wider(
    names_from = Var1,
    values_from = Freq
  )

write_clip(sw_group_tab_per_occ_wide)

# Remove demographic columns as not used going forward
totternhoe_all_captures_simple <- totternhoe_captures_with_age_group_wo_nas %>%
  select(- 'Adult Males', -'Adult Females', -'Juveniles', -'sw_group')

# 7. Calculate changes in spatial distribution of population each year ----
# Calculate EOO (extent of occurrence) and AOO (area of occupancy) per year
years <- unique(year(totternhoe_all_captures_simple$date))
aeoo_results <- list()
for (i in seq_along(years)) {
  # For each year, select the captures from that year.
  yr <- years[i]
  year_df <- filter(totternhoe_all_captures_simple,
                    year(totternhoe_all_captures_simple$date) == yr)
  # Create sf version of observations
  sw_obs_as_sf <- st_as_sf(
    year_df,
    coords = c("easting", "northing"),
    crs = 27700
  )
  # Get the Extent of Occurrence (a minimum convex polygon with an area)
  eoo <- getEOO(sw_obs_as_sf)
  # Get the Area of Occupancy (grids of 4km2, with number of occupied cells)
  aoo <- getAOO(sw_obs_as_sf,
                cell_size=2000, # 2000m x 2000m i.e. 4km2
                jitter = 0,
                bottom_1pct_rule = F)
  # Plot AOO grid
  plot(aoo@grid, col="lightgrey",
        main = paste0("Occupied 4km2 grid cells in ", yr, ": ", aoo@AOO))
  # Plot A00 occupied cells
  plot(st_geometry(aoo@input), add = T, col="red")
  # Get the Area of Occupancy (grids of 400m2, with number of occupied cells)
  aoo_small_grid <- getAOO(sw_obs_as_sf,
                           cell_size=20, # 20m x 20m i.e. 400m2
                           jitter = 0,
                           bottom_1pct_rule = F)

  # Add these results to a list
  aeoo_results[[i]] <- list(
    Year = yr,
    eoo_km2 = eoo@EOO, # Area of minimum convex polygon of detections
    eoo_Polygon = eoo@pol, # Minimum convex polygon of detections
    aoo_obj = aoo, # AOO object with 4km2 grid
    aoo_small_obj = aoo_small_grid # AOO object with 400m2 grid
  )
}
# Convert the results list to a dataframe
per_year_AEOO <- data.frame(
  Year = sapply(aeoo_results, `[[`, "Year"),
  km2 = sapply(aeoo_results, `[[`, "eoo_km2"),
  aoo_cells_4km2 = sapply(aeoo_results, function(x) x$aoo_obj@AOO),
  small_aoo_cells_400m2 = sapply(aeoo_results, function(x) x$aoo_small_obj@AOO)
)
write_clip(per_year_AEOO)

# Create sf version of all detections so that total EOO can be calculated:
sw_obs_as_sf <- st_as_sf(
  totternhoe_all_captures_simple,
  coords = c("easting", "northing"),
  crs = 27700
)
total_eoo <- getEOO(sw_obs_as_sf)


# 8. Create traps object ----
traps_df <- combined_tile_locations %>% 
  rename(x = easting, y = northing) %>%
  select(x, y, detector_code, session)
# Make sure traps data is a dataframe with columns in correct order
traps_df <-
  as.data.frame(traps_df[,c("detector_code", "x", "y", "session")],
                stringsAsFactors=FALSE)

# Split traps dataframe into one for each session
traps_df_list <- split(traps_df, traps_df$session)
traps_df_list <- lapply(traps_df_list, function(d) {
  d <- d %>%
    select(x, y, detector_code)
})
traps_df_list <- lapply(traps_df_list, function(d){
  rownames(d) <- as.character(d$detector_code)
  d
})

assert_that(length(traps_df_list) == 15,
            msg= "There should be traps dataframes for 15 sessions")


# 9. Combine capture and traps data into capture history object ----
# Change order to suit capture history object requirements:
totternhoe_all_captures_simple <-
  totternhoe_all_captures_simple[,c("session",
                                    "sw_id",
                                    "occasion",
                                    "detector_code")]

# Make sure capture data is a dataframe
capt_df <- as.data.frame(totternhoe_all_captures_simple, stringsAsFactors=FALSE)

# Check detectors used in the capture data and traps data match.----
diff_values <- setdiff(unique(capt_df$detector_code),
                       traps_df$detector_code)
assert_that(
  length(diff_values) == 0,
  msg= "All detectors in capt data should have a match in the traps data")

# Create a list of traps objects, with proximity detectors, one per session
list_traps_objects <- lapply(traps_df_list, function(df) {
  assert_that(is.data.frame(df), msg="Traps df list contains a non-df")
  read.traps(data=df, detector="proximity")
})

# Reapply object names from traps_df_list
list_traps_objects <- setNames(list_traps_objects, names(traps_df_list))

# Remove traps objects for 2010 as no slow worm capture data then
list_traps_objects <- list_traps_objects[-(1:2)]

# Specify correct order of sessions:
session_order <- c("2011spring", "2011autumn", "2012spring", "2015spring",
                   "2015autumn", "2016spring", "2016autumn", "2018spring",
                   "2018autumn", "2019spring", "2019autumn", "2021spring",
                   "2021autumn")

# Specify the intervals (gaps between sessions)
# These are given in units of years
intervals <- c(
  0.5,  # 2011spring → 2011autumn
  0.5,  # 2011autumn → 2012spring
  3.0,  # 2012spring → 2015spring
  0.5,  # 2015spring → 2015autumn
  0.5,  # 2015autumn → 2016spring
  0.5,  # 2016spring → 2016autumn
  1.5,  # 2016autumn → 2018spring
  0.5,  # 2018spring → 2018autumn
  0.5,  # 2018autumn → 2019spring
  0.5,  # 2019spring → 2019autumn
  1.5,  # 2019autumn → 2021spring
  0.5   # 2021spring → 2021autumn
)

# Add in usage information to show occasions on which traps were used (this
# is required to account for occasions on which traps were used but no
# animals detected)

# Number of occasions per session, in the same order of sessions as used in
# capt_df
num_occasions <- c(8,8,8,8,8,8,11,6,11,8,8,8,11)

# Make capthist object
capture_hist_object <- make.capthist(
  captures=capt_df,
  traps=list_traps_objects,
  fmt="trapID",
  noccasions = num_occasions)

# Correctly ordered version:
capture_hist_object_correct_order <- subset(capture_hist_object,
                                            sessions = session_order)
attr(capture_hist_object_correct_order, "intervals") <- intervals
rm(capture_hist_object)

# 10. Make a habitat mask ----
# Uses mask area with northern field excluded

#Import mask shapefile for 200m buffer
mask_polygon_200m_new <- 
  st_read(paste0(chosen_root, "mask_200m_buffer.shp"))

# Remove z and m dimensions
mask_polygon_200m_new_zm <- st_zm(mask_polygon_200m_new)

# Reproject to British National Grid
mask_polygon_200m_new_bng <- st_transform(mask_polygon_200m_new_zm, 27700)

# Convert to Spatial class required by make.mask
mask_polygon_200m_new_spatial <- as(mask_polygon_200m_new_bng, "Spatial")

# Create masks with different spacings and 200m buffer
mask25_200_new <- make.mask(traps = NULL, spacing = 25,
    poly = mask_polygon_200m_new_spatial,
    poly.habitat = TRUE, type = "polygon")
    
mask35_200_new <- make.mask(traps = NULL, spacing = 35,
    poly = mask_polygon_200m_new_spatial,
    poly.habitat = TRUE, type = "polygon") 

mask40_200_new <- make.mask(traps = NULL, spacing = 40,
    poly = mask_polygon_200m_new_spatial,
    poly.habitat = TRUE, type = "polygon") 

mask20_200_new <- make.mask(traps = NULL, spacing = 20,
    poly = mask_polygon_200m_new_spatial,
    poly.habitat = TRUE, type = "polygon")
    
mask10_200_new <- make.mask(traps = NULL, spacing = 10,
    poly = mask_polygon_200m_new_spatial,
    poly.habitat = TRUE, type = "polygon") 

#Import mask shapefile for 100m buffer
mask_polygon_100m_new <- 
  st_read(paste0(chosen_root, "mask_100m_buffer.shp"))

# Remove z and m dimensions
mask_polygon_100m_new_zm <- st_zm(mask_polygon_100m_new)

# Reproject to British National Grid
mask_polygon_100m_new_bng <- st_transform(mask_polygon_100m_new_zm, 27700)

# Convert to Spatial class required by make.mask
mask_polygon_100m_new_spatial <- as(mask_polygon_100m_new_bng, "Spatial")

# Create masks with different spacings and 100m buffer
mask20_100_new <- make.mask(traps = NULL, spacing = 20,
    poly = mask_polygon_100m_new_spatial,
    poly.habitat = TRUE, type = "polygon") 

mask10_100_new <- make.mask(traps = NULL, spacing = 10,
                            poly = mask_polygon_100m_new_spatial,
                            poly.habitat = TRUE, type = "polygon") 

#Import mask shapefile for 300m buffer
mask_polygon_300m_new <- 
  st_read(paste0(chosen_root, "mask_300m_buffer.shp"))

# Remove z and m dimensions
mask_polygon_300m_new_zm <- st_zm(mask_polygon_300m_new)

# Reproject to British National Grid
mask_polygon_300m_new_bng <- st_transform(mask_polygon_300m_new_zm, 27700)

# Convert to Spatial class required by make.mask
mask_polygon_300m_new_spatial <- as(mask_polygon_300m_new_bng, "Spatial")

# Create masks with different spacings and 300m buffer
mask35_300_new <- make.mask(traps = NULL, spacing = 35,
    poly = mask_polygon_300m_new_spatial,
    poly.habitat = TRUE, type = "polygon") 

mask40_300_new <- make.mask(traps = NULL, spacing = 40,
    poly = mask_polygon_300m_new_spatial,
    poly.habitat = TRUE, type = "polygon") 

mask25_300_new <- make.mask(traps = NULL, spacing = 25,
                            poly = mask_polygon_300m_new_spatial,
                            poly.habitat = TRUE, type = "polygon") 

mask20_300_new <- make.mask(traps = NULL, spacing = 30,
                            poly = mask_polygon_300m_new_spatial,
                            poly.habitat = TRUE, type = "polygon") 

# 11. Capture History Plots ----
# Plot detectors, animals, site outline and 200m buffer

# Set colours
green_solid <- rgb(85, 255, 0, maxColorValue = 255)
green_fill <- adjustcolor(rgb(85, 255, 0, maxColorValue = 255), alpha.f=0.2)
orange_solid <- rgb(255, 170, 0, maxColorValue = 255)
orange_fill <- adjustcolor(rgb(255, 170, 0, maxColorValue = 255), alpha.f=0.2)

# Plot total capture history:
size <- dev.size()
png("complete_capthist.png",
    width = size[1], height = size[2], units= "in", res=300)
res_outline <- st_read("Reserve boundary.shp") # Plot reserve area
plot(st_geometry(res_outline),
     add=F,
     col=green_fill,
     border = green_solid,
     lwd=2
)
plot(mask20_200_new, add=T, cex = 0.5) # Plot mask

for (s in session(capture_hist_object_correct_order)) { # Plot traps
  plot(traps(capture_hist_object_correct_order[[s]]),
       tracks = F,
       main = s,
       title=F,
       subtitle = F,
       add=T,
       varycol=F)
}
for (s in session(capture_hist_object_correct_order)) { # Plot observations
  plot(capture_hist_object_correct_order[[s]],
       tracks = F,
       main = s,
       title=F,
       subtitle = F,
       add=T,
       varycol=F)
}
legend(
  "bottomleft", 
  inset = c(0.01, 0.00),
  legend = c("Survey refugia (all)",
             "Slow worms (all)",
             "Mask outline",
             "Mask spacing",
             "Site boundary"),
  col = c("red", "blue", "red", "grey", green_fill),
  pch = c(3, 16, 45, 16, 15),
  cex = 1
)

addscalebar(pos="topleft")
dev.off()

# Export mask for use in ArcGIS so can create a version of this plot overlaid
# with aerial imagery
mask_sf <- st_as_sf(
  as.data.frame(mask20_200_new),
  coords = c("x", "y"),
  crs = 27700
)
#st_write(mask_sf, "mask20_200_for_gis.shp")

# Plot of one session capthist (spring 2019) as an example
size <- dev.size()
png("complete_slow_worms_spring_2019_capthist.png",
    width = size[1], height = size[2], units= "in", res=300)

# Create colours for individual animals
colours_spring_2019 <- distinctColorPalette( 
  nrow(covariates(capture_hist_object_correct_order[[10]]))) 

plot(capture_hist_object_correct_order[[10]], varycol = T, # Plot observations
     icolours=colours_spring_2019, tracks=T, title=F, subtitle = F, rad=3)
legend(
  "bottom", 
  legend = c("Refugia tiles (spring 2019)",
             "Slow worm sightings (spring 2019, coloured by individual)",
             "Tracks (spring 2019, coloured by individual)"),
  col = c("red", "blue", "blue"),
  pch = c(3, 16, 45, 45, 16),
  cex = 1
)
addscalebar(pos="topleft",
            padin = c(0.5,1),
            widthhint = 0.4)
dev.off()

# Check other seasons for noteable movements:
plot(capture_hist_object_correct_order[[1]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[1]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[2]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[2]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[3]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[3]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[4]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[4]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[5]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[5]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[6]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[6]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[7]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[7]]))),
     tracks=T, title=F, subtitle = F, rad=3) # this has a long track
plot(capture_hist_object_correct_order[[8]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[8]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[9]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[9]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[11]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[11]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[12]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[12]]))),
     tracks=T, title=F, subtitle = F, rad=3)
plot(capture_hist_object_correct_order[[13]],
     varycol = T,
     icolours=distinctColorPalette( 
       nrow(covariates(capture_hist_object_correct_order[[13]]))),
     tracks=T, title=F, subtitle = F, rad=3) # this has a long track


# 12. Calculate and plot capture distances, recapture rate etc. ----
# Create a dataframe for use in GIS:
traps_df_unique <- traps_df %>%
  distinct(detector_code, .keep_all = TRUE) %>%
  select(-session)

df_joined <- left_join(totternhoe_all_captures_simple,
                       traps_df_unique,
                       by = "detector_code")

write.csv(df_joined, "complete_final_joined_data_for_gis.csv")

# Calculate maximum distances traveled:
distances <- df_joined %>%
  group_by(sw_id) %>%
  group_modify(~{
    if(nrow(.x) < 2) {
      return(data.frame(max_dist = NA))
    }
    
    d <- dist(.x[, c("x","y")])
    
    data.frame(max_dist = max(d))
  })


# Calculate number of individual slow worms
length(distances$max_dist)
# 595 slow worms
pc_recaptures <- ((length(df_joined$sw_id) - 
                     length(distances$max_dist))/ length(df_joined$sw_id)) * 100
pc_recaptures
# 17%

# Calculate how many slow worms only seen once:
seen_once <- distances[is.na(distances$max_dist), ]
length(seen_once$sw_id)
# 516 slow worms only seen once
(length(seen_once$sw_id) / length(distances$max_dist)) * 100
# which is 87% of all slow worm individuals

seen_more_than_once <- distances[!is.na(distances$max_dist), ]
length(seen_more_than_once$sw_id)
# 79 slow worms seen >1x

# Of the slow worms seen >1x, how many were only seen at 1 location?
seen_more_than_once_only_one_location <- seen_more_than_once[
  seen_more_than_once$max_dist == 0, ]
length(seen_more_than_once_only_one_location$sw_id)
# 52 of the 79 slow worms seen >1x were only seen at the same location
seen_more_than_one_location <- seen_more_than_once[
  seen_more_than_once$max_dist != 0, ]
length(seen_more_than_one_location$sw_id)
# 27 of the 79 slow worms seen >1x were seen at >1 location

# Calculate how far slow worms moved on average, if seen >1x:
mean(seen_more_than_once$max_dist)
se(seen_more_than_once$max_dist)
# Of those 79, the mean distance moved with 13.25414, se 3.655878
median(seen_more_than_once$max_dist)
# Of those 79, the median is 0

# Calculate how far slow worms moved on average, if seen at >1 location:
mean(seen_more_than_one_location$max_dist)
# Of those 27, the mean distance moved is 38.78064
se(seen_more_than_one_location$max_dist) # se 8.90m

median(seen_more_than_one_location$max_dist)
# Of those 27, the median distance moved is 22.2036

# Calculate how far slow worms move on average if seen >1x, excluding 1 outlier:
remove_outlier <- seen_more_than_once %>%
  filter(sw_id != "T67")

mean(remove_outlier$max_dist)
# Of those 78, the mean distance moved is 10.44504
se(remove_outlier$max_dist) # se 2.37m

median(remove_outlier$max_dist)
# Of those 78, the median is 0

# Calculate how far slow worms moved on average, if seen at >1 location,
# excluding 1 outlier:
remove_outlier <- seen_more_than_one_location %>%
  filter(sw_id != "T67")
mean(remove_outlier$max_dist)
# Of those 26, the mean distance moved with 31.33513
se(remove_outlier$max_dist) # se 5.1

median(remove_outlier$max_dist)
# Of those 26, the median is 21.87213


# Plot for only slow worms that moved
size <- dev.size()
png("complete_mv_distances_for_sw_that_moved.png",
    width = size[1], height = size[2], units= "in", res=300)
ggplot(seen_more_than_once,
         aes(x = max_dist)) +
  geom_histogram(binwidth = 10,
                 boundary = 0) +
  labs(
    x = "Maximum distance between detections (m)",
    y = "Frequency",
  ) +
  theme_bw()
dev.off()

# Plot for all slow worms
size <- dev.size()
png("complete_mv_distances_for_all_sw.png",
    width = size[1], height = size[2], units= "in", res=300)
distances %>%
  filter(!is.na(max_dist)) %>%
  ggplot(aes(x = max_dist)) +
  geom_histogram(binwidth = 10) +
  labs(
    x = "Maximum distance between detections (m)",
    y = "Frequency",
  ) +
  theme_bw()
dev.off()

# 13. Check average spacing of traps ----
distance_list <- c()
for (season_capthist_summ in summary(capture_hist_object_correct_order)) {
  distance_list <- c(distance_list, season_capthist_summ$trapsum$spacing)
}
average_spacing <- mean(distance_list)
# Average trap spacing: 13.3m
se_spacing <- se(distance_list)
# Trap spacing average SE +- 0.937

# 14. Plot slow worms by group ----
# Add row for pre-translocation:
sw_group_tab_per_occ_wide <- sw_group_tab_per_occ_wide %>% add_row(
                                      Var2 = "2009autumn",
                                      Female = 250,
                                      Juvenile = 575,
                                      Male = 77,
                                      "NA" = 0)

# Add sum columns and calculate percentage of slow worms in each session that
# fall into each demographic group
sw_group_tab_per_occ_wide <- sw_group_tab_per_occ_wide %>%
  mutate(sum = rowSums(across(2:5)))
sw_group_tab_per_occ_wide$pc_female <- (sw_group_tab_per_occ_wide$Female /
                                          sw_group_tab_per_occ_wide$sum) * 100
sw_group_tab_per_occ_wide$pc_male <- (sw_group_tab_per_occ_wide$Male /
                                        sw_group_tab_per_occ_wide$sum) * 100
sw_group_tab_per_occ_wide$pc_juv <- (sw_group_tab_per_occ_wide$Juvenile /
                                       sw_group_tab_per_occ_wide$sum) * 100
sw_group_tab_per_occ_wide$pc_unknown <- (sw_group_tab_per_occ_wide$'NA' /
                                           sw_group_tab_per_occ_wide$sum) * 100

# Remove column sums, rename season column, and re-order seasons correctly
session_order_incl_pre_trans <- c(
  "2009autumn", "2011spring", "2011autumn", "2012spring", "2015spring",
  "2015autumn", "2016spring", "2016autumn", "2018spring", "2018autumn",
  "2019spring", "2019autumn", "2021spring", "2021autumn")

sw_group_tab_per_occ_wide <- sw_group_tab_per_occ_wide %>%
  rename(season = Var2) %>%
  mutate(season = factor(season, levels =session_order_incl_pre_trans)) %>%
  select(-sum)
# Rename seasons to suit plotting
levels(sw_group_tab_per_occ_wide$season) <- c("Autumn 2009", "Spring 2011",
    "Autumn 2011", "Spring 2012", "Spring 2015", "Autumn 2015", "Spring 2016", 
    "Autumn 2016", "Spring 2018", "Autumn 2018", "Spring 2019", "Autumn 201",
    "Spring 2021", "Autumn 2021")

# Plot stacked bar graph of slow worm demographic proportions per session
size <- dev.size()
png("demog_proportions.png",
    width = size[1], height = size[2], units= "in", res=300)
ggplot(
  sw_group_tab_per_occ_wide %>%
    pivot_longer(
      c(pc_female,
        pc_male,
        pc_juv,
        pc_unknown),
      names_to = "group",
      values_to = "percentage"
    ) %>%
    mutate(
      group = factor(
        group,
        levels = c(
          "pc_juv",
          "pc_female",
          "pc_male",
          "pc_unknown"
        )
      )
    ),
  aes(x = season,
      y = percentage,
      fill = group)
) +
labs(x= "Survey season",
     y = "Proportion of detected individuals (%)",
     fill = "Age/sex group",
     colour = ""
) +
# Wrap season strings over two lines so they are more narrow:
scale_x_discrete(labels = function(season) str_wrap(season, width = 5)) +
geom_col()+ scale_fill_manual(
  values = c(
    pc_juv = "#FDE725FF",
    pc_female = "#31688EFF",
    pc_male = "#35B779FF",
    pc_unknown = "darkgrey"
  ),
  labels = c(
    pc_female = "Adult female",
    pc_male = "Adult male",
    pc_juv = "Juvenile",
    pc_unknown = "Unknown"
  )
) +
theme(
  legend.position = "bottom",
  panel.background = element_blank(),
  axis.ticks.x = element_blank(),
  legend.key.width = unit(1, "cm")
) +
geom_segment(
  aes(
  x = 1.5, xend = 1.5,
  y = -1, yend = 101,
  colour = "Pre-/Post-translocation"
  ),
  linewidth = 1,
  linetype = "dashed"
  ) +
scale_y_continuous(expand=c(0,0)) # Remove gap below 0 on y axis
dev.off()

# Check if female:male ratio changes with season
unique_per_occ_capt_w_age_group_no_juv <-
  filter(unique_per_occasion_totternhoe_captures_with_age_group,
         sw_group != "Juvenile")
unique_per_occ_capt_w_age_group_no_juv$season <-
  as.factor(ifelse(
              grepl("autumn", unique_per_occ_capt_w_age_group_no_juv$session),
              "Autumn",
              "Spring"))
  
season_sex_tab <- table(unique_per_occ_capt_w_age_group_no_juv$sw_group,
                        unique_per_occ_capt_w_age_group_no_juv$season)
chisq.test(season_sex_tab)
write_clip(season_sex_tab)

unique_per_occ_capt_w_age_group_no_juv$fem_binary <-
  as.logical(ifelse(
    unique_per_occ_capt_w_age_group_no_juv$sw_group == "Female",
    TRUE,
    FALSE))
fem_bin <- table(unique_per_occ_capt_w_age_group_no_juv$season,
                 unique_per_occ_capt_w_age_group_no_juv$fem_binary,
                 useNA = "ifany")
glm_sex <- glm(fem_binary ~ factor(season),
               family = binomial,
               data = unique_per_occ_capt_w_age_group_no_juv)
summary(glm_sex)

# 15. Calculate spacing of surveys, average per season, average overall and 
# number of surveys per season ----
spring_2011 <- as.Date(c("06/04/11",
                         "12/04/11",
                         "20/04/11",
                         "26/04/11",
                         "04/05/11",
                         "11/05/11",
                         "18/05/11",
                         "25/05/11"
), format = "%d/%m/%y")

autumn_2011 <- as.Date(c(
  "22/08/11",
  "30/08/11",
  "09/09/11",
  "15/09/11",
  "21/09/11",
  "29/09/11",
  "04/10/11",
  "13/10/11"
), format = "%d/%m/%y")



spring_2012 <- as.Date(c("12/04/12",
                         "24/04/12",
                         "30/04/12",
                         "11/05/12",
                         "16/05/12",
                         "23/05/12",
                         "14/06/12",
                         "19/06/12"
), format = "%d/%m/%y")

spring_2015 <- as.Date(c("08/04/15",
                         "14/04/15",
                         "21/04/15",
                         "27/04/15",
                         "07/05/15",
                         "15/05/15",
                         "21/05/15",
                         "27/05/15"
), format = "%d/%m/%y")



autumn_2015 <- as.Date(c("27/08/15",
                         "02/09/15",
                         "09/09/15",
                         "15/09/15",
                         "24/09/15",
                         "29/09/15",
                         "08/10/15",
                         "14/10/15"
), format = "%d/%m/%y")



spring_2016 <- as.Date(c("05/04/16",
                         "13/04/16",
                         "19/04/16",
                         "27/04/16",
                         "05/05/16",
                         "12/05/16",
                         "17/05/16",
                         "24/05/16",
                         "07/06/16",
                         "14/06/16",
                         "21/06/16"
), format = "%d/%m/%y")

autumn_2016 <- as.Date(c("30/08/16",
                         "06/09/16",
                         "13/09/16",
                         "20/09/16",
                         "26/09/16",
                         "04/10/16",
                         "11/10/16",
                         "18/10/16"
), format = "%d/%m/%y")


spring_2018 <- as.Date(c("16/04/18",
                         "23/04/18",
                         "01/05/17",
                         "08/05/18",
                         "17/05/18",
                         "22/05/18",
                         "31/05/18",
                         "07/06/18",
                         "19/06/18",
                         "03/07/18",
                         "17/07/18"
), format = "%d/%m/%y")

autumn_2018 <- as.Date(c("11/09/18",
                         "18/09/18",
                         "25/09/18",
                         "02/10/18",
                         "09/10/18",
                         "16/10/18"
), format = "%d/%m/%y")



spring_2021 <- as.Date(c("04/04/21",
                         "16/04/21",
                         "22/04/21",
                         "29/04/21",
                         "07/05/21",
                         "12/05/21",
                         "18/05/21",
                         "26/05/21",
                         "03/06/21",
                         "08/06/21",
                         "17/06/21"
), format = "%d/%m/%y")

autumn_2021 <- as.Date(c("26/08/21",
                         "01/09/21",
                         "07/09/21",
                         "17/09/21",
                         "23/09/21",
                         "29/09/21",
                         "06/10/21",
                         "13/10/21"
), format = "%d/%m/%y")

spring_2019 <- as.Date(c("11/04/19",
                         "17/04/19",
                         "24/04/19",
                         "30/04/19",
                         "07/05/19",
                         "13/05/19",
                         "21/05/19",
                         "30/05/19"
), format = "%d/%m/%y")


autumn_2019 <- as.Date(c("10/09/19",
                         "13/09/19",
                         "18/09/19",
                         "23/09/19",
                         "30/09/19",
                         "08/10/19",
                         "15/10/19",
                         "23/10/19"
), format = "%d/%m/%y")

date_lists <- list(
  spring_2011, autumn_2011, spring_2012, spring_2015, autumn_2015, spring_2016,
  autumn_2016,spring_2018, autumn_2018, spring_2019, autumn_2019, spring_2021,
  autumn_2021
)

spacing_of_surveys <- sapply(date_lists, function(x) (diff(x)))
average_spacing_of_surveys <- sapply(date_lists, function(x) mean(diff(x)))
num_surveys_per_season <- sapply(date_lists, function(x) (length(x)))

average_spacing_of_surveys
spacing_of_surveys
num_surveys_per_season

mean(average_spacing_of_surveys)

# 16. Save workspace ----
save(mask20_100_new, mask10_100_new, mask25_200_new, mask35_200_new, 
     mask40_200_new, mask20_200_new, mask10_200_new, mask35_300_new,
     mask40_300_new, mask25_300_new, mask20_300_new, 
     capture_hist_object_correct_order,
  file="capt_hist_workspace_ready_for_modelling_final.RData")
