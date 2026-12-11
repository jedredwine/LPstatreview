# ==============================================================================

# File Name: _env_data_summary.R
# Author: Dan Gann
# email: gannd@fiu.edu

# Required: 
#   (1) Environmental Data (C123_Yr1_5_ALL_Plots_envData.csv)
#   (2) Plot Information (C123_Yr1_5_ALL_Plots_locations.csv')
# ==============================================================================
library(sf)
library(tidyr)
library(dplyr)
library(ggplot2)
# ==============================================================================
# load ENV data (Jay Sah raw data table (2026-05-16) converted to .csv, column names fixed: no underscores at beginning, changed: WD_mean_cm, Class, EDEN_based_elev_cm CLAJAM_ht_cm)
loc <- read.csv('./data/processed/C123_Yr1_5_ALL_Plots_locations.csv')
env <- read.csv('./data/processed/C123_Yr1_5_ALL_Plots_envData.csv')

# subset to current PSUs
loc <- loc[loc$PSUID %in% psu_keep,]
env <- env[env$PSUID %in% psu_keep,]


length(unique(loc$PSUID))
length(unique(env$PSUID))

# ==============================================================================

# PLOTS & ANALYSIS

# plot class differences in elevation by PSU
for (psu in unique(env$PSUID)){
  
  psu.ELE.HAB <- ggplot(env[env$PSUID == psu,], aes(x=psu,y=EDEN_based_elev_cm,fill=Class)) +
    geom_boxplot() +
    labs(y='Ground Elevation (cm)',fill = "Habitat") +
    theme_minimal()
  
  ggsave(paste0('./figures/psus_ELE_x_HAB/',psu,'_ele_x_hab.jpg'), plot = psu.ELE.HAB, width = 10, height = 5, dpi = 400, device = "jpeg")
}


