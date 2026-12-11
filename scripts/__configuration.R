


# ==============================================================================

# File Name: CONFIGURATION
# Purpose: data set and variable definitions for analysis preparation
# Author: Dan Gann
# email: gannd@fiu.edu

# Required: 
#   (1) PSU spatial layer (PSU_ALL_Sampled.shp)
#   (2) xxx
# ==============================================================================
library(sf)
#-------------------------------------------------------------------------------

# load PSU shapefile with final approved LS analysis PSUs
psu_sp <- st_read('./data/spatial/PSU_ALL_Sampled.shp')
x11()
psus_region <- ggplot() + 
  geom_sf(data = psu_sp, aes(fill = Region))

# PSU list
psu_list <- psu_sp$PSU_ID
length(psu_list)

# set PSU list for statistical review
psu.drop <- c("P005","P008","P010","P012","P013","P014","P016","P025","P027","P029",
              "P033","P038","P040","P041","P042","P046","P048","P049","P057","P060",
              "P064","P070","P072","P074","P075","P076","P077","P078","P080","P513",
              "PDPM","PBS1","PBS2","PBS3")

# subset list for analysis
psu_keep <- psu_list[! psu_list %in% psu.drop]
length(psu_keep)
# ------------------------------------------------------------------------------