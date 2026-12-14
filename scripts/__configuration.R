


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
library(ggplot2)
#-------------------------------------------------------------------------------

# load PSU shapefile with final approved LS analysis PSUs
psu_sp <- st_read('./data/spatial/PSU_ALL_Sampled.shp')
psus_all <- ggplot() + 
  geom_sf(data = psu_sp, aes(fill = Region))
# psus_all
# ggsave("./figures/psus_x_region_all.jpg", width = 6, height = 4, units = "in")

# PSU list
psu_list <- psu_sp$PSU_ID
length(psu_list)

# set PSU list for statistical review
psu.drop <- c("P005","P008","P010","P012","P013","P014","P016","P025","P027","P029",
              "P033","P038","P040","P041","P042","P046","P048","P049","P057","P060",
              "P064","P070","P072","P074","P075","P076","P077","P078","P513",
              "PDPM","PBS1","PBS2","PBS3")

# subset list for analysis
psu_keep <- psu_list[! psu_list %in% psu.drop]
length(psu_keep)

# ---- subset the shapefile to the statistical-review PSUs ----------------------
psu_statrev <- psu_sp[psu_sp$PSU_ID %in% psu_keep, ]
nrow(psu_statrev)                      # should be 54

# check: any names in psu.drop that are not in the shapefile (typos)?
setdiff(psu.drop, psu_list)            # character(0) means none

# save the subset as a new shapefile (overwrites an earlier version)
statrev_file <- './data/spatial/PSU_statrev.shp'
st_write(psu_statrev, statrev_file, delete_dsn = file.exists(statrev_file))

# graph the subset and save the figure
# graph the subset with PSU labels and save the figure
library(ggrepel)                                 # keeps labels from overlapping
psus_stat <- ggplot(psu_statrev) + 
  geom_sf(aes(fill = Region)) +
  geom_text_repel(aes(label = PSU_ID, geometry = geometry),
                  stat = "sf_coordinates",       # label at each PSU's centre
                  size = 2, min.segment.length = 0, segment.size = 0.2,
                  max.overlaps = Inf, seed = 1) +  # label every PSU; same layout each run
  scale_x_continuous(breaks = seq(-80.9, -80.3, by = 0.2)) +   # fewer longitude labels so they do not overlap
  labs(title = paste0("Statistical review PSUs (n = ", nrow(psu_statrev), ")"),
       x = NULL, y = NULL)
# psus_stat
# ggsave("./figures/psus_x_region_stat.jpg", plot = psus_stat, width = 7, height = 9, units = "in", dpi = 300)

#----------------------------------------------------------------------------



