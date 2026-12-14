# ==============================================================================
# File Name: CONFIGURATION (__configuration.R)
# Purpose: data set and variable definitions for analysis preparation.
#          Step 0 of the pipeline: source this at the top of every analysis.
# Author: Dan Gann; statrev subset/map J. Redwine; profiles and input checks
#         added in the Phase 1 cleanup (2026-12)
# email: gannd@fiu.edu
#
# Usage (run from the project root, i.e. open LPstatReview.Rproj):
#   source("scripts/__configuration.R")                  # default: stat_review
#   lp_profile <- "full_program"; source("scripts/__configuration.R")
#   # or from a terminal:  LP_PROFILE=full_program Rscript some_script.R
#
#   To (re)write PSU_statrev.shp and the two PSU maps, set this first:
#   make_outputs <- TRUE; source("scripts/__configuration.R")
#
# Creates:
#   cfg          list of settings for the chosen profile
#   psu_sp       PSU spatial layer, all sampled PSUs (sf)
#   psu_list     all PSU IDs in the layer
#   psu.drop     PSUs excluded under this profile
#   psu_keep     PSUs retained for analysis (54 for stat_review)
#   psu_statrev  psu_sp subset to psu_keep (sf)
#   psus_all, psus_stat   ggplot maps (all PSUs; retained PSUs with labels)
#
# Rule agreed by the team: QAQC checks ALL data; the profile's subsetting is
# applied from the "organize data" step on (see decisions.md).
#
# Required:
#   (1) PSU spatial layer (./data/spatial/PSU_ALL_Sampled.shp)
#   (2) R packages: sf, ggplot2, ggrepel
# ==============================================================================
library(sf)
library(ggplot2)
library(ggrepel)                                 # keeps map labels from overlapping
#-------------------------------------------------------------------------------

# ---- 1. Choose profile -------------------------------------------------------
if (!exists("lp_profile"))   lp_profile   <- Sys.getenv("LP_PROFILE", "stat_review")
if (!exists("make_outputs")) make_outputs <- FALSE

# set PSU list for statistical review (excluded PSUs; yields 54 of 87)
psu.drop.stat_review <- c("P005","P008","P010","P012","P013","P014","P016","P025","P027","P029",
                          "P033","P038","P040","P041","P042","P046","P048","P049","P057","P060",
                          "P064","P070","P072","P074","P075","P076","P077","P078","P513",
                          "PDPM","PBS1","PBS2","PBS3")

profiles <- list(
  # current project: statistical review of the monitoring program
  stat_review = list(
    description    = "Statistical review: selected PSUs",
    psu_drop       = psu.drop.stat_review,
    cycles         = c("C1", "C2", "C3"),
    fn_groups      = c("ridge", "slough", "transition"),
    expected_n_psu = 54
  ),
  # all data collected; TODO (team): confirm whether PDPM / PBS1-3 / P513 belong here
  full_program = list(
    description    = "Full program: all sampled PSUs",
    psu_drop       = character(0),
    cycles         = c("C1", "C2", "C3"),
    fn_groups      = c("ridge", "slough", "transition"),
    expected_n_psu = NA
  )
)

if (!lp_profile %in% names(profiles)) {
  stop("Unknown profile '", lp_profile, "'. Choose one of: ",
       paste(names(profiles), collapse = ", "))
}
cfg <- profiles[[lp_profile]]
cfg$profile <- lp_profile

# ---- 2. Shared paths (relative to project root) ------------------------------
cfg$paths <- list(
  raw        = "./data/raw_data",
  processed  = "./data/processed",
  spatial    = "./data/spatial",
  qaqc       = "./analysis/QAQC",
  models     = "./analysis/tests_models",
  figures    = "./figures",
  tables     = "./tables"
)

# ---- 3. Check that key inputs exist ------------------------------------------
# Files read by current scripts. Missing files are reported, not fatal.
cfg$inputs <- c(
  psu_layer      = "./data/spatial/PSU_ALL_Sampled.shp",
  psu_statrev    = "./data/spatial/PSU_statrev.shp",
  psu_sampled    = "./data/processed/C123_Yr1-5_PSU_Sampled.csv",
  plot_locations = "./data/processed/C123_Yr1_5_ALL_Plots_locations.csv",
  plot_env       = "./data/processed/C123_Yr1_5_ALL_Plots_envData.csv",
  plot_habs_smpl = "./data/processed/C123_Yr1_5_ALL_Plots_locations_habs_smpl.csv",
  spp_cover      = "./data/processed/C123_Yr1_5_ALL_SppCover_Final.csv",
  spp_fn_types   = "./data/processed/spp_functional_types.csv",
  veg_analysis   = "./data/processed/_veg_analysis_data.csv",
  vg_mdl_new     = "./data/processed/vg_mdl.new.csv"
)
missing_inputs <- cfg$inputs[!file.exists(cfg$inputs)]
if (length(missing_inputs) > 0) {
  message("Configuration: ", length(missing_inputs), " input file(s) not found:\n  ",
          paste(names(missing_inputs), missing_inputs, sep = " = ", collapse = "\n  "))
}

# ---- 4. PSU layer and analysis list ------------------------------------------
# load PSU shapefile with all sampled PSUs
psu_sp <- st_read(cfg$inputs[["psu_layer"]], quiet = TRUE)

# PSU list
psu_list <- psu_sp$PSU_ID

# PSUs excluded under this profile
psu.drop <- cfg$psu_drop

# check: any names in psu.drop that are not in the shapefile (typos)?
drop_not_found <- setdiff(psu.drop, psu_list)
if (length(drop_not_found) > 0) {
  warning("psu.drop names not in PSU_ALL_Sampled.shp: ", paste(drop_not_found, collapse = ", "))
}

# subset list for analysis
psu_keep <- psu_list[! psu_list %in% psu.drop]
cfg$psu_keep <- psu_keep

if (!is.na(cfg$expected_n_psu) && length(psu_keep) != cfg$expected_n_psu) {
  warning("Profile '", lp_profile, "' expects ", cfg$expected_n_psu,
          " PSUs but psu_keep has ", length(psu_keep), ".")
}
message("Configuration: profile '", lp_profile, "' - ", cfg$description, "; ",
        length(psu_keep), " of ", length(psu_list), " PSUs retained.")

# ---- 5. Subset the shapefile to the retained PSUs ----------------------------
psu_statrev <- psu_sp[psu_sp$PSU_ID %in% psu_keep, ]

# ---- 6. Maps -----------------------------------------------------------------
# all sampled PSUs
psus_all <- ggplot() +
  geom_sf(data = psu_sp, aes(fill = Region)) +
  scale_x_continuous(breaks = seq(-80.9, -80.3, by = 0.2))     # fewer longitude labels so they do not overlap

# retained PSUs with labels
psus_stat <- ggplot(psu_statrev) +
  geom_sf(aes(fill = Region)) +
  geom_text_repel(aes(label = PSU_ID, geometry = geometry),
                  stat = "sf_coordinates",       # label at each PSU's centre
                  size = 2, min.segment.length = 0, segment.size = 0.2,
                  max.overlaps = Inf, seed = 1) +  # label every PSU; same layout each run
  scale_x_continuous(breaks = seq(-80.9, -80.3, by = 0.2)) +   # fewer longitude labels so they do not overlap
  labs(title = paste0("Statistical review PSUs (n = ", nrow(psu_statrev), ")"),
       x = NULL, y = NULL)

# ---- 7. Write outputs only when asked (make_outputs <- TRUE) -----------------
# PSU_statrev.shp is the stat-review subset used by other scripts; it is only
# rewritten on request so that sourcing the config never changes data files.
if (isTRUE(make_outputs)) {
  if (lp_profile == "stat_review") {
    statrev_file <- './data/spatial/PSU_statrev.shp'
    st_write(psu_statrev, statrev_file, delete_dsn = file.exists(statrev_file), quiet = TRUE)
    ggsave("./figures/psus_x_region_stat.jpg", plot = psus_stat,
           width = 7, height = 9, units = "in", dpi = 300)
  }
  ggsave("./figures/psus_x_region_all.jpg", plot = psus_all,
         width = 6, height = 4, units = "in")
  message("Configuration: wrote PSU_statrev.shp and PSU maps.")
}
#-------------------------------------------------------------------------------
