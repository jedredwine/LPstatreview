# ==============================================================================

# File Name: env_data_QAQC.R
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
#-------------------------------------------------------------------------------

# DATA issues encountered by D. Gann for cleaned data 2026-03-23 (S. Bogan) 

{ 
  # Inconsistency of habitat names
  # -999 for NA
  # non-random PSUs -- 513 and 220? - 220 should be included in stat review
  # plots outside PSUs
  # water depth SD too high for local variability
  
  
  ## First Cleaned Data
  
  # # load ENV data (Jay Sah raw data table converted to .csv modified column names)
  # # loc <- read.csv('./data/processed/plotsRef_byCycle.csv')
  # # env <- read.csv('./data/processed/envData_cln.csv')
  # # head(env)
  # # nrow(env)
  # 
  # # # generate PSU and PLOT_ID -- first time only then save
  # # env <- separate(env, PLOT_ID, into = c('PSU','PLOT'),sep = c(4))
  # 
  # # check NA status for location --> remove because point might fall outside cluster distance tolerance
  # # check NA status for location --> elevation
  # table(is.na(env$EAST_UTM_NAD83))
  # table(is.na(env$NORTH_UTM_NAD83))
  # table(!is.na(env$GR_ELEV))
  # 
  # env[is.na(env$EAST_UTM_NAD83),]
  # 
  # # check for WD errors
  # env$WD_SD <- apply(env[, c("WD1","WD2","WD3")], 1, function(x) sd(x, na.rm=TRUE))
  # env$WD_SD[!is.na(env$WD_SD) & env$WD_SD > 50]
  # 
  # # check habitat classes and MAP classes
  # as.data.frame(table(env$HABITAT_L2))                # typos fixed, but classes are still redundant or inconsistent in descriptors
  # as.data.frame(table(env$MAP_CLASS)) # -- omit                # many non-map class labels
  # 
  # # dropping sites that are outside of PSU boundary and those > 80 (added in cycle 3)
  # # check HABITAT_L2 against MAP_CLASS # -- omit
  # table(env$HABITAT_L2,env$MAP_CLASS)
  # # ------------------------------------------------------------------------------
  # # plot ELE and save to jpeg
  # psu.ELE.HAB <- ggplot(env, aes(x=PSU,y=GR_ELEV,fill=HABITAT_L2)) +
  #   geom_boxplot() +
  #   # geom_text(aes(label=Freq),color="black",size=3) +
  #   # scale_fill_gradient(low='white',high='slateblue') +
  #   # scale_x_discrete(labels=c("Cycle 1","Cycle 2","Cycle 3")) +
  #   labs(x='PSU', y='Ground Elevation (cm)',fill = "Habitat") +
  #   theme_minimal()
  # 
  # ggsave("./figures/psus_ELE_byHabitat.jpg", plot = psu.ELE.HAB, width = 10, height = 5, dpi = 400, device = "jpeg")
}
# ==============================================================================

# DATA issues encountered by D. Gann for cleaned data 2026-05-16 (J. Sah)


# ==============================================================================
# load ENV data (Jay Sah raw data table (2026-05-16) converted to .csv, column names fixed: no underscores at beginning, changed: WD_mean_cm, Class, EDEN_based_elev_cm CLAJAM_ht_cm)
loc <- read.csv('./data/processed/C123_Yr1_5_ALL_Plots_locations.csv')
env <- read.csv('./data/processed/C123_Yr1_5_ALL_Plots_envData.csv')
head(env)
nrow(env)

# check location in location files where C1 differs from C2 and C3


# check env locations and decide if we can drop columns in this file
table(is.na(env$X_NAD83))
table(is.na(env$Y_NAD83))
table(!is.na(env$EDEN_based_elev_cm))
table(!is.na(env$PSUID))
# ------------------------------------------------------------------------------
# subset plots to final PSU list
env <- env[env$PSUID %in% psu_keep,]

# check PSUs
table(env$PSUID)
length(unique(env$PSUID))
# ------------------------------------------------------------------------------

# PLOT LEVEL QA/QC

{
# check records with no location info
table(env[is.na(env$X_NAD83),]$PSUID,env[is.na(env$X_NAD83),]$Cluster)  # PSU 17, Clusters 48,49,50 in Cycle 1, Year 2

# convert plot data to spatial data frame
plot_sp <- st_as_sf(env[!is.na(env$X_NAD83),], coords = c("X_NAD83", "Y_NAD83"), crs = 26917)

# check location coordinate consistency across time
coord_test <- env %>%
  group_by(PlotID_New) %>%
  summarise(East_mm = mean(X_NAD83),
            East_sd = sd(X_NAD83),
            North_mm = mean(Y_NAD83),
            North_sd = sd(Y_NAD83))

# write summary to csv
write.csv(coord_test,'./analysis/QAQC/plot_coordinate_consistency.csv')
# ----------------------
# convert to longform for plotting
coord_test_lf <- coord_test[,c('PlotID_New','East_sd','North_sd')] %>%
    pivot_longer(
      cols = c(East_sd,North_sd),
      names_to = 'variable',
      values_to = 'value'
    )

# plot standard deviations
plot.coord.sd <- ggplot(coord_test_lf[! is.na(coord_test_lf$value),], aes(x=variable,y=value)) +
  geom_boxplot() +
  labs(x='Coordinate', y='Coordiante SD (m)') +
  theme_minimal()

ggsave("./figures/plot_coord_sd.jpg", plot = plot.coord.sd, width = 10, height = 5, dpi = 400, device = "jpeg")
# ----------------------
# summarize spatial consistency of plots within PSUs
plot_psu_sp <- st_join(plot_sp,psu_statrev,left=TRUE)

# group by PSU and count points
summary_plot_counts_PSU <- plot_psu_sp %>%
  group_by(PSU_ID) %>%
  summarise(point_count = n())
print(summary_plot_counts_PSU, n=100)

# write summary to csv
write.csv(as.data.frame(summary_plot_counts_PSU)[,c("PSU_ID","point_count")],'./analysis/QAQC/plot_psu_count.csv')

# identify plot outside of PSUs & write to file
non_intersecting_pts <- plot_psu_sp %>% filter(is.na(PSU_ID))

# write summary to csv
write.csv(as.data.frame(non_intersecting_pts)[,c("C123Merged_EnvSNO","C123_Plot_SNO","PlotID_New","PSUID","Cycle.x","Cycle_Year")],'./analysis/QAQC/plot_no_psu.csv')

# summarize plots by PSU an Cycle
write.csv(as.data.frame(table(non_intersecting_pts$PSUID)),'./analysis/QAQC/plot_no_psu_count.csv')

# ----------------------
# identify plots in wrong PSUs & write to file
intersecting_pts <- plot_psu_sp %>% filter(!is.na(PSU_ID))

plot_psu_sp_wrongPSU <- intersecting_pts[intersecting_pts$PSUID != intersecting_pts$PSU_ID,]

# write summary to csv
write.csv(as.data.frame(plot_psu_sp_wrongPSU)[,c("C123Merged_EnvSNO","C123_Plot_SNO","PlotID_New","PSU.x","PSU.y","Cycle.x","Cycle_Year")],'./analysis/QAQC/plot_wrong_psu.csv')
}
# ==============================================================================
# SSU-LEVEL QA/QC: fidelity of sampled plot locations to the sampling design
#   Design: plot (3 per cluster) -> cluster (5 per SSU) -> SSU (16 per PSU) -> PSU
#   Unit counted: one sampled plot location in one census (Cycle C1, C2, C3)
#   Outputs (./analysis/QAQC/):
#     ssu_plot_count_by_cycle.csv       plots physically in each SSU, by cycle (wide)
#     ssu_plot_count_by_cycle_long.csv  same, long, with designated/correct counts
#     ssu_fidelity_by_psu_cycle.csv     per PSU and cycle: counts by location status
#     plot_ssu_exceptions.csv           every plot location not in its correct SSU
#     plot_ssu_exception_counts.csv     exception counts by status and cycle
# ==============================================================================
{
# ---- settings: edit to match SSU.shp ------------------------------------------
ssu_file      <- "./data/spatial/SSU.shp"
ssu_psu_field <- "PSU_ID"   # field in SSU.shp with the PSU ("P006" or 6 both work)
ssu_id_field  <- "SSU_num"  # field in SSU.shp with the SSU number within the PSU (1-16)
n_ssu_design  <- 16         # SSUs per PSU in the design

# Designated SSU of each plot, in order of preference:
#   1. the SSU_num column added to the env data by the location step
#      (configuration section 8, from the official plot locations workbook)
#   2. a lookup file with columns PSUID, Cluster, SSU_design (one row per cluster)
#   3. otherwise, the SSU holding most of the cluster's plot locations
#      (internal consistency only: flags plots that drifted from their cluster)
ssu_design_file <- "./data/processed/cluster_ssu_design.csv"
# -------------------------------------------------------------------------------

if (!exists("psu_statrev")) source("scripts/__configuration.R")

# PSU IDs as "P006" whether stored as "P006", "6" or 6
std_psu <- function(x) {
  x <- trimws(as.character(x))
  ifelse(grepl("^[0-9]+$", x), sprintf("P%03d", suppressWarnings(as.integer(x))), x)
}

# ---- SSU layer -------------------------------------------------------------------
ssu_q <- st_read(ssu_file, quiet = TRUE)
if (is.na(st_crs(ssu_q))) {
  warning("SSU.shp has no CRS; assuming it matches the PSU layer (EPSG:26917).")
  st_crs(ssu_q) <- st_crs(psu_statrev)
} else {
  ssu_q <- st_transform(ssu_q, st_crs(psu_statrev))
}
ssu_q <- ssu_q %>%
  transmute(SSU_PSU = std_psu(.data[[ssu_psu_field]]),
            SSU     = as.integer(.data[[ssu_id_field]]))
ssu_q <- ssu_q[ssu_q$SSU_PSU %in% psu_keep, ]

# check the SSU layer against the design (16 SSUs per PSU)
ssu_per_psu <- ssu_q %>% st_drop_geometry() %>% count(SSU_PSU, name = "n_SSU")
print(table(ssu_per_psu$n_SSU))                              # should all be 16
setdiff(psu_keep, ssu_per_psu$SSU_PSU)                       # PSUs with no SSUs in SSU.shp
ssu_per_psu[ssu_per_psu$n_SSU != n_ssu_design, ]             # PSUs with too few / many SSUs

# ---- sampled plot locations: one row per plot x cycle ---------------------------
# C1 records have a blank PlotSamp_YN; "No" = location kept but not sampled
pv <- env %>%
  filter(PlotSamp_YN != "No") %>%
  mutate(Cluster = as.character(Cluster))

pv_sp <- st_as_sf(pv[!is.na(pv$X_NAD83) & !is.na(pv$Y_NAD83), ],
                  coords = c("X_NAD83", "Y_NAD83"), crs = 26917, remove = FALSE)

# PSU containing each location (PSUs do not overlap)
psu_hit <- st_intersects(pv_sp, psu_statrev)
pv_sp$PSU_located <- vapply(psu_hit, function(i) if (length(i)) psu_statrev$PSU_ID[i[1]] else NA_character_, "")

# SSU(s) containing each location; a point on a shared edge touches 2 SSUs
ssu_key <- paste(ssu_q$SSU_PSU, ssu_q$SSU, sep = "_")
ssu_hit <- st_intersects(pv_sp, ssu_q)
pv_sp$n_SSU_hits <- lengths(ssu_hit)
pv_sp$SSU_hits   <- vapply(ssu_hit, function(i) paste(ssu_key[i], collapse = ";"), "")

pv_loc <- st_drop_geometry(pv_sp)

# ---- designated SSU for each cluster ----------------------------------------------
first_hit <- function(h) sub(";.*$", "", h)
if ("SSU_num" %in% names(env)) {
  # per plot, from the official locations workbook (one value per PlotID_New)
  ssu_design <- env %>%
    transmute(PlotID_New, SSU_design = suppressWarnings(as.integer(SSU_num))) %>%
    distinct(PlotID_New, .keep_all = TRUE) %>%
    mutate(design_source = ifelse(is.na(SSU_design), "no SSU in workbook", "locations workbook"))
  message("SSU QAQC: designated SSU from SSU_num (plot locations workbook).")
} else if (file.exists(ssu_design_file)) {
  ssu_design <- read.csv(ssu_design_file, colClasses = "character") %>%
    transmute(PSUID = std_psu(PSUID), Cluster = Cluster,
              SSU_design = as.integer(SSU_design), design_source = "lookup file")
} else {
  ssu_design <- pv_loc %>%
    filter(n_SSU_hits >= 1) %>%
    mutate(key = first_hit(SSU_hits),
           SSU_PSU = sub("_[0-9]+$", "", key),
           SSU     = as.integer(sub("^.*_", "", key))) %>%
    filter(SSU_PSU == PSUID) %>%                              # only SSUs of the plot's own PSU
    count(PSUID, Cluster, SSU) %>%
    group_by(PSUID, Cluster) %>%
    mutate(n_tied = sum(n == max(n))) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(PSUID, Cluster, SSU_design = SSU,
              design_source = ifelse(n_tied > 1, "majority (tie)", "majority"))
  message("No ", ssu_design_file, ": designated SSU = SSU holding most of each cluster's plot locations.")
}

# ---- classify each sampled plot location -------------------------------------------
pv_all <- pv %>%
  left_join(pv_loc[, c("C123Merged_EnvSNO", "PSU_located", "n_SSU_hits", "SSU_hits")],
            by = "C123Merged_EnvSNO") %>%
  left_join(ssu_design,                                   # per plot, or per PSU x cluster
            by = if ("PlotID_New" %in% names(ssu_design)) "PlotID_New" else c("PSUID", "Cluster")) %>%
  mutate(
    design_key = paste(PSUID, SSU_design, sep = "_"),
    # on a shared edge, use the designated SSU if it is one of the SSUs touched
    SSU_key = ifelse(!is.na(n_SSU_hits) & n_SSU_hits > 1 &
                       mapply(function(h, k) k %in% strsplit(h, ";")[[1]], SSU_hits, design_key),
                     design_key, first_hit(SSU_hits)),
    SSU_key     = ifelse(SSU_key == "", NA, SSU_key),
    SSU_PSU     = sub("_[0-9]+$", "", SSU_key),
    SSU_located = suppressWarnings(as.integer(sub("^.*_", "", SSU_key))),
    status = case_when(
      is.na(X_NAD83) | is.na(Y_NAD83)  ~ "no coordinates",
      is.na(PSU_located)               ~ "outside PSU",
      PSU_located != PSUID             ~ "in another PSU",
      is.na(SSU_located)               ~ "in PSU, outside SSUs",
      SSU_PSU != PSUID                 ~ "in SSU of another PSU",
      is.na(SSU_design)                ~ "no designated SSU",
      SSU_located != SSU_design        ~ "wrong SSU",
      TRUE                             ~ "correct SSU"),
    on_SSU_edge = !is.na(n_SSU_hits) & n_SSU_hits > 1
  )

status_levels <- c("correct SSU", "wrong SSU", "in SSU of another PSU", "in PSU, outside SSUs",
                   "in another PSU", "outside PSU", "no coordinates", "no designated SSU")
pv_all$status <- factor(pv_all$status, levels = status_levels)

# overall check: every sampled plot location is counted once
table(pv_all$status, pv_all$Cycle, useNA = "ifany")

# ---- Table 1: plots physically within each SSU, by cycle ------------------------
# every SSU of every retained PSU is listed, including SSUs with no plots
ssu_grid <- tidyr::expand_grid(st_drop_geometry(ssu_q), Cycle = sort(unique(pv_all$Cycle)))

ssu_counts_long <- ssu_grid %>%
  left_join(pv_all %>% filter(!is.na(SSU_located)) %>%
              count(SSU_PSU, SSU = SSU_located, Cycle, name = "n_located"),
            by = c("SSU_PSU", "SSU", "Cycle")) %>%
  left_join(pv_all %>% filter(!is.na(SSU_design)) %>%
              count(SSU_PSU = PSUID, SSU = SSU_design, Cycle, name = "n_designated"),
            by = c("SSU_PSU", "SSU", "Cycle")) %>%
  left_join(pv_all %>% filter(status == "correct SSU") %>%
              count(SSU_PSU = PSUID, SSU = SSU_design, Cycle, name = "n_correct"),
            by = c("SSU_PSU", "SSU", "Cycle")) %>%
  mutate(across(c(n_located, n_designated, n_correct), ~ tidyr::replace_na(.x, 0L))) %>%
  rename(PSUID = SSU_PSU) %>%
  arrange(PSUID, SSU, Cycle)

ssu_counts_wide <- ssu_counts_long %>%
  select(PSUID, SSU, Cycle, n_located) %>%
  pivot_wider(names_from = Cycle, values_from = n_located, names_prefix = "plots_")

write.csv(ssu_counts_long, './analysis/QAQC/ssu_plot_count_by_cycle_long.csv', row.names = FALSE)
write.csv(ssu_counts_wide, './analysis/QAQC/ssu_plot_count_by_cycle.csv',      row.names = FALSE)

# ---- Table 2: fidelity summary per PSU and cycle -----------------------------------
ssu_fidelity <- pv_all %>%
  count(PSUID, Cycle, status, .drop = FALSE) %>%
  filter(PSUID %in% psu_keep) %>%
  pivot_wider(names_from = status, values_from = n, values_fill = 0) %>%
  left_join(pv_all %>% filter(!is.na(SSU_located), SSU_PSU == PSUID) %>%
              group_by(PSUID, Cycle) %>% summarise(n_SSU_with_plots = n_distinct(SSU_located), .groups = "drop"),
            by = c("PSUID", "Cycle")) %>%
  mutate(n_SSU_with_plots = tidyr::replace_na(n_SSU_with_plots, 0L),
         n_sampled   = rowSums(across(any_of(status_levels))),
         pct_correct = round(100 * `correct SSU` / n_sampled, 1)) %>%
  relocate(PSUID, Cycle, n_sampled, pct_correct, n_SSU_with_plots) %>%
  arrange(PSUID, Cycle)

write.csv(ssu_fidelity, './analysis/QAQC/ssu_fidelity_by_psu_cycle.csv', row.names = FALSE)

# ---- Table 3: plot locations not in their correct SSU ------------------------------
plot_ssu_exceptions <- pv_all %>%
  filter(status != "correct SSU") %>%
  select(C123Merged_EnvSNO, C123_Plot_SNO, PlotID_New, PSUID, Cluster, Plot_Pt, Cycle, Cycle_Year,
         X_NAD83, Y_NAD83, status, PSU_located, SSU_design, SSU_PSU, SSU_located,
         on_SSU_edge, design_source) %>%
  arrange(PSUID, Cluster, Plot_Pt, Cycle)

write.csv(plot_ssu_exceptions, './analysis/QAQC/plot_ssu_exceptions.csv', row.names = FALSE)

# ---- Table 4: exception counts by status and cycle ----------------------------------
plot_ssu_exception_counts <- pv_all %>%
  count(status, Cycle) %>%
  pivot_wider(names_from = Cycle, values_from = n, values_fill = 0) %>%
  mutate(Total = rowSums(across(-status)))

print(plot_ssu_exception_counts)
write.csv(plot_ssu_exception_counts, './analysis/QAQC/plot_ssu_exception_counts.csv', row.names = FALSE)

# not-sampled locations (PlotSamp_YN == "No"), excluded above, for reference
table(env$PlotSamp_YN == "No", env$Cycle)
}
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------

# Water Depth QA/QC
{
# identify WD standard deviations of greater 30 cm
env$WD_SD <- apply(env[, c("WD_1_cm","WD_2_cm","WD_3_cm")], 1, function(x) sd(x, na.rm=TRUE))
env[!is.na(env$WD_SD) & env$WD_SD > 30,]  # 5 records
}
# ------------------------------------------------------------------------------

# Elevation QA/QC
{
# check derived elevation consistency across time
ele_test <- env %>%
  group_by(PlotID_New) %>%
  summarise(ele_sd = sd(EDEN_based_elev_cm),
            ele_range = max(EDEN_based_elev_cm, na.rm = TRUE) - min(EDEN_based_elev_cm, na.rm = TRUE))
# ----------------------
# write summary to csv
write.csv(ele_test,'./analysis/QAQC/plot_elevation_consistency.csv')
# ----------------------
# plot standard deviations
plot.elev.sd <- ggplot(ele_test[!is.na(ele_test$ele_sd),], aes(x='',y=ele_sd)) +
  geom_boxplot() +
  labs(x='All Plots', y='Elevation SD (cm)') +
  theme_minimal()

ggsave("./figures/plot_elev_sd.jpg", plot = plot.elev.sd, width = 5, height = 5, dpi = 400, device = "jpeg")
# ----------------------
# plot range
plot.elev.rng <- ggplot(ele_test[!is.na(ele_test$ele_range),], aes(x='All Plots',y=ele_range)) +
  geom_boxplot() +
  labs(x='', y='Elevation Range (cm)') +
  theme_minimal()

ggsave("./figures/plot_elev_rng.jpg", plot = plot.elev.rng, width = 5, height = 5, dpi = 400, device = "jpeg")
# = = = = = = = = = = = =

# check derived elevation consistency across cycles 2 & 3
ele_test_c23 <- env[env$Cycle == "C2" | env$Cycle == "C3",] %>%
  group_by(PlotID_New) %>%
  summarise(ele_sd = sd(EDEN_based_elev_cm),
            ele_range = max(EDEN_based_elev_cm, na.rm = TRUE) - min(EDEN_based_elev_cm, na.rm = TRUE))
# ----------------------
# write summary to csv
write.csv(ele_test_c23,'./analysis/QAQC/plot_elevation_consistency_C2C3.csv')
# ----------------------
# plot standard deviations
plot.elev.c2c3.sd <- ggplot(ele_test_c23[!is.na(ele_test_c23$ele_sd),], aes(x='',y=ele_sd)) +
  geom_boxplot() +
  labs(x='All Plots', y='Elevation SD (cm)') +
  theme_minimal()

ggsave("./figures/plot_elev_C2C3_sd.jpg", plot = plot.elev.c2c3.sd, width = 5, height = 5, dpi = 400, device = "jpeg")
# ----------------------
# plot range
plot.elev.c2c3.rng <- ggplot(ele_test_c23[!is.na(ele_test_c23$ele_range),], aes(x='All Plots',y=ele_range)) +
  geom_boxplot() +
  labs(x='', y='Elevation Range (cm)') +
  theme_minimal()

ggsave("./figures/plot_elev_C2C3_rng.jpg", plot = plot.elev.c2c3.rng, width = 5, height = 5, dpi = 400, device = "jpeg")
}
# ------------------------------------------------------------------------------

# Vegetation Class QA/QC

# check habitat classes
as.data.frame(table(env$Class))       # typos initially fixed are wrong again, classes are still redundant or inconsistent in descriptors

# ==============================================================================

# PLOTS & ANALYSIS

# plot class differences in elevation by PSU
for (psu in unique(env$PSUID)){
  
  psu.ELE.HAB <- ggplot(env[env$PSUID == psu,], aes(x=psu,y=EDEN_based_elev_cm,fill=Class)) +
    geom_boxplot() +
    labs(y='Ground Elevation (cm)',fill = "Habitat") +
    theme_minimal()
  
  ggsave(paste0('./figures/PSU_ELE_x_HAB/',psu,'_ele_x_hab.jpg'), plot = psu.ELE.HAB, width = 10, height = 5, dpi = 400, device = "jpeg")
}


