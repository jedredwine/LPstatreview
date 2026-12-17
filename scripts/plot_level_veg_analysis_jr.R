

# File name: plot_level_veg_analysis_jr.R
# Author: Dan Gann, with extensive modifications by Jed Redwine
# email: gannd@fiu.edu, jredwine@fiu.edu

# Required: PSU sampling info (LP_R&S_C123_Yr1-5_PSU_Sampled.csv)...and more
#-------------------------------------------------------------------------------
library(sf)
library(terra)
library(tidyr)
library(dplyr)
library(ggplot2)
library(rstatix)
library(Rmisc)
library(spdep)
# ==============================================================================


# # load PSU shapefile with final approved LS analysis PSUs
# psu_sp <- sf::st_read('./data/spatial/PSU_statrev.shp')
# x11()
# psus_region_nums <- ggplot(psu_sp) + 
#   geom_sf(aes(fill = Region)) +
#   geom_sf_text(aes(label = PSU_N), size = 3) +
#   theme_minimal()
# psus_region_nums # plots the PSUs contained in the valid design and displays PSU number colored by region
# 
# ggsave("./figures/psus_x_region_nums.jpg", width = 6, height = 4, units = "in")
# 

# # PSU list
# psu_list <- psu_sp$PSU_N
# psu_list <- psu_list[order(psu_list)]
# length(psu_list)

# ------------------------------------------------------------------------------
# load updated PSU data (modified Gann -- removed all PSUs outside of scope)
# JR - this is the same information as the file
psu <- read.csv('./data/processed/C123_Yr1-5_PSU_Sampled.csv')
head(psu)
nrow(psu)

# PSU list
psu_valid <- psu$PSU_ID
length(psu_valid)

# region list
rgn_valid <- unique(psu$Region)
# ------------------------------------------------------------------------------
# load vegetation data
veg_all <- read.csv('./data/processed/C123_Yr1_5_ALL_SppCover_Final.csv')
nrow(veg_all)

# species list
sp_list <- as.data.frame(table(veg_all$SPCODE));names(sp_list) <- c('SPCODE','freq')

# write to table
# write.csv(sp_list,'./data/processed/C123_Yr1_5_ALL_SppCover_list_freq.csv') #only needed to be written once
# ------------------------------------------------------------------------------
# check PSU count and plot surveys
veg <- veg_all[veg_all$PSU %in% psu_valid,] #filters veg information down to only observations within statistical design PSUs
nrow(veg)

table(veg$PSUID)
length(unique(veg$PSUID))

# species list
sp_list_des <- as.data.frame(table(veg$SPCODE));names(sp_list) <- c('SPCODE','freq')

# add Custer ID
veg$ClusterID <- substring(veg$PlotID,1,6)

# add plot ID
veg$PlotID_Cycle <- paste(veg$PlotID,veg$Cycle,sep='_') #this serves as unique identifier of each sampling plot

# convert cover to numeric
# develop a list of cover values and identify the frequency of their occurrence
cover_val_list <- as.data.frame(table(veg$Cover));names(cover_val_list) <- c('Cover','freq') 
na_rows <- veg[veg$Cover == "-999",]

veg$Cover <- as.integer(veg$Cover)
head(veg)
# ------------------------------------------------------------------------------
# # add mean cover by functional class
# # load functional type class table
fnc_tbl <- read.csv('./data/processed/spp_functional_types.csv')

# # join functional class to vegetation data
veg_all <- merge(veg,fnc_tbl,by= "SPCODE", x.all=TRUE)
# ------------------------------------------------------------------------------

# load plot classification data
plot_cls <- read.csv('./data/processed/C123_Yr1_5_ALL_Plots_locations_habs_smpl.csv')
#x11();plot(plot_cls)
head(plot_cls);nrow(plot_cls)
table(plot_cls$PSU,plot_cls$hab_09)

# identical(habs$C123_Plot_, plot_cls$C123_Plot_SNO) #determines that files contain identically sorted rows

plot_cls_hab <- as.data.frame(plot_cls[plot_cls$hab_09 != '',])
head(plot_cls_hab)
# ------------------------------------------------------------------------------

# Plotting and Analysis

#-------------------------------------------------------------------------------

# Summarize plot level species change by Plot, Habitat Type, PSU  and Region
#     -- loop over all species of interest

# set region of interest
rgn <- 'ENP'

# select sub-regions that match region of interest
rgn_cur <- rgn_valid[grepl(rgn, rgn_valid, fixed = TRUE)] 

# subset PSU list for ROI
psu_cur <- psu$PSU_ID[psu$Region %in% rgn_cur]

# subset plots for ROI
veg_cur <- veg_all[veg$PSUID %in% psu_cur,]
head(veg_cur)
# ------------------------------------------------------------------------------
plot_list_cycle <- as.data.frame(unique(veg_cur$PlotID_Cycle));names(plot_list_cycle) <- 'PlotID_Cycle'
plot_list_cycle$PlotID <- substr(plot_list_cycle$PlotID_Cycle,1,8)

# species of interest list (no more than 9)
soi_list <- c('CLAJAM','TYPDOM','ELECEL','NYMODO','NYMAQU','UTRPUR')
# ------------------------------------------------------------------------------
# generate plot_cycle_soi table
cy_list <- c('C1','C2','C3')

# # Generate combinations
# combos <- expand.grid(list(plot_list_cycle[,1],soi_list),stringsAsFactors = FALSE)

# join with underscore
plot_cycle_sp_list <- as.data.frame(apply(combos, 1, paste, collapse = "_"));names(plot_cycle_sp_list) <- 'plot_cycle_sp'
plot_cycle_sp_list$PlotID <- substring(plot_cycle_sp_list$plot_cycle_sp,1,8)
head(plot_cycle_sp_list)

# merge habitat data to plot vegetation data 
plot_cycle_sp_list <- merge(plot_cycle_sp_list,plot_cls[c('PlotID_New','hab_09','C3_X_NAD83','C3_Y_NAD83')], by.x='PlotID', by.y='PlotID_New')
head(plot_cycle_sp_list)
# ------------------------------------------------------------------------------
# ...
veg_cur$plot_cycle_sp <- paste(veg_cur$PlotID_Cycle,veg_cur$FNCODE,sep='_')

# merge data frames outer left join
veg_anl <- merge(plot_cycle_sp_list,veg_cur[,c('plot_cycle_sp','FNCODE','Cover')],by='plot_cycle_sp',all.x=TRUE)
head(veg_anl,200)
veg_anl$SPCODE <- substring(veg_anl$plot_cycle_sp,13,18)
veg_anl$Cover[is.na(veg_anl$Cover)] <- 0
veg_anl$PSUID <- substring(veg_anl$plot_cycle_sp,1,4)
veg_anl$PlotID <- substring(veg_anl$plot_cycle_sp,1,8)
veg_anl$ClusterID <- substring(veg_anl$plot_cycle_sp,1,6)
veg_anl$Cycle <- substring(veg_anl$plot_cycle_sp,10,11)

# # stats summary collector
# stats.df <- data.frame(PSU = character(), SPCODE=character(), n = integer(),stat = numeric(),df=integer(),p=numeric())

# ------------------------------------------------------------------------------
# test for spatial autocorrelation to test assumption that samples could have been drawn with simple random procedure
soi <- "CLAJAM"

for (PSU in psu_cur){
  veg_anl_PSU <- veg_anl[veg_anl$PSUID == PSU,]
  head(veg_anl_PSU)
  
  # test for spatial autocorrelation to test assumption that samples could have been drawn with simple random procedure
  for (cy in cy_list){
    
    soi_PSU_cy <- veg_anl_PSU[veg_anl_PSU$SPCODE == soi & veg_anl_PSU$Cycle == cy,]
    if(nrow(soi_PSU_cy) > 5){
      
      mdl_0 <- lm(Cover ~ 1, data = soi_PSU_cy)
      
      # spatial weights matrix
      suppressWarnings({nb_points <- knn2nb(knearneigh(soi_PSU_cy[, c("C3_X_NAD83", "C3_Y_NAD83")], k = 7))})
      listw_points <- nb2listw(nb_points, style = "W")
      
      # test spatial autocorrelation in residuals Null: no spatial autocorrelation
      test_stat <- lm.morantest(mdl_0, listw_points)
      print(paste0("FOr ",soi," in ",PSU," and Cycle",cy,", p-value for M-I is:",test_stat$p.value))
    }
  }
}
# ------------------------------------------------------------------------------
# for PSU of interest and species of interest (SOI) plot habitat specific species abundance trends
for (PSU in psu_cur){
  veg_anl_PSU <- veg_anl[veg_anl$PSUID == PSU,]
  head(veg_anl_PSU)
  
  # summarySE provides the standard deviation, standard error of the mean, and a (default 95%) confidence interval
  stats <- summarySE(veg_anl_PSU, measurevar="Cover", groupvars=c("Cycle","SPCODE","hab_09"))
 
  p <- ggplot(veg_anl_PSU, aes(x = Cycle, y = Cover, group = hab_09, color=hab_09)) +
    geom_line(aes(group = PlotID), colour = "grey70", alpha = 0.7) +
    geom_point(aes(group = PlotID), colour = "grey30", size = 1.5) +
    #geom_errorbar() +
    stat_summary(fun = mean, geom = "point",size = 3.5) +
    stat_summary(fun = mean, geom = "line", size = 1.2) +
    labs(title = paste("Species Cover Change in PSU",PSU),
         x = "Cycle", y = "Cover") +
    theme_minimal(base_size = 13) +
    facet_wrap(~ SPCODE)

  # plot change of SOI of plot by PSU
  ggsave(paste0('./figures/SOI_trend_by_PSU/v2/',PSU,'_SOI_trend.jpg'), 
         plot = p, width = 10, height = 10, dpi = 400, device = "jpeg")
  
  # write summary stats to file
  write.csv(stats,paste0('./figures/SOI_trend_by_PSU/v2/',PSU,'_SOI_trend_stats_v2.csv'))

  # # for species of interest (SOI) test for significance of change
  # for (soi in soi_list){
  #   
  #   # remove unreplicated plots
  #   with(veg_soi_cur, table(PlotID, Cycle))
  #   
  #   print(soi)
  #   veg_soi_cur <- veg_anl_PSU[veg_anl_PSU$SPCODE == soi,]
  #   head(veg_soi_cur)
  # 
  #   veg_soi_cur$Cover_prp <- veg_soi_cur$Cover/100
  #   
  #   # test difference by PSU --> which test? and at what level?
  #   soi_mdl.stats <- test|model(Cover ~ Cycle | PlotID)
  #   
  #   stats.df <- rbind(stats.df, c(PSU,soi,soi_mdl.stats$n,soi_mdl.stats$statistic,soi_mdl.stats$df,soi_mdl.stats$p))
  # }
}
# # write stats summary table to file
# write.csv(stats.df,paste0('./figures/SOI_trend_by_PSU/SOI_trend_PlotID_mdl',rgn,'.csv'))


## EOF








