
# Spatial Model for Varying Percent Cover 

# response variable: percent cover of species by habitat for each PSU
# 

library(sf)
library('R-INLA')
library(ggplot2)

# ==============================================================================
# LOAD DATA SETS

# load vegetation analysis data (proc: plt_level_veg_analysis.R)
veg.dat <- read.csv('./data/processed/_veg_analysis_data.csv')
# ------------------------------------------------------------------------------

# 
beta <- Cover ~ hab_25 + f(spatial_field, model=spde)
model_fit <- inla(formula_beta, 
                  data=veg.dat, 
                  family="beta", 
                  control.predictor=list(A=A_matrix, compute=TRUE))
