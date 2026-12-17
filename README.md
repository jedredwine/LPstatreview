# Ridge & Slough Landscape Panel Statistical Review

### Objectives & Goals
This is the work environment for the Ridge & Slough Landscape Panel Statistical 
Review of the Restoration, Coordination, Verification (RECOVER) for the 
Comprehensive Everglades Restoration Plan (CERP).

The purpose of the review is to ensure that the sampling design is likely to detect that the effects of restoration of flows to the Everglades results in appropriate shifts in plant species composition and recovery of the ridge slough and tree island landscape.

### Getting started
1. Clone the repository and open `LPstatReview.Rproj` in RStudio. All paths are relative to the project root.
2. At the top of any analysis, run the configuration:
   ```r
   source("scripts/__configuration.R")        # default profile: stat_review (54 PSUs)
   # lp_profile <- "full_program"; source("scripts/__configuration.R")   # all data
   ```
   It prints the profile, the number of PSUs kept, and any expected input files that are missing.
3. Read `CLAUDE.md` for working rules and `decisions.md` for why things are done the way they are.

### Analysis pipeline
| Step | Purpose | Main scripts (current names) |
|---|---|---|
| 0. Configuration | choose report profile, PSU list, paths | `__configuration.R` |
| 1. QAQC | check and clean **all** data (ignores the profile) | `plot_QAQC.R`, `env_data_QAQC.R`, `_env_data_summary.R` |
| 2. Organize | apply the profile subset; build analysis data sets | `plot_level_veg_analysis_prep.R`, `plot_level_veg_analysis_nlme.R` (data-build sections) |
| 3. Models | model ladder, model selection, statistical summaries | `model_development.R`, `Model_summary_table.R`, `Indicator species analysis_c1/c2/c3.R` |
| 4. Simulation | simulate degrees of change to test the design | *to be added* |
| 5. Report | LaTeX report built from saved outputs | *to be added* (`report/`) |

Exploratory scripts (not part of the pipeline): `bayes_model.R`, `spatial_model.R`, `nlme_veg_enp.R`.
Earlier versions kept for reference: `plot_level_veg_analysis.R`, `plot_level_veg_analysis_jr.R`.

### Repository Folder Structure

#### analysis
- `QAQC/`: data QAQC output for data review and error checks
- `Indicator_Species_Analysis/`: indicator species results and diagnostics by cycle, PSU and region
- `tests_models/`: saved statistical models and test results (created when first used)

#### data
- `raw_data/`: raw datasheets (never edited by hand or by code)
- `processed/`: cleaned and filtered data
- `spatial/`: spatial vector and raster data

#### docs
Supporting documents of sampling designs, field protocols, QAQC protocol.

#### figures
Data visualization and associated descriptive summary statistics. The root contains global summaries; subfolders contain individual unit summaries (e.g., plot, PSU):
- at different focal scales (plot, cluster, psu, lsu)
- variables of interest (SOI = species of interest, COM = community, HAB = habitat)
- environmental variables (ELE = elevation, WD = water depth, HP = hydroperiod)

#### tables
Report-ready tables (CSV, HTML, Word), e.g. plots per PSU per cycle and the model summary.

#### scripts
Scripts for configuration, QAQC, data organization, models and visualization (see the pipeline table above).

#### _archive folders
Contain deprecated versions of scripts and data files.
