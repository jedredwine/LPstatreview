# CLAUDE.md — guide for working in this repository

This file tells Claude (and any new team member) how this repository works.
Keep it short and current; record the *reasons* for choices in `decisions.md`.

## Project
Ridge & Slough Landscape Panel Statistical Review (RECOVER / CERP).
Goal: judge whether the monitoring design can detect restoration-driven shifts in
plant species composition and recovery of the ridge–slough–tree island landscape.

## Sampling design
Plot → Cluster → PSU → Region, sampled in cycles C1, C2, C3 (5-year cycles).
- Plot ID: `PlotID_New` (also `PlotID` in derived data); PSU: `PSU` / `PSU_ID`; cluster: `Cluster`
- Habitat classes: `hab_25`, `hab_09`; functional groups (`FNCODE`): ridge, slough, transition
- The current project (statistical review) uses 54 selected PSUs (see `scripts/__configuration.R`);
  their boundaries are in `data/spatial/PSU_statrev.shp`
- Official plot locations and SSU identity: `data/raw_data/C123_Yr1_5_ALL_Plots_locations.xlsx`
  (edit this, not the processed files); SSU boundaries: `data/spatial/SSU.shp` (16 per PSU)
- Plot habitat (with corrected hab_25): `data/processed/C123_Yr1_5_ALL_Plots_locations_habs_smpl.csv`

## Pipeline (team-agreed)
| Step | What | Scripts today (Phase 1 names) | Outputs |
|---|---|---|---|
| 0 Config | choose profile, PSU list, paths | `__configuration.R` | `cfg`, `psu_keep`, `psu_statrev`; on request `PSU_statrev.shp` + PSU maps |
| 0b Locations | apply official plot locations + SSU identity to env data (config section 8) | `_prep_locations.R` | updated `data/processed/` env files, `analysis/QAQC/location_update_*` |
| 1 QAQC | check and clean ALL data | `plot_QAQC.R`, `env_data_QAQC.R`, `_env_data_summary.R` | `analysis/QAQC/`, `data/processed/` |
| 2 Organize | apply profile subset, build analysis data | `plot_level_veg_analysis_prep.R`, data-build part of `plot_level_veg_analysis_nlme.R` | `data/processed/vg_mdl.new.csv`, `tables/` |
| 3 Models | model ladder, selection, summaries | `model_development.R`, `Model_summary_table.R`, indicator species scripts | `analysis/tests_models/`, `analysis/Indicator_Species_Analysis/`, `tables/` |
| 4 Simulation | simulate change to test design power | (to be written) | `analysis/simulation/` |
| 5 Report | LaTeX report from saved outputs | (to be written) | `report/` |

Exploratory, not part of the pipeline: `bayes_model.R`, `spatial_model.R`, `nlme_veg_enp.R`.
Utility: `SSU_generator.R` (splits PSUs into 16 subunits → `PSU_subunits.shp`).
Out of date, do not run: `habitat_class_merge.R` (see `decisions.md`).
Earlier versions: `plot_level_veg_analysis.R`, `plot_level_veg_analysis_jr.R`.
Phase 2 will rename scripts with step prefixes (`00_`, `1x_`, `2x_` …).

## Rules
1. **Run everything from the project root** (open `LPstatReview.Rproj`). Use relative paths
   (`./data/...`), never `C:/Users/...` or other machine-specific paths.
2. **Source the config first:** `source("scripts/__configuration.R")`. Change profile with
   `lp_profile <- "full_program"` before sourcing, or `LP_PROFILE=full_program`.
   Sourcing never writes files; set `make_outputs <- TRUE` first to rewrite
   `data/spatial/PSU_statrev.shp` and the PSU maps.
3. **QAQC ignores the profile.** It checks all data. Subsetting to `psu_keep` starts at Step 2.
4. **Never edit files in `data/raw_data/`.** Corrections are made in code and documented.
5. **The report only reads saved outputs** (`tables/`, `figures/`, `analysis/`); it never refits
   models or reruns simulations.
6. **Match folder-name case exactly** (e.g. `figures/PSU_ELE_x_HAB/`) so code works on Mac/Linux.
7. Superseded scripts and data go to the nearest `_archive/` folder, not deleted.
8. Every script starts with a header: file name, author, purpose, required inputs, outputs.
9. Work on a branch and open a pull request; don't commit directly to `main`.
   Never commit unresolved merge-conflict markers (`<<<<<<<`, `=======`, `>>>>>>>`).

## Key R packages
glmmTMB, DHARMa, nlme, sf, terra, spdep, dplyr, tidyr, ggplot2, gt, vegan, indicspecies, readxl.

## Where to look
- Why something was done a certain way: `decisions.md`
- Known problems and missing inputs: "Open issues" in `decisions.md`
