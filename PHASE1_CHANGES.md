# Phase 1 cleanup — change log

Goal: make the repository runnable by every team member and document the agreed
pipeline, **without renaming scripts or reorganizing data** (that is Phase 2).

This version is built on top of `jr-edits` (P220 added; hab_25 corrected for 15 plots;
J. Redwine's QAQC and configuration edits) merged with `main` (D. Gann's 2026-12-11 QAQC
update). How the merge conflicts were resolved is described at the end.

## Fixes that stopped scripts from running

| File | Problem | Fix |
|---|---|---|
| `scripts/Indicator species analysis_c1.R` | Unresolved Git merge conflict (5 blocks); R could not read the file | Kept the newer side of each block, which matches the c2 and c3 scripts line for line |
| `scripts/plot_level_veg_analysis_nlme.R` | Leftover merge markers near line 836; the discarded side saved `p_region`, which is never created | Removed the markers and the `p_region` save; kept the `cover_by_psu.png` save |
| `scripts/plot_level_veg_analysis_nlme.R` | `dev.off()` with no open device (errors when sourced); an uncommented section title | `if (dev.cur() > 1) dev.off()`; added `#` |
| `scripts/plot_level_veg_analysis_nlme.R`, `scripts/plot_level_veg_analysis.R` | A loop's opening line was commented out but its closing `}` was not | Commented out the closing `}` |
| `scripts/bayes_model.R` | Unfinished line `mdata <- cbind(veg_locs_reg$)` | Commented out with a TODO |
| `scripts/Indicator species analysis_c1/c2/c3.R` | Hard-coded `C:/Users/druge/Dropbox/...` paths | Project-relative paths |
| same | Read `..._ALL Plots_envData.csv` (space), which does not exist | Read `..._ALL_Plots_envData.csv` |
| same | Read `..._ALL Plots_locations_habs.csv`, which was moved to `_archive/` and is corrupted | Read `..._ALL_Plots_locations_habs_smpl.csv` (has the needed `PlotID_New`, `PSU`, `hab_09`, `hab_25`). **Note:** this limits the analysis to the plots in that file |
| `scripts/bayes_model.R`, `plot_level_veg_analysis_jr.R`, `plot_level_veg_analysis_nlme.R` | Read `..._ALL Plots_locations_habs_smpl.csv` (space); the file was renamed with an underscore | Read the underscore name |
| same | Read `data/spatial/PSU_RS_LS.shp`, which was deleted | Read `data/spatial/PSU_statrev.shp` (same columns and CRS; 54 PSUs incl. P220, vs 53) |
| `scripts/SSU_generator.R` | Hard-coded `C:/Users/jed_r/...` paths to the deleted `PSU_RS_LS.shp` | Project-relative paths; reads `PSU_statrev.shp` |
| `scripts/plot_QAQC.R` | Header named the wrong input file | Header corrected (the code was already fixed) |
| `scripts/_env_data_summary.R` | Saved to `figures/psus_ELE_x_HAB/`; the folder is `PSU_ELE_x_HAB/` (fails on Mac/Linux) | Path matches the folder |
| `scripts/env_data_QAQC.R` | Wrote QAQC tables to `analysis/` instead of `analysis/QAQC/` | Writes to `analysis/QAQC/` |

All 18 scripts in `scripts/` parse in R 4.3.3. `__configuration.R` and `env_data_QAQC.R` were
also run end to end on the repository data (see Checks).

## QAQC output tables
The tables in `analysis/` from the 2026-12-14 run contained only header rows (no data) and
were removed; `env_data_QAQC.R` now writes to `analysis/QAQC/`. Rerunning
`env_data_QAQC.R` after sourcing the config produced tables identical to those already in
`analysis/QAQC/` (P220 included), so those were kept unchanged. The empty tables most
likely came from a session where `psu_keep` was not set by the current config.

## Headers corrected (comment lines only)
`plot_QAQC.R`, `env_data_QAQC.R`, `model_development.R`, `plot_level_veg_analysis.R`,
`plot_level_veg_analysis_jr.R`, `plot_level_veg_analysis_nlme.R`,
`plot_level_veg_analysis_prep.R`.

## Configuration (`scripts/__configuration.R`)
Combines Dan's file, Jed's additions (shapefile subset, labelled map) and profiles:
- Profiles: `stat_review` (default; 54 of 87 PSUs) and `full_program` (all PSUs).
  Choose with `lp_profile <- "full_program"` before sourcing, or `LP_PROFILE`.
- Creates `cfg`, `psu_sp`, `psu_list`, `psu.drop`, `psu_keep` (as before), plus
  `psu_statrev`, `psus_all`, `psus_stat`.
- **Sourcing no longer writes files.** Set `make_outputs <- TRUE` first to rewrite
  `PSU_statrev.shp` and the two PSU maps. (Before, every `source()` rewrote the shapefile.)
- Reports missing input files, names in `psu.drop` not found in the shapefile, and a PSU
  count other than 54. `x11()` removed (it failed in non-interactive runs).

## Other
- `.gitignore`: added `.RDataTmp*` (R temporary files). The two committed `.RDataTmp`
  files (22 MB) are still in the repository; see `decisions.md`, open issue 6.

## New documentation
`CLAUDE.md` (working rules, pipeline), `decisions.md` (decisions incl. P220 and the hab_25
corrections, plus 12 open issues), `README.md` (Getting started, pipeline table, folders).

## Checks run
- All 18 scripts parse; no merge-conflict text in any script.
- Config, `stat_review`: 54 of 87 PSUs, no warnings; `full_program`: 87; a wrong profile
  name stops with an error; `make_outputs <- TRUE` rewrites `PSU_statrev.shp` with the same
  54 PSUs as the committed file.
- `C123_Yr1-5_PSU_Sampled.csv` has all 54 review PSUs (P220 present).
- Every file path read by a script exists, except the inputs of `habitat_class_merge.R`
  (out of date; do not run).

## How the merge conflicts were resolved
| File | Resolution |
|---|---|
| `data/processed/C123_Yr1_5_ALL_Plots_locations_habs_smpl.csv` | Kept the `jr-edits` version (newer; includes the hab_25 corrections). Restored byte-for-byte from `jr-edits` after Git wrote conflict text into it during the merge |
| `data/spatial/PSU_statrev.*` vs deleted `PSU_RS_LS.*` | Kept `PSU_statrev`; `PSU_RS_LS` removed as on `main` |
| `scripts/__configuration.R` | Combined (above) |
| `data/processed/_archive/C123_Yr1_5_ALL Plots_locations_habs.csv` | Kept the `jr-edits` version; both versions contain old stash-conflict text (open issue 10) |
