# Decisions log

Record decisions that affect the analysis: what was decided, why, who, and when.
Add new entries at the top of each section. Mark anything still open as **Open**.

## Pipeline and repository

**2026-12 — Five-step pipeline adopted** (Jed Redwine, with team)
Config → QAQC → organize → models/model selection/summaries → simulation of change to
validate the design → LaTeX report. The config file is run at the start of every analysis
and holds per-report settings (profiles).

**2026-12 — QAQC runs on all data, independent of the profile**
Every report then starts from the same validated master data. Profile subsetting begins at
the organize step.

**2026-12 — Report reads saved outputs only**
Models and simulations are run and saved before the report is built, so the report is fast
to rebuild and safe to edit.

**2026-12 — Phase 1 cleanup** (see `PHASE1_CHANGES.md`)
Fixed machine-specific paths, merge-conflict remnants, file-name mismatches; added config
profiles, this log and `CLAUDE.md`. No scripts renamed yet (Phase 2).

## Sampling design and data subsets

**2026-12-16 — SSU layer adopted** (J. Redwine): `data/spatial/SSU.shp`, 848 SSUs = 16 per PSU
for 53 PSUs (all review PSUs except P220); fields `PSU_ID`, `SSU_num` (1–16), `SSU_ID`
(`P006_1`), `Band`, `Section`, `Area_ha`. Covers 100% of PSU area; 27 sliver overlaps
(< 0.02 m²) along shared PSU edges, which do not affect plot counts.

**2026-12-16 — Official plot locations** (J. Redwine):
`data/raw_data/C123_Yr1_5_ALL_Plots_locations.xlsx` is the official record of plot
locations (by cycle) and SSU identity (`SSU_ID`, `SSU_num`). The configuration (section 8,
`scripts/_prep_locations.R`) applies it to `envData_cln.csv`, `envData_cln_2.csv` and
`C123_Yr1_5_ALL_Plots_envData.csv` before QAQC, and writes
`C123_Yr1_5_ALL_Plots_locations.csv`. The workbook stores coordinates rounded to whole
metres, so a coordinate is replaced only if X or Y differs by more than 0.5 m (or is
missing); sub-metre GPS precision is kept otherwise. First run: 384 moved + 11 filled in
each envData_cln file, 492 moved in ALL_Plots_envData; all 13 changes > 100 m put plots
back inside their own PSU. Log: `analysis/QAQC/location_update_log.csv`.

**2026-12-16 — Designated SSU = workbook `SSU_num`.** `env_data_QAQC.R` compares each
sampled plot location with its designated SSU. First result: 95.5% (C1), 95.9% (C2),
97.9% (C3) of sampled plot locations are in their designated SSU; 6 in a different SSU;
372 outside every review PSU (229 C1, 132 C2, 11 C3). Tables in `analysis/QAQC/ssu_*.csv`
and `plot_ssu_*.csv`.

**2026-12-14 — P220 added to the statistical review** (J. Redwine)
P220 (WCA3B, Intensive) was missing from `C123_Yr1-5_PSU_Sampled.csv`; added. The review
set is now 54 PSUs. `data/spatial/PSU_statrev.shp` (54 PSUs, written by the config) replaces
`PSU_RS_LS.shp` (53 PSUs, no P220), which was deleted; scripts that read `PSU_RS_LS.shp`
now read `PSU_statrev.shp`.

**2026-12-13 — hab_25 corrected for 15 plot locations** (D. Gann, per F. Breen's location and
habitat edits). Current file: `data/processed/C123_Yr1_5_ALL_Plots_locations_habs_smpl.csv`.

**Statistical review PSU set: 54 of 87 PSUs** (`scripts/__configuration.R`, D. Gann)
33 PSUs listed in `psu.drop` are excluded (`P080`, which is not in `PSU_ALL_Sampled.shp`, was
removed from the list). **Open:** record the reason for each exclusion (or the rule used).

**Design balance uses clusters present in C2 and C3**
Cycle 1 was the least predictable cycle, so PSU design balance is computed only from
clusters present in cycles 2 and 3. This reduces the number of PSUs removed from the
change analysis. (`plot_level_veg_analysis_nlme.R`, `ref_cycles <- c("C2","C3")`;
output `tables/psu_plots_by_cycle_C2C3_v2.*`)

**Open — PSU flag thresholds**
`min_plots_per_cycle = 40` and `min_all_cycle_pct = 0.80` are marked as placeholders in the
code. Agree final values and record them here.

**Open — full_program profile**
Currently drops no PSUs. Confirm whether PDPM, PBS1–PBS3 and P513 belong in all-data reports.

## Models

**Responses and family**
Percent cover of ridge, slough and transition functional groups, modeled separately with
glmmTMB zero-inflated beta (`beta_family(link = "logit")`, `ziformula = ~1`). This is a
first-step workflow; species-composition models come later.

**Cycle as a fixed factor**
With three time points, Cycle is treated as fixed (cycle-to-cycle contrasts, no linearity
assumption); the plot random intercept handles repeated measures.

**Model ladder M0–M10, compared by AIC** (`scripts/Model_summary_table.R`)
A baseline → B repeated measures and spatial grouping (plot, cycle, cluster, PSU) →
C region as fixed effects → D median PSU ridge cover (X) as predictor with region random
intercept and slope. Model of interest: (β₀ + u₀ᵣ) + (β₁ + γᵣ)X.
**Open:** record the preferred model and the reason once selection is final.

## Open issues (to resolve in Phase 1 follow-up / Phase 2)

0. **Plot locations workbook:** P220 is not in it (its records keep old coordinates and have
   no SSU) and P220 has no SSUs in `SSU.shp`; 246 plots have no SSU (mostly P026, P015,
   P019, P030); P04524_C/E/N are in P045 but labelled `SSU_ID` P047_12; coordinates are
   rounded to whole metres (check whether this was intended).
1. **P220 has no plots in `..._locations_habs_smpl.csv`** (53 PSUs). Scripts that join plots
   to habitat (indicator species, `plot_level_veg_analysis_nlme.R`, `bayes_model.R`) will
   leave P220 out until its plots are added.
2. **`env_data_QAQC.R` subsets to `psu_keep`** before its checks. The agreed rule is that QAQC
   checks all data; decide whether to remove the subset or record an exception here.
3. **`habitat_class_merge.R` is out of date.** Its inputs (`..._locations_20261105.csv`,
   `..._Johan_Habitat.csv`) are no longer in the repository, and it writes the old file names.
   Do **not** rerun it: it would not reproduce the corrected habitat file. Archive or update it.
4. **Indicator species scripts now read `..._habs_smpl.csv`** (the file they used before was
   archived and is corrupted). This limits the analysis to the plots in that file
   (statistical-review PSUs). Confirm this is intended.
5. **`PSU_subunits.shp` (848 subunits = 53 PSUs x 16)** was made from `PSU_RS_LS.shp`.
   `SSU_generator.R` now reads `PSU_statrev.shp`; rerunning it would add P220's subunits.
6. **`.RDataTmp` and `.RDataTmp1` (22 MB)** are R temporary files committed by accident; they
   are now listed in `.gitignore` but still in the repository. Remove with
   `git rm --cached .RDataTmp .RDataTmp1` and commit (this keeps your local copies).
7. **`scripts/.gitignore` lists `nlme_veg_enp.R` and `plot_level_veg_analysis.R`.** Both are
   tracked, so the entry has no effect on them; remove it or move the scripts to `_archive/`.
8. **Raw → processed conversion is manual.** Comments describe converting the raw Excel
   tables to CSV and renaming columns by hand. Phase 2: script this step so QAQC starts from
   `data/raw_data/`.
9. `Indicator species analysis_c2.R` and `_c3.R` have the duplicate-plot check commented
   out; `_c1.R` has it active. Decide which is intended.
10. `data/processed/_archive/C123_Yr1_5_ALL Plots_locations_habs.csv` contains merge-conflict
    text from an old Git stash and cannot be read as a CSV.
11. `README.html` and `docs/readme.docx` are older copies of the README; regenerate or remove.
12. Repository is large (figures, shapefiles, data). Consider not committing figures that
    scripts regenerate, and keep any single file under GitHub's 50 MB warning size.
