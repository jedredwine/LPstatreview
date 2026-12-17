# ==============================================================================
# File Name: _prep_locations.R
# Purpose: Step 0b. Apply the official plot locations (raw workbook) to the
#          processed environmental data files BEFORE the QAQC scripts
#          (plot_QAQC.R, env_data_QAQC.R) are run.
#          Run from __configuration.R (section 7); it can also be sourced alone.
# Author: J. Redwine / Phase 1 cleanup (2026-12)
#
# Source of truth (one row per plot):
#   ./data/raw_data/C123_Yr1_5_ALL_Plots_locations.xlsx
#   PlotID_New, PSUID, SSU_ID, SSU_num, Cluster, Plot_Pt,
#   C1_/C2_/C3_X_NAD83 and _Y_NAD83 (coordinates for each census), ...
#
# Writes:
#   ./data/processed/C123_Yr1_5_ALL_Plots_locations.csv  workbook as CSV
#   each file in loc_targets (set in __configuration.R):
#       coordinates replaced by the workbook's coordinates for that plot and
#       cycle; SSU_ID and SSU_num columns added (or refreshed)
#   ./analysis/QAQC/location_update_log.csv      every coordinate changed (old/new)
#   ./analysis/QAQC/location_update_summary.csv  counts per file
#
# A coordinate is replaced only where X or Y differs from the workbook by more
# than 0.5 m (the workbook is rounded to whole metres) or where it is missing.
# Only coordinates and the SSU columns change. Every other value, and the
# file layout (NA vs blank, quoting, line endings), is kept byte for byte,
# so a Git diff shows only the corrected rows. Records with no coordinates in
# the workbook for that cycle (e.g. PSUs outside the review) are left as they are.
# Running it again with the same workbook changes nothing.
#
# Required packages: readxl, sf (sf is loaded by the configuration)
# ==============================================================================
library(readxl)

# ---- settings (normally set in __configuration.R) -----------------------------
if (!exists("loc_raw_file")) loc_raw_file <- "./data/raw_data/C123_Yr1_5_ALL_Plots_locations.xlsx"
if (!exists("loc_csv_file")) loc_csv_file <- "./data/processed/C123_Yr1_5_ALL_Plots_locations.csv"
if (!exists("loc_targets"))  stop("loc_targets is not defined; source scripts/__configuration.R first.")
loc_log_file     <- "./analysis/QAQC/location_update_log.csv"
loc_summary_file <- "./analysis/QAQC/location_update_summary.csv"
# The workbook stores coordinates rounded to whole metres, while C2/C3 coordinates
# in the env files keep GPS decimals. A coordinate is replaced only if X or Y
# differs by more than 0.5 m (i.e. by more than rounding), or if it is missing,
# so sub-metre precision is kept where the location is otherwise the same.
loc_tolerance_m  <- 0.5

# ---- helpers: read/write CSV exactly as stored ---------------------------------
# every field is read as text, exactly as written ("NA" stays "NA", blanks stay blank)
read_csv_verbatim <- function(f) {
  head_bytes <- readBin(f, "raw", min(file.size(f), 1e5))
  d <- read.csv(f, colClasses = "character", na.strings = character(0), check.names = FALSE,
                strip.white = FALSE, encoding = "latin1", fileEncoding = "latin1")
  attr(d, "eol") <- if (any(head_bytes == as.raw(13))) "\r\n" else "\n"
  d
}
# quotes a field only if it contains a comma, quote or line break (as the source files do)
write_csv_verbatim <- function(d, f, eol = attr(d, "eol")) {
  if (is.null(eol)) eol <- "\n"
  q <- function(x) {
    need <- grepl('[,"\n\r]', x)
    x[need] <- paste0('"', gsub('"', '""', x[need], fixed = TRUE), '"')
    x
  }
  lines <- c(paste(q(names(d)), collapse = ","), do.call(paste, c(lapply(d, q), sep = ",")))
  con <- file(f, open = "wb", encoding = "latin1"); on.exit(close(con))
  writeLines(lines, con, sep = eol, useBytes = TRUE)
}
num <- function(x) suppressWarnings(as.numeric(x))      # "NA", "" -> NA
fmt <- function(x) as.character(x)                       # 2841021.15 -> "2841021.15"
fmt_date <- function(x) ifelse(is.na(x), "",
  paste0(as.integer(format(x, "%m")), "/", as.integer(format(x, "%d")), "/", format(x, "%Y")))

# ---- 1. read and check the workbook ---------------------------------------------
loc_ref <- read_excel(loc_raw_file, sheet = 1, guess_max = 10000)
loc_ref <- loc_ref[!is.na(loc_ref$PlotID_New), ]

if (anyDuplicated(loc_ref$PlotID_New)) {
  stop("Duplicate PlotID_New in ", loc_raw_file, ": ",
       paste(head(unique(loc_ref$PlotID_New[duplicated(loc_ref$PlotID_New)]), 10), collapse = ", "))
}
ssu_mismatch <- !is.na(loc_ref$SSU_num) &
  loc_ref$SSU_ID != paste0(loc_ref$PSUID, "_", loc_ref$SSU_num)
if (any(ssu_mismatch, na.rm = TRUE)) {
  warning(sum(ssu_mismatch, na.rm = TRUE), " plots where SSU_ID is not PSUID_SSU_num, e.g. ",
          paste(head(loc_ref$PlotID_New[which(ssu_mismatch)], 5), collapse = ", "))
}
bad_ssu <- !is.na(loc_ref$SSU_num) & !(loc_ref$SSU_num %in% 1:16)
if (any(bad_ssu)) warning(sum(bad_ssu), " plots with SSU_num outside 1-16.")
message("Locations: ", nrow(loc_ref), " plots in ", length(unique(loc_ref$PSUID)), " PSUs; ",
        sum(is.na(loc_ref$SSU_num)), " plots have no SSU.")
if (exists("psu_keep")) {
  no_loc <- setdiff(psu_keep, loc_ref$PSUID)
  if (length(no_loc)) message("Locations: retained PSUs not in the workbook (coordinates left unchanged): ",
                              paste(no_loc, collapse = ", "))
}

# ---- 2. workbook -> processed CSV ------------------------------------------------
loc_out <- as.data.frame(loc_ref, stringsAsFactors = FALSE)
for (v in names(loc_out)) {
  if (inherits(loc_out[[v]], c("POSIXct", "Date"))) loc_out[[v]] <- fmt_date(loc_out[[v]])
  else { x <- loc_out[[v]]; x <- ifelse(is.na(x), "", fmt(x)); loc_out[[v]] <- x }
}
write_csv_verbatim(loc_out, loc_csv_file, eol = "\n")

# ---- 3. official coordinates: one row per plot x cycle ---------------------------
loc_long <- do.call(rbind, lapply(1:3, function(i) data.frame(
  key   = paste(loc_ref$PlotID_New, paste0("C", i)),
  X_new = loc_ref[[paste0("C", i, "_X_NAD83")]],
  Y_new = loc_ref[[paste0("C", i, "_Y_NAD83")]],
  stringsAsFactors = FALSE)))
loc_long <- loc_long[!is.na(loc_long$X_new) & !is.na(loc_long$Y_new), ]

ssu_ref <- loc_ref[, c("PlotID_New", "SSU_ID", "SSU_num", "Corrected?", "Comments")]

# PSU containing a set of coordinates (NA if none or no coordinates)
psu_at <- function(x, y) {
  out <- rep(NA_character_, length(x)); ok <- !is.na(x) & !is.na(y)
  if (!any(ok) || !exists("psu_sp")) return(out)
  p <- st_as_sf(data.frame(x = x[ok], y = y[ok]), coords = c("x", "y"), crs = st_crs(psu_sp))
  h <- st_intersects(p, psu_sp)
  out[ok] <- vapply(h, function(i) if (length(i)) psu_sp$PSU_ID[i[1]] else NA_character_, "")
  out
}

# ---- 4. update each target file ---------------------------------------------------
loc_log <- list(); loc_summary <- list()
for (tg in loc_targets) {
  d <- read_csv_verbatim(tg$file)
  plot_id <- do.call(paste0, d[tg$id])
  m <- match(paste(plot_id, d[[tg$cycle]]), loc_long$key)

  x_old <- num(d[[tg$x]]); y_old <- num(d[[tg$y]])
  x_new <- loc_long$X_new[m]; y_new <- loc_long$Y_new[m]
  has_new <- !is.na(m)
  filled  <- has_new & (is.na(x_old) | is.na(y_old))
  moved   <- has_new & !filled &
    (abs(x_old - x_new) > loc_tolerance_m | abs(y_old - y_new) > loc_tolerance_m)
  chg <- which(filled | moved)

  d[[tg$x]][chg] <- fmt(x_new[chg])
  d[[tg$y]][chg] <- fmt(y_new[chg])

  # SSU identity from the workbook (by plot)
  s <- match(plot_id, ssu_ref$PlotID_New)
  d$SSU_ID  <- ifelse(is.na(ssu_ref$SSU_ID[s]),  tg$na, ssu_ref$SSU_ID[s])
  d$SSU_num <- ifelse(is.na(ssu_ref$SSU_num[s]), tg$na, fmt(ssu_ref$SSU_num[s]))

  write_csv_verbatim(d, tg$file)

  if (length(chg)) {
    loc_log[[tg$file]] <- data.frame(
      file = basename(tg$file), PlotID_New = plot_id[chg], Cycle = d[[tg$cycle]][chg],
      change = ifelse(filled[chg], "filled (was missing)", "moved"),
      X_old = x_old[chg], Y_old = y_old[chg], X_new = x_new[chg], Y_new = y_new[chg],
      shift_m = round(sqrt((x_old[chg] - x_new[chg])^2 + (y_old[chg] - y_new[chg])^2), 2),
      PSU_at_old = psu_at(x_old[chg], y_old[chg]), PSU_at_new = psu_at(x_new[chg], y_new[chg]),
      Corrected = ssu_ref$`Corrected?`[s[chg]], Comments = ssu_ref$Comments[s[chg]],
      stringsAsFactors = FALSE)
  }
  loc_summary[[tg$file]] <- data.frame(
    file = basename(tg$file), rows = nrow(d),
    rows_with_workbook_coords = sum(has_new), coords_moved = sum(moved), coords_filled = sum(filled),
    rows_left_unchanged_no_workbook_coords = sum(!has_new),
    rows_with_SSU = sum(!is.na(ssu_ref$SSU_num[s])), stringsAsFactors = FALSE)
}

loc_log <- do.call(rbind, loc_log); loc_summary <- do.call(rbind, loc_summary)
rownames(loc_summary) <- NULL
if (is.null(loc_log)) loc_log <- data.frame(file = character(0))
rownames(loc_log) <- NULL
dir.create(dirname(loc_log_file), showWarnings = FALSE, recursive = TRUE)
write.csv(loc_log, loc_log_file, row.names = FALSE)
write.csv(loc_summary, loc_summary_file, row.names = FALSE)

print(loc_summary)
if (nrow(loc_log)) {
  big <- loc_log[!is.na(loc_log$shift_m) & loc_log$shift_m > 100, ]
  if (nrow(big)) message("Locations: ", nrow(big), " coordinate changes > 100 m; see ", loc_log_file)
}
message("Locations: processed files updated from ", basename(loc_raw_file), ".")
# ------------------------------------------------------------------------------
