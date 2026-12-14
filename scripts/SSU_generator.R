library(sf)
library(dplyr)

# 1. Load panels (must be in a projected CRS, e.g., NAD83 UTM Zone 17N / EPSG:26917)
panels <- st_read("C:/Users/jed_r/Github_repos/LPstatreview/data/spatial/PSU_RS_LS.shp")

split_panel <- function(geom, panel_id, nx = 4, ny = 4) {
  # 1. Remove any redundant collinear vertices along edges to isolate the 4 true corners
  # (Adjust dTolerance if corners are slightly rounded, e.g., 1 to 10 meters)
  clean_geom <- st_simplify(geom, preserveTopology = TRUE, dTolerance = 1)
  
  # Extract coordinates and drop the closing duplicate point
  raw_coords <- st_coordinates(clean_geom)[, 1:2]
  coords <- raw_coords[-nrow(raw_coords), ]
  
  # Fallback: If the panel still has >4 vertices (e.g., curved edges), 
  # fit a minimum oriented bounding rectangle to get exact 4 corners
  if (nrow(coords) != 4) {
    mrr <- st_minimum_rotated_rectangle(geom)
    raw_coords <- st_coordinates(mrr)[, 1:2]
    coords <- raw_coords[-nrow(raw_coords), ]
  }
  
  # 2. Assign corners using sequential perimeter order (works at ANY rotation angle)
  # Find the top-most point (or top-left if tied) to anchor the sequence
  start_idx <- order(-coords[, 2], coords[, 1])[1]
  
  # Reorder vertices cyclically starting from start_idx
  idx <- ((start_idx - 1 + 0:3) %% 4) + 1
  ordered_coords <- coords[idx, ]
  
  # Check winding order (clockwise vs. counter-clockwise) using signed area
  # Ensures tl -> tr -> br -> bl mapping stays consistent
  area_sign <- sum(
    (ordered_coords[c(2,3,4,1), 1] - ordered_coords[, 1]) * 
      (ordered_coords[c(2,3,4,1), 2] + ordered_coords[, 2])
  )
  
  if (area_sign > 0) {
    # Clockwise order: TL -> TR -> BR -> BL
    tl <- ordered_coords[1, ]
    tr <- ordered_coords[2, ]
    br <- ordered_coords[3, ]
    bl <- ordered_coords[4, ]
  } else {
    # Counter-clockwise order: TL -> BL -> BR -> TR
    tl <- ordered_coords[1, ]
    bl <- ordered_coords[2, ]
    br <- ordered_coords[3, ]
    tr <- ordered_coords[4, ]
  }
  
  # 3. Bilinear interpolation on unit square
  bilerp <- function(u, v) {
    (1 - u) * (1 - v) * tl +
      u * (1 - v) * tr +
      (1 - u) * v * bl +
      u * v * br
  }
  
  u_seq <- seq(0, 1, length.out = nx + 1)
  v_seq <- seq(0, 1, length.out = ny + 1)
  
  sub_polys <- list()
  sub_num <- 1
  
  for (j in 1:ny) {
    for (i in 1:nx) {
      p1 <- bilerp(u_seq[i], v_seq[j])
      p2 <- bilerp(u_seq[i + 1], v_seq[j])
      p3 <- bilerp(u_seq[i + 1], v_seq[j + 1])
      p4 <- bilerp(u_seq[i], v_seq[j + 1])
      
      ring <- rbind(p1, p2, p3, p4, p1)
      sub_polys[[sub_num]] <- st_polygon(list(ring))
      sub_num <- sub_num + 1
    }
  }
  
  st_sf(
    Panel_ID = panel_id,
    Sub_Num = 1:(nx * ny),
    Unique_ID = paste0(panel_id, "_", sprintf("%02d", 1:(nx * ny))),
    geometry = st_sfc(sub_polys, crs = st_crs(geom))
  )
}

# 2. Apply across all panels (replace 'PANEL_ID' with your actual ID field name)
subunits_list <- lapply(seq_len(nrow(panels)), function(idx) {
  split_panel(st_geometry(panels)[[idx]], panels$PSU[idx], nx = 4, ny = 4)
})

subunits_sf <- do.call(rbind, subunits_list)

# 3. Export for ArcGIS Pro
st_write(subunits_sf, "C:/Users/jed_r/Github_repos/LPstatreview/data/spatial/PSU_subunits.shp", delete_dsn = TRUE)
