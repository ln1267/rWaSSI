#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
out_root <- if (length(args) >= 1) args[[1]] else "sample_data/rwassi_test_dataset"
out_root <- normalizePath(out_root, winslash = "/", mustWork = FALSE)

set.seed(42)

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

make_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

write_message <- function(...) cat(sprintf(...), "\n")

make_dir(out_root)
raw_dir <- file.path(out_root, "raw_inputs")
table_dir <- file.path(out_root, "input_tables")
aux_dir <- file.path(out_root, "auxiliary")
make_dir(raw_dir)
make_dir(table_dir)
make_dir(aux_dir)

start_year <- 2000
n_years <- 2
n_months <- n_years * 12
dates <- seq(as.Date(sprintf("%04d-01-01", start_year)), by = "month", length.out = n_months)

# -----------------------------------------------------------------------------
# 1) Build synthetic watersheds (sf polygon GML)
# -----------------------------------------------------------------------------
wgs84_proj <- "+proj=longlat +datum=WGS84 +no_defs"
region <- st_as_sfc(
  st_bbox(
    c(xmin = -83.20, ymin = 34.80, xmax = -82.40, ymax = 35.40),
    crs = st_crs(4326)
  )
)
watersheds <- st_make_grid(region, n = c(3, 2), what = "polygons") |>
  st_sf(geometry = _) |>
  mutate(
    WS_ID = as.integer(row_number()),
    WS_NAME = paste0("WS_", WS_ID)
  ) |>
  dplyr::select(WS_ID, WS_NAME, geometry)

watersheds_m <- st_transform(watersheds, 3857)
watershed_centers <- watersheds_m |>
  st_geometry() |>
  st_centroid() |>
  st_transform(4326) |>
  st_coordinates()

watersheds <- watersheds |>
  mutate(
    Area_m2 = as.numeric(st_area(watersheds_m)),
    Latitude = watershed_centers[, "Y"],
    Longitude = watershed_centers[, "X"],
    Flwlen_m = round(sqrt(Area_m2) * 1.2, 1)
  )

gml_path <- file.path(raw_dir, "watersheds.gml")
if (file.exists(gml_path)) invisible(file.remove(gml_path))
st_write(watersheds, gml_path, quiet = TRUE)
write_message("Wrote %s", gml_path)

# -----------------------------------------------------------------------------
# 2) Build raster template and synthetic layers
# -----------------------------------------------------------------------------
template <- rast(
  ext(-83.20, -82.40, 34.80, 35.40),
  resolution = 0.01,
  crs = wgs84_proj
)
xy <- crds(template, df = TRUE)
x <- xy$x
y <- xy$y

# DEM
z_dem <- 680 + 420 * (y - min(y)) + 240 * (x - min(x)) + 45 * sin((x + 83) * 18) * cos((y - 35) * 16)
dem <- setValues(template, round(z_dem, 3))
dem_path <- file.path(raw_dir, "dem.tif")
writeRaster(dem, dem_path, overwrite = TRUE)
write_message("Wrote %s", dem_path)

# Land cover classes (1..3)
lc_vals <- ((floor((x - min(x)) / 0.04) + floor((y - min(y)) / 0.04)) %% 3) + 1
lc <- setValues(template, as.integer(lc_vals))
lc_path <- file.path(raw_dir, "landcover.tif")
writeRaster(lc, lc_path, overwrite = TRUE, datatype = "INT2S")
write_message("Wrote %s", lc_path)

# Impervious ratio (0-1)
imp_vals <- pmin(0.40, pmax(0.01, 0.03 + 0.05 * (lc_vals == 2) + 0.10 * (lc_vals == 3) + 0.05 * (y - min(y))))
imp <- setValues(template, round(imp_vals, 4))
imp_path <- file.path(raw_dir, "impervious_ratio.tif")
writeRaster(imp, imp_path, overwrite = TRUE)
write_message("Wrote %s", imp_path)

# Monthly climate and LAI stacks
temp_layers <- vector("list", n_months)
prcp_layers <- vector("list", n_months)
lai_layers <- vector("list", n_months)

base_lai <- ifelse(lc_vals == 1, 2.8, ifelse(lc_vals == 2, 4.2, 1.5))
amp_lai <- ifelse(lc_vals == 1, 0.4, ifelse(lc_vals == 2, 2.0, 0.8))

for (i in seq_len(n_months)) {
  m <- month(dates[i])
  # temperature (C)
  t_season <- sin(2 * pi * (m - 1) / 12 - pi / 3)
  t_vals <- 8 + 10.5 * t_season - 0.006 * (z_dem - mean(z_dem)) + 1.1 * (x - mean(x))

  # precipitation (mm/month)
  p_season <- 1 + sin(2 * pi * (m - 1) / 12 + pi / 5)
  p_vals <- 55 + 38 * p_season + 0.003 * (z_dem - mean(z_dem)) + 30 * (y - mean(y))

  # lai (unitless)
  lai_vals <- pmax(0.2, base_lai + amp_lai * sin(2 * pi * (m - 1) / 12 - pi / 2))

  temp_layers[[i]] <- setValues(template, round(t_vals, 3))
  prcp_layers[[i]] <- setValues(template, round(p_vals, 3))
  lai_layers[[i]] <- setValues(template, round(lai_vals, 3))
}

temp_stack <- rast(temp_layers)
prcp_stack <- rast(prcp_layers)
lai_stack <- rast(lai_layers)

names(temp_stack) <- format(dates, "%Y-%m-%d")
names(prcp_stack) <- format(dates, "%Y-%m-%d")
names(lai_stack) <- format(dates, "%Y-%m-%d")

temp_path <- file.path(raw_dir, "temperature_monthly_2000_2001.tif")
prcp_path <- file.path(raw_dir, "precipitation_monthly_2000_2001.tif")
lai_path <- file.path(raw_dir, "lai_monthly_2000_2001.tif")

writeRaster(temp_stack, temp_path, overwrite = TRUE)
writeRaster(prcp_stack, prcp_path, overwrite = TRUE)
writeRaster(lai_stack, lai_path, overwrite = TRUE)
write_message("Wrote %s", temp_path)
write_message("Wrote %s", prcp_path)
write_message("Wrote %s", lai_path)

# Soil stack with 11 layers in required order
soil_layers <- list(
  uztwm = pmin(120, pmax(20, 35 + 35 * (y - min(y)) + 4 * (lc_vals == 2))),
  uzfwm = pmin(80, pmax(10, 22 + 24 * (x - min(x)) + 3 * (lc_vals == 3))),
  uzk   = pmin(0.45, pmax(0.08, 0.18 + 0.10 * (y - min(y)))),
  zperc = pmin(220, pmax(20, 80 + 0.030 * (z_dem - mean(z_dem)))),
  rexp  = pmin(4.5, pmax(1.0, 2.2 + 0.45 * (x - min(x)))),
  lztwm = pmin(320, pmax(40, 120 + 130 * (y - min(y)))),
  lzfsm = pmin(260, pmax(20, 95 + 80 * (x - min(x)))),
  lzfpm = pmin(620, pmax(80, 280 + 110 * (y - min(y)) - 60 * (x - min(x)))),
  lzsk  = pmin(0.28, pmax(0.01, 0.05 + 0.10 * (x - min(x)))),
  lzpk  = pmin(0.20, pmax(0.002, 0.03 + 0.08 * (y - min(y)))),
  pfree = pmin(0.55, pmax(0.03, 0.18 + 0.20 * ((x - min(x)) + (y - min(y))) / 2))
)

soil_stack <- rast(lapply(soil_layers, function(v) setValues(template, round(v, 4))))
names(soil_stack) <- names(soil_layers)
soil_path <- file.path(raw_dir, "soil_parameters_11band.tif")
writeRaster(soil_stack, soil_path, overwrite = TRUE)
write_message("Wrote %s", soil_path)

# -----------------------------------------------------------------------------
# 3) Generate derived tabular inputs (Upload input data tab)
# -----------------------------------------------------------------------------
watersheds_v <- vect(watersheds)
wsid_r <- rasterize(watersheds_v, lc, field = "WS_ID")

# Climate table
ext_temp <- terra::extract(temp_stack, watersheds_v, fun = mean, na.rm = TRUE, weights = TRUE)
ext_prcp <- terra::extract(prcp_stack, watersheds_v, fun = mean, na.rm = TRUE, weights = TRUE)

prcp_df <- as.data.frame(ext_prcp[, -1, drop = FALSE])
temp_df <- as.data.frame(ext_temp[, -1, drop = FALSE])
colnames(prcp_df) <- paste0("P_", names(prcp_stack))
colnames(temp_df) <- paste0("T_", names(temp_stack))

climate <- bind_cols(
  data.frame(
    ID = ext_temp$ID,
    WS_ID = watersheds$WS_ID[ext_temp$ID]
  ),
  prcp_df,
  temp_df
)

climate_long <- climate |>
  dplyr::select(-ID) |>
  pivot_longer(cols = -WS_ID, names_to = "VarDate", values_to = "Value") |>
  mutate(
    Var = substr(VarDate, 1, 1),
    Date = as.Date(substr(VarDate, 3, 12))
  ) |>
  dplyr::select(-VarDate) |>
  pivot_wider(names_from = Var, values_from = Value) |>
  mutate(
    Year = as.integer(format(Date, "%Y")),
    Month = as.integer(format(Date, "%m"))
  ) |>
  dplyr::rename(Ppt_mm = P, Tavg_C = T) |>
  dplyr::select(WS_ID, Year, Month, Ppt_mm, Tavg_C) |>
  arrange(WS_ID, Year, Month)

# Cellinfo + land-cover ratios
wsid_vals <- values(wsid_r, mat = FALSE)
lc_cell_vals <- values(lc, mat = FALSE)

ratio_tbl <- data.frame(WS_ID = wsid_vals, Class = lc_cell_vals) |>
  filter(!is.na(WS_ID), !is.na(Class)) |>
  mutate(Class = as.integer(Class)) |>
  group_by(WS_ID, Class) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(WS_ID) |>
  mutate(ratio = n / sum(n)) |>
  ungroup() |>
  dplyr::select(-n) |>
  pivot_wider(names_from = Class, values_from = ratio, names_prefix = "Lc_", values_fill = 0)

centroids <- watersheds |>
  st_transform(3857) |>
  st_geometry() |>
  st_centroid() |>
  st_transform(4326)
coords <- st_coordinates(centroids)

elev_tbl <- terra::extract(dem, watersheds_v, fun = mean, na.rm = TRUE, weights = TRUE)

cellinfo <- watersheds |>
  st_drop_geometry() |>
  mutate(
    Area_m2 = as.numeric(st_area(watersheds)),
    Latitude = coords[, "Y"],
    Longitude = coords[, "X"],
    Elev_m = elev_tbl[[2]]
  ) |>
  dplyr::select(WS_ID, Latitude, Longitude, Elev_m, Area_m2) |>
  left_join(ratio_tbl, by = "WS_ID") |>
  arrange(WS_ID)

# LAI table by WS_ID/month/class
lai_df <- bind_cols(
  data.frame(WS_ID = wsid_vals, Class = lc_cell_vals),
  as.data.frame(values(lai_stack))
) |>
  filter(!is.na(WS_ID), !is.na(Class)) |>
  mutate(Class = paste0("Lc_", as.integer(Class))) |>
  group_by(WS_ID, Class) |>
  summarise(across(all_of(names(lai_stack)), ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
  pivot_longer(cols = -c(WS_ID, Class), names_to = "Date", values_to = "LAI") |>
  mutate(
    Date = as.Date(Date),
    Year = as.integer(format(Date, "%Y")),
    Month = as.integer(format(Date, "%m"))
  ) |>
  dplyr::select(WS_ID, Year, Month, Class, LAI) |>
  pivot_wider(names_from = Class, values_from = LAI, values_fill = 0) |>
  arrange(WS_ID, Year, Month)

# Soil table
soil_ext <- terra::extract(soil_stack, watersheds_v, fun = mean, na.rm = TRUE, weights = TRUE)
soilinfo <- data.frame(
  WS_ID = watersheds$WS_ID[soil_ext$ID],
  soil_ext[, -1, drop = FALSE]
) |>
  arrange(WS_ID)

# Impervious table by WS_ID/class
imp_df <- data.frame(WS_ID = wsid_vals, Class = lc_cell_vals, imp = values(imp, mat = FALSE)) |>
  filter(!is.na(WS_ID), !is.na(Class)) |>
  mutate(Class = as.integer(Class)) |>
  group_by(WS_ID, Class) |>
  summarise(imp = mean(imp, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = Class, values_from = imp, names_prefix = "Lc_", values_fill = 0) |>
  arrange(WS_ID)

# PET table (optional): derive from climate + LAI
lc_cols <- grep("^Lc_", names(lai_df), value = TRUE)
pet_df <- climate_long |>
  left_join(lai_df, by = c("WS_ID", "Year", "Month"))
for (lc_col in lc_cols) {
  pet_df[[lc_col]] <- pmax(5, 0.52 * pet_df$Ppt_mm + 3.2 * pet_df[[lc_col]])
}
pet_df <- pet_df |>
  dplyr::select(WS_ID, Year, Month, all_of(lc_cols)) |>
  arrange(WS_ID, Year, Month)

# Optional water use table
water_use <- data.frame(
  WS_ID = watersheds$WS_ID,
  Timestamp = sprintf("%04d-01-01", start_year),
  Wateruse_m3yr = round(seq(1.5, 4.0, length.out = nrow(watersheds)) * 1e6, 0)
)

# -----------------------------------------------------------------------------
# 4) Auxiliary validation/calibration test inputs
# -----------------------------------------------------------------------------
prcp_mean <- terra::global(prcp_stack, "mean", na.rm = TRUE)[[1]]
temp_mean <- terra::global(temp_stack, "mean", na.rm = TRUE)[[1]]
pet_mean <- pmax(5, 22 + 1.4 * pmax(temp_mean, 0))
seasonal <- sin(2 * pi * (seq_len(n_months) - 1) / 12 + 0.3)
q_obs <- pmax(2, 0.58 * prcp_mean - 0.33 * pet_mean + 18 * seasonal + 26)

validation_obs <- data.frame(
  Date = dates,
  Q_obs_mm = round(q_obs, 3)
)

calibration_obs <- data.frame(
  Date = dates,
  Prcp_mm = round(prcp_mean, 3),
  PET_mm = round(pet_mean, 3),
  Q_obs_mm = round(q_obs, 3)
)

routing <- data.frame(
  FROM = c(1, 2, 3, 4, 5),
  TO = c(4, 5, 6, 6, 6)
)

# -----------------------------------------------------------------------------
# 5) Write all output files
# -----------------------------------------------------------------------------
write.csv(climate_long, file.path(table_dir, "Climate.csv"), row.names = FALSE)
write.csv(lai_df, file.path(table_dir, "LAI.csv"), row.names = FALSE)
write.csv(cellinfo, file.path(table_dir, "Cellinfo.csv"), row.names = FALSE)
write.csv(soilinfo, file.path(table_dir, "Soilinfo.csv"), row.names = FALSE)
write.csv(imp_df, file.path(table_dir, "Impinfo.csv"), row.names = FALSE)
write.csv(pet_df, file.path(table_dir, "PETinfo.csv"), row.names = FALSE)
write.csv(water_use, file.path(table_dir, "WaterUse.csv"), row.names = FALSE)

write.csv(routing, file.path(aux_dir, "routing_FROM_TO.csv"), row.names = FALSE)
write.csv(validation_obs, file.path(aux_dir, "validation_obs_Q_mm.csv"), row.names = FALSE)
write.csv(calibration_obs, file.path(aux_dir, "calibration_obs.csv"), row.names = FALSE)

meta_path <- file.path(out_root, "README.md")
meta_text <- c(
  "# rWaSSI Synthetic Test Dataset",
  "",
  "This dataset is generated for end-to-end testing of the rWaSSI workflow.",
  "",
  "## Folder structure",
  "",
  "- `raw_inputs/`: files for **Input preparation** tab",
  "  - `watersheds.gml`",
  "  - `dem.tif`",
  "  - `landcover.tif`",
  "  - `temperature_monthly_2000_2001.tif`",
  "  - `precipitation_monthly_2000_2001.tif`",
  "  - `lai_monthly_2000_2001.tif`",
  "  - `soil_parameters_11band.tif`",
  "  - `impervious_ratio.tif`",
  "- `input_tables/`: files for **Upload input data** tab",
  "  - `Cellinfo.csv`, `Climate.csv`, `LAI.csv`, `Soilinfo.csv`, `Impinfo.csv`, `PETinfo.csv`, `WaterUse.csv`",
  "- `auxiliary/`: optional routing and evaluation files",
  "  - `routing_FROM_TO.csv`",
  "  - `validation_obs_Q_mm.csv`",
  "  - `calibration_obs.csv`",
  "",
  "## Suggested UI settings",
  "",
  "- `yearStartClimate`: `2000`",
  "- `yearStartLai`: `2000`",
  "- Date range for simulation: within `2000-01` to `2001-12`",
  "",
  "## Regenerate",
  "",
  "Run from repository root:",
  "",
  "```bash",
  "Rscript scripts/generate_test_dataset.R",
  "```",
  ""
)
writeLines(meta_text, con = meta_path)

write_message("Wrote %s", meta_path)
write_message("Done. Dataset root: %s", out_root)
