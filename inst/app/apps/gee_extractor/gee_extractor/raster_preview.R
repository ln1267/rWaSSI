# Display-only TIFF catalogue and plots for the GEE app.
# Rscript raster_preview.R catalogue ROOT
# Rscript raster_preview.R plot ROOT RELATIVE_TIFF BAND OUTPUT_PNG
# Requires terra, sf and jsonlite, already used by spatial preparation.
args <- commandArgs(TRUE)
suppressPackageStartupMessages({library(terra); library(sf); library(jsonlite)})
terraOptions(progress = 0)
if (!nzchar(Sys.getenv("PROJ_DATA"))) Sys.setenv(PROJ_DATA = sf::sf_proj_info("path"))
root <- normalizePath(args[2])

preview_files <- function() {
  directories <- file.path(root, c("rasters/app_grid", "rasters", "source"))
  unlist(lapply(directories, function(folder) {
    if (!dir.exists(folder)) return(character())
    paths <- list.files(folder, pattern = "\\.tif$", full.names = TRUE, ignore.case = TRUE)
    paths[!grepl("\\.part", basename(paths), ignore.case = TRUE)]
  }), use.names = FALSE)
}

source_meta <- file.path(root, "source/download_settings.json")
sources <- if (file.exists(source_meta)) fromJSON(source_meta) else list()
assets <- sources$assets
cover_path <- file.path(root, "source/land_cover.json")
igbp <- if (file.exists(cover_path)) fromJSON(cover_path) else NULL
group_labels <- c("Tree cover and mangroves", "Other vegetation and built-up",
                  "Bare/sparse vegetation, snow/ice and water")
worldcover_labels <- c("Tree cover", "Shrubland", "Grassland", "Cropland", "Built-up",
  "Bare / sparse vegetation", "Snow and ice", "Permanent water bodies",
  "Herbaceous wetland", "Mangroves", "Moss and lichen")
worldcover_codes <- c(10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 100)
worldcover_colors <- c("#006400", "#ffbb22", "#ffff4c", "#f096ff", "#fa0000",
  "#b4b4b4", "#f0f0f0", "#0064c8", "#0096a0", "#00cf75", "#fae6a0")

crs_info <- function(x) {
  definition <- st_crs(crs(x))
  if (is.na(definition)) stop("Raster CRS is missing or unreadable.")
  name <- definition$Name
  # Custom LAEA grids may be named "unknown" in the TIFF. Use the actual
  # projection method, never invent an EPSG identifier for those grids.
  if (is.na(name) || !nzchar(name) || tolower(name) %in% c("unknown", "unnamed")) {
    method <- regmatches(definition$wkt, regexpr('METHOD\\["[^"]+"', definition$wkt))
    name <- if (length(method) && nzchar(method)) sub('METHOD\\["([^"]+)"', "\\1", method) else "Unnamed projection"
  }
  identifier <- if (is.na(definition$epsg)) "Custom CRS (no EPSG code)" else paste0("EPSG:", definition$epsg)
  list(label = paste(identifier, name, sep = " — "), name = name,
       epsg = definition$epsg, wkt = definition$wkt, proj4 = definition$proj4string,
       units = definition$units_gdal)
}

describe <- function(path) {
  x <- rast(path)
  file <- substring(path, nchar(root) + 2L)
  name <- basename(path)
  stage <- if (startsWith(file, "rasters/app_grid/")) "Prepared app grid" else
    if (startsWith(file, "rasters/")) "Prepared source grid" else "Native download"
  kind <- "continuous"; unit <- "Source units"; note <- ""; product <- "Source metadata not available"
  title <- sub("\\.tif$", "", name, ignore.case = TRUE)
  bands <- names(x)
  if (grepl("landcover_MODIS_IGBP|MCD12Q1_[0-9]+_native", name)) {
    if (is.null(igbp)) stop("MODIS IGBP legend is missing.")
    product <- igbp$asset; unit <- "IGBP class code / encoded QC"
    kind <- if (startsWith(name, "MCD12Q1")) "igbp_raw" else "igbp"
    title <- "MODIS IGBP land cover"
    bands <- if (kind == "igbp_raw") c(paste(igbp$year, "IGBP LC_Type1"), "Land-cover QC", "Land/water mask") else paste(igbp$year, "IGBP LC_Type1")
    note <- "Original IGBP codes retained. Fixed reference-year map; native classes are used for input preparation. Unclassified QC 1/3 and fills are missing in prepared cover."
  } else if (grepl("landcover_3class|WorldCover", name)) {
    kind <- if (grepl("3class", name)) "grouped_cover" else "worldcover"
    title <- if (kind == "grouped_cover") "Grouped land cover" else "Land cover (11 source classes)"
    product <- "ESA WorldCover 2021 v200"; unit <- "Class code"
    bands <- "2021 land cover"
    note <- "Static 2021 land cover. Grouped class 2 includes built-up land."
  } else if (grepl("MODIS_.*_raw", name)) {
    product <- assets$LAI; title <- "MODIS LAI and QC composites"
    unit <- "LAI: m2/m2; QC: encoded flags"; kind <- "modis_raw"
    meta <- sub("_raw.tif$", "_bands.json", path)
    if (file.exists(meta)) bands <- fromJSON(meta)$bands
    note <- "Raw LAI is scaled by 0.1 for display; fill values are masked. QC is NOT applied to raw LAI. QC layers show encoded flags, not LAI."
  } else if (grepl("LAI_monthly", name)) {
    product <- assets$LAI
    if (grepl("support", name)) {
      title <- "Monthly accepted LAI support"; unit <- "Area-day support fraction (0-1)"; kind <- "fraction"
    } else { title <- "Monthly QC-accepted LAI"; unit <- "m2/m2" }
    note <- "Composite-overlap monthly estimate; missing retrievals retained, no gap filling."
  } else if (grepl("precipitation", name)) {
    product <- assets$precipitation; title <- "Monthly precipitation"; unit <- "mm/month"
  } else if (grepl("temperature", name)) {
    product <- assets$temperature; title <- "Monthly air temperature"; unit <- "degrees C"
  } else if (grepl("impervious|GHSL", name)) {
    product <- assets$impervious_proxy; title <- "Built-surface proxy"
    unit <- if (grepl("GHSL", name)) "m2 per original 100 m cell" else "Fraction (0-1)"
    if (!grepl("GHSL", name)) kind <- "fraction"
    note <- "GHSL 2020 built surface is a proxy, not measured effective connected imperviousness."
  } else if (grepl("soil|SACSMA|^published_", name, ignore.case = TRUE)) {
    product <- "CSIRO published conceptual SAC-SMA parameters"; title <- "SAC-SMA soil parameters"
    unit <- "Parameter-specific units (see selected band)"; kind <- "soil"
    if (startsWith(name, "published_")) bands <- sub("^published_(.*)_native.tif$", "\\1", name)
    note <- "Published parameters, not discharge-calibrated for this selected catchment."
  } else if (grepl("DEM|elevation", name)) {
    product <- assets$elevation; title <- "Elevation"; unit <- "m"
  }
  if (is.null(product) || !nzchar(product)) product <- "Source metadata not available"
  if (startsWith(file, "source/") && grepl("^(precipitation|temperature)_[0-9]{4}_", name)) {
    year <- sub("^(precipitation|temperature)_([0-9]{4})_.*", "\\2", name)
    if (nlyr(x) != 12L) stop("Expected 12 monthly bands in ", name)
    bands <- sprintf("%s_%02d", year, 1:12)
  }
  if (length(bands) != nlyr(x)) stop("Band metadata does not match the TIFF: ", name)
  # Soil bands carry different physical meanings; do not label all layers mm.
  if (kind == "soil") {
    keys <- toupper(bands)
    units <- ifelse(keys %in% c("UZTWM", "UZFWM", "LZTWM", "LZFSM", "LZFPM"), "mm",
      ifelse(keys %in% c("UZK", "LZSK", "LZPK", "PFREE"), "Fraction", "Source parameter units"))
    bands <- paste(keys, units, sep = " — ")
  }
  raster_crs <- crs_info(x)
  plot_crs <- raster_crs
  if (kind %in% c("modis_raw", "igbp_raw")) {
    display <- x[[1]]
    crs(display) <- "+proj=sinu +R=6371007.181 +nadgrids=@null +wktext"
    plot_crs <- crs_info(display)
    note <- paste(note, "Boundary alignment uses the explicitly defined MODIS sinusoidal sphere; source TIFF CRS metadata is retained below.")
  }
  list(file = file, title = title, stage = stage, source = product, units = unit,
       kind = kind, note = note, bands = I(unname(bands)), count = nlyr(x),
       resolution = unname(res(x)), resolution_units = raster_crs$units,
       raster_crs = raster_crs, plot_crs = plot_crs)
}

if (args[1] == "catalogue") {
  entries <- lapply(preview_files(), function(path) tryCatch(describe(path), error = function(e)
    list(file = substring(path, nchar(root) + 2L), error = conditionMessage(e))))
  cat(toJSON(list(rasters = entries), auto_unbox = TRUE, digits = NA, na = "null"))
} else {
  path <- normalizePath(file.path(root, args[3]), mustWork = TRUE)
  stopifnot(path %in% preview_files())
  metadata <- describe(path)
  band <- as.numeric(args[4])
  if (!is.finite(band) || band != floor(band) || band < 1 || band > metadata$count)
    stop("Band must be an integer from 1 to ", metadata$count)
  x <- rast(path)[[band]]
  # Some GEE exports declare NoData=0 although zero is a valid LAI/QC,
  # precipitation, temperature or built-surface value. A temporary single-band
  # VRT removes that metadata; explicit product fill masks are applied below.
  preserve_zero <- startsWith(metadata$file, "source/") &&
    (metadata$kind %in% c("modis_raw", "igbp_raw") || grepl("^(precipitation_|temperature_|GHSL_|MERIT_DEM)", basename(path)))
  if (preserve_zero) {
    vrt <- tempfile(fileext = ".vrt")
    sf::gdal_utils("translate", path, vrt, options = c("-of", "VRT", "-b", as.character(band),
      "-a_nodata", "none"), quiet = TRUE)
    x <- rast(vrt, raw = TRUE)
  }
  if (metadata$kind %in% c("modis_raw", "igbp_raw")) {
    crs(x) <- "+proj=sinu +R=6371007.181 +nadgrids=@null +wktext"
  }
  candidates <- file.path(root, c("source/Upstream_HydroBASINS.geojson",
    "../raw/Upstream_HydroBASINS.geojson", "source/boundary.geojson"))
  boundary_path <- candidates[file.exists(candidates)][1]
  if (is.na(boundary_path)) stop("Catchment boundary is not available yet.")
  boundary <- project(vect(boundary_path), crs(x))
  native_res <- res(x)
  x <- crop(x, boundary, snap = "out")
  # A regular nearest-cell display sample bounds reads even for 200M-cell
  # native WorldCover extracts. This is NOT the model's majority resampling.
  sampled <- ncell(x) > 120000
  if (sampled) x <- spatSample(x, size = 100000, method = "regular", as.raster = TRUE)
  x <- mask(x, boundary, touches = TRUE)
  if (metadata$kind == "igbp_raw") {
    x[x == 255] <- NA
  } else if (metadata$kind == "modis_raw") {
    if ((band - 1) %% 3 == 0) { x[x < 0 | x > 100] <- NA; x <- x * 0.1 } else x[x == 255] <- NA
  } else if (startsWith(metadata$file, "source/") && grepl("GHSL|DEM|elevation", basename(path))) {
    x[x == -9999] <- NA
  }
  values <- values(x, mat = FALSE)
  finite <- values[is.finite(values)]
  if (!length(finite)) stop("No valid values overlap the catchments for this band.")
  band_label <- metadata$bands[band]
  unit <- metadata$units
  if (metadata$kind == "soil") unit <- sub(".* — ", "", band_label)
  if (metadata$kind == "modis_raw") unit <- if ((band - 1) %% 3 == 0) "LAI (m2/m2), unfiltered" else "Encoded QC flag"
  png(args[5], width = 1100, height = 820, res = 130)
  if (dev.cur() == 1L) stop("Could not open a PNG graphics device; preview cancelled.")
  par(oma = c(5, 0, 0, 0))
  categorical <- metadata$kind %in% c("grouped_cover", "worldcover", "igbp") || (metadata$kind == "igbp_raw" && band == 1)
  if (categorical) {
    codes <- sort(unique(finite))
    all_codes <- if (startsWith(metadata$kind, "igbp")) igbp$classes$code else if (metadata$kind == "grouped_cover") 1:3 else worldcover_codes
    labels <- if (startsWith(metadata$kind, "igbp")) igbp$classes$label else if (metadata$kind == "grouped_cover") group_labels else worldcover_labels
    colors <- if (startsWith(metadata$kind, "igbp")) igbp$classes$color else if (metadata$kind == "grouped_cover") c("#006400", "#d5b94c", "#668ba5") else worldcover_colors
    stopifnot(all(codes %in% all_codes))
    # Remap only the display copy to consecutive categories for exact legends.
    represented <- match(codes, all_codes)
    x <- classify(x, cbind(codes, seq_along(codes)), others = NA)
    levels(x) <- data.frame(ID = seq_along(codes), Label = labels[represented])
    colors <- colors[represented]
    plot(x, col = colors, colNA = "#f4f7fa", axes = FALSE, mar = c(0.5, 0.5, 3, 9),
      main = paste(metadata$title, "—", band_label), cex.main = 1.1, plg = list(cex = 0.7))
  } else {
    limits <- if (metadata$kind == "fraction") c(0, 1) else range(finite)
    if (diff(limits) == 0) limits <- limits + c(-0.5, 0.5)
    plot(x, col = hcl.colors(80, "Viridis"), range = limits, colNA = "#f4f7fa", axes = FALSE,
      mar = c(0.5, 0.5, 3, 5), cex.main = 1.1,
      main = paste(metadata$title, "—", band_label), plg = list(cex = 0.85))
  }
  lines(boundary, col = "#213547", lwd = 0.8)
  mtext(paste("Source:", metadata$source, "| Units:", unit), side = 1, line = 0.2, cex = 0.7, outer = TRUE)
  mtext(sprintf("Display min–max: %.4g–%.4g | %s | NoData shown pale grey",
    min(finite), max(finite), if (sampled) "regular nearest-cell sample (display only)" else "source cells"),
    side = 1, line = 1.3, cex = 0.7, outer = TRUE)
  mtext(sprintf("Raster resolution: %s %s | Display resolution: %s %s",
    paste(signif(native_res, 6), collapse = " x "), metadata$resolution_units,
    paste(signif(res(x), 6), collapse = " x "), metadata$resolution_units), side = 1, line = 2.4, cex = 0.65, outer = TRUE)
  mtext(paste("Plot CRS:", metadata$plot_crs$label), side = 1, line = 3.5, cex = 0.65, outer = TRUE)
  invisible(dev.off())
  cat(toJSON(list(display_cells = ncell(x), minimum = min(finite), maximum = max(finite),
    zeros = sum(finite == 0), missing = sum(!is.finite(values)), sampled = sampled,
    plot_crs = metadata$plot_crs,
    category_codes = if (categorical) I(codes) else NULL,
    category_colors = if (categorical) I(colors) else NULL),
    auto_unbox = TRUE, digits = NA, na = "null"))
}
