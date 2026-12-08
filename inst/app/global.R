rwassi_app_root <- normalizePath(".", mustWork = TRUE)
# Simulation artifacts are written beneath this app directory. Disable Shiny's
# development file watcher so completing a run does not restart the session and
# clear uploaded files such as watershed geometry.
options(shiny.devmode = FALSE, shiny.autoreload = FALSE)
source("R/run_integrity.R")
source("R/input_plots.R")
source("R/raster_preparation.R")
source("R/lai_gap_fill.R")
source("R/raster_preview.R")
source("R/gee_launcher.R")
source("R/carbon_parameters.R")
source("R/sacsma_engine.R")
source("R/ecosystem_services.R", local = TRUE)
# This is the global functions

## Retain the configured library order; personal libraries are fallback locations.
rwassi_r_minor <- strsplit(R.version$minor, "\\.")[[1]][1]
rwassi_r_ver <- paste0(R.version$major, ".", rwassi_r_minor)
rwassi_user_libs <- unique(path.expand(c(
  file.path("~", "Library", "R", rwassi_r_ver, "library"),
  file.path("~", "Library", "R", R.version$platform, rwassi_r_ver, "library")
)))
rwassi_user_libs <- rwassi_user_libs[dir.exists(rwassi_user_libs)]
if (length(rwassi_user_libs) > 0) {
  .libPaths(unique(c(.libPaths(), rwassi_user_libs)))
}

## Load libraries----
#' Paste by value one to one for two vectors, matrixes or arrays
#' @param x The first object, which can be vector, matrix or array.
#' @param y The second object, which can be vector, matrix or array.
#' @param sep The separate letter
#' @keywords paste
#' @export
#' @examples
#' x<-c(1,2,3)
#' y<-c("A","B","C")
#' f_paste(x,y,sep="-")
# function for checking libs
f_lib_check<-function(libs){
  for (lib in libs ){
    if(lib %in% rownames(installed.packages())){

    }else{
      install.packages(lib,repos='http://cran.us.r-project.org')
    }
  }

  a<-lapply(libs, require, character.only = TRUE)
}

## Read watershed boundaries
#' Read and enhance watershed spatial data
#' @param fname The file name or path of the shapefile.
#' @return An sf object with added attributes: WS_ID, Latitude, Longitude, and Area_m2.
#' @examples
#' Watersheds <- f_read_Watershed("path/to/your/watershed_file.shp")
#' @export
f_read_Watershed <- function(fname) {
  require(sf)

  # Load spatial data as an sf object
  if (rwassi_public_mode()) {
    Watersheds <- st_read(fname, quiet = TRUE, drivers = c("GeoJSON", "GPKG", "GML"))
  } else {
    Watersheds <- st_read(fname, quiet = TRUE)
  }

  # Check if any geometries are invalid
  invalid_geoms <- !st_is_valid(Watersheds)

  # Display the number of invalid geometries
  cat("Number of invalid geometries:", sum(invalid_geoms), "\n")

  # Fix invalid geometries only if there are any
  if (any(invalid_geoms)) {
    Watersheds[invalid_geoms, ] <- st_make_valid(Watersheds[invalid_geoms, ])
    cat("Invalid geometries have been made valid.\n")
  } else {
    cat("All geometries are valid. No need to fix.\n")
  }

  # Ensure there is a WS_ID column; if not, create it
  if (!"WS_ID" %in% names(Watersheds)) {
    Watersheds$WS_ID <- seq_len(nrow(Watersheds))
  }

  # Factor labels are identifiers, not 32-bit integers (HydroBASINS IDs can
  # exceed the integer limit; text IDs can also contain leading zeros).
  if (is.factor(Watersheds$WS_ID)) {
    Watersheds$WS_ID <- as.character(Watersheds$WS_ID)
  }

  # An unspecified CRS can also be represented by GDAL as an undefined engineering CRS.
  source_crs <- st_crs(Watersheds)
  if (is.na(source_crs) || grepl("Undefined.*unknown", source_crs$wkt)) {
    stop("Watershed CRS is missing. Assign the verified source CRS before uploading.")
  }

  # Add Latitude and Longitude information
  if (!"Latitude" %in% names(Watersheds)) {
    # Get the centroid coordinates of each polygon in geographic coordinates (WGS84)
    Watersheds_wgs <- st_transform(Watersheds, 4326)
    centroids <- st_centroid(st_geometry(Watersheds_wgs))

    Watersheds$Latitude <- st_coordinates(centroids)[,2]
    Watersheds$Longitude <- st_coordinates(centroids)[,1]
  }

  # Calculate the area of each polygon in square meters
  if (!"Area_m2" %in% names(Watersheds)) {
    # Ellipsoidal area matches geodesic raster-cell areas; sf's default s2 area
    # uses a sphere and would introduce a separate area convention.
    Watersheds$Area_m2 <- round(terra::expanse(terra::vect(Watersheds), unit = "m"), 2)
  }

  return(Watersheds)
}


## Paste two vectors, matrixes or arrays----
#' Paste by value one to one for two vectors, matrixes or arrays
#' @param x The first object, which can be vector, matrix or array.
#' @param y The second object, which can be vector, matrix or array.
#' @param sep The separate letter
#' @keywords paste
#' @export
#' @examples
#' x<-c(1,2,3)
#' y<-c("A","B","C")
#' f_paste(x,y,sep="-")
f_paste<-function(x,y,sep=""){
  dimx<-dim(x)
  if(is.null(dimx)){
    sapply(c(1:length(x)),function(a) paste(x[a],y[a],sep=sep))
  }else{
    pas<-sapply(c(1:length(x)),function(a) paste(as.vector(x)[a],as.vector(y)[a],sep=sep))
    if(length(dimx)==2){
      matrix(pas,dimx)
    }else{
      array(pas,dimx)
    }
  }
}

# Coerce sf/spatial-like objects to terra SpatVector.
f_as_spatvector <- function(x) {
  if (inherits(x, "SpatVector")) return(x)
  if (inherits(x, "sf") || inherits(x, "sfc")) return(terra::vect(x))
  if (inherits(x, "Spatial")) return(terra::vect(x))
  stop("Unsupported geometry type. Expected sf/sfc/Spatial/SpatVector.")
}

## Zonal raster by shapefile----
#' Paste by value one to one for two vectors, matrixes or arrays
#' @param x The first object, which can be vector, matrix or array.
#' @param y The second object, which can be vector, matrix or array.
#' @param sep The separate letter
#' @keywords paste
#' @export
#' @examples
#' x<-c(1,2,3)
#' y<-c("A","B","C")
#' f_paste(x,y,sep="-")
## Zonal raster by shapefile
#' Computes zonal statistics from a NetCDF file using a shapefile.
#' @param ncfilename Path to the NetCDF file.
#' @param Watershed An sf object representing watershed boundaries.
#' @param fun Function to apply for calculating statistics (default: "mean").
#' @param varname Name of the variable in the NetCDF file to analyze.
#' @param zonal_field Field in the Watershed shapefile used for zonation.
#' @param yr.start Starting year for the analysis.
#' @param scale Temporal aggregation scale (default: "1 month").
#' @param weight Logical indicating whether to use area-weighted averaging.
#' @param plot Logical indicating whether to plot the first raster layer and shapefile.
#' @return A data frame of zonal statistics with dates.
#' @examples
#' f_sta_shp_nc_new("path/to/netcdf.nc", Watersheds, varname="precipitation", zonal_field="WS_ID", yr.start=2000)
#' @export
f_sta_shp_nc_new <- function(ncfilename, Watershed, fun="mean", varname, zonal_field, yr.start, scale="1 month", weight=TRUE, plot=TRUE) {
  require(terra)
  require(sf)
  require(dplyr)
  require(tidyr)

  # Read NetCDF file as a SpatRaster
  da <- rwassi_rast_file(ncfilename)

  # Transform CRS of Watershed to match the raster if needed
  if (!crs(Watershed) %in% crs(da)) {
    Watershed <- st_transform(Watershed, crs(da))
  }

  # Crop and mask raster data to the Watershed bounds
  da <- crop(mask(da, Watershed, maskvalue = NA), ext(Watershed))

  if (plot) {
    plotRGB(da)
    plot(Watershed, add = TRUE)
  }

  # Rasterize the watershed to match the raster's resolution
  Watershed_r <- rasterize(Watershed, da, field=zonal_field)

  # Generate a sequence of dates
  dates <- seq(as.Date(paste0(yr.start, "-01-01")), by = scale, length.out = nlayers(da))

  # Calculate zonal statistics
  results <- zonal(da, Watershed_r, fun, weights = weight)

  # Prepare data frame
  da_sta <- cbind(Watershed_r, results)
  colnames(da_sta) <- c("WS_ID", as.character(dates))

  da_sta <- as.data.frame(da_sta) |>
    filter(!is.na(WS_ID)) |>
    group_by(WS_ID) |>
    summarise_all(list(~ mean(., na.rm = TRUE)))

  # Reshape for output
  da_sta <- pivot_longer(da_sta, cols = -WS_ID, names_to = "Date", values_to = varname) |>
    mutate(Date = as.Date(Date))

  return(da_sta)
}


## Zonal raster statistics from NetCDF using shapefile
#' @param ncfilename Path to the NetCDF file.
#' @param Watershed An sf object for watersheds.
#' @param fun Statistical function to apply ("mean" or "sum").
#' @param varname Name of the variable to be extracted.
#' @param zonal_field Field used for grouping zones.
#' @param yr.start Start year for time series.
#' @param scale Time scale for aggregation ("month", "annual", or other).
#' @param weight Logical; if TRUE, area weights are applied.
#' @param plot Logical; if TRUE, plot the raster and shapefile.
#' @return A data frame with zonal statistics organized by date.
#' @examples
#' result <- f_sta_shp_nc("path/to/netcdf.nc", Watersheds, varname="precipitation", zonal_field="WS_ID", yr.start=2000)
#' @export
f_sta_shp_nc <- function(ncfilename, Watershed, fun = "mean", varname, zonal_field, yr.start, scale = "month", weight = TRUE, plot = TRUE) {
  require(terra)
  require(dplyr)
  require(tidyr)

  da <- rwassi_rast_file(ncfilename)
  Watershed_v <- f_as_spatvector(Watershed)
  ws_df <- as.data.frame(Watershed_v)

  if (!zonal_field %in% names(ws_df)) {
    stop(paste0("Field '", zonal_field, "' not found in Watershed attributes."))
  }

  if (!terra::same.crs(Watershed_v, da)) Watershed_v <- terra::project(Watershed_v, da)
  da <- terra::crop(da, Watershed_v)
  da <- terra::mask(da, Watershed_v)

  if (plot && ncell(da) > 2) {
    plot(da[[1]])
    plot(Watershed_v, add = TRUE)
  }

  zonal_fun <- if (tolower(fun) == "mean") mean else sum
  ex <- terra::extract(da, Watershed_v, fun = zonal_fun, na.rm = TRUE, weights = weight)

  zone_ids <- if ("ID" %in% names(ex)) ex$ID else seq_len(nrow(ex))
  # Select bands by position: duplicate raster band names must not drop months.
  ex <- as.data.frame(ex[, which(names(ex) != "ID"), drop = FALSE])

  date_step <- ifelse(
    tolower(scale) == "month",
    "1 month",
    ifelse(tolower(scale) == "annual", "1 year", "1 day")
  )
  dates <- seq(as.Date(paste0(yr.start, "-01-01")), by = date_step, length.out = ncol(ex))
  names(ex) <- as.character(dates)

  sta_catchment <- data.frame(
    zone = ws_df[[zonal_field]][zone_ids],
    ex,
    check.names = FALSE
  )
  names(sta_catchment)[1] <- zonal_field

  sta_catchment <- sta_catchment |>
    pivot_longer(cols = -all_of(zonal_field), names_to = "Date", values_to = varname) |>
    mutate(
      Date = as.Date(Date),
      Year = as.integer(format(Date, "%Y")),
      Month = as.integer(format(Date, "%m")),
      Day = as.integer(format(Date, "%d"))
    )

  if (tolower(scale) == "annual") {
    sta_catchment <- sta_catchment |>
      dplyr::select(all_of(zonal_field), Year, all_of(varname))
  } else if (tolower(scale) == "month") {
    sta_catchment <- sta_catchment |>
      dplyr::select(all_of(zonal_field), Year, Month, all_of(varname))
  } else {
    sta_catchment <- sta_catchment |>
      dplyr::select(all_of(zonal_field), Year, Month, Day, all_of(varname))
  }

  sta_catchment[[varname]] <- round(sta_catchment[[varname]], 3)
  sta_catchment
}


# this function is used for zonal LAI of each HRU in by a shp file
hru_lc_zonal<-function(classname,daname,shp,fun='mean',field=NULL,plot=T){
  require(terra)
  require(dplyr)
  require(tidyr)

  if (is.null(field)) field <- "WS_ID"

  class <- rwassi_rast_file(classname)
  da <- rwassi_rast_file(daname)
  shp_v <- f_as_spatvector(shp)

  if (is.na(terra::crs(da)) && !is.na(terra::crs(class))) {
    terra::crs(da) <- terra::crs(class)
  }

  if (!terra::same.crs(shp_v, da)) shp_v <- terra::project(shp_v, da)
  da <- terra::crop(da, shp_v)
  da <- terra::mask(da, shp_v)

  if (!terra::same.crs(shp_v, class)) shp_v <- terra::project(shp_v, class)
  class <- terra::crop(class, shp_v)
  class <- terra::mask(class, shp_v)

  if (!terra::same.crs(class, da)) da <- terra::project(da, class)
  if (
    terra::nrow(da) != terra::nrow(class) ||
    terra::ncol(da) != terra::ncol(class) ||
    !isTRUE(all.equal(terra::ext(da), terra::ext(class)))
  ) {
    da <- terra::resample(da, class, method = "bilinear")
  }

  if (plot) {
    print("percentage for each lc")
    class_vals <- terra::values(class, mat = FALSE)
    class_vals <- class_vals[!is.na(class_vals)]
    print(round(table(class_vals) / sum(table(class_vals)) * 100, 2))
    plot(class)
    plot(da[[1]], add = TRUE, alpha = 0.5)
    plot(shp_v, add = TRUE)
  }

  wsid_r <- terra::rasterize(shp_v, class, field = field)
  zone_vals <- terra::values(wsid_r, mat = FALSE)
  class_vals <- terra::values(class, mat = FALSE)
  da_vals <- as.data.frame(terra::values(da))
  layer_names <- names(da_vals)
  if (is.null(layer_names) || any(layer_names == "")) {
    layer_names <- paste0("Layer_", seq_len(ncol(da_vals)))
    names(da_vals) <- layer_names
  }

  da_df <- cbind(
    data.frame(Zone = zone_vals, Class = class_vals),
    da_vals
  ) |>
    filter(!is.na(Zone), !is.na(Class)) |>
    mutate(Zone = as.character(Zone), Class = as.integer(Class))

  if (nrow(da_df) < 1) return(list())

  if (tolower(fun) == "sum") {
    da_zone <- da_df |>
      group_by(Zone, Class) |>
      summarise(across(all_of(layer_names), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
  } else {
    da_zone <- da_df |>
      group_by(Zone, Class) |>
      summarise(across(all_of(layer_names), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
  }

  da_split <- split(da_zone, da_zone$Zone)
  da_zonal <- lapply(da_split, function(x) {
    x <- x |> arrange(Class)
    xmat <- as.matrix(x[, layer_names, drop = FALSE])
    out <- t(xmat)
    colnames(out) <- paste0("Lc_", x$Class)
    out
  })

  da_zonal
}

## Zonal vegetation ratio for each land cover----
#' Paste by value one to one for two vectors, matrixes or arrays
#' @param x The first object, which can be vector, matrix or array.
#' @param y The second object, which can be vector, matrix or array.
#' @param sep The separate letter
#' @keywords paste
#' @export
#' @examples
#' x<-c(1,2,3)
#' y<-c("A","B","C")
#' f_paste(x,y,sep="-")
hru_lc_ratio_new<-function(classname,shp,field=NULL){
  rwassi_landcover_areas(classname, shp, if (is.null(field)) "WS_ID" else field)
}

hru_lc_ratio<-function(classname,shp,field=NULL,mcores=1){
  require(terra)
  require(dplyr)

  zone_field <- if (is.null(field)) "WS_ID" else field
  class <- rwassi_rast_file(classname)
  shp_v <- f_as_spatvector(shp)
  if (!terra::same.crs(shp_v, class)) shp_v <- terra::project(shp_v, class)

  class <- terra::crop(class, shp_v)
  class <- terra::mask(class, shp_v)
  shp_r <- terra::rasterize(shp_v, class, field = zone_field)

  lc_ratio <- data.frame(
    ZoneID = terra::values(shp_r, mat = FALSE),
    Class = terra::values(class, mat = FALSE)
  ) |>
    filter(!is.na(ZoneID), !is.na(Class)) |>
    mutate(Class = as.integer(Class)) |>
    group_by(ZoneID, Class) |>
    summarise(Count = n(), .groups = "drop") |>
    group_by(ZoneID) |>
    mutate(Ratio = round(Count / sum(Count), 3)) |>
    ungroup()

  lc_ratio[[zone_field]] <- as.integer(lc_ratio$ZoneID)
  lc_ratio <- lc_ratio |>
    dplyr::select(-ZoneID) |>
    dplyr::select(Class, Ratio, Count, all_of(zone_field))

  lc_ratio
}

## Zonal LAI for each land cover----
#' Paste by value one to one for two vectors, matrixes or arrays
#' @param x The first object, which can be vector, matrix or array.
#' @param y The second object, which can be vector, matrix or array.
#' @param sep The separate letter
#' @keywords paste
#' @export
#' @examples
#' x<-c(1,2,3)
#' y<-c("A","B","C")
#' f_paste(x,y,sep="-")
f_landlai_new<-function(lcfname,laifname,Watersheds,byfield,yr.start,scale="1 month",
                            supportfname=NULL,nonvegetated_codes=integer()){
  rwassi_prepare_lai(lcfname,laifname,Watersheds,byfield,yr.start,scale,
                     supportfname,nonvegetated_codes)
}

f_landlai<-function(lcfname,laifname,Watersheds,byfield,yr.start){
  f_landlai_new(
    lcfname = lcfname,
    laifname = laifname,
    Watersheds = Watersheds,
    byfield = byfield,
    yr.start = yr.start
  )
}

f_cellinfo<-function(classfname,Watersheds,byfield="WS_ID",demfname=NULL){
  require(terra)
  require(sf)
  require(dplyr)

  hru_lcs <- hru_lc_ratio_new(
    classname = classfname,
    shp = Watersheds,
    field = byfield
  )

  watersheds_sf <- if (inherits(Watersheds, "sf")) Watersheds else sf::st_as_sf(Watersheds)
  watersheds_v <- f_as_spatvector(watersheds_sf)

  print("getting elevation for each HUC")
  if (!"Elev_m" %in% names(watersheds_sf) && !is.null(demfname)) {
    dem <- rwassi_rast_file(demfname)
    if (!terra::same.crs(watersheds_v, dem)) watersheds_v <- terra::project(watersheds_v, dem)

    elev_df <- terra::extract(dem, watersheds_v, fun = mean, na.rm = TRUE, weights = TRUE)
    names(elev_df) <- c("ID", "Elev_m")
    ws_ids <- as.data.frame(watersheds_v)[[byfield]]
    elev_df[[byfield]] <- ws_ids[elev_df$ID]
    elev_df <- elev_df |>
      dplyr::select(all_of(byfield), Elev_m) |>
      mutate(Elev_m = round(Elev_m, 2))

    watersheds_sf <- watersheds_sf |>
      left_join(elev_df, by = byfield)
  }

  cellinfo <- watersheds_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(any_of(c(byfield, "Area_m2", "Latitude", "Longitude", "Elev_m", "Flwlen_m"))) |>
    arrange(.data[[byfield]]) |>
    mutate(
      Area_m2 = round(Area_m2, 1),
      Latitude = round(Latitude, 3),
      Longitude = round(Longitude, 3)
    ) |>
    merge(hru_lcs, by = byfield)

  if ("Elev_m" %in% names(cellinfo)) cellinfo[["Elev_m"]] <- round(cellinfo[["Elev_m"]], 1)
  cellinfo
}

hru_lc_imp<-function(impname,classname,shp,byfield=NULL,units="fraction"){
  rwassi_prepare_impervious(impname,classname,shp,
                            if (is.null(byfield)) "WS_ID" else byfield,units)
}


f_soilinfo<-function(soilfname,Watersheds){
  require(terra)

  SOIL <- rwassi_rast_file(soilfname)
  Watersheds_v <- f_as_spatvector(Watersheds)
  if (!terra::same.crs(Watersheds_v, SOIL)) Watersheds_v <- terra::project(Watersheds_v, SOIL)

  SOIL_catchment <- terra::extract(SOIL, Watersheds_v, fun = mean, na.rm = TRUE, weights = TRUE)
  SOIL_catchment <- SOIL_catchment[, -1, drop = FALSE]
  SOIL_catchment[is.infinite(as.matrix(SOIL_catchment))] <- NA
  SOIL_catchment[is.na(SOIL_catchment)] <- 0
  SOIL_catchment <- round(SOIL_catchment, 4)

  if (ncol(SOIL_catchment) == 11) {
    colnames(SOIL_catchment) <- c(
      "uztwm", "uzfwm", "uzk", "zperc", "rexp", "lztwm",
      "lzfsm", "lzfpm", "lzsk", "lzpk", "pfree"
    )
  }

  # Preserve IDs unchanged: as.integer() turns 10-digit HydroBASINS IDs into NA.
  data.frame(WS_ID = Watersheds_v$WS_ID, SOIL_catchment, check.names = FALSE)
}

## Crop raster by a shapefile---
#' Paste by value one to one for two vectors, matrixes or arrays
#' @param x The first object, which can be vector, matrix or array.
#' @param y The second object, which can be vector, matrix or array.
#' @param sep The separate letter
#' @keywords paste
#' @export
#' @examples
#' x<-c(1,2,3)
#' y<-c("A","B","C")
#' f_paste(x,y,sep="-")
f_crop_roi<-function(da,roi_shp,mask=T,plot=T){
  require(terra)

  input_is_raster <- inherits(da, c("RasterLayer", "RasterStack", "RasterBrick"))
  da_terra <- if (input_is_raster) rwassi_rast_file(da) else da

  roi_v <- f_as_spatvector(roi_shp)
  if (!terra::same.crs(roi_v, da_terra)) roi_v <- terra::project(roi_v, da_terra)

  da_terra <- terra::crop(da_terra, roi_v)
  if (terra::ncell(da_terra) < 2) return(NULL)

  if (mask) da_terra <- terra::mask(da_terra, roi_v)
  if (plot) {
    plot(da_terra[[1]])
    plot(roi_v, add = TRUE)
  }

  if (!input_is_raster) return(da_terra)

  if (inherits(da, "RasterLayer")) return(raster::raster(da_terra))
  if (inherits(da, "RasterBrick")) return(raster::brick(da_terra))
  raster::stack(da_terra)
}

f_stream_level_pete<-function(streamfile=NA,mc_cores=1){

  stream <- if (is.data.frame(streamfile)) streamfile else read.csv(streamfile)
  stream_level<-stream[c("FROM","TO")]
  #names(stream_level)<-c("FROM","TO")
  stream_level$LEVEL <- rep(NA_integer_, nrow(stream_level))
  if (!nrow(stream_level)) return(stream_level)

  # Level 1 links drain to an outlet; level n + 1 links drain into a level n
  # link. Continue until every link has a level, however deep the network.
  lev <- 1L
  index <- which(!stream_level$TO %in% stream_level$FROM)
  while (length(index)) {
    stream_level$LEVEL[index] <- lev
    index <- which(is.na(stream_level$LEVEL) & stream_level$TO %in% stream_level$FROM[index])
    lev <- lev + 1L
  }

  return(stream_level)
}

f_upstreamHUCs<-function(WS_ID,routpar){
  level_to<-routpar$LEVEL[routpar$TO==WS_ID]
  upids<-NA
  To<-WS_ID
  if(length(level_to)>0){

    while (length(level_to)>0){
      FROM_HUCs<-routpar$FROM[routpar$TO %in% To]

      upids<-c(upids,FROM_HUCs)

      To<-routpar$FROM[routpar$TO %in% To]

      level_to<-routpar$LEVEL[routpar$TO %in% To]

    }

    return(upids[-1])
  }else{
    return(NULL)
  }

}

multiplot <- function(..., plotlist=NULL, file, cols=1, layout=NULL) {
  require(grid)

  plots <- c(list(...), plotlist)

  numPlots = length(plots)

  if (is.null(layout)) {
    layout <- matrix(seq(1, cols * ceiling(numPlots/cols)),
                     ncol = cols, nrow = ceiling(numPlots/cols))
  }

  if (numPlots==1) {
    print(plots[[1]])

  } else {
    grid.newpage()
    pushViewport(viewport(layout = grid.layout(nrow(layout), ncol(layout))))

    for (i in 1:numPlots) {
      matchidx <- as.data.frame(which(layout == i, arr.ind = TRUE))

      print(plots[[i]], vp = viewport(layout.pos.row = matchidx$row,
                                      layout.pos.col = matchidx$col))
    }
  }
}

hrurouting<-function(Flwdata,routpar,mc_cores=1){
  library(parallel)
  max_level<-max(routpar$LEVEL)

  hru_accm<-function(hru,water,routpar){
    hru<-as.numeric(hru)
    water$flow[water$WS_ID==hru] +sum(water$flow[water$WS_ID %in% routpar$FROM[which(routpar$TO==hru)]])
  }

  Flwdata$flow<-Flwdata$flwTot
  for (level in c(max_level:1)){
    hrus<-unique(routpar$TO[routpar$LEVEL==level])
    #print(paste0("There are ",length(hrus)," hrus in level ",level))

    if(length(hrus)>100) {
      flowaccu<-mclapply(hrus,hru_accm,water=Flwdata,routpar=routpar,mc.cores = mc_cores)

    }else{
      flowaccu<-lapply(hrus,hru_accm,water=Flwdata,routpar=routpar)

    }
    for (i in c(1:length(hrus))) Flwdata$flow[Flwdata$WS_ID==hrus[i]]<- flowaccu[[i]]
  }
  return(Flwdata$flow)
}

#' This function allows you to get the number of days for a specific month.
#' @param date A date object.
#' @keywords cats
#' @export
#' @examples
#' date<-as.Date("2001-01-01")
#' numberOfDays(date)
numberOfDays <- function(date) {
  m <- format(date, format="%m")

  while (format(date, format="%m") == m) {
    date <- date + 1
  }

  return(as.integer(format(date - 1, format="%d")))
}
# Hamon Potential Evapotranspiration Equation----
#' @title Hamon Potential Evapotranspiration Equation
#' @description The Hamon method is also considered as one of the simplest estimates
#'     of potential Evapotranspiration.
#' @param par proportionality coefficient (unitless)
#' @param tavg  vector of mean daily temperature (deg C)
#' @param lat latitude ()
#' @param jdate a day number of the year (julian day of the year)
#' @return outputs potential evapotranspiration (mm day-1)
#' @details For details see Haith and Shoemaker (1987)
#' @examples
#' \dontrun{
#' if(interactive()){
#'  #EXAMPLE1deg
#'  }
#' }
#' @rdname hamon
#' @export
hamon <- function(par, tavg, lat, jdate) {

  var_theta <- 0.2163108 + 2 * atan(0.9671396 * tan(0.0086 * (jdate - 186)))
  var_pi <- asin(0.39795 * cos(var_theta))
  daylighthr <- 24 - 24/pi * acos((sin(0.8333 * pi/180) + sin(lat * pi/180) * sin(var_pi))/(cos(lat *
                                                                                                  pi/180) * cos(var_pi)))

  esat <- 0.611 * exp(17.27 * tavg/(237.3 + tavg))

  return(par * 29.8 * daylighthr * (esat/(tavg + 273.2)))

}



# SNOW Model based on Tavg----
#' @title SNOW Model
#' @description Temperature-index snow accumulation and melt.
#' @param ts.prcp numeric vector of precipitation time-series (mm)
#' @param ts.temp numeric vector of average temperature time-series (Deg C)
#' @param snowrange temperature range (Deg C) between all snow and all rain (default: c(-5,-1))
#' @param meltmax  maximum fraction of the snowpack that melts per step (default: 1)
#' @param snowpack  initial snowpack (default: 0)
#' @return a dataframe of c("prcp","snowpack","snowmelt"), effective rainfall, snowpack and snowmelt
#' @rdname snowmelt
#' @details Snowpacks of 10 mm or less melt fully (McCabe and Wolock, 1999).
#' @examples
#' \dontrun{
#' mellt<-snow_melt(ts.prcp,ts.temp,meltmax=0.5,snowrange=c(-3,1),snowpack=0)
#' }
#' @export
snow_melt<-function(ts.prcp,ts.temp,meltmax=1,snowrange=c(-5,-1),snowpack=0) {

  # Define outputs
  ts.snowpack <- vector(mode = "numeric", length = length(ts.prcp))
  ts.snowmelt <- vector(mode = "numeric", length = length(ts.prcp))
  ts.prcp.eff<- vector(mode = "numeric", length = length(ts.prcp))
  # loop each time step
  for (i in c(1:length(ts.prcp))){
    tavg<-ts.temp[i];prcp<-ts.prcp[i]
    # ---- FOR TEMPERATURE LESS THAN SNOW TEMP, CALCULATE SNOWPPT
    if (tavg <= snowrange[1]) {
      snow<-prcp
      rain<-0
      # ---- FOR TEMPERATURE GREATER THAN RAIN TEMP, CALCULATE RAINPPT
    }else if (tavg >= snowrange[2]){
      rain<-prcp
      snow<-0
      # ---- FOR TEMPERATURE BETWEEN RAINTEMP AND SNOWTEMP, CALCULATE SNOWPPT AND RAINPPT
    }else{
      snow<- prcp*((snowrange[2] - tavg)/(snowrange[2] - snowrange[1]))
      rain<-prcp-snow
    }
    # Calculate the snow pack
    snowpack<-snowpack+snow
    # ---- CALCULATE SNOW MELT FRACTION BASED ON MAXIMUM MELT RATE (MELTMAX) AND MONTHLY TEMPERATURE

    snowmfrac = ((tavg-snowrange[1])/(snowrange[2] - snowrange[1]))*meltmax

    if (snowmfrac >= meltmax) snowmfrac <- meltmax
    if (snowmfrac <0) snowmfrac <- 0

    # ---- CALCULATE AMOUNT OF SNOW MELTED (MM) TO CONTRIBUTE TO INFILTRATION & RUNOFF

    # ---- IF SNOWPACK IS LESS THAN 10.0 MM, ASSUME IT WILL ALL MELT (MCCABE AND WOLOCK, 1999)
    # ---- (GENERAL-CIRCULATION-MODEL SIMULATIONS OF FUTURE SNOWPACK IN THE WESTERN UNITED STATES)

    if (snowpack <= 10.0) {
      snowm<-snowpack
      snowpack<- 0

    }else{
      snowm = snowpack * snowmfrac
      snowpack = snowpack - snowm
    }

    # -- COMPUTE THE INFILTRATION FOR A GIVEN MONTH FOR EACH LAND USE
    ts.snowpack[i]<-snowpack
    ts.snowmelt[i]<-snowm
    ts.prcp.eff[i]<-rain+snowm
  }
  return(data.frame(prcp=ts.prcp.eff,snowpack=ts.snowpack,snowmelt=ts.snowmelt))
}


# Interception----
#' @title Canopy interception
#' @description Rainfall interception loss from the canopy.
#' @param ts.prcp numeric vector of precipitation time-series (mm)
#' @param ts.lai numeric vector of leaf area index time-series
#' @param lc_code MODIS land-cover class code (default: "ENF")
#' @return numeric vector of interception loss Ei (mm)
#' @details Follows the AWRA-L interception formulation (Van Dijk and Warren, 2010).
#' @examples
#' \dontrun{
#' ei<-Einterception(ts.prcp,ts.lai,lc_code="ENF")
#' }
#' @export
Einterception<-function(ts.prcp,ts.lai,lc_code="ENF") {

  # Interception Precipitation Evaporation: prcp_real = prcp - Ei
  # @references
  # Van Dijk, A.I.J.M. and Warren, G., 2010. The Australian water resources assessment system. Version 0.5, 3(5). P39
  # TWO INTERCEPTION PARAMETERS
  # S_sls  : specific canopy rainfall storage capacity per unit leaf area (mm)
  # fER0   :
  #   set:
  #   13 (Urban and Built-Up)           = 5  (mixed forest)
  #   16 (Barren or Sparsely Vegetated) = 10 (grassland)
  MODIS_LCs<-c("Water","ENF","EBF","DNF","DBF","MF","CSH","OSH","WSA","SA","GRA","WET","CRO","Urban","CROPandNature","Snow","Barren","Unclass")
  S_sls <- c(0.000, 0.123, 0.098, 0.123, 0.069, 0.131,
             0.014, 0.014, 0.174, 0.049, 0.114, 0.010,
             0.010, 0.131, 0.010, 0.000, 0.114, 0.000)
  fER0 <- c(0.000, 0.055, 0.085, 0.055, 0.010, 0.010,
            0.010, 0.010, 0.109, 0.055, 0.023, 0.010,
            0.158, 0.010, 0.158, 0.000, 0.023, 0.000)
  LAIref<-7
  LAI<-ts.lai;P<-ts.prcp
  lc_id<-which(MODIS_LCs==lc_code)

  fveg <- 1 - exp(-LAI/LAIref)
  Sveg <- S_sls[lc_id]*LAI

  fER <- fveg*fER0[lc_id]
  Pwet <- -log(1 - fER0[lc_id]) / fER0[lc_id] * Sveg / fveg
  Ei <- (P < Pwet) * fveg * P + (P >= Pwet) * ( fveg*Pwet + fER*(P - Pwet) )

  Ei
  # df<-data.frame(LAI=LAI,fveg=fveg,Sveg=Sveg,fER=fER,Pwet=Pwet,Ei=Ei)
  # ggplot(aes(x=LAI,y=Ei),data=df)+geom_point()

}


# Parallel wrap of WaSSI model----
#' @title Parallel wrap of WaSSI model
#' @description FUNCTION_DESCRIPTION
#' @param sim.dates  list of all dates
#' @param warmup years for warming up WaSSI-C model
#' @param mcores how many cores using for simulation
#' @param WUE.coefs the input parameters of WUE
#' @param ET.coefs the input parameter of ET
#' @return outputs potential evapotranspiration (mm day-1)
#' @details For details see Haith and Shoemaker (1987)
#' @examples
#' \dontrun{
#' dWaSSIC(sim.dates = sim_dates,
#'              hru.par = hru_par, hru.info = hru_info, hru.elevband = NULL,
#'              clim.prcp = stcroix$prcp.grid, clim.tavg = stcroix$tavg.grid,
#'              snow.flag = 0, progress.bar = TRUE)
#' }
#' @rdname WaSSI
#' @export
#'

# WaSSI for each HRU and calculate adjust temp and pet values
WaSSI<-function(hru,datain,sim.dates,DailyStep=TRUE,runPET=FALSE){
  require(dplyr)
  library(tidyr)

  lc <- rwassi_lc_names(datain)
  forcing <- rwassi_month_rows(datain$Climate, hru, sim.dates$Seq_date, c("Ppt_mm", "Tavg_C"))
  hru_prcp <- forcing$Ppt_mm
  hru_tavg <- forcing$Tavg_C
  NoLcs <- length(lc)
  cell <- datain$Cellinfo[datain$Cellinfo$WS_ID == hru, , drop = FALSE]
  soil <- datain$Soilinfo[datain$Soilinfo$WS_ID == hru, , drop = FALSE]
  imp <- datain$Impinfo[datain$Impinfo$WS_ID == hru, , drop = FALSE]
  if (nrow(cell) != 1L || nrow(soil) != 1L || nrow(imp) != 1L) stop("Static inputs require one row per WS_ID.")
  hru_lat <- cell$Latitude
  jdate <- sim.dates$jdate
  days_mon <- sim.dates$dateDays
  hru.lc.lai <- as.matrix(rwassi_month_rows(datain$LAI, hru, sim.dates$Seq_date, lc))
  names(soil) <- toupper(names(soil))
  par.sacsma <- unlist(soil[, rwassi_soil_names, drop = FALSE])
  Imp_lcs <- unlist(imp[, lc, drop = FALSE])
  huc.lc.ratio <- unlist(cell[, lc, drop = FALSE])

  ET.coefs<-datain$ET_coefs
  WUE.coefs<-datain$WUE_coefs
  if (!is.null(WUE.coefs)) WUE.coefs <- rwassi_carbon_resolve(WUE.coefs, lc)

  # Using snowmelt function to calculate effective rainfall and snowmelt
  snow.result<-snow_melt(ts.prcp = hru_prcp,ts.temp = hru_tavg,snowrange = c(-5,-3))
  hru_rain <- snow.result$prcp

  # PET using Hamon equation
  hru_pet <- hamon(par = 1, tavg = hru_tavg, lat = hru_lat, jdate = jdate)
  hru_pet<-hru_pet*days_mon
  pet_adj <- 1
  if(!is.null(datain$pet_adj)){
    pet_adj_in <- suppressWarnings(as.numeric(datain$pet_adj[1]))
    if(length(pet_adj_in) == 1 && !is.na(pet_adj_in)) pet_adj <- pet_adj_in
  }

  # Calculate hru flow for each elevation band
  # Calculate PET_Sun based on LAI
  #browser()
  if(is.null(ET.coefs)){
    if(hru_lat>40){ #
    #if(0){ #
      #hru_lc_pet<-0.4*hru_pet+7.87*hru.lc.lai+0.00169*hru_pet*hru_rain
      hru_lc_pet<-0.75*hru_pet+3.92*hru.lc.lai+0.04*hru_rain-4.79
    }else{
      hru_lc_pet<-0.174*hru_rain+0.502*hru_pet+5.31*hru.lc.lai+0.0222*hru_pet*hru.lc.lai
    }

  }else{
    # Calculate the PET_Sun based on user defined model
    hru_lc_pet<-matrix(0, ncol=NoLcs,nrow = length(hru_pet))
    for (i in c(1:NoLcs)){
      #print(i)
      hru_lc_pet[,i]<- ET.coefs[i,"Intercept"] +
        ET.coefs[i,"P_coef"]*hru_rain+
        ET.coefs[i,"PET_coef"]*hru_pet+
        ET.coefs[i,"LAI_coef"]*hru.lc.lai[,i]+
        ET.coefs[i,"P_PET_coef"]*hru_rain*hru_pet +
        ET.coefs[i,"P_LAI_coef"]*hru_rain*hru.lc.lai[,i] +
        ET.coefs[i,"PET_LAI_coef"] *hru_pet*hru.lc.lai[,i]
    }
  }

  # In Dec-Feb for latitudes > 30N, cap ETlc by pet_adj * PET.
  if(hru_lat > 30){
    hru_month <- as.integer(format(sim.dates$Seq_date, "%m"))
    winter_idx <- hru_month %in% c(12, 1, 2)
    if(any(winter_idx)){
      pet_cap <- pet_adj * hru_pet[winter_idx]
      hru_lc_pet <- as.matrix(hru_lc_pet)
      hru_lc_pet[winter_idx, ] <- pmin(
        hru_lc_pet[winter_idx, , drop = FALSE],
        matrix(pet_cap, nrow = length(pet_cap), ncol = ncol(hru_lc_pet))
      )
    }
  }

  if("PET" %in% names(datain) & runPET){
    # use user defined PET
    hru_lc_pet<-as.matrix(rwassi_month_rows(datain$PET, hru, sim.dates$Seq_date, lc))
    if(NoLcs==1) hru_lc_pet<-matrix(hru_lc_pet, ncol=NoLcs)

  }
    # calculate flow based on PET and SAC-SMA model
   # browser()
  if(DailyStep){

    hru_lc_out<-sacSma_Wastershed(hru_lc_pet,prcp = hru_rain,sim.dates=sim.dates,soil_pars = par.sacsma,Imp.lcs=Imp_lcs,DailyStep=DailyStep)

  }else{
    # hru_lc_out <-apply(hru_lc_pet,2,sacSma,par = par.sacsma, prcp = hru_rain)
    hru_lc_out <-sacSma_monthly(hru_lc_pet = hru_lc_pet,par = par.sacsma, prcp = hru_rain,Imp.lcs=Imp_lcs)
  }

  # Calculate Carbon based on WUE for each vegetation type
  if(!is.null(WUE.coefs)){
    for (i in c(1:NoLcs)){
      hru_lc_out[[i]][["GEP"]]<-hru_lc_out[[i]][["aetTot"]] *WUE.coefs$WUE[i]
      # print(WUE.coefs$WUE[i])
      hru_lc_out[[i]][["RECO"]]<-WUE.coefs$RECO_Intercept[i] + hru_lc_out[[i]][["GEP"]] *WUE.coefs$RECO_Slope[i]
      hru_lc_out[[i]][["NEE"]] <-hru_lc_out[[i]][["RECO"]]-hru_lc_out[[i]][["GEP"]]
    }
  }
  # Add LAI and PET to each land cover and subset the target period
  for (i in c(1:NoLcs)){
    hru_lc_out[[i]][["LAI"]]<-hru.lc.lai[,i]
    hru_lc_out[[i]][["PET"]]<-hru_lc_pet[,i]
    hru_lc_out[[i]][["Date"]]<-sim.dates$Seq_date
    hru_lc_out[[i]]<-hru_lc_out[[i]]|>filter(Date>=sim.dates$Start & Date<=sim.dates$End) |> dplyr::select(-Date)
  }

  # combin all the input
  hru_in<-data.frame(Date=sim.dates$Seq_date,
                     prcp=hru_prcp,
                     temp = hru_tavg,
                     rain=hru_rain,
                     snowpack=snow.result$snowpack,
                     snowmelt=snow.result$snowmelt,
                     PET_hamon=hru_pet)|>
    filter(Date>=sim.dates$Start & Date<=sim.dates$End)|>
    dplyr::select(-Date)

  # process data for each lc
  vars<-names(hru_lc_out[[1]])
  #vars<-vars[1:(length(vars)-1)]
  hru_lc_out<-lapply(vars, function(x) sapply(hru_lc_out, "[[", x))
  names(hru_lc_out)<-vars
  hru_out<-sapply(hru_lc_out, function(x) apply(x, 1, weighted.mean,huc.lc.ratio) )
  #colnames(hru_out)<-vars
  #hru_lc_out$Date<-hru_in$Date
  hru_in<-cbind(hru_in,hru_out)
  return(list(output=hru_in,lc_output=hru_lc_out))
}


huc_routing <- function(h) stop("Travel-time routing is not implemented; use area-weighted aggregation.")


# Calibration Soil parameters based on Q ----
#' @title Calibration Soil parameters of WaSSI model
#' @description FUNCTION_DESCRIPTION
#' @param stationname  Name of the validation station
#' @param warmup months or days for warming up WaSSI-C model
#' @param Sim_year The priod for calibration and validation
#' @return outputs calibration and validation result
#' @examples
#'  warmup=12
#'  stationname=""
#'  Sim_year<-list("Calibration"=c("2003-01-01","2010-12-01"),"Validation"=c("2011-01-01","2016-12-01"))
#'  WaSSI_calibration(data_in,stationname,warmup,Sim_year)
#' @export

rwassi_public_mode <- function() {
  isTRUE(getOption("rwassi.public", FALSE))
}

# Errors the app does not catch would show their raw text, which can include
# server paths; hosted visitors see Shiny's generic message instead.
if (rwassi_public_mode()) options(shiny.sanitize.errors = TRUE)

# Hosted sessions can share one single-threaded R process, so public mode bounds
# each visitor's work. Hosts can override any value with
# options(rwassi.public.limits = list(max_watersheds = 50)).
rwassi_public_limits <- function() {
  utils::modifyList(
    list(max_upload_mb = 30, max_watersheds = 100,
         max_morris_trajectories = 20, max_morris_levels = 10),
    getOption("rwassi.public.limits", list())
  )
}

rwassi_check_public_watersheds <- function(n) {
  limit <- rwassi_public_limits()$max_watersheds
  if (rwassi_public_mode() && n > limit) {
    stop("The hosted app accepts up to ", limit, " watersheds per run (", n,
         " supplied). Install rWaSSI locally for larger domains.", call. = FALSE)
  }
  invisible(TRUE)
}

# Shiny does not export its per-session upload registry. Public mode reads it to
# confirm that a file path came from this session's uploads, and the server
# checks it at session start so an incompatible Shiny version fails visibly.
rwassi_upload_registry <- function(session = shiny::getDefaultReactiveDomain()) {
  root <- tryCatch(session$rootScope(), error = function(e) NULL)
  context <- tryCatch(root$.__enclos_env__$private$fileUploadContext, error = function(e) NULL)
  uploads <- tryCatch(context$.__enclos_env__$private, error = function(e) NULL)
  if (!is.environment(uploads) || !all(c("basedir", "ids") %in% ls(uploads, all.names = TRUE))) return(NULL)
  list(basedir = uploads$basedir, ids = uploads$ids)
}

# Validate paths before reading files because reactive input values can also
# arrive as ordinary browser messages.
rwassi_uploaded_path <- function(upload, session = shiny::getDefaultReactiveDomain()) {
  path <- upload$datapath
  if (!rwassi_public_mode() || is.null(path)) return(path)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("Choose a file uploaded in this session.")
  }
  uploads <- rwassi_upload_registry(session)
  if (is.null(uploads) || !length(uploads$ids)) stop("Choose a file uploaded in this session.")
  resolved <- normalizePath(path, winslash = "/", mustWork = FALSE)
  allowed <- normalizePath(file.path(uploads$basedir, uploads$ids), winslash = "/", mustWork = FALSE)
  if (!dirname(resolved) %in% allowed || !file_test("-f", resolved)) {
    stop("Choose a file uploaded in this session.")
  }
  resolved
}

rwassi_runtime_root <- function() {
  if (!rwassi_public_mode()) return("runtime_outputs")
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session) || is.null(session$userData$rwassi_runtime_root)) {
    stop("Public runtime files require an active Shiny session.")
  }
  session$userData$rwassi_runtime_root
}

# Hosted visitors see session-relative paths, never the server's temporary folders.
rwassi_public_text <- function(x, session = shiny::getDefaultReactiveDomain()) {
  if (!rwassi_public_mode() || !is.character(x) || !length(x)) return(x)
  # Shiny stores uploads in tempdir() itself, so "<upload>" only labels a
  # separate upload folder; duplicates keep the first label.
  roots <- c("<session>" = session$userData$rwassi_runtime_root,
             "<tmp>" = tempdir(),
             "<upload>" = rwassi_upload_registry(session)$basedir)
  roots <- roots[!is.na(roots) & nzchar(roots)]
  forms <- c(roots, stats::setNames(normalizePath(roots, winslash = "/", mustWork = FALSE), names(roots)))
  forms <- forms[!duplicated(forms)]
  forms <- forms[order(nchar(forms), decreasing = TRUE)]
  for (i in seq_along(forms)) x <- gsub(forms[[i]], names(forms)[[i]], x, fixed = TRUE)
  x
}

# Error text shown in the app or saved in run records; in public mode server
# paths become <session>/ or <tmp>/. Server logs keep the original message.
rwassi_error_text <- function(e) rwassi_public_text(conditionMessage(e))

rwassi_runtime_path <- function(...) {
  file.path(rwassi_runtime_root(), ...)
}

rwassi_runtime_href <- function(path) {
  path <- gsub("\\\\", "/", path)
  path <- sub("^\\./", "", path)
  paste0("/", path)
}

rwassi_runtime_dir <- function(subdir = "validation", run_stamp = NULL, date_tag = NULL) {
  if (is.null(date_tag) || !nzchar(date_tag)) {
    date_tag <- format(Sys.Date(), "%Y%m%d")
  }

  base_dir <- rwassi_runtime_path(subdir, date_tag)
  dir.create(base_dir, recursive = TRUE, showWarnings = FALSE)

  if (is.null(run_stamp) || !nzchar(run_stamp)) {
    run_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  }

  out_dir <- tempfile(pattern = paste0("run_", run_stamp, "_"), tmpdir = base_dir)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  run_info_file <- file.path(out_dir, "RUN_INFO.txt")
  if (!file.exists(run_info_file)) {
    writeLines(
      c(
        paste0("subdir=", subdir),
        paste0("date_tag=", date_tag),
        paste0("run_stamp=", run_stamp),
        paste0("created_at=", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
      ),
      run_info_file
    )
  }

  out_dir
}

f_sacramento_ranges_calibration <- function() {
  list(
    uztwm = c(1, 150),
    uzfwm = c(1, 150),
    uzk = c(0.1, 0.5),
    zperc = c(1, 250),
    rexp = c(0, 5),
    lztwm = c(1, 500),
    lzfsm = c(1, 1000),
    lzfpm = c(1, 1000),
    lzsk = c(0.01, 0.25),
    lzpk = c(0.0001, 0.25),
    pfree = c(0, 0.6)
  )
}

f_param_group_keys <- function(group = "Full") {
  grp <- tolower(trimws(as.character(group)[1]))
  if (!grp %in% c("quick", "baseflow", "full")) grp <- "full"
  switch(
    grp,
    quick = c("uztwm", "uzfwm", "uzk", "zperc", "rexp"),
    baseflow = c("lztwm", "lzfsm", "lzfpm", "lzsk", "lzpk", "pfree"),
    full = c("uztwm", "uzfwm", "uzk", "zperc", "rexp", "lztwm", "lzfsm", "lzfpm", "lzsk", "lzpk", "pfree")
  )
}

f_hydromad_metric_value <- function(metric = "KGE", obs, sim) {
  metric <- toupper(trimws(as.character(metric)[1]))
  if (!metric %in% c("KGE", "NSE", "RMSE", "PBIAS")) metric <- "KGE"
  ok <- is.finite(obs) & is.finite(sim)
  if (sum(ok) < 2) return(NA_real_)
  oo <- as.numeric(obs[ok])
  ss <- as.numeric(sim[ok])
  if (metric == "KGE") return(f_KGE(oo, ss))
  if (metric == "NSE") return(f_NSE(oo, ss))
  if (metric == "RMSE") return(f_RMSE(oo, ss))
  f_Pbias(oo, ss)
}

f_hydromad_metric_score <- function(metric = "KGE", value = NA_real_) {
  metric <- toupper(trimws(as.character(metric)[1]))
  if (!metric %in% c("KGE", "NSE", "RMSE", "PBIAS")) metric <- "KGE"
  vv <- suppressWarnings(as.numeric(value)[1])
  if (!is.finite(vv)) return(-Inf)
  if (metric == "RMSE") return(-vv)
  if (metric == "PBIAS") return(-abs(vv))
  vv
}

f_build_hydromad_objective <- function(metric = "KGE") {
  metric <- toupper(trimws(as.character(metric)[1]))
  if (!metric %in% c("KGE", "NSE", "RMSE", "PBIAS")) metric <- "KGE"
  objective <- function(Q, X, ...) {
    val <- f_hydromad_metric_value(metric = metric, obs = Q, sim = X)
    score <- f_hydromad_metric_score(metric = metric, value = val)
    if (!is.finite(score)) -1e+12 else score
  }
  attr(objective, "metric") <- metric
  objective
}

f_calibration_metrics_matrix <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) < 1) {
    return(data.frame(
      Period = character(0),
      N = integer(0),
      KGE = numeric(0),
      NSE = numeric(0),
      RMSE = numeric(0),
      PBIAS = numeric(0),
      stringsAsFactors = FALSE
    ))
  }
  if (!all(c("Period", "Q", "Q_sim") %in% names(df))) {
    stop("f_calibration_metrics_matrix requires Period, Q, and Q_sim columns.")
  }
  periods <- unique(as.character(df$Period))
  periods <- periods[nzchar(periods)]
  out <- lapply(periods, function(pp) {
    oo <- suppressWarnings(as.numeric(df$Q[df$Period == pp]))
    ss <- suppressWarnings(as.numeric(df$Q_sim[df$Period == pp]))
    ok <- !is.na(oo) & !is.na(ss)
    oo <- oo[ok]
    ss <- ss[ok]
    data.frame(
      Period = pp,
      N = length(oo),
      KGE = if (length(oo) >= 2) f_KGE(oo, ss) else NA_real_,
      NSE = if (length(oo) >= 2) f_NSE(oo, ss) else NA_real_,
      RMSE = if (length(oo) >= 2) f_RMSE(oo, ss) else NA_real_,
      PBIAS = if (length(oo) >= 2) f_Pbias(oo, ss) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  bind_rows(out)
}

WaSSI_sensitivity <- function(
  X,
  eval_fun,
  mode = c("global", "site"),
  metric_names = c("KGE", "NSE", "RMSE", "PBIAS"),
  run_dir = NULL,
  design_obj = NULL
) {
  mode <- match.arg(mode)
  if (!is.data.frame(X) || nrow(X) < 1) stop("Sensitivity design matrix X is empty.")
  if (!is.function(eval_fun)) stop("eval_fun must be a function.")

  sample_ids <- seq_len(nrow(X))
  eval_rows <- lapply(sample_ids, function(i) {
    res <- tryCatch(eval_fun(as.list(X[i, , drop = FALSE]), i), error = function(e) {
      list(ok = FALSE, error = rwassi_error_text(e))
    })
    if (is.null(res$ok)) res$ok <- FALSE
    if (!isTRUE(res$ok)) {
      return(data.frame(sample_id = i, ok = FALSE, error = as.character(ifelse(is.null(res$error), "Evaluation failed", res$error)), stringsAsFactors = FALSE))
    }
    row <- data.frame(sample_id = i, ok = TRUE, error = "", stringsAsFactors = FALSE)
    if (mode == "global") {
      row$global_response <- suppressWarnings(as.numeric(res$global_response)[1])
    } else {
      for (mm in metric_names) {
        col_nm <- paste0("metric_", toupper(mm))
        row[[col_nm]] <- suppressWarnings(as.numeric(res$metrics[[toupper(mm)]])[1])
      }
    }
    row
  })
  eval_df <- bind_rows(eval_rows)
  failed <- sum(!eval_df$ok)

  if (mode == "global") {
    y <- eval_df$global_response
    y[!is.finite(y)] <- NA_real_
    if (sum(is.finite(y)) < 2) {
      stop("Sensitivity evaluation produced insufficient valid global responses.")
    }
    design_use <- design_obj
    if (is.null(design_use)) {
      design_use <- sensitivity::morris(
        model = NULL,
        factors = colnames(X),
        r = max(1, floor(nrow(X) / (ncol(X) + 1))),
        design = list(type = "oat", levels = 4, grid.jump = 2),
        binf = apply(X, 2, min, na.rm = TRUE),
        bsup = apply(X, 2, max, na.rm = TRUE)
      )
    }
    design_use$X <- as.matrix(X)
    design_use <- sensitivity::tell(design_use, y)
    ee <- as.data.frame(design_use$ee)
    ranking <- data.frame(
      parameter = names(ee),
      mu = vapply(ee, function(v) mean(v, na.rm = TRUE), numeric(1)),
      mu_star = vapply(ee, function(v) mean(abs(v), na.rm = TRUE), numeric(1)),
      sigma = vapply(ee, function(v) stats::sd(v, na.rm = TRUE), numeric(1)),
      stringsAsFactors = FALSE
    ) |>
      arrange(desc(mu_star))
    diagnostics <- data.frame(
      mode = mode,
      samples_total = nrow(X),
      samples_failed = failed,
      samples_valid = sum(is.finite(y)),
      stringsAsFactors = FALSE
    )
    return(list(
      evaluation = eval_df,
      ranking = ranking,
      elementary_effects = ee,
      diagnostics = diagnostics
    ))
  }

  metric_cols <- paste0("metric_", toupper(metric_names))
  missing_metric_cols <- setdiff(metric_cols, names(eval_df))
  for (mc in missing_metric_cols) eval_df[[mc]] <- NA_real_
  effects_all <- list()
  rank_all <- list()
  ee_long <- list()
  for (ii in seq_along(metric_names)) {
    mm <- toupper(metric_names[ii])
    y <- suppressWarnings(as.numeric(eval_df[[paste0("metric_", mm)]]))
    y[!is.finite(y)] <- NA_real_
    if (sum(is.finite(y)) < 2) next
    design_use <- design_obj
    if (is.null(design_use)) {
      design_use <- sensitivity::morris(
        model = NULL,
        factors = colnames(X),
        r = max(1, floor(nrow(X) / (ncol(X) + 1))),
        design = list(type = "oat", levels = 4, grid.jump = 2),
        binf = apply(X, 2, min, na.rm = TRUE),
        bsup = apply(X, 2, max, na.rm = TRUE)
      )
    }
    design_use$X <- as.matrix(X)
    design_use <- sensitivity::tell(design_use, y)
    ee <- as.data.frame(design_use$ee)
    ee_long[[length(ee_long) + 1]] <- ee |>
      mutate(sample_row = row_number()) |>
      tidyr::pivot_longer(cols = -sample_row, names_to = "parameter", values_to = "elementary_effect") |>
      mutate(metric = mm)
    rank_all[[length(rank_all) + 1]] <- data.frame(
      metric = mm,
      parameter = names(ee),
      mu = vapply(ee, function(v) mean(v, na.rm = TRUE), numeric(1)),
      mu_star = vapply(ee, function(v) mean(abs(v), na.rm = TRUE), numeric(1)),
      sigma = vapply(ee, function(v) stats::sd(v, na.rm = TRUE), numeric(1)),
      stringsAsFactors = FALSE
    ) |>
      arrange(desc(mu_star))
    effects_all[[length(effects_all) + 1]] <- ee
  }
  ranking <- bind_rows(rank_all)
  ee_tbl <- bind_rows(ee_long)
  diagnostics <- data.frame(
    mode = mode,
    samples_total = nrow(X),
    samples_failed = failed,
    samples_valid = nrow(eval_df) - failed,
    stringsAsFactors = FALSE
  )
  list(
    evaluation = eval_df,
    ranking = ranking,
    elementary_effects = ee_tbl,
    diagnostics = diagnostics
  )
}

WaSSI_calibration<-function(
  data_in,
  validation=TRUE,
  stationname="",
  pctim=0,
  warmup=12,
  Sim_year,
  fit_method = "sce_optim",
  objective_metric = "KGE",
  param_group = "Full",
  calibration_ws_id = NULL,
  soilinfo = NULL,
  et_placeholder = list(enabled = FALSE, fields = "", mode = "placeholder")
){

  # Define values
    if (length(warmup) != 1L || !is.finite(warmup) || warmup < 1 || warmup != floor(warmup)) stop("Warm-up must be a positive integer number of months.")
    nse_cal<-NULL;nse_val<-NULL
    validation_dir <- rwassi_runtime_dir("calibration")

    timeseq_day <- seq(data_in$Date[1],data_in$Date[length(data_in$Date)],by = "month")

    HydroTestData <- as.zooreg(zoo(data_in[c("P","E","Q")], order.by = data_in$Date))

    # select particular time period for calibration
    index_cal<-which(index(HydroTestData)<= Sim_year$Calibration[2] & index(HydroTestData)>= Sim_year$Calibration[1])

    rwassi_check_calibration(data_in)
    if (!length(index_cal)) stop("No months in the calibration period.")
    if (index_cal[1] <= warmup) stop("Supply ", warmup, " real forcing months before calibration; warm-up is not synthesized.")
    index_cal <- c(seq.int(index_cal[1] - warmup, index_cal[1] - 1L), index_cal)
    da_cal <- HydroTestData[index_cal, ]

    da_cal$Period<-0

    metric_id <- toupper(trimws(as.character(objective_metric)[1]))
    if (!metric_id %in% c("KGE", "NSE", "RMSE", "PBIAS")) metric_id <- "KGE"
    group_id <- tolower(trimws(as.character(param_group)[1]))
    if (!group_id %in% c("quick", "baseflow", "full")) group_id <- "full"
    method_id <- as.character(fit_method)[1]
    if (!method_id %in% c("sce_optim", "fitByOptim", "fitBySampling")) method_id <- "sce_optim"
    method_label_req <- if (method_id == "sce_optim") "SCE-UA -> Optim refine" else method_id

    sac_ranges <- f_sacramento_ranges_calibration()
    selected_soil <- f_param_group_keys(group_id)
    selected_soil <- selected_soil[selected_soil %in% names(sac_ranges)]
    fixed_soil <- setdiff(names(sac_ranges), selected_soil)

    soil_seed_df <- if (is.data.frame(soilinfo)) soilinfo else NULL
    if (is.null(soil_seed_df) || nrow(soil_seed_df) < 1 || !"WS_ID" %in% names(soil_seed_df)) {
      stop("Soilinfo with WS_ID is required for configurable calibration.")
    }
    seed_ws_id <- trimws(as.character(calibration_ws_id)[1])
    fit_notes <- character(0)
    if (!nzchar(seed_ws_id) || is.na(seed_ws_id)) {
      seed_ws_id <- as.character(soil_seed_df$WS_ID[1])
      fit_notes <- c(fit_notes, paste0("Calibration WS_ID was blank; defaulted to first Soilinfo WS_ID: ", seed_ws_id))
    }
    seed_idx <- which(as.character(soil_seed_df$WS_ID) == seed_ws_id)
    if (length(seed_idx) < 1) {
      stop(paste0("Calibration WS_ID not found in Soilinfo: ", seed_ws_id))
    }
    seed_idx <- seed_idx[1]

    soil_seed_vals <- list()
    seed_col_lc <- tolower(names(soil_seed_df))
    clamped_seed <- character(0)
    missing_seed_cols <- character(0)
    for (pp in names(sac_ranges)) {
      idx_col <- which(seed_col_lc == pp)
      if (length(idx_col) < 1) {
        missing_seed_cols <- c(missing_seed_cols, pp)
        next
      }
      vv <- suppressWarnings(as.numeric(soil_seed_df[[idx_col[1]]][seed_idx]))
      if (!is.finite(vv)) {
        missing_seed_cols <- c(missing_seed_cols, pp)
        next
      }
      rng <- sac_ranges[[pp]]
      vv_clamped <- min(max(vv, rng[1]), rng[2])
      if (!isTRUE(all.equal(vv, vv_clamped))) {
        clamped_seed <- c(clamped_seed, pp)
      }
      soil_seed_vals[[pp]] <- vv_clamped
    }
    if (length(missing_seed_cols) > 0) {
      stop(paste0("Selected Soilinfo row is missing required soil parameter(s): ", paste(unique(missing_seed_cols), collapse = ", ")))
    }
    if (length(clamped_seed) > 0) {
      fit_notes <- c(
        fit_notes,
        paste0("Seed Soilinfo values clamped to Sacramento bounds for: ", paste(unique(clamped_seed), collapse = ", "))
      )
    }

    objective_fun <- f_build_hydromad_objective(metric_id)
    required_pars <- c("uztwm", "uzfwm", "uzk", "pctim", "adimp", "zperc", "rexp",
                       "lztwm", "lzfsm", "lzfpm", "lzsk", "lzpk", "pfree")

    model_args <- list(da_cal, sma = "sacramento", warmup = warmup, adimp = 0, pctim = pctim)
    for (pp in names(sac_ranges)) {
      if (pp %in% selected_soil) {
        model_args[[pp]] <- sac_ranges[[pp]]
      } else {
        model_args[[pp]] <- soil_seed_vals[[pp]]
      }
    }
    modx <- do.call(hydromad, model_args)

    f_run_fit <- function(fun_name, method_label = fun_name, fit_args = list()) {
      warn_msgs <- character(0)
      fit_call_args <- c(list(modx), fit_args)
      if (is.null(fit_call_args[["objective"]])) fit_call_args[["objective"]] <- objective_fun
      fit_obj <- tryCatch(
        withCallingHandlers(
          do.call(fun_name, fit_call_args),
          warning = function(w) {
            warn_msgs <<- c(warn_msgs, rwassi_error_text(w))
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) e
      )

      list(
        method = method_label,
        fit = if (inherits(fit_obj, "error")) NULL else fit_obj,
        warnings = unique(warn_msgs),
        error = if (inherits(fit_obj, "error")) rwassi_error_text(fit_obj) else NULL
      )
    }

    f_normalize_pars <- function(par_obj) {
      if (is.null(par_obj)) return(NULL)
      par_vec <- tryCatch(unlist(par_obj), error = function(e) NULL)
      if (is.null(par_vec)) return(NULL)
      if (!all(required_pars %in% names(par_vec))) return(NULL)
      par_vec <- suppressWarnings(as.numeric(par_vec[required_pars]))
      if (any(is.na(par_vec))) return(NULL)
      names(par_vec) <- required_pars
      as.list(par_vec)
    }

    f_apply_sacramento <- function(da_ref, par_obj) {
      n_ref <- nrow(da_ref)
      pars <- f_normalize_pars(par_obj)
      if (is.null(pars) || n_ref < 1) return(rep(NA_real_, n_ref))
      out <- tryCatch(
        hydromad::sacramento.sim(
          da_ref,
          uztwm = pars$uztwm, uzfwm = pars$uzfwm, uzk = pars$uzk,
          pctim = pars$pctim, adimp = pars$adimp,
          zperc = pars$zperc, rexp = pars$rexp,
          lztwm = pars$lztwm, lzfsm = pars$lzfsm,
          lzfpm = pars$lzfpm, lzsk = pars$lzsk, lzpk = pars$lzpk,
          pfree = pars$pfree, return_state = TRUE
        ),
        error = function(e) NULL
      )
      if (is.null(out) || is.null(out$U)) return(rep(NA_real_, n_ref))
      sim_series <- suppressWarnings(as.numeric(out$U))
      if (length(sim_series) < n_ref) {
        sim_series <- c(sim_series, rep(NA_real_, n_ref - length(sim_series)))
      } else if (length(sim_series) > n_ref) {
        sim_series <- sim_series[seq_len(n_ref)]
      }
      sim_series
    }

    f_eval_par_candidate <- function(par_obj, da_ref, warmup_ref) {
      n_ref <- nrow(da_ref)
      if (n_ref < 1) return(list(ok = FALSE))

      sim_series <- f_apply_sacramento(da_ref, par_obj)
      if (is.null(sim_series)) return(list(ok = FALSE))

      if (length(sim_series) < n_ref) {
        sim_series <- c(sim_series, rep(NA_real_, n_ref - length(sim_series)))
      } else if (length(sim_series) > n_ref) {
        sim_series <- sim_series[seq_len(n_ref)]
      }

      idx_start <- min(max(warmup_ref + 1, 1), n_ref)
      idx_eval <- seq(idx_start, n_ref)
      obs_eval <- suppressWarnings(as.numeric(da_ref$Q[idx_eval]))
      sim_eval <- sim_series[idx_eval]
      valid_idx <- which(is.finite(obs_eval) & is.finite(sim_eval))
      n_total <- length(idx_eval)
      n_valid <- length(valid_idx)
      n_na <- n_total - n_valid
      coverage <- if (n_total > 0) n_valid / n_total else 0
      nse <- if (n_valid >= 2) f_NSE(obs_eval[valid_idx], sim_eval[valid_idx]) else NA_real_
      metric_value <- if (n_valid >= 2) f_hydromad_metric_value(metric = metric_id, obs = obs_eval[valid_idx], sim = sim_eval[valid_idx]) else NA_real_
      metric_score <- f_hydromad_metric_score(metric = metric_id, value = metric_value)

      list(
        ok = TRUE,
        sim = sim_series,
        n_total = n_total,
        n_valid = n_valid,
        n_na = n_na,
        coverage = coverage,
        nse = nse,
        metric_value = metric_value,
        metric_score = metric_score
      )
    }

    f_is_better_eval <- function(eval_new, eval_old) {
      if (is.null(eval_old)) return(TRUE)
      if (eval_new$coverage > eval_old$coverage + 1e-12) return(TRUE)
      if (eval_new$coverage < eval_old$coverage - 1e-12) return(FALSE)
      score_new <- if (is.finite(eval_new$metric_score)) eval_new$metric_score else -Inf
      score_old <- if (is.finite(eval_old$metric_score)) eval_old$metric_score else -Inf
      score_new > score_old
    }

    f_collect_candidate <- function(candidates, method_label, fit_obj = NULL, par_obj = NULL) {
      pars <- if (is.null(par_obj) && !is.null(fit_obj)) fit_obj$parlist else par_obj
      pars <- f_normalize_pars(pars)
      if (is.null(pars)) return(candidates)
      ev <- f_eval_par_candidate(pars, da_cal, warmup)
      if (!isTRUE(ev$ok)) return(candidates)
      candidates[[length(candidates) + 1]] <- list(
        method = method_label,
        fit = fit_obj,
        parlist = pars,
        eval = ev
      )
      candidates
    }

    f_pick_best_candidate <- function(candidates) {
      if (length(candidates) < 1) return(NULL)
      best <- candidates[[1]]
      if (length(candidates) == 1) return(best)
      for (k in 2:length(candidates)) {
        cand <- candidates[[k]]
        if (f_is_better_eval(cand$eval, best$eval)) best <- cand
      }
      best
    }

    f_append_fit_messages <- function(fit_obj) {
      if (length(fit_obj$warnings) > 0) {
        fit_notes <<- c(fit_notes, paste0(fit_obj$method, " warning: ", paste(fit_obj$warnings, collapse = " | ")))
      }
      if (!is.null(fit_obj$error) && nzchar(fit_obj$error)) {
        fit_notes <<- c(fit_notes, paste0(fit_obj$method, " error: ", fit_obj$error))
      }
      invisible(NULL)
    }

    fit_candidates <- list()
    fit_notes <- c(
      fit_notes,
      paste0("Requested calibration method: ", method_label_req),
      paste0("Objective metric: ", metric_id),
      paste0("Parameter group: ", tools::toTitleCase(group_id)),
      paste0("Seed WS_ID: ", seed_ws_id),
      paste0("Optimized parameters: ", paste(selected_soil, collapse = ", ")),
      if (length(fixed_soil) > 0) paste0("Fixed parameters: ", paste(fixed_soil, collapse = ", ")) else "Fixed parameters: none"
    )
    et_enabled <- isTRUE(et_placeholder$enabled)
    et_fields <- trimws(as.character(et_placeholder$fields)[1])
    fit_notes <- c(
      fit_notes,
      paste0("ET calibration placeholder enabled: ", ifelse(et_enabled, "true", "false")),
      paste0("ET calibration placeholder fields: ", ifelse(nzchar(et_fields), et_fields, "none"))
    )

    if (method_id == "fitByOptim") {
      set.seed(0)
      fit_opt <- f_run_fit("fitByOptim", method_label = "fitByOptim")
      f_append_fit_messages(fit_opt)
      fit_candidates <- f_collect_candidate(fit_candidates, "fitByOptim", fit_obj = fit_opt$fit)
    } else if (method_id == "fitBySampling") {
      set.seed(0)
      fit_sampling <- f_run_fit(
        "fitBySampling",
        method_label = "fitBySampling(samples=3000)",
        fit_args = list(samples = 3000)
      )
      f_append_fit_messages(fit_sampling)
      fit_candidates <- f_collect_candidate(fit_candidates, "fitBySampling(samples=3000)", fit_obj = fit_sampling$fit)
      if (!is.null(fit_sampling$fit) &&
          !is.null(fit_sampling$fit$fit.result) &&
          !is.null(fit_sampling$fit$fit.result$psets)) {
        psets <- fit_sampling$fit$fit.result$psets
        for (i in seq_len(nrow(psets))) {
          fit_candidates <- f_collect_candidate(
            fit_candidates,
            method_label = "fitBySampling(pset_scan)",
            fit_obj = fit_sampling$fit,
            par_obj = as.list(psets[i, , drop = FALSE])
          )
        }
      }
    } else {
      set.seed(0)
      fit_sce <- f_run_fit("fitBySCE", method_label = "fitBySCE")
      f_append_fit_messages(fit_sce)
      fit_candidates <- f_collect_candidate(fit_candidates, "fitBySCE", fit_obj = fit_sce$fit)
      if (!is.null(fit_sce$fit)) {
        init_pars <- f_normalize_pars(fit_sce$fit$parlist)
        if (!is.null(init_pars)) {
          set.seed(0)
          fit_refined <- f_run_fit(
            "fitByOptim",
            method_label = "fitByOptim(initpars=fitBySCE)",
            fit_args = list(initpars = unlist(init_pars), samples = 0)
          )
          f_append_fit_messages(fit_refined)
          fit_candidates <- f_collect_candidate(fit_candidates, "fitByOptim(initpars=fitBySCE)", fit_obj = fit_refined$fit)
        }
      }
    }

    best_candidate <- f_pick_best_candidate(fit_candidates)
    if (is.null(best_candidate)) {
      stop("Calibration fitting failed: no valid hydromad fit candidate was produced.")
    }
    best_method <- best_candidate$method
    fitx <- best_candidate$fit
    fit_eval <- best_candidate$eval
    soil_pars <- best_candidate$parlist
    fit_notes <- unique(fit_notes)

    fit_summary <- paste0(
      "Requested method: ", method_label_req,
      "; selected fit: ", best_method,
      "; objective ", metric_id, "=",
      ifelse(is.na(fit_eval$metric_value), "NA", round(fit_eval$metric_value, 3)),
      "; score=", ifelse(is.finite(fit_eval$metric_score), round(fit_eval$metric_score, 3), "NA"),
      "; coverage=", round(100 * fit_eval$coverage, 1), "% (",
      fit_eval$n_valid, "/", fit_eval$n_total, ")",
      "; NSE(valid rows)=", ifelse(is.na(fit_eval$nse), "NA", round(fit_eval$nse, 3))
    )
    print(fit_summary)
    # Written now so a later failure still leaves the fit record, and rewritten
    # if a summary figure is skipped below.
    write_fit_log <- function() {
      writeLines(
        c(fit_summary, if (length(fit_notes) > 0) fit_notes else "No fit warnings/errors."),
        file.path(validation_dir, "CALIBRATION_FIT_LOG.txt")
      )
    }
    write_fit_log()

    # Add simulated Q to calibratin data
    da_cal$Q_sim<-fit_eval$sim

    da_all<-da_cal[-c(1:warmup),]

    # write calibrated soil parameters
    soil_par_dataframe<-t(as.data.frame(round(unlist(soil_pars),4)))
    rownames(soil_par_dataframe)<-stationname
    write.csv(soil_par_dataframe,file.path(validation_dir,paste0("SoilPar_calibrated_",stationname,".csv")))

    # get the validation data
    if (validation ){

      index_val<-which(index(HydroTestData)<= Sim_year$Validation[2] & index(HydroTestData)>= Sim_year$Validation[1])
      if (!length(index_val) || index_val[1] <= warmup) stop("Validation requires real preceding warm-up forcing.")
      cal_eval_dates <- seq(as.Date(Sim_year$Calibration[1]), as.Date(Sim_year$Calibration[2]), by = "month")
      if (any(index(HydroTestData)[index_val] %in% cal_eval_dates)) stop("Calibration and held-out validation periods must not overlap.")
      index_val<-c((index_val[1]-c(warmup:1)),index_val)

      da_val<-HydroTestData[index_val,]

      # apply soil parameters to validation period
      out<-hydromad::sacramento.sim(da_val,uztwm = soil_pars$uztwm, uzfwm = soil_pars$uzfwm, uzk = soil_pars$uzk, pctim = soil_pars$pctim, adimp = soil_pars$adimp,
                          zperc = soil_pars$zperc, rexp = soil_pars$rexp, lztwm = soil_pars$lztwm, lzfsm = soil_pars$lzfsm,
                          lzfpm = soil_pars$lzfpm, lzsk = soil_pars$lzsk, lzpk = soil_pars$lzpk, pfree = soil_pars$pfree,return_state = T)

      da_val$Q_sim<-out$U
      da_val$Period<-1
      da_val<-da_val[-c(1:warmup),]

    # merge calibration and validation data
      da_all<-rbind(da_all,da_val)
    }

    # write calibration
    df<-da_all|>
      as.data.frame()|>
      mutate(
        Date = as.Date(index(da_all)),
        Q = suppressWarnings(as.numeric(Q)),
        Q_sim = suppressWarnings(as.numeric(Q_sim)),
        Period = ifelse(Period>0,"Validation","Calibration")
      )

    write.csv(df,file.path(validation_dir,paste0("Q_",stationname,"_calibration.csv")),row.names = F)

    df_plot_sim <- df |>
      filter(!is.na(Date), is.finite(Q_sim))
    df_plot_obs <- df |>
      filter(!is.na(Date), is.finite(Q))

    p1<-df|>
      ggplot()+
      geom_line(data =df_plot_sim,aes(x=Date,y=Q_sim,color="Simulated"))+
      geom_line(data =df_plot_obs,aes(x=Date,y=Q,color="Observed"))+
      facet_grid(Period~.)+
      theme_ning(size.axis = 8,size.title = 10)+
      labs(y="Flow (mm/month)",colour ="Source")+
      scale_x_date(date_breaks ="1 year",date_labels = "%Y")
    ggsave(file.path(validation_dir,paste0("Q_",stationname,"_calibration.png")),p1,width = 6,height = 3)

    metrics_matrix <- f_calibration_metrics_matrix(df) |>
      mutate(
        KGE = round(KGE, 4),
        NSE = round(NSE, 4),
        RMSE = round(RMSE, 4),
        PBIAS = round(PBIAS, 4)
      )
    write.csv(metrics_matrix, file.path(validation_dir, "Calibration_metrics_matrix.csv"), row.names = FALSE)

    nse_cal_val <- metrics_matrix$NSE[metrics_matrix$Period == "Calibration"]
    nse_cal_val <- if (length(nse_cal_val) > 0) nse_cal_val[1] else NA_real_
    nse_cal <- paste0("NSE = ", ifelse(is.finite(nse_cal_val), round(nse_cal_val, 2), "NA"))
    print(nse_cal)

    if(validation){
      nse_val_val <- metrics_matrix$NSE[metrics_matrix$Period == "Validation"]
      nse_val_val <- if (length(nse_val_val) > 0) nse_val_val[1] else NA_real_
      nse_val <- paste0("NSE = ", ifelse(is.finite(nse_val_val), round(nse_val_val, 2), "NA"))
      print(nse_val)
    }

    # Getting the new numeric goodness of fit
    for(pred in c("Calibration","Validation")){
      Simulated<-df$Q_sim[df$Period==pred]
      Observed<-df$Q[df$Period==pred]
      if(pred== "Validation" & (!validation | length(Observed)<24)) next()

      # The PDF is a supplementary figure: keep the fit if it cannot be drawn,
      # and close the device either way because hosted sessions share the R process.
      daily <- (index(HydroTestData)[2]-index(HydroTestData)[1])==1
      pdf_file <- file.path(validation_dir,paste0("Q_",stationname,"_",pred,".pdf"))
      pdf(pdf_file,width = 9,height = if (daily) 9 else 6)
      pdf_device <- grDevices::dev.cur()
      plot_error <- tryCatch({
        ggof(sim=Simulated, obs=Observed,dates=df$Date[df$Period==pred],ylab = "Flow (mm)",main =stationname,
             ftype = if (daily) "dma" else "ma",FUN = "sum",gofs=c( "RMSE", "PBIAS", "NSE", "KGE","R2"))
        NULL
      }, error = function(e) rwassi_error_text(e), finally = grDevices::dev.off(pdf_device))
      if (!is.null(plot_error)) {
        unlink(pdf_file)
        fit_notes <- c(fit_notes, paste0("Skipped the ", pred, " summary PDF: ", plot_error))
        write_fit_log()
      }

    }
    return(list(
      "fig"=p1,
      "soil_pars"=soil_pars,
      "nse_cal"=nse_cal,
      "nse_val"=nse_val,
      "metrics_matrix"=metrics_matrix,
      "output_dir"=validation_dir,
      "fit_method"=best_method,
      "fit_summary"=fit_summary,
      "fit_notes"=fit_notes,
      "requested_fit_method"=method_label_req,
      "objective_metric"=metric_id,
      "param_group"=tools::toTitleCase(group_id),
      "calibration_ws_id"=seed_ws_id
    ))
  }

# Monthly data to daily ----
f_m2d<-function(da_mon){
  require(imputeTS)

  da_daily<-da_mon|>
    as.data.frame()|>
    mutate(Date=as.Date(index(da_mon),"%Y-%m-%d"))|>
    mutate(ndays=days_in_month(Date),E=E/ndays,P=P/ndays)|>
    complete(Date = seq.Date(rollback(min(Date),roll_to_first = T), rollforward(max(Date)), by="day"))|>
    dplyr::select(-ndays)|>
    na_locf()

  da_daily <- as.zooreg(zoo(da_daily[,-1], order.by = da_daily$Date))

  return(da_daily)
}
# f_m2d<-function(da_mon,sim.dates){
#
#   if(is.vector(da_mon)) {
#     da_mon<-da_mon/sim.dates$dateDays
#   }else{
#     da_mon<-sweep(da_mon, 2, sim.dates$dateDays, FUN = '/')
#   }
#
#   da_mon<-as.data.frame(da_mon)
#   #da_mon$date<-seq(sim.dates$Start,sim.dates$End,by="1 month")
#   da_mon$date<-sim.dates$Seq_date
#   da_daily<-data.frame(date=seq(as.Date(da_mon$date[1]),sim.dates$End+ months(1) - days(1),by="1 day"))
#   da_daily<-merge(da_daily,da_mon,by="date",all=T)
#   da_daily <- na.locf(da_daily)
#   da_daily <- as.zooreg(zoo(da_daily[,-1], order.by = da_daily$date))
#   #plot(da_daily)
#   #da_daily<-as.matrix(da_daily[,-1])
#   return(da_daily)
# }

# Daily output data to monthly ----
f_d2m<-function(da_daily,sim.dates){
  date_daily<-seq(as.Date(sim.dates$Seq_date[1]),rollforward(sim.dates$End),by="1 day")
  da_daily <- as.zooreg(zoo(da_daily, order.by = date_daily))
  #da_mon<-daily2monthly(da_daily,FUN=sum)
  da_sum<-daily2monthly(da_daily[,c("WaYldTot","aetTot","WYSurface","WYInter","bfp","bfs","WYBase")],FUN=sum)
  da_mean<-daily2monthly(da_daily[,c("uztwc","uzfwc","lztwc","lzfsc","lzfpc")],FUN=mean)
  da_mon<-cbind(da_sum,da_mean) |> as.data.frame()
  return(da_mon)
}

# Function for validation----
## RMSE
f_RMSD<-function(obs,sim){
  da<-data.frame(obs=obs,sim=sim)
  da<-na.rm(da)
  sqrt(sum((da$obs-da$sim)^2)/(length(da$obs)-1))

}

rwassi_metric_pairs <- function(obs, sim) {
  if (length(obs) != length(sim)) stop("Observed and simulated series must have equal lengths.")
  ok <- is.finite(obs) & is.finite(sim)
  cbind(obs = as.numeric(obs[ok]), sim = as.numeric(sim[ok]))
}

f_RMSE <- function(obs, sim) {
  x <- rwassi_metric_pairs(obs, sim)
  if (!nrow(x)) return(NA_real_)
  sqrt(mean((x[, "obs"] - x[, "sim"])^2))
}

f_NSE <- function(obs, sim) {
  x <- rwassi_metric_pairs(obs, sim)
  if (nrow(x) < 2L || var(x[, "obs"]) == 0) return(NA_real_)
  1 - sum((x[, "obs"] - x[, "sim"])^2) / sum((x[, "obs"] - mean(x[, "obs"]))^2)
}

# Sign convention: positive PBIAS means simulated values exceed observations.
f_Pbias <- function(obs, sim) {
  x <- rwassi_metric_pairs(obs, sim)
  if (!nrow(x) || sum(x[, "obs"]) == 0) return(NA_real_)
  100 * sum(x[, "sim"] - x[, "obs"]) / sum(x[, "obs"])
}

f_KGE <- function(Q, X, ...) {
  x <- rwassi_metric_pairs(Q, X)
  if (nrow(x) < 2L || mean(x[, "obs"]) == 0 || sd(x[, "obs"]) == 0 || sd(x[, "sim"]) == 0) return(NA_real_)
  1 - sqrt((cor(x[, "sim"], x[, "obs"]) - 1)^2 +
             (mean(x[, "sim"]) / mean(x[, "obs"]) - 1)^2 +
             (sd(x[, "sim"]) / sd(x[, "obs"]) - 1)^2)
}

# Others functions ----
theme_ning<-function(size.axis=11,size.title=12){
  size.axis <- max(11, size.axis)
  size.title <- max(12, size.title)
  rwassi_plot_theme(base_size = max(11, size.axis)) +
    theme(axis.title = element_text(face="bold", colour="black", size=size.title),
          axis.text= element_text(angle=0, vjust=0.3, size=size.axis),
          legend.title = element_text(colour="black", size=size.axis, face="bold"),
          legend.text = element_text(colour="black", size = size.axis),
          strip.text.x = element_text(size = size.axis,margin=margin(4, 2, 6, 2), face="bold"),
          strip.text.y = element_text(size = size.axis,margin=margin(4, 2, 4, 6), face="bold",angle=-90),
          legend.key.size=unit(1.2, "lines"),
          legend.box.spacing=unit(1, "mm"),
          strip.background = element_blank(),
          plot.title = element_text(hjust = 0,face="bold")
    )
}
## Check the input
f_checkInput <- function(data_input) rwassi_check_inputs(data_input)

# Convert m3/s to mm/month
f_m3stomm<-function(qfile,area_m2){
  Qda<-read.csv(qfile)

  if("Date" %in% names(Qda)){

    Qda<-Qda|>
      mutate(Date=as.Date(Date))
  }else{
    Qda<-Qda|>
      mutate(Date=as.Date(paste0(Year,"-",Month,"-01")))
  }

  Qda|>
    mutate(Days=days_in_month(Date))|>
    mutate(Q_mm=Q_m3s*1000*24*Days*3600/area_m2)
}

if (!rwassi_public_mode()) {
  for (dir in c("tmp", "inputs", "outputs", "validation")) {
    dir.create(rwassi_runtime_path(dir), recursive = TRUE, showWarnings = FALSE)
  }
}

librs<-c("dplyr","sf","terra","zip","lubridate","raster","ggplot2","cartography","parallel","tidyr","reshape2","hydroTSM")
#f_lib_check(librs)
#lapply(librs, require, character.only = TRUE)

if (!requireNamespace("hydromad", quietly = TRUE)) {
  stop("Missing dependency 'hydromad'. Install it before running the app (e.g., remotes::install_github('ln1267/hydromad@e2b5466')).")
}

library(parallel)
mcores <- if (rwassi_public_mode() || .Platform$OS.type == "windows") 1L else detectCores() - 1L

loadNamespace("rWaSSI") # Loads the native SAC-SMA routines.
source("sacramento.R")
