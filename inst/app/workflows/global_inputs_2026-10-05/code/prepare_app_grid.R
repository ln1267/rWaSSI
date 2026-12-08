# App grid in a catchment-centred equal-area projection; native sources retained.
# Rscript prepare_app_grid.R CASE RESOLUTION_M
args <- commandArgs(TRUE); stopifnot(length(args) == 2L)
root <- normalizePath(args[1]); resolution <- as.numeric(args[2])
stopifnot(resolution %in% c(500, 1000))
suppressPackageStartupMessages({library(terra);library(sf);library(jsonlite)})
if (!nzchar(Sys.getenv("PROJ_DATA"))) Sys.setenv(PROJ_DATA = sf::sf_proj_info("path"))
b <- st_read(file.path(root, "source/boundary.geojson"), quiet = TRUE)
centre <- st_coordinates(st_centroid(st_geometry(st_transform(b,4326))))[1,]
crs_out <- sprintf("+proj=laea +lat_0=%.8f +lon_0=%.8f +datum=WGS84 +units=m",centre[2],centre[1])
basin <- project(vect(b), crs_out); bounds <- as.vector(ext(basin))
bounds[c(1,3)] <- floor(bounds[c(1,3)] / resolution) * resolution - 2 * resolution
bounds[c(2,4)] <- ceiling(bounds[c(2,4)] / resolution) * resolution + 2 * resolution
template <- rast(ext(bounds), resolution=resolution, crs=crs_out)
out <- file.path(root,"rasters/app_grid");dir.create(out,showWarnings=FALSE)
methods <- c(landcover_3class.tif="mode", elevation_m.tif="average", soil_SACSMA_11layer.tif="average",
  impervious_fraction_proxy.tif="average", LAI_monthly_QCaccepted.tif="bilinear",
  LAI_monthly_support_fraction.tif="bilinear", precipitation_monthly.tif="bilinear", temperature_monthly.tif="bilinear")
land_cover <- if (file.exists(file.path(root,"source/land_cover.json"))) fromJSON(file.path(root,"source/land_cover.json")) else NULL
lc_file <- if (is.null(land_cover)) "landcover_3class.tif" else land_cover$filename
names(methods)[1] <- lc_file
for (name in names(methods)) {
  r <- rast(file.path(root,"rasters",name)); y <- project(r,template,method=methods[[name]])
  names(y) <- names(r)
  writeRaster(y,file.path(out,name),overwrite=TRUE,gdal="COMPRESS=DEFLATE")
}
# Category modes can remove minority classes; retain native and analysis-grid counts.
counts <- lapply(c("native","app_grid"),function(grid) {
  path <- file.path(root,"rasters",if(grid=="native") "" else "app_grid",lc_file)
  lc <- rast(path); z <- mask(lc,project(vect(b),crs(lc)))
  result <- as.data.frame(freq(z));result$grid <- grid;result
})
write.csv(do.call(rbind,counts),file.path(root,"audit/app_grid_class_counts.csv"),row.names=FALSE)
write.csv(data.frame(raster=names(methods),method=unname(methods),resolution_m=resolution),
  file.path(root,"audit/app_grid_methods.csv"),row.names=FALSE)
cat("Prepared",resolution,"m app grid; native/QC source rasters retained.\n")
