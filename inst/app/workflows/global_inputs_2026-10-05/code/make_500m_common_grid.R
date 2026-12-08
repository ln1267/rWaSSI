# Rscript make_500m_common_grid.R CASE
args <- commandArgs(TRUE); stopifnot(length(args)==1); root <- normalizePath(args)
library(terra); library(sf)
out <- file.path(root,"rasters","500m_common_grid"); dir.create(out,recursive=TRUE,showWarnings=FALSE)
b <- vect(st_read(file.path(root,"source","boundary.geojson"),quiet=TRUE)); bb <- ext(project(b,"+proj=aea +lat_1=-18 +lat_2=-36 +lat_0=0 +lon_0=132 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs"))
t <- rast(bb+1000,resolution=500,crs="+proj=aea +lat_1=-18 +lat_2=-36 +lat_0=0 +lon_0=132 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs")
conv <- function(n,method) {x<-rast(file.path(root,"rasters",n)); y<-project(x,t,method=method); names(y)<-names(x); writeRaster(y,file.path(out,n),overwrite=TRUE,wopt=list(gdal="COMPRESS=DEFLATE"));y}
lc<-conv("landcover_3class.tif","mode"); conv("elevation_m.tif","average"); conv("soil_SACSMA_11layer.tif","average"); conv("impervious_fraction_proxy.tif","average"); conv("LAI_monthly_QCaccepted.tif","bilinear"); conv("LAI_monthly_support_fraction.tif","average"); conv("precipitation_monthly.tif","bilinear"); conv("temperature_monthly.tif","bilinear")
write.csv(as.data.frame(freq(mask(lc,project(b,t)),value=TRUE)),file.path(root,"audit","500m_landcover_majority_counts.csv"),row.names=FALSE)
writeLines(capture.output(t),file.path(root,"audit","500m_common_grid_spec.txt"))
