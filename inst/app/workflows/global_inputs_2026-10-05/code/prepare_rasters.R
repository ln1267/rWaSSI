# Prepare app rasters from the regional source cache. No model run or gap fill.
# Rscript prepare_rasters.R SOURCE_CASE [NEW_OUTPUT_CASE]
args <- commandArgs(TRUE); stopifnot(length(args) %in% 1:2)
source_root <- normalizePath(args[1]); out <- if (length(args)==2) args[2] else source_root
dir.create(out,recursive=TRUE,showWarnings=FALSE); out <- normalizePath(out)
suppressPackageStartupMessages({library(terra);library(sf);library(jsonlite)})
if (!nzchar(Sys.getenv("PROJ_DATA"))) Sys.setenv(PROJ_DATA=sf::sf_proj_info("path"))
src <- file.path(source_root,"source"); dst <- file.path(out,"rasters")
dir.create(dst,showWarnings=FALSE); dir.create(file.path(out,"audit"),showWarnings=FALSE)
if (out!=source_root) {
  dir.create(file.path(out,"source"),showWarnings=FALSE)
  for (name in c("boundary.geojson","download_settings.json","published_soil_provenance.json","selection.json","land_cover.json")) {
    path <- file.path(src,name)
    if (file.exists(path)) stopifnot(file.copy(path,file.path(out,"source",name),overwrite=FALSE))
  }
}
meta <- fromJSON(file.path(src,"download_settings.json"))
years <- meta$first_year:meta$last_year
dates <- seq(as.Date(sprintf("%d-01-01",min(years))),as.Date(sprintf("%d-12-01",max(years))),by="month")
save_raster <- function(x,name) writeRaster(x,file.path(dst,name),overwrite=TRUE,
  wopt=list(gdal="COMPRESS=DEFLATE"))
if (identical(meta$land_cover_product, "modis_igbp")) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
  source(file.path(dirname(script), "prepare_igbp_cover.R"))
  if (out != source_root) stopifnot(file.copy(file.path(src, sprintf("MCD12Q1_%d_native.tif", meta$land_cover_year)), file.path(out,"source"), overwrite=FALSE))
  rwassi_prepare_igbp_cover(out)
} else {
wc <- rast(file.path(src,"WorldCover_2021_native.tif"))
# Explicit broad classes avoid pretending small 10 m patches have unmixed
# 500 m satellite LAI. Preserve the original 11 WorldCover categories in source/.
lc <- classify(wc,rbind(c(10,1),c(95,1),c(20,2),c(30,2),c(40,2),c(50,2),c(90,2),c(100,2),
  c(60,3),c(70,3),c(80,3)),others=NA)
names(lc) <- "1_tree_mangrove__2_other_vegetated_land__3_bare_snow_water"
save_raster(lc,"landcover_3class.tif")
write.csv(data.frame(WorldCover_code=c(10,95,20,30,40,50,90,100,60,70,80),
  model_code=c(1,1,2,2,2,2,2,2,3,3,3)),file.path(out,"audit/class_mapping.csv"),row.names=FALSE)
}
parameters <- c("UZTWM","UZFWM","UZK","ZPERC","REXP","LZTWM","LZFSM","LZFPM","LZSK","LZPK","PFREE")
soil <- rast(file.path(src,paste0("published_",parameters,"_native.tif")))
names(soil) <- tolower(parameters); save_raster(soil,"soil_SACSMA_11layer.tif")
ghsl <- rast(file.path(src,"GHSL_2020_built_surface_100m.tif"))
ghsl[ghsl==-9999] <- NA
limits <- minmax(ghsl,compute=TRUE); stopifnot(all(limits[is.finite(limits)]>=0),all(limits[is.finite(limits)]<=10000))
imp <- ghsl/10000; names(imp)<-"GHSL_built_surface_fraction_proxy"
save_raster(imp,"impervious_fraction_proxy.tif")
dem_file <- if (is.null(meta$elevation_filename)) "MERIT_DEM_native.tif" else meta$elevation_filename
dem <- rast(file.path(src,dem_file));dem[dem==-9999]<-NA
names(dem)<-"elevation_m";save_raster(dem,"elevation_m.tif")
for (variable in c("precipitation","temperature")) {
  units <- if (variable=="precipitation") "mm" else "C"
  annual <- lapply(years,function(year) rast(file.path(src,sprintf("%s_%d_%s.tif",variable,year,units))))
  stopifnot(all(vapply(annual,nlyr,numeric(1))==12L))
  x <- rast(annual);names(x)<-format(dates,"%Y_%m")
  save_raster(x,paste0(variable,"_monthly.tif"))
}
monthly <- support <- list(); missing <- list()
modis_template <- NULL
for (year in years) {
  m <- fromJSON(file.path(src,sprintf("MODIS_%d_bands.json",year)))
  starts <- as.Date(as.POSIXct(m$dates/1000,origin="1970-01-01",tz="UTC"))
  expected <- seq(as.Date(sprintf("%d-01-01",year)),as.Date(sprintf("%d-12-31",year)),by="4 days")
  stopifnot(!anyDuplicated(starts),all(diff(starts)>=4),all(starts %in% expected))
  missing[[as.character(year)]] <- data.frame(Year=year,
    expected_composites=length(expected),downloaded_composites=length(starts),
    missing_composites=sum(!expected %in% starts))
  raw <- rast(file.path(src,sprintf("MODIS_%d_raw.tif",year)))
  # The MODIS sinusoidal sphere has no datum shift to WGS84.
  crs(raw) <- "+proj=sinu +R=6371007.181 +nadgrids=@null +wktext"
  # Older geometry-based exports can contain extra edge rows/columns. Align
  # cached and exact-window exports on the first native grid: trim excess and
  # pad absent outer cells with NA, never interpolate or invent retrievals.
  if (is.null(modis_template)) modis_template <- raw[[1]] else {
    stopifnot(compareGeom(raw[[1]], modis_template, ext=FALSE, rowcol=FALSE,
                          res=TRUE, stopOnError=FALSE))
    raw <- crop(raw, ext(modis_template), snap="near")
    raw <- extend(raw, modis_template)
    stopifnot(compareGeom(raw[[1]], modis_template, stopOnError=FALSE))
  }
  stopifnot(nlyr(raw)==3L*length(starts))
  stopifnot(all(grepl("_Lai$",m$bands[seq(1,length(m$bands),3)])),
    all(grepl("_FparLai_QC$",m$bands[seq(2,length(m$bands),3)])),
    all(grepl("_FparExtra_QC$",m$bands[seq(3,length(m$bands),3)])))
  x <- values(raw,mat=TRUE)
  lai <- x[,seq(1,ncol(x),3),drop=FALSE];qc<-x[,seq(2,ncol(x),3),drop=FALSE]
  extra <- x[,seq(3,ncol(x),3),drop=FALSE]
  accepted <- is.finite(lai)&lai>=0&lai<=100&is.finite(qc)&is.finite(extra)&
    bitwAnd(qc,1L)==0&bitwAnd(qc,4L)==0&bitwAnd(bitwShiftR(qc,3L),3L)==0&
    bitwAnd(bitwShiftR(qc,5L),7L)<=1&bitwAnd(extra,124L)==0
  accepted[is.na(accepted)]<-FALSE; lai[!accepted]<-0 # Mask numerator only.
  ends<-pmin(starts+4,as.Date(sprintf("%d-01-01",year+1)))
  for (month in 1:12) {
    start<-as.Date(sprintf("%d-%02d-01",year,month));end<-seq(start,by="month",length.out=2)[2]
    overlap<-pmax(0,as.numeric(pmin(ends,end)-pmax(starts,start)))
    den<-as.vector(accepted%*%overlap);num<-as.vector((lai*.1)%*%overlap)
    monthly[[length(monthly)+1L]]<-setValues(raw[[1]],ifelse(den>0,num/den,NA_real_))
    support[[length(support)+1L]]<-setValues(raw[[1]],den/as.numeric(end-start))
  }
  cat("Prepared monthly LAI and support:",year,"\n")
}
x<-rast(monthly);names(x)<-format(dates,"%Y_%m");save_raster(x,"LAI_monthly_QCaccepted.tif")
x<-rast(support);names(x)<-format(dates,"%Y_%m");save_raster(x,"LAI_monthly_support_fraction.tif")
write.csv(do.call(rbind,missing),file.path(out,"audit/composite_coverage.csv"),row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(out,"audit/preparation_sessionInfo.txt"))
cat("Prepared eight app rasters; no LAI gap filling.\n")
