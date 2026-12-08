# Regional windows from the published global SAC-SMA COGs. Run after downloads.
# Usage: Rscript download_soil.R OUTPUT_DIRECTORY
args <- commandArgs(TRUE); stopifnot(length(args)==1)
root <- normalizePath(args[1]); source <- file.path(root,"source")
library(terra);library(sf);library(jsonlite)
if (!nzchar(Sys.getenv("PROJ_DATA"))) Sys.setenv(PROJ_DATA=sf::sf_proj_info("path"))
boundary <- st_read(file.path(source,"boundary.geojson"),quiet=TRUE)
parameters <- c("UZTWM","UZFWM","UZK","ZPERC","REXP","LZTWM","LZFSM","LZFPM","LZSK","LZPK","PFREE")
targets <- file.path(source,paste0("published_",parameters,"_native.tif"))
if (all(file.exists(targets))) quit(status=0)
lines <- readLines("https://data.csiro.au/dap/ws/v2/collections/62260/files/list",warn=FALSE)
urls <- lines[startsWith(lines,"https://") & grepl("/data/cog/",lines,fixed=TRUE)]
stopifnot(length(urls)==11L)
source_paths <- sub("\\?.*$","",urls)
for (i in seq_along(urls)) {
  parameter <- sub("_.*$","",basename(source_paths[i]))
  target <- file.path(source,paste0("published_",parameter,"_native.tif"))
  if (file.exists(target)) next
  r <- rast(paste0("/vsicurl/",urls[i]))
  b <- st_transform(boundary,st_crs(crs(r)))
  out <- crop(r,ext(vect(b))+500,snap="out")
  writeRaster(out,target,datatype="FLT4S")
  cat("Cropped published",parameter,"\n")
}
write_json(list(catalogue="https://data.csiro.au/collection/csiro:62260",doi="10.25919/vj30-h988",
  version=1,source_files=source_paths,decoding="Original floating-point parameters; no packing scale applied"),
  file.path(source,"published_soil_provenance.json"),auto_unbox=TRUE,pretty=TRUE)
