# Join native-grid rectangular source tiles without interpolation.
args<-commandArgs(TRUE);stopifnot(length(args)==2L)
suppressPackageStartupMessages(library(terra))
if (!nzchar(Sys.getenv("PROJ_DATA"))) Sys.setenv(PROJ_DATA=sf::sf_proj_info("path"))
paths<-file.path(dirname(args[1]),readLines(args[1]));stopifnot(length(paths)>0,all(file.exists(paths)))
types<-unique(datatype(rast(paths[1])));stopifnot(length(types)==1L,nzchar(types))
# The downloader passes its own temporary output, published only on success.
merge(sprc(paths),filename=args[2],overwrite=TRUE,datatype=types,
  wopt=list(gdal="COMPRESS=DEFLATE"))
