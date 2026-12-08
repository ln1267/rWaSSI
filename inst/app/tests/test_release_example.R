# Fresh-extraction smoke test: six synthetic catchments, real Shiny handlers.
# Covers input import -> simulate -> bundle export -> restore, plus UI creation.
# Existing dependency libraries are used; this is not a clean OS/dependency install.
# Run from the app root: Rscript --vanilla tests/test_release_example.R [out_dir]
args <- commandArgs(TRUE)
dest <- if (length(args)) args[1] else tempdir()
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
source('tests/test_bundle_io.R')
ui <- source('ui.R')$value
stopifnot(inherits(ui,c('shiny.tag','shiny.tag.list','bslib_page')))
source('R/ecosystem_services.R')
packages <- installed.packages()
cols <- intersect(c('Package','Version','License'),colnames(packages))
write.csv(packages[,cols,drop=FALSE],file.path(dest,'dependency_environment.csv'),row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(dest,'fresh_example_sessionInfo.txt'))
cat('PASS: extracted source native build, UI creation, six-unit input/run bundle round trip.\n')
