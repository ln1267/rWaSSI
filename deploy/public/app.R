# Hosted entry point for the installed rWaSSI package.
library(rWaSSI)
options(rwassi.public = TRUE)
shiny::shinyAppDir(system.file("app", package = "rWaSSI", mustWork = TRUE))
