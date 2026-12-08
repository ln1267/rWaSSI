# Run after generate_test_dataset.R. Bundle the generated example for Shiny.
args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(args[[1]], mustWork = TRUE)
tables <- c("Cellinfo", "Climate", "LAI", "Soilinfo", "Impinfo", "PETinfo")
inputs <- setNames(lapply(tables, function(name) {
  read.csv(file.path(root, "input_tables", paste0(name, ".csv")), check.names = FALSE)
}), tables)
names(inputs)[names(inputs) == "PETinfo"] <- "PET"
boundary <- sf::st_read(file.path(root, "raw_inputs", "watersheds.gml"), quiet = TRUE)
boundary$WS_ID <- as.integer(boundary$WS_ID)
links <- read.csv(file.path(root, "auxiliary", "routing_FROM_TO.csv"))
bundle <- list(
  format = "rWaSSI_input_bundle",
  schema_version = "1.0",
  inputs = inputs,
  watershed = boundary,
  routing = list(links = links, outlet_ws_id = 6L, kind = "synthetic"),
  settings = list(date_simulation = c("2001-01-01", "2001-12-01"),
                  daily_step = FALSE, use_uploaded_pet = FALSE,
                  routing_method = "Area-weighted", station_id = "6"),
  provenance = list(source = "rWaSSI synthetic test data generated with seed 42")
)
saveRDS(bundle, file.path(root, "Inputs.rds"), version = 3)
