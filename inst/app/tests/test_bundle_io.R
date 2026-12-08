# Verify that reusable input bundles and complete run bundles round-trip in Shiny.
suppressPackageStartupMessages({
  source("global.R")
  srv <- source("server.R")$value
})

upload <- function(path) {
  data.frame(
    name = basename(path), size = file.info(path)$size,
    type = "application/octet-stream", datapath = normalizePath(path),
    stringsAsFactors = FALSE
  )
}

shiny::testServer(srv, {
  fixture <- function(name) upload(file.path("tests", "fixtures", paste0(name, ".csv")))
  session$setInputs(
    dateSimulation = as.Date(c("2001-01-01", "2001-12-01")),
    Input_climate = fixture("Climate"), Input_LAI = fixture("LAI"),
    Input_cellinfo = fixture("Cellinfo"), Input_soilinfo = fixture("Soilinfo"),
    Input_Impinfo = fixture("Impinfo"), Input_PETinfo = fixture("PETinfo"),
    StationID = "0", Input_pet_adj = 1, simActionMode = "baseline",
    Input_RunStep = FALSE, Input_RunPET = FALSE,
    Input_routingmethod = "Area-weighted"
  )
  session$setInputs(readdata = 1)

  input_path <- output$downloadInputBundle
  input_bundle <- readRDS(input_path)
  stopifnot(identical(input_bundle$format, "rWaSSI_input_bundle"),
            identical(input_bundle$schema_version, "1.0"),
            all(c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo") %in% names(input_bundle$inputs)))

  data_input <<- list()
  session$setInputs(Input_RdsBundle = upload(input_path))
  restored_bundle <- f_input_bundle()
  stopifnot(all(c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo") %in% names(restored_bundle$inputs)))

  session$setInputs(runSimulation = 1)
  run_path <- output$downloadCurrentRunBundle
  run_bundle <- readRDS(run_path)
  stopifnot(identical(run_bundle$format, "rWaSSI_run_bundle"),
            isTRUE(run_bundle$current_run$results$run_complete),
            is.data.frame(run_bundle$current_run$results$Station_output))

  expected_station <- run_bundle$current_run$results$Station_output
  state_env <- environment(f_restore_bundle)
  assign("resultOutput", list(), envir = state_env)
  assign("resultOutput_baseline", NULL, envir = state_env)
  assign("data_simulation", list(), envir = state_env)
  assign("Sim_dates", list(), envir = state_env)
  session$setInputs(Input_RdsBundle = upload(run_path))
  restored_result <- get("resultOutput", envir = state_env)
  restored_dates <- get("Sim_dates", envir = state_env)
  stopifnot(
    isTRUE(restored_result$run_complete),
    identical(restored_result$Station_output, expected_station),
    !is.null(restored_dates$Start),
    !is.null(restored_dates$End)
  )
  cat("BUNDLE IO TEST PASSED: input and completed-result RDS bundles round-trip\n")
})
