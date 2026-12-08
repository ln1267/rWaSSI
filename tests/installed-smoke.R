# Exercise the installed Shiny source and the distributed example.
app <- system.file("app", package = "rWaSSI", mustWork = TRUE)
work <- tempfile("rwassi_install_test_")
dir.create(work)
stopifnot(all(file.copy(list.files(app, full.names = TRUE, all.files = TRUE, no.. = TRUE),
                        work, recursive = TRUE)))
setwd(work)
source("tests/test_release_example.R")
bundle_path <- rWaSSI::example_bundle()
sample <- readRDS(bundle_path)
stopifnot(nrow(sample$inputs$Cellinfo) == 6L, nrow(sample$inputs$Climate) == 144L,
          nrow(sample$watershed) == 6L, nrow(sample$routing$links) == 5L)

# Synthetic observations drive validation and calibration through the real handlers.
evaluation_inputs <- list(
  unit_obs = "mm", Input_StationArea_val = "", plotValScale = "Monthly",
  plotValStyle = "Time series", plotValYearType = "Calendar Year",
  Input_Stationname = "StationName", unit_CalObs = "mm", Input_StationArea = "",
  Input_validate = FALSE, plotValDaterange = as.Date(c("2001-01-01", "2001-12-01")),
  calFitMethod = "fitByOptim", calObjectiveMetric = "KGE", calSoilParamGroup = "Full",
  plotCalScale = "Monthly", plotCalStyle = "Time series", calEtPlaceholderEnable = FALSE,
  calEtPlaceholderParams = "Intercept,P_coef,PET_coef,LAI_coef")
write_observations <- function(flow, path) {
  set.seed(1)
  dates <- seq(as.Date("2001-01-01"), by = "month", length.out = length(flow))
  write.csv(data.frame(Date = dates, Q_obs_mm = round(flow * runif(length(flow), 0.8, 1.2), 3)),
            path, row.names = FALSE)
  path
}
write_calibration_file <- function(path) {
  set.seed(2)
  dates <- seq(as.Date("2000-01-01"), as.Date("2005-12-01"), by = "month")
  season <- cos(2 * pi * (as.integer(format(dates, "%m")) - 1) / 12)
  P <- pmax(0, 90 + 50 * season + rnorm(length(dates), 0, 20))
  E <- 60 - 45 * season
  Q <- pmax(0.5, 0.45 * P - 0.2 * E + 0.3 * c(0, utils::head(P, -1)) + rnorm(length(dates), 0, 5))
  write.csv(data.frame(Date = dates, Prcp_mm = round(P, 2), PET_mm = round(E, 2), Q_obs_mm = round(Q, 2)),
            path, row.names = FALSE)
  path
}

shiny::testServer(srv, {
  session$setInputs(Input_RdsBundle = upload(bundle_path))
  restored <- f_input_bundle()
  stopifnot(nrow(restored$inputs$Cellinfo) == 6L,
            identical(restored$routing$links$FROM, as.numeric(sample$routing$links$FROM)))
  session$setInputs(dateSimulation = as.Date(c("2001-01-01", "2001-12-01")),
                    StationID = "6", Input_pet_adj = 1, simActionMode = "baseline",
                    Input_RunStep = FALSE, Input_RunPET = FALSE,
                    Input_routingmethod = "Area-weighted", runSimulation = 1)
  result <- f_current_run_bundle()$current_run$results
  stopifnot(isTRUE(result$run_complete), nrow(result$Station_output) == 12L,
            all(is.finite(result$Station_output$WaYldTot)))

  # Calibrate from the validation record under Rscript. Ten months cannot fill the
  # annual summary PDF; the fit must still be saved and no default device opened.
  do.call(session$setInputs, evaluation_inputs)
  session$setInputs(Input_Qobs = upload(write_observations(result$Station_output$WaYldTot, "Qobs.csv")),
                    plotvalresult = 1)
  stopifnot(!is.null(validation_cal_input()))
  session$setInputs(calDataSource = "validation", Input_warmup = "2",
                    plotCalDaterange = as.Date(c("2001-03-01", "2001-12-01")), plotCalResult = 1)
  stopifnot(file.exists(file.path(calibration_run_dir(), "Calibration_metrics_matrix.csv")),
            !file.exists("Rplots.pdf"), names(grDevices::dev.cur()) == "null device")

  # Uploaded routing tables: outlet rows with TO = 0 are accepted, unknown
  # upstream IDs stop the run clearly, and unrouted catchments are reported.
  links <- sample$routing$links
  run_with_routing <- function(routing, dates = c("2001-01-01", "2001-12-01")) {
    path <- tempfile("Routing_", fileext = ".csv")
    write.csv(routing, path, row.names = FALSE)
    session$setInputs(Input_routpar = upload(path), dateSimulation = as.Date(dates), runSimulation = input$runSimulation + 1)
    inforprint$simulating
  }
  run_with_routing(rbind(links, data.frame(FROM = 6, TO = 0)))
  avg <- f_current_run_bundle()$current_run$results$Output_Watershed_avg
  stopifnot(isTRUE(all.equal(avg$accFlw[avg$WS_ID == 6], sum(avg$flwTot))))
  stopifnot(grepl("lists WS_ID 99 upstream", run_with_routing(rbind(links, data.frame(FROM = 99, TO = 6)))),
            grepl("not in the routing table: WS_ID 3.", run_with_routing(links[links$FROM != 3, ]), fixed = TRUE),
            grepl("complete calendar years", run_with_routing(links, c("2001-03-01", "2001-12-01"))))
})

# Verify both compiled entry points resolve to rWaSSI even with hydromad loaded.
for (symbol in c("sma_sac", "sma_sac_state")) {
  stopifnot(is.loaded(symbol, PACKAGE = "rWaSSI"))
}
cat("PASS: bundled six-unit example ran, validated, calibrated and routed through the installed Shiny server.\n")

# Run the packaged native routines with known, finite monthly forcing.
soil <- setNames(as.numeric(sample$inputs$Soilinfo[1, -1]), toupper(names(sample$inputs$Soilinfo)[-1]))
soil <- c(soil, pctim = 0.05)
forcing <- cbind(P = c(40, 80, 60), E = c(30, 35, 45))
native <- sacramento.sim(forcing, soil, return_state = TRUE)
plain <- sacramento.sim(forcing, soil)
stopifnot(all(is.finite(as.matrix(native))),
          isTRUE(all.equal(as.numeric(plain[, "U"]), native$WaYldTot, tolerance = 1e-10)))
cat("PASS: both installed native SAC-SMA routines executed.\n")

testthat::test_file("tests/testthat/test-sacsma-overflow.R",
                    reporter = "summary", stop_on_failure = TRUE)

local({
  previous <- options(rwassi.public = TRUE)
  on.exit(options(previous))
  markup <- as.character(source("ui.R")$value)
  stopifnot(grepl('id="loadExample"', markup, fixed = TRUE),
            !grepl('id="Input_RdsBundle"', markup, fixed = TRUE),
            !grepl('id="startGeeExtractor"', markup, fixed = TRUE))

  stopifnot(inherits(try(rwassi_check_public_watersheds(101), silent = TRUE), "try-error"),
            isTRUE(rwassi_check_public_watersheds(100)))

  shiny::testServer(srv, {
    session$setInputs(loadExample = 1)
    stopifnot(nrow(f_input_bundle()$inputs$Cellinfo) == 6L)
    root <- rwassi_runtime_root()

    # A public run names its release and keeps server paths out of exports.
    session$setInputs(dateSimulation = as.Date(c("2001-01-01", "2001-12-01")),
                      StationID = "6", Input_pet_adj = 1, simActionMode = "baseline",
                      Input_RunStep = FALSE, Input_RunPET = FALSE,
                      Input_routingmethod = "Area-weighted", runSimulation = 1)
    stopifnot(isTRUE(f_current_run_bundle()$current_run$results$run_complete))
    identity <- list.files(root, "^Code_identity[.]txt$", recursive = TRUE, full.names = TRUE)
    stopifnot(length(identity) == 1L,
              paste("rWaSSI version:", utils::packageVersion("rWaSSI")) %in% readLines(identity))
    hashes <- read.csv(file.path(dirname(identity), "Code_hashes.csv"))
    stopifnot(all(c("R/carbon_parameters.R", "R/ecosystem_services.R") %in% hashes$file))
    inventory <- read.csv(file.path(dirname(identity), "Output_input_file_inventory.csv"))
    stopifnot(!any(grepl(basename(tempdir()), unlist(inventory), fixed = TRUE)))

    # Hosted validation and calibration keep server folders out of views and exports.
    # Stand in for Shiny's upload registry, which test sessions do not have.
    upload_dir <- file.path(tempfile("rwassi_uploads_"), "1")
    dir.create(upload_dir, recursive = TRUE)
    hosted_upload <- function(name, path) {
      data.frame(name = name, size = file.size(path), type = "text/csv", datapath = path)
    }
    registry <- rwassi_upload_registry
    assign("rwassi_upload_registry", function(session = NULL) {
      list(basedir = dirname(upload_dir), ids = basename(upload_dir))
    }, envir = globalenv())
    flow <- f_current_run_bundle()$current_run$results$Station_output$WaYldTot
    tryCatch({
      do.call(session$setInputs, evaluation_inputs)
      session$setInputs(Input_Qobs = hosted_upload("Qobs.csv", write_observations(flow, file.path(upload_dir, "0.csv"))),
                        plotvalresult = 1)
      stopifnot(!is.null(validation_cal_input()))
      session$setInputs(calDataSource = "validation")
      shown <- paste(unlist(output$calValidationSourceStatus), collapse = " ")
      session$setInputs(calDataSource = "file", Input_warmup = "12",
                        Input_CalObs = hosted_upload("CalObs.csv", write_calibration_file(file.path(upload_dir, "1.csv"))),
                        plotCalDaterange = as.Date(c("2001-01-01", "2004-12-01")), plotCalResult = 1)
    }, finally = assign("rwassi_upload_registry", registry, envir = globalenv()))
    cal_dir <- calibration_run_dir()
    cal_inventory <- read.csv(file.path(cal_dir, "Calibration_input_file_inventory.csv"))
    stopifnot(file.exists(file.path(cal_dir, "Q_StationName_Calibration.pdf")),
              "CalObs.csv" %in% cal_inventory$file_name)
    temp_roots <- unique(c(tempdir(), normalizePath(tempdir())))
    has_temp_path <- function(text) any(vapply(temp_roots, grepl, logical(1), x = text, fixed = TRUE))

    # A screening above the Morris cap fails visibly instead of looking hung, and
    # a completed screening reports its folder without the server path.
    session$setInputs(sensMode = "global", sensDateRange = as.Date(c("2001-01-01", "2001-12-01")),
                      sensWarmupMonths = 12, sensTrajectories = 25, sensLevels = 4, sensGridJump = 2,
                      sensSeed = 1, runSensitivity = 1)
    stopifnot(startsWith(sensitivity_state$status, "Sensitivity failed: The hosted app allows"))
    session$setInputs(sensTrajectories = 2, sensLevels = 3, sensGridJump = 1, runSensitivity = 2)
    status_card <- paste(unlist(output$sensitivityStatusCard), collapse = " ")
    stopifnot(startsWith(sensitivity_state$status, "Sensitivity run completed"),
              grepl("<session>/sensitivity/", sensitivity_state$status, fixed = TRUE),
              nzchar(status_card), !has_temp_path(status_card))

    # Error text shown to visitors hides server folders.
    stopifnot(!has_temp_path(rwassi_error_text(simpleError(file.path(tempdir(), "abc", "0.tif")))))

    records <- list.files(root, "[.](csv|txt|html)$", recursive = TRUE, full.names = TRUE)
    leaked <- Filter(function(f) has_temp_path(paste(readLines(f, warn = FALSE), collapse = "\n")), records)
    if (length(leaked)) stop("Server paths in hosted records: ", paste(basename(leaked), collapse = ", "))
    stopifnot(nzchar(shown), !has_temp_path(shown),
              !has_temp_path(paste(unlist(reactiveValuesToList(inforprint)), collapse = "\n")))

    for (type in c("validation", "calibration", "sensitivity")) {
      run <- rwassi_runtime_dir(type)
      stopifnot(startsWith(run, paste0(root, "/")))
      writeLines(type, file.path(run, "check.txt"))
      if (type == "validation") val_compare_state$run_dir <- run
      if (type == "calibration") calibration_run_dir(run)
      if (type == "sensitivity") sensitivity_state$run_dir <- run
      download <- output[[paste0("download", tools::toTitleCase(type))]]
      stopifnot("check.txt" %in% utils::unzip(download, list = TRUE)$Name)
    }
    session$close()
    stopifnot(!dir.exists(root))
  })
})
cat("PASS: public example, private run directories, evaluation downloads and session cleanup.\n")
