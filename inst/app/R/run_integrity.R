# Monthly input integrity and reproducible execution helpers.
rwassi_lc_names <- function(dat) setdiff(names(dat$LAI), c("WS_ID", "Year", "Month"))
rwassi_soil_names <- c("UZTWM", "UZFWM", "UZK", "ZPERC", "REXP", "LZTWM", "LZFSM", "LZFPM", "LZSK", "LZPK", "PFREE")
rwassi_flux_names <- c("prcp", "rain", "snowmelt", "PET", "PET_hamon", "aetTot", "WaYldTot", "WYSurface", "WYInter", "WYBase", "bfp", "bfs", "GEP", "RECO", "NEE")

rwassi_month_id <- function(x) {
  if (!all(c("Year", "Month") %in% names(x)) ||
      any(!is.finite(x$Year) | x$Year != floor(x$Year) |
          !is.finite(x$Month) | !x$Month %in% 1:12)) stop("Invalid Year/Month values.")
  x$Year * 12L + x$Month
}

# Return messages for the UI; NULL means that the required tables are consistent.
rwassi_check_inputs <- function(dat, dates = NULL, runPET = FALSE) {
  tryCatch({
    tables <- c("Cellinfo", "Soilinfo", "Impinfo", "Climate", "LAI", if (runPET) "PET")
    for (nm in tables) {
      x <- dat[[nm]]
      if (!is.data.frame(x) || !nrow(x) || !"WS_ID" %in% names(x)) stop(nm, ": missing table or WS_ID.")
      if (anyNA(x$WS_ID) || any(!nzchar(as.character(x$WS_ID)))) stop(nm, ": missing WS_ID.")
    }
    ids <- dat$Cellinfo$WS_ID
    lc <- rwassi_lc_names(dat)
    if (!length(lc)) stop("No land-cover columns in LAI.")
    required <- list(Cellinfo = c("Latitude", "Longitude", "Area_m2", lc),
                     Soilinfo = rwassi_soil_names, Impinfo = lc,
                     Climate = c("Year", "Month", "Ppt_mm", "Tavg_C"),
                     LAI = c("Year", "Month", lc), PET = c("Year", "Month", lc))
    for (nm in tables) {
      x <- dat[[nm]]
      if (!setequal(ids, x$WS_ID)) stop(nm, ": WS_ID set differs from Cellinfo.")
      cols <- required[[nm]]
      if (nm == "Soilinfo") {
        names(x) <- toupper(names(x)); cols <- toupper(cols)
      }
      if (!all(cols %in% names(x))) stop(nm, ": missing column(s): ", paste(setdiff(cols, names(x)), collapse = ", "))
      vals <- x[, cols, drop = FALSE]
      if (!all(vapply(vals, is.numeric, logical(1))) || any(!is.finite(as.matrix(vals)))) stop(nm, ": required numeric values must be finite.")
      if (nm %in% c("Cellinfo", "Soilinfo", "Impinfo")) {
        if (anyDuplicated(dat[[nm]]$WS_ID)) stop(nm, ": duplicate WS_ID.")
      } else {
        month <- rwassi_month_id(x)
        key <- paste(x$WS_ID, month)
        if (anyDuplicated(key)) stop(nm, ": duplicate WS_ID/year/month.")
        month_sets <- split(month, x$WS_ID)
        expected <- if (is.null(dates)) seq.int(min(month), max(month)) else as.integer(format(dates, "%Y"))*12L + as.integer(format(dates, "%m"))
        if (any(!vapply(month_sets, function(m) all(expected %in% m), logical(1)))) stop(nm, ": missing months for one or more watersheds (including warm-up).")
      }
    }
    if (any(dat$Cellinfo$Area_m2 <= 0) || any(abs(dat$Cellinfo$Latitude) > 90)) stop("Cellinfo: invalid area or latitude.")
    ratios <- as.matrix(dat$Cellinfo[, lc, drop = FALSE])
    if (any(ratios < 0 | ratios > 1) || any(abs(rowSums(ratios)-1) > 0.005)) stop("Cellinfo: land-cover fractions must be in [0,1] and sum to 1 (rounding tolerance 0.005).")
    imp <- as.matrix(dat$Impinfo[, lc, drop = FALSE])
    if (any(imp < 0 | imp > 1)) stop("Impinfo: fractions must be in [0,1].")
    if (any(dat$Climate$Ppt_mm < 0) || any(as.matrix(dat$LAI[, lc, drop = FALSE]) < 0)) stop("Negative precipitation or LAI.")
    if (runPET && any(as.matrix(dat$PET[, lc, drop = FALSE]) < 0)) stop("Negative PET.")
    soil <- dat$Soilinfo; names(soil) <- toupper(names(soil))
    if (any(as.matrix(soil[, c("UZTWM", "UZFWM", "LZTWM", "LZFSM", "LZFPM")]) <= 0) ||
        any(as.matrix(soil[, c("ZPERC", "REXP")]) < 0) ||
        any(as.matrix(soil[, c("UZK", "LZSK", "LZPK", "PFREE")]) < 0 | as.matrix(soil[, c("UZK", "LZSK", "LZPK", "PFREE")]) > 1)) stop("Soilinfo: invalid capacities, exponents or fractions.")
    NULL
  }, error = function(e) paste0("!!! ERROR: ", rwassi_error_text(e)))
}

# Match dates explicitly: input row order must never change simulated results.
rwassi_month_rows <- function(x, hru, dates, cols) {
  x <- x[x$WS_ID == hru, , drop = FALSE]
  month <- rwassi_month_id(x)
  if (anyDuplicated(month)) stop("Duplicate forcing month for WS_ID ", hru)
  wanted <- as.integer(format(dates, "%Y"))*12L + as.integer(format(dates, "%m"))
  rows <- match(wanted, month)
  if (anyNA(rows)) stop("Missing forcing month for WS_ID ", hru)
  ans <- x[rows, cols, drop = FALSE]
  if (any(!is.finite(as.matrix(ans)))) stop("Non-finite forcing for WS_ID ", hru)
  ans
}

rwassi_run <- function(ids, dat, dates, DailyStep = TRUE, runPET = FALSE, cores = 1L) {
  msg <- rwassi_check_inputs(dat, dates$Seq_date, runPET)
  if (length(msg)) stop(paste(msg, collapse = "\n"))
  # Split once, avoiding a complete multi-catchment table scan for every model call.
  table_names <- intersect(c("Cellinfo", "Soilinfo", "Impinfo", "Climate", "LAI", "PET"), names(dat))
  parts <- lapply(dat[table_names], function(x) split(x, as.character(x$WS_ID)))
  jobs <- lapply(ids, function(id) {
    one <- dat
    for (nm in table_names) one[[nm]] <- parts[[nm]][[as.character(id)]]
    list(id = id, dat = one)
  })
  cores <- max(1L, min(as.integer(cores), length(ids)))
  if (cores > 1L) {
    # Separate R processes avoid macOS native-library fork crashes and work on Windows.
    cl <- parallel::makePSOCKcluster(cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, function(root) {
      setwd(root)
      suppressPackageStartupMessages({
        source("global.R"); library(zoo); library(lubridate); library(hydroTSM)
        library(dplyr); library(tidyr)
      })
      NULL
    }, rwassi_app_root)
    ans <- parallel::parLapplyLB(cl, jobs, rwassi_run_one_task, dates = dates, DailyStep = DailyStep, runPET = runPET)
  } else {
    ans <- lapply(jobs, rwassi_run_one_task, dates = dates, DailyStep = DailyStep, runPET = runPET)
  }
  complete <- vapply(ans, function(x) is.list(x) && is.data.frame(x$output) && nrow(x$output) > 0L && all(is.finite(as.matrix(x$output))) && is.list(x$lc_output), logical(1))
  if (length(ans) != length(ids) || !all(complete)) stop("A watershed worker failed; no complete run is available.")
  names(ans) <- as.character(ids)
  ans
}

rwassi_run_one_task <- function(task, dates, DailyStep, runPET) {
  WaSSI(task$id, task$dat, dates, DailyStep = DailyStep, runPET = runPET)
}

# Flux totals; mean monthly states/intensive variables. Flag incomplete years.
rwassi_annual <- function(x, groups = character(), fluxes = rwassi_flux_names) {
  x$Year <- as.integer(format(x$Date, "%Y"))
  keys <- c(groups, "Year")
  if (anyDuplicated(x[, c(groups, "Date"), drop = FALSE])) stop("Duplicate month in annual aggregation.")
  vars <- setdiff(names(x), c(keys, "Date"))
  out <- lapply(split(x, interaction(x[, keys, drop = FALSE], drop = TRUE)), function(d) {
    row <- d[1, keys, drop = FALSE]
    row$n_months <- length(unique(format(d$Date, "%m")))
    row$complete_year <- row$n_months == 12L
    for (v in vars) row[[v]] <- if (v %in% fluxes) sum(d[[v]]) else mean(d[[v]])
    row
  })
  ans <- do.call(rbind, out); rownames(ans) <- NULL
  ans[do.call(order, ans[keys]), , drop = FALSE]
}

# App sources that identify a run. The run settings hash and the snapshot use
# the same list, so every file that can change results is archived.
rwassi_code_files <- function() {
  code <- c("global.R", "server.R", "ui.R", "sacramento.R",
    list.files("R", pattern = "[.]R$", full.names = TRUE),
    list.files("src", pattern = "[.](c|h|cpp|hpp|f|f90)$", full.names = TRUE))
  sort(code[file.exists(code)])
}

# Name the code that produced a run. The installed package (and its GitHub
# commit, if any) is named only when the running sources match it exactly, so a
# source checkout or an edited copy is never credited to another build.
rwassi_code_identity <- function(code = rwassi_code_files(),
                                 desc = tryCatch(suppressWarnings(utils::packageDescription("rWaSSI")),
                                                 error = function(e) NULL),
                                 installed_app = system.file("app", package = "rWaSSI")) {
  version <- as.character(read.dcf("DESCRIPTION")[1, "Version"])
  installed <- is.list(desc) && identical(desc$Version, version) && nzchar(installed_app) &&
    identical(unname(tools::md5sum(code)), unname(tools::md5sum(file.path(installed_app, code))))
  source <- if (!installed) {
    "local sources that do not match an installed rWaSSI package"
  } else if (!is.null(desc$RemoteSha) && !is.null(desc$RemoteRepo)) {
    paste0(desc$RemoteType, " ", desc$RemoteUsername, "/", desc$RemoteRepo, "@", desc$RemoteSha)
  } else {
    "installed source package (no repository commit recorded)"
  }
  c(paste("rWaSSI version:", version),
    paste("Installed from:", source),
    "The code/ folder and Code_hashes.csv preserve the exact sources used.")
}

rwassi_snapshot <- function(path, dat, dates, settings) {
  saveRDS(list(inputs = dat, dates = dates, settings = settings), file.path(path, "Effective_inputs.rds"))
  code <- rwassi_code_files()
  dir.create(file.path(path, "code"), showWarnings = FALSE)
  for (f in code) {
    dest <- file.path(path, "code", f)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    file.copy(f, dest, overwrite = FALSE)
  }
  write.csv(data.frame(file = code, md5 = unname(tools::md5sum(code))), file.path(path, "Code_hashes.csv"), row.names = FALSE)
  writeLines(capture.output(sessionInfo()), file.path(path, "Session_info.txt"))
  writeLines(rwassi_code_identity(code), file.path(path, "Code_identity.txt"))
}

rwassi_check_calibration <- function(data_in) {
  if (anyNA(data_in$Date) || anyDuplicated(data_in$Date) ||
      !identical(as.Date(data_in$Date), seq(min(data_in$Date), max(data_in$Date), by = "month"))) stop("Calibration requires unique, continuous monthly dates.")
  if (any(!is.finite(as.matrix(data_in[c("P", "E")]))) || any(as.matrix(data_in[c("P", "E")]) < 0)) stop("Calibration P/E forcing must be finite and nonnegative for every month.")
  if (sum(is.finite(data_in$Q)) < 3L) stop("Calibration requires at least three finite observations; missing Q can remain NA.")
  invisible(TRUE)
}
