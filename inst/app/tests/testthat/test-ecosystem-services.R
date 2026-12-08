services_fixture <- function() {
  list(results = list(run_complete = TRUE, run_is_scenario = FALSE, run_dir = "fixture_baseline",
    Output_Watershed_monthly = data.frame(WS_ID = 1,
      Date = seq(as.Date("2001-01-01"), by = "month", length.out = 14),
      WaYldTot = 10, WYBase = 4, prcp = 20, temp = 15)),
    cellinfo = data.frame(WS_ID = 1, Area_m2 = 1e6))
}

testthat::test_that("imported fluxes obey physical bounds without hiding invalid values", {
  for (values in list(c(-1,0),c(10,-1),c(10,11))) {
    r <- services_fixture()
    r$results$Output_Watershed_monthly$WaYldTot[1] <- values[1]
    r$results$Output_Watershed_monthly$WYBase[1] <- values[2]
    testthat::expect_error(rwassi_services_monthly(r,1), "negative|exceed")
  }
  r <- services_fixture(); r$results$Output_Watershed_monthly$WYBase[1] <- Inf
  testthat::expect_error(rwassi_services_monthly(r,1), "finite")
  r <- services_fixture(); r$results$Output_Watershed_monthly$WaYldTot[1] <- -1e-10
  r$results$Output_Watershed_monthly$WYBase[1] <- 0
  testthat::expect_equal(rwassi_services_monthly(r,1)$Water_yield_mm[1], -1e-10)
})

testthat::test_that("configuration comparisons distinguish matches, differences and unknowns", {
  r <- services_fixture()
  r$results$run_settings <- data.frame(setting=c("software_version","code_identity","daily_step",
    "use_uploaded_pet","pet_adj","initialization","et_coefficients"),
    value=c("1.0.0","fixture hash","FALSE","FALSE","1","full soil; zero snow","default"))
  r$effective_inputs <- list(Cellinfo=r$cellinfo,Soilinfo=data.frame(WS_ID=1,UZTWM=50),
    Impinfo=data.frame(WS_ID=1,Forest=.1),LAI=data.frame(WS_ID=1,Year=2001,Month=1,Forest=2))
  a <- rwassi_services_monthly(r,1)
  d <- rwassi_services_compare(a,a)
  testthat::expect_true(all(unlist(d[1,grepl("_status$",names(d))])=="match"))
  canonical <- r
  names(canonical$effective_inputs$Soilinfo)[2] <- "uztwm"
  canonical$effective_inputs$Soilinfo$WS_ID <- "1"
  testthat::expect_equal(unique(rwassi_services_compare(rwassi_services_monthly(canonical,1),a)$Parameters_status),"match")
  r$effective_inputs$Soilinfo$UZTWM <- 60
  r$results$run_settings$value[3] <- "TRUE"
  b <- rwassi_services_monthly(r,1)
  d <- rwassi_services_compare(b,a)
  testthat::expect_equal(unique(d$Parameters_status),"different")
  testthat::expect_equal(unique(d$Mode_status),"different")
  testthat::expect_equal(unique(d$Code_status),"match")
  d <- rwassi_services_compare(rwassi_services_monthly(services_fixture(),1),a)
  testthat::expect_equal(unique(d$Code_status),"unknown")
  testthat::expect_equal(unique(d$Parameters_status),"unknown")
  testthat::expect_equal(unique(d$Initialization_status),"unknown")
})

services_network_fixture <- function() {
  ids <- sprintf("%03d", 1:5)
  x <- do.call(rbind, lapply(seq_along(ids), function(i) data.frame(WS_ID = ids[i],
    Date = seq(as.Date("2001-01-01"), by = "month", length.out = 12),
    WaYldTot = i * 10, WYBase = i * 4, prcp = 100, temp = 15, accFlw = 999999)))
  list(results = list(run_complete = TRUE, run_is_scenario = FALSE, run_dir = "network_fixture",
    Output_Watershed_monthly = x,
    routing_network = list(links = data.frame(FROM = c("001", "002", "003"), TO = c("003", "003", "004")))),
    cellinfo = data.frame(WS_ID = ids, Area_m2 = c(1, 2, 4, 8, 16) * 1e6))
}

services_boundary_fixture <- function() {
  polygon <- function(x, y) sf::st_polygon(list(matrix(c(x,y, x+0.04,y, x+0.04,y+0.04, x,y+0.04, x,y), ncol = 2, byrow = TRUE)))
  sf::st_sf(WS_ID = sprintf("%03d", 1:5),
    geometry = sf::st_sfc(polygon(145,-38), polygon(145.04,-38), polygon(145,-38.04),
      polygon(145.04,-38.04), polygon(145.08,-38), crs = 4326))
}

testthat::test_that("overview uses character IDs, known CRS and actual polygon boundaries", {
  boundary <- services_boundary_fixture()
  projected <- sf::st_transform(boundary, 3577)
  x <- rwassi_services_map_geometry(projected, sprintf("%03d", 1:5), c("003", "001", "002"), "003")
  testthat::expect_identical(sf::st_crs(x)$epsg, 4326L)
  testthat::expect_equal(x$Role, c("Selected contributing catchment", "Selected contributing catchment",
    "Outlet catchment", "Other run catchment", "Other run catchment"))
  testthat::expect_equal(as.numeric(sf::st_bbox(x)), as.numeric(sf::st_bbox(boundary)), tolerance = 1e-7)
  testthat::expect_identical(sf::st_crs(projected)$epsg, 3577L)
  testthat::expect_error(rwassi_services_map_geometry(NULL, "003", "003", "003"), "No catchment boundaries")
  testthat::expect_error(rwassi_services_map_geometry(sf::st_set_crs(boundary, NA), "003", "003", "003"), "known CRS")
  testthat::expect_error(rwassi_services_map_geometry(boundary[-3, ], sprintf("%03d", 1:5), c("003", "001"), "003"), "missing.*003")
  testthat::expect_error(rwassi_services_map_geometry(rbind(boundary, boundary[1, ]), sprintf("%03d", 1:5), "003", "003"), "unique WS_ID")
})

testthat::test_that("overview follows selection and geometry failure leaves hydrology usable", {
  r <- services_network_fixture(); r$results$watershed <- services_boundary_fixture()
  current <- shiny::reactiveVal(r)
  loaded <- shiny::reactiveVal(NULL)
  shiny::testServer(rwassi_services_server, args = list(run = current, watershed = loaded), {
    session$setInputs(scope = "upstream", catchment = "003", dates = as.Date(c("2001-01-01", "2001-12-31")), months = as.character(1:12))
    testthat::expect_equal(sum(map_geometry()$Role == "Selected contributing catchment"), 2)
    widget <- jsonlite::fromJSON(output$overview, simplifyVector = FALSE)
    methods <- vapply(widget$x$calls, function(call) call$method, character(1))
    testthat::expect_true("addPolygons" %in% methods)
    testthat::expect_true(all(vapply(widget$x$fitBounds[1:4], is.numeric, logical(1))))
    testthat::expect_match(output$map_note$html, "saved with the completed run", fixed = TRUE)
    session$setInputs(scope = "catchment", catchment = "001")
    testthat::expect_equal(map_geometry()$WS_ID[map_geometry()$Role == "Outlet catchment"], "001")
    testthat::expect_false(any(map_geometry()$Role == "Selected contributing catchment"))
    old <- r; old$results$watershed <- NULL
    current(old); session$flushReact()
    testthat::expect_error(map_geometry(), "No catchment boundaries", class = "shiny.silent.error")
    testthat::expect_equal(nrow(monthly()), 12L)
    loaded(services_boundary_fixture()); session$flushReact()
    testthat::expect_equal(nrow(map_geometry()), 5L)
    testthat::expect_match(output$map_note$html, "currently loaded boundaries", fixed = TRUE)
    # A later boundary upload cannot replace geometry saved with a completed run.
    current(r); loaded(services_boundary_fixture()[-1, ]); session$flushReact()
    testthat::expect_equal(nrow(map_geometry()), 5L)
    session$setInputs(zoom_selection = 1)
    testthat::expect_identical(current(), r)
  })
})

testthat::test_that("volumes use completed-run area, annual sums and season completeness", {
  r <- services_fixture()
  x <- rwassi_services_monthly(r, "1")
  testthat::expect_equal(x$Water_yield_m3, rep(10000, 14))
  a <- rwassi_services_annual(x, 1:3)
  testthat::expect_equal(a$Water_yield_m3, c(120000, 20000))
  testthat::expect_equal(a$Baseflow_fraction, c(.4, .4))
  testthat::expect_equal(a$complete_year, c(TRUE, FALSE))
  testthat::expect_equal(a$complete_season, c(TRUE, FALSE))
  testthat::expect_equal(a$Season_baseflow_m3, c(12000, NA))
  testthat::expect_error(rwassi_services_annual(x, integer()), "Select at least")
  r$results$Output_Watershed_monthly$WaYldTot <- 0
  r$results$Output_Watershed_monthly$WYBase <- 0
  testthat::expect_true(all(is.na(rwassi_services_annual(rwassi_services_monthly(r, 1))$Baseflow_fraction)))
})

testthat::test_that("matching dates preserve signed changes and identify climate changes", {
  r <- services_fixture()
  base <- rwassi_services_monthly(r, 1)
  r$results$Output_Watershed_monthly$WaYldTot <- 8
  r$results$Output_Watershed_monthly$WYBase <- 5
  cur <- rwassi_services_monthly(r, 1)
  d <- rwassi_services_compare(cur, base[-1, ])
  testthat::expect_equal(nrow(d), 13L)
  testthat::expect_equal(d$Water_yield_m3, rep(-2000, 13))
  testthat::expect_equal(d$Baseflow_m3, rep(1000, 13))
  testthat::expect_true(all(d$Precipitation_matches))
  cur$Precipitation_mm[2] <- 30
  testthat::expect_false(rwassi_services_compare(cur, base)$Precipitation_matches[2])
  base$Area_m2 <- 2e6
  testthat::expect_error(rwassi_services_compare(cur, base), "areas differ")
})

testthat::test_that("ambiguous months and missing areas cannot silently alter accounts", {
  r <- services_fixture()
  r$results$Output_Watershed_monthly <- rbind(r$results$Output_Watershed_monthly, r$results$Output_Watershed_monthly[1, ])
  testthat::expect_error(rwassi_services_monthly(r, 1), "one valid record")
  r <- services_fixture(); r$cellinfo$Area_m2 <- NA_real_
  testthat::expect_error(rwassi_services_monthly(r, 1), "area is missing")
})

testthat::test_that("reported abstractions retain records and reject duplicates and invalid months", {
  file <- tempfile(fileext = ".csv")
  x <- data.frame(WS_ID = "001", Year = 2001, Month = c(1, 3), Sector = "Water supplier", Abstraction_m3 = c(100, 200))
  utils::write.csv(x, file, row.names = FALSE)
  got <- rwassi_services_abstractions(file)
  testthat::expect_equal(got$WS_ID, c("001", "001"))
  testthat::expect_equal(got$Month, c(1L, 3L))
  utils::write.csv(rbind(x, x[1, ]), file, row.names = FALSE)
  testthat::expect_error(rwassi_services_abstractions(file), "Duplicate")
  x$Month[1] <- 1.5
  utils::write.csv(x, file, row.names = FALSE)
  testthat::expect_error(rwassi_services_abstractions(file), "valid years, months")
  unlink(file)
})

testthat::test_that("empty result views preserve Shiny validation before annual aggregation", {
  current <- shiny::reactiveVal(NULL)
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(catchment = "1", dates = as.Date(c("2001-01-01", "2002-02-01")),
      months = as.character(1:3), reference_source = "baseline")
    testthat::expect_identical(output$has_results, "false")
    testthat::expect_null(output$kpis)
    for (name in c("annual", "hydrology", "comparison_status", "comparison", "comparison_annual"))
      testthat::expect_error(output[[name]], "Run a simulation or load a completed run bundle", class = "shiny.silent.error")
    # A prior baseline must not leave old summaries visible after results are cleared.
    current(services_fixture()); session$flushReact()
    testthat::expect_identical(output$has_results, "true")
    testthat::expect_equal(nrow(annual()), 2L)
    current(NULL); session$flushReact()
    testthat::expect_error(output$annual, "Run a simulation", class = "shiny.silent.error")
    testthat::expect_error(output$comparison_annual, "Run a simulation", class = "shiny.silent.error")
  })
})

testthat::test_that("isolated module captures a baseline, updates results and exports metadata", {
  current <- shiny::reactiveVal(services_fixture())
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(catchment = "1", dates = as.Date(c("2001-01-01", "2002-02-01")),
      months = as.character(1:3), reference_source = "baseline")
    testthat::expect_equal(nrow(monthly()), 14L)
    testthat::expect_equal(nrow(annual()), 2L)
    testthat::expect_true(all(differences()$Baseflow_m3 == 0))
    changed <- services_fixture(); changed$results$run_is_scenario <- TRUE
    changed$results$run_dir <- "fixture_scenario"
    changed$results$Output_Watershed_monthly$WYBase <- 5
    current(changed); session$flushReact()
    testthat::expect_true(all(differences()$Baseflow_m3 == 1000))
    chart <- jsonlite::fromJSON(output$hydrology, simplifyVector = FALSE)
    testthat::expect_equal(length(chart$x$data), 2L)
    testthat::expect_match(output$comparison_status$html, "14 of 14")
    archive <- output$export
    names <- utils::unzip(archive, list = TRUE)$Name
    testthat::expect_true(all(c("Hydrology_monthly.csv", "Hydrology_annual.csv", "README.txt") %in% names))
    folder <- tempfile(); dir.create(folder); utils::unzip(archive, exdir = folder)
    testthat::expect_match(paste(readLines(file.path(folder, "README.txt")), collapse = " "), "fixture_scenario")
    testthat::expect_equal(utils::read.csv(file.path(folder, "Hydrology_annual.csv"))$complete_year, c(TRUE, FALSE))
    ref_file <- tempfile(fileext = ".rds")
    saveRDS(list(format = "rWaSSI_run_bundle", schema_version = "1.0", current_run = list(
      results = services_fixture()$results, effective_inputs = list(Cellinfo = services_fixture()$cellinfo))), ref_file)
    session$setInputs(reference_file = data.frame(datapath = ref_file), reference_source = "upload")
    testthat::expect_true(all(differences()$Baseflow_m3 == 1000))
    abstraction_file <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(WS_ID = 1, Year = 2001, Month = c(1, 3), Sector = "Households", Abstraction_m3 = c(10, 20)), abstraction_file, row.names = FALSE)
    session$setInputs(abstraction_file = data.frame(datapath = abstraction_file))
    testthat::expect_equal(abstractions()$Month, c(1L, 3L))
    testthat::expect_true("Reported_abstractions.csv" %in% utils::unzip(output$export, list = TRUE)$Name)
    invalid_file <- tempfile(fileext = ".rds"); saveRDS(list(format = "rWaSSI_input_bundle"), invalid_file)
    session$setInputs(reference_file = data.frame(datapath = invalid_file))
    testthat::expect_error(differences(), "completed rWaSSI run bundle")
    testthat::expect_equal(nrow(monthly()), 14L)
    # Loading an input-only state clears the result views without mutating the last baseline.
    current(NULL); session$flushReact()
    testthat::expect_match(output$status$html, "Run a simulation")
    unlink(folder, recursive = TRUE)
    unlink(c(ref_file, abstraction_file, invalid_file))
  })
})

testthat::test_that("upstream selection preserves IDs and sums local volumes exactly once", {
  r <- services_network_fixture()
  ids <- rwassi_services_upstream(r, "003")
  testthat::expect_equal(ids, c("003", "001", "002"))
  testthat::expect_equal(rwassi_services_upstream(r, "001"), "001")
  testthat::expect_setequal(rwassi_services_upstream(r, "004"), sprintf("%03d", 1:4))
  x <- rwassi_services_monthly(r, ids)
  testthat::expect_equal(x$Water_yield_m3, rep(170000, 12))
  testthat::expect_equal(x$Water_yield_mm, rep(170000 * 1000 / 7e6, 12))
  testthat::expect_equal(x$Area_m2, rep(7e6, 12))
  testthat::expect_equal(x$Baseflow_m3, rep(68000, 12))
  testthat::expect_equal(rwassi_services_annual(x)$Baseflow_fraction, .4)
  testthat::expect_equal(rwassi_services_annual(x)$Water_yield_m3, 2040000)
  testthat::expect_equal(attr(x, "catchment_ids"), ids)
  # Changing a later/current network must not replace completed-run topology.
  r$routing <- list(links = data.frame(FROM = "005", TO = "003"))
  testthat::expect_equal(rwassi_services_upstream(r, "003"), ids)
  legacy <- r; legacy$routing <- r$results$routing_network; legacy$results$routing_network <- NULL
  testthat::expect_equal(rwassi_services_upstream(legacy, "003"), ids)
  folder <- tempfile("services_routing_"); dir.create(folder)
  utils::write.csv(legacy$routing$links, file.path(folder, "Routing.csv"), row.names = FALSE)
  legacy$results$run_dir <- folder
  legacy$routing <- list(links = data.frame(FROM = "005", TO = "003"))
  testthat::expect_equal(rwassi_services_upstream(legacy, "003"), ids)
  unlink(folder, recursive = TRUE)
  r$results$Output_Watershed_monthly$WS_ID <- as.character(as.numeric(r$results$Output_Watershed_monthly$WS_ID) + 5120592420)
  r$results$routing_network$links[] <- lapply(r$results$routing_network$links, function(v) as.character(as.numeric(v) + 5120592420))
  testthat::expect_equal(rwassi_services_upstream(r, "5120592423"), c("5120592423", "5120592421", "5120592422"))
})

testthat::test_that("missing topology, cycles and incomplete upstream months are explicit", {
  r <- services_network_fixture()
  r$results$routing_network <- NULL
  testthat::expect_error(rwassi_services_upstream(r, "003"), "requires.*FROM/TO")
  r <- services_network_fixture()
  r$results$routing_network$links <- data.frame(FROM = c("001", "003"), TO = c("003", "001"))
  testthat::expect_error(rwassi_services_upstream(r, "003"), "cycle")
  r <- services_network_fixture()
  r$results$Output_Watershed_monthly <- subset(r$results$Output_Watershed_monthly, WS_ID != "001")
  testthat::expect_error(rwassi_services_upstream(r, "003"), "missing.*001")
  r <- services_network_fixture()
  r$results$Output_Watershed_monthly <- r$results$Output_Watershed_monthly[-14, ]
  testthat::expect_error(rwassi_services_monthly(r, c("003", "001", "002")), "same months")
  r$cellinfo$Area_m2[1] <- NA_real_
  testthat::expect_error(rwassi_services_monthly(r, c("003", "001", "002")), "area is missing")
})

testthat::test_that("upstream comparisons retain constituent area and climate checks", {
  r <- services_network_fixture(); ids <- rwassi_services_upstream(r, "003")
  reference <- rwassi_services_monthly(r, ids)
  changed <- r
  changed$results$Output_Watershed_monthly$prcp[changed$results$Output_Watershed_monthly$WS_ID == "001"] <- 102
  changed$results$Output_Watershed_monthly$prcp[changed$results$Output_Watershed_monthly$WS_ID == "002"] <- 99
  current <- rwassi_services_monthly(changed, ids)
  testthat::expect_equal(current$Precipitation_mm, reference$Precipitation_mm)
  testthat::expect_true(all(!rwassi_services_compare(current, reference)$Precipitation_matches))
  changed$cellinfo$Area_m2[1:2] <- c(2, 1) * 1e6
  testthat::expect_error(rwassi_services_compare(rwassi_services_monthly(changed, ids), reference), "individual areas differ")
})

testthat::test_that("module switches upstream scope, formats displays and exports selected IDs", {
  current <- shiny::reactiveVal(services_network_fixture())
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(scope = "catchment", catchment = "003", dates = as.Date(c("2001-01-01", "2001-12-31")),
      months = as.character(1:12), reference_source = "baseline")
    testthat::expect_equal(monthly()$Water_yield_m3, rep(120000, 12))
    testthat::expect_equal(unique(annual()$Spatial_scope), "Single catchment")
    testthat::expect_equal(unique(annual()$Catchment_count), 1L)
    testthat::expect_match(output$annual_scope, "no upstream aggregation", fixed = TRUE)
    session$setInputs(scope = "upstream")
    testthat::expect_equal(selected_ids(), c("003", "001", "002"))
    testthat::expect_equal(monthly()$Water_yield_m3, rep(170000, 12))
    testthat::expect_equal(unique(annual()$Spatial_scope), "Upstream including outlet")
    testthat::expect_equal(unique(annual()$Catchment_count), 3L)
    testthat::expect_match(output$annual_scope, "Upstream of outlet 003", fixed = TRUE)
    testthat::expect_match(output$annual_scope, "3 catchment(s), including the outlet", fixed = TRUE)
    testthat::expect_match(output$status$html, "7.00 km²", fixed = TRUE)
    testthat::expect_match(output$kpis$html, "2.04 million m³", fixed = TRUE)
    testthat::expect_match(output$kpis$html, "0.82 million m³", fixed = TRUE)
    testthat::expect_true(all(differences()$Baseflow_m3 == 0))
    chart <- jsonlite::fromJSON(output$hydrology, simplifyVector = FALSE)
    testthat::expect_identical(chart$x$layout$yaxis$tickformat, ",.2f")
    testthat::expect_true(all(vapply(chart$x$data, function(trace) all(grepl("y:,.2f", trace$hovertemplate, fixed = TRUE)), logical(1))))
    widget <- table(annual())
    testthat::expect_match(paste(unlist(widget$x$options$columnDefs), collapse = " "), "formatRound\\(data, 2")
    # Abstractions retain individual supplied records; do not zero-fill catchments.
    file <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(WS_ID = c("001", "003", "005"), Year = 2001, Month = 1,
      Sector = "Households", Abstraction_m3 = c(10.12345, 20, 100)), file, row.names = FALSE)
    session$setInputs(abstraction_file = data.frame(datapath = file))
    testthat::expect_equal(abstractions()$WS_ID, c("001", "003"))
    archive <- output$export; folder <- tempfile(); dir.create(folder); utils::unzip(archive, exdir = folder)
    exported <- utils::read.csv(file.path(folder, "Selected_catchments.csv"), colClasses = c(WS_ID = "character"))
    testthat::expect_equal(exported$WS_ID, selected_ids())
    testthat::expect_match(paste(readLines(file.path(folder, "README.txt")), collapse = " "), "upstream including outlet")
    annual_export <- utils::read.csv(file.path(folder, "Hydrology_annual.csv"))
    testthat::expect_equal(unique(annual_export$Spatial_scope), "Upstream including outlet")
    testthat::expect_equal(unique(annual_export$Catchment_count), 3L)
    testthat::expect_equal(utils::read.csv(file.path(folder, "Reported_abstractions.csv"))$Abstraction_m3[1], 10.12345)
    # Older reference bundles retain topology at the bundle level.
    ref <- services_network_fixture(); topology <- ref$results$routing_network; ref$results$routing_network <- NULL
    ref_file <- tempfile(fileext = ".rds")
    saveRDS(list(format = "rWaSSI_run_bundle", schema_version = "1.0", routing = topology,
      current_run = list(results = ref$results, effective_inputs = list(Cellinfo = ref$cellinfo))), ref_file)
    session$setInputs(reference_file = data.frame(datapath = ref_file), reference_source = "upload")
    testthat::expect_true(all(differences()$Baseflow_m3 == 0))
    changed <- services_network_fixture(); changed$results$run_is_scenario <- TRUE
    changed$results$Output_Watershed_monthly$WYBase <- changed$results$Output_Watershed_monthly$WYBase + 1
    current(changed); session$flushReact()
    testthat::expect_equal(differences()$Baseflow_m3, rep(7000, 12))
    bad <- services_network_fixture(); bad$results$routing_network <- NULL
    current(bad); session$flushReact()
    testthat::expect_error(monthly(), "requires.*FROM/TO", class = "shiny.silent.error")
    session$setInputs(scope = "catchment")
    testthat::expect_equal(nrow(monthly()), 12L)
    unlink(folder, recursive = TRUE); unlink(c(file, ref_file))
  })
})

testthat::test_that("annual scope distinguishes upstream headwaters from single-catchment mode", {
  current <- shiny::reactiveVal(services_network_fixture())
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(scope = "upstream", catchment = "001", dates = as.Date(c("2001-01-01", "2001-12-31")), months = as.character(1:12))
    testthat::expect_equal(unique(annual()$Spatial_scope), "Upstream including outlet")
    testthat::expect_equal(unique(annual()$Catchment_count), 1L)
    upstream_values <- annual()$Water_yield_m3
    testthat::expect_match(output$annual_scope, "Upstream of outlet 001", fixed = TRUE)
    session$setInputs(scope = "catchment")
    testthat::expect_equal(unique(annual()$Spatial_scope), "Single catchment")
    testthat::expect_identical(annual()$Water_yield_m3, upstream_values)
  })
})

testthat::test_that("routing upload repairs an older run without changing its results", {
  original <- services_network_fixture()
  links <- original$results$routing_network$links
  original$results$routing_network <- NULL
  current <- shiny::reactiveVal(original)
  file <- tempfile(fileext = ".csv")
  utils::write.csv(links, file, row.names = FALSE)
  on.exit(unlink(file))
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(scope = "upstream", catchment = "003", dates = as.Date(c("2001-01-01", "2001-12-31")),
      months = as.character(1:12), reference_source = "baseline")
    err <- tryCatch(monthly(), error = identity)
    testthat::expect_s3_class(err, "shiny.silent.error")
    testthat::expect_match(conditionMessage(err), "Upload Routing.csv", fixed = TRUE)
    testthat::expect_false(grepl("evaluating the argument|unique", conditionMessage(err)))
    session$setInputs(routing_file = data.frame(name = "Routing.csv", datapath = file))
    testthat::expect_equal(selected_ids(), c("003", "001", "002"))
    testthat::expect_equal(monthly()$Water_yield_m3, rep(170000, 12))
    testthat::expect_true(all(differences()$Baseflow_m3 == 0))
    testthat::expect_identical(current(), original)
    testthat::expect_match(output$routing_status$html, "Uploaded fallback: Routing.csv", fixed = TRUE)
    folder <- tempfile(); dir.create(folder)
    utils::unzip(output$export, exdir = folder)
    testthat::expect_equal(utils::read.csv(file.path(folder, "Routing_uploaded.csv"), colClasses = "character"), links)
    readme <- paste(readLines(file.path(folder, "README.txt")), collapse = " ")
    testthat::expect_match(readme, unname(tools::md5sum(file)), fixed = TRUE)
    paired <- utils::read.csv(output$comparison_export)
    testthat::expect_match(paired$Current_routing_source[1], "Uploaded fallback")
    testthat::expect_match(paired$Reference_routing_source[1], "Uploaded fallback")
    unlink(folder, recursive = TRUE)
    session$setInputs(clear_routing = 1)
    testthat::expect_error(monthly(), "requires.*FROM/TO", class = "shiny.silent.error")
    session$setInputs(scope = "catchment")
    testthat::expect_equal(monthly()$Water_yield_m3, rep(120000, 12))
  })
})

testthat::test_that("routing upload rejects invalid networks and missing contributing results", {
  original <- services_network_fixture(); original$results$routing_network <- NULL
  current <- shiny::reactiveVal(original)
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  candidates <- list(
    columns = data.frame(from = "001", to = "003"),
    duplicate = data.frame(FROM = c("001", "001"), TO = c("003", "004")),
    cycle = data.frame(FROM = c("001", "003"), TO = c("003", "001")),
    unrelated = data.frame(FROM = "999", TO = "998"),
    missing = data.frame(FROM = "999", TO = "003"))
  paths <- file.path(folder, paste0(names(candidates), ".csv"))
  for (i in seq_along(paths)) utils::write.csv(candidates[[i]], paths[i], row.names = FALSE)
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(scope = "upstream", catchment = "003", dates = as.Date(c("2001-01-01", "2001-12-31")), months = as.character(1:12))
    messages <- c("FROM and TO", "unique FROM", "cycle", "outlet WS_ID is not in", "missing.*999")
    for (i in seq_along(paths)) {
      session$setInputs(routing_file = data.frame(name = basename(paths[i]), datapath = paths[i]))
      testthat::expect_error(monthly(), messages[i], class = "shiny.silent.error")
    }
  })
})

testthat::test_that("saved topology takes precedence and fallback clears on a different run", {
  current <- shiny::reactiveVal(services_network_fixture())
  file <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(FROM = "005", TO = "003"), file, row.names = FALSE)
  on.exit(unlink(file))
  shiny::testServer(rwassi_services_server, args = list(run = current), {
    session$setInputs(scope = "upstream", catchment = "003", dates = as.Date(c("2001-01-01", "2001-12-31")), months = as.character(1:12))
    session$setInputs(routing_file = data.frame(name = "Other.csv", datapath = file))
    testthat::expect_equal(selected_ids(), c("003", "001", "002"))
    testthat::expect_match(output$routing_status$html, "Saved routing takes precedence", fixed = TRUE)
    folder <- tempfile(); dir.create(folder); utils::unzip(output$export, exdir = folder)
    testthat::expect_false(file.exists(file.path(folder, "Routing_uploaded.csv")))
    unlink(folder, recursive = TRUE)
    other <- services_network_fixture(); other$results$routing_network <- NULL
    current(other); session$flushReact()
    testthat::expect_null(uploaded_routing())
    testthat::expect_error(monthly(), "requires.*FROM/TO", class = "shiny.silent.error")
  })
  markup <- as.character(rwassi_services_ui("services"))
  testthat::expect_match(markup, "services-routing_file", fixed = TRUE)
})
