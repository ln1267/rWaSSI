# Water-service exploration from completed runs. Dependencies: shiny, plotly, DT, zip, sf, leaflet.
# This module reads results only; it does not alter inputs or rerun the model.

# Use completed-run topology, never a later change to the simulation controls.
rwassi_services_routing <- function(run) {
  network <- run$results$routing_network
  if (is.null(network) && length(run$results$run_dir) == 1L) {
    path <- file.path(run$results$run_dir, "Routing.csv")
    if (file.exists(path)) network <- list(links = utils::read.csv(path, colClasses = "character"))
  }
  if (is.null(network)) network <- run$routing # Older completed run bundles.
  if (is.data.frame(network)) network else network$links
}

#' Select an outlet and every contributing catchment from FROM/TO links
#' @param run Completed run, including its routing network or saved Routing.csv.
#' @param outlet Outlet WS_ID, retained as a character identifier.
#' @return Outlet first, followed by contributing WS_IDs; unavailable results fail.
rwassi_services_upstream <- function(run, outlet) {
  outlet <- as.character(outlet)
  available <- unique(as.character(run$results$Output_Watershed_monthly$WS_ID))
  if (length(outlet) != 1L || !outlet %in% available) stop("Choose an outlet WS_ID in the completed run.")
  links <- rwassi_services_routing(run)
  if (!is.data.frame(links) || !all(c("FROM", "TO") %in% names(links)))
    stop("Upstream selection requires a FROM/TO routing network. Upload Routing.csv below the outlet selector, load a run bundle with routing, or select a single catchment.")
  links <- links[c("FROM", "TO")]
  links[] <- lapply(links, as.character)
  if (anyNA(links) || any(!nzchar(unlist(links))) || anyDuplicated(links$FROM) || any(links$FROM == links$TO))
    stop("Routing must have non-empty IDs, unique FROM links and no self-links.")
  ids <- frontier <- outlet
  repeat {
    upstream <- unique(links$FROM[links$TO %in% frontier])
    if (!length(upstream)) break
    if (any(upstream %in% ids)) stop("The selected upstream network contains a cycle.")
    ids <- c(ids, upstream); frontier <- upstream
  }
  if (any(!ids %in% available)) stop("Upstream catchments are missing from the completed run: ",
    paste(setdiff(ids, available), collapse = ", "), ". Run the full contributing network first.")
  ids
}

# Display-only geometry; never infer coordinates or alter effective model areas.
rwassi_services_map_geometry <- function(boundary, available, selected, outlet) {
  if (!inherits(boundary, "sf") || !nrow(boundary) || !"WS_ID" %in% names(boundary))
    stop("No catchment boundaries available. Load a run bundle with watershed geometry, or load the matching boundaries in Prepare inputs.")
  if (is.na(sf::st_crs(boundary))) stop("Catchment boundaries need a known CRS for the overview map.")
  boundary <- boundary[as.character(boundary$WS_ID) %in% available, "WS_ID", drop = FALSE]
  boundary$WS_ID <- as.character(boundary$WS_ID)
  if (anyDuplicated(boundary$WS_ID)) stop("Catchment boundaries require unique WS_ID values.")
  if (!all(selected %in% boundary$WS_ID)) stop("Boundaries are missing for selected WS_IDs: ",
    paste(setdiff(selected, boundary$WS_ID), collapse = ", "))
  if (anyNA(sf::st_is_valid(boundary)) || any(!sf::st_is_valid(boundary)) || any(sf::st_is_empty(boundary)))
    stop("Catchment boundaries contain empty or invalid geometry; repair the source boundaries before mapping.")
  if (any(!sf::st_geometry_type(boundary) %in% c("POLYGON", "MULTIPOLYGON")))
    stop("The overview map requires catchment polygon boundaries.")
  # Keep large boundaries responsive; simplify only a display copy in metres.
  if (nrow(sf::st_coordinates(boundary)) > 100000L) {
    projected <- sf::st_transform(boundary, 3857)
    box <- sf::st_bbox(projected)
    tolerance <- max(box$xmax - box$xmin, box$ymax - box$ymin) / 10000
    for (i in seq_len(4L)) {
      boundary <- sf::st_simplify(projected, dTolerance = tolerance, preserveTopology = TRUE)
      if (nrow(sf::st_coordinates(boundary)) <= 100000L) break
      tolerance <- tolerance * 2
    }
  }
  boundary <- sf::st_transform(boundary, 4326)
  boundary$Role <- ifelse(boundary$WS_ID == outlet, "Outlet catchment",
    ifelse(boundary$WS_ID %in% selected, "Selected contributing catchment", "Other run catchment"))
  boundary
}

#' Extract catchment hydrology in depths and volumes
#' @param run A list with completed `results` and their effective `cellinfo`.
#' @param ws_id Catchment IDs; the outlet is first for an upstream selection.
#' @param dates Optional inclusive date range.
#' @return Monthly hydrological indicators, not final ecosystem-service flows.
rwassi_services_monthly <- function(run, ws_id, dates = NULL) {
  x <- run$results$Output_Watershed_monthly
  needed <- c("WS_ID", "Date", "WaYldTot", "WYBase")
  if (!is.data.frame(x) || !all(needed %in% names(x)))
    stop("A completed run with monthly catchment water yield and baseflow is required.")
  ids <- unique(as.character(ws_id))
  x <- x[as.character(x$WS_ID) %in% ids, , drop = FALSE]
  x$Date <- as.Date(x$Date)
  if (anyNA(x$Date) || anyDuplicated(paste(x$WS_ID, format(x$Date, "%Y-%m"))))
    stop("Catchment results must contain one valid record per month.")
  if (length(dates) == 2L) x <- x[x$Date >= as.Date(dates[1]) & x$Date <= as.Date(dates[2]), , drop = FALSE]
  if (!nrow(x)) stop("No results for this catchment and period.")
  cell <- run$cellinfo
  if (!is.data.frame(cell) || !all(c("WS_ID", "Area_m2") %in% names(cell)))
    stop("The completed run's effective catchment areas are required.")
  selected <- cell[as.character(cell$WS_ID) %in% ids, , drop = FALSE]
  area <- selected$Area_m2[match(ids, as.character(selected$WS_ID))]
  if (anyDuplicated(as.character(selected$WS_ID)) || any(!is.finite(area) | area <= 0))
    stop("Catchment area is missing or invalid.")
  fluxes <- x[, c("WaYldTot", "WYBase"), drop = FALSE]
  if (!all(vapply(fluxes, is.numeric, logical(1))) || any(!is.finite(as.matrix(fluxes))))
    stop("Hydrological fluxes must be finite numeric depths in mm/month.")
  # Absolute tolerance in mm, for floating-point roundoff only; never clip data.
  tolerance <- 1e-8
  if (any(x$WaYldTot < -tolerance | x$WYBase < -tolerance))
    stop("Water yield and baseflow cannot be negative (tolerance 1e-8 mm/month).")
  if (any(x$WYBase > x$WaYldTot + tolerance))
    stop("Baseflow cannot exceed total water yield (tolerance 1e-8 mm/month).")
  x <- x[order(x$Date), , drop = FALSE]
  x$Area_m2 <- area[match(as.character(x$WS_ID), ids)]
  # Sum local generated volumes once, not already accumulated/routed flows.
  ans <- do.call(rbind, lapply(split(x, x$Date), function(y) {
    if (!setequal(as.character(y$WS_ID), ids))
      stop("Every selected upstream catchment must have results for the same months; missing catchments/months are not zero.")
    weight <- y$Area_m2 / sum(area)
    data.frame(WS_ID = ids[1], Date = y$Date[1],
      Year = as.integer(format(y$Date[1], "%Y")), Month = as.integer(format(y$Date[1], "%m")),
      Area_m2 = sum(area), Water_yield_mm = sum(y$WaYldTot * weight), Baseflow_mm = sum(y$WYBase * weight),
      Water_yield_m3 = sum(y$WaYldTot * y$Area_m2 / 1000), Baseflow_m3 = sum(y$WYBase * y$Area_m2 / 1000),
      Precipitation_mm = if ("prcp" %in% names(y)) sum(y$prcp * weight) else NA_real_,
      Temperature_C = if ("temp" %in% names(y)) sum(y$temp * weight) else NA_real_)
  }))
  rownames(ans) <- NULL
  attr(ans, "catchment_ids") <- ids
  attr(ans, "catchment_areas") <- stats::setNames(area, ids)
  # Retain constituent climate for comparisons: offsetting changes must not hide.
  attr(ans, "component_climate") <- data.frame(WS_ID = as.character(x$WS_ID), Date = x$Date,
    Precipitation = if ("prcp" %in% names(x)) x$prcp else NA_real_,
    Temperature = if ("temp" %in% names(x)) x$temp else NA_real_)
  attr(ans, "configuration") <- rwassi_services_configuration(run, ids, x$Date)
  ans
}

# Compare recorded settings and effective tables, never the current UI controls.
# Missing legacy metadata remains unknown. Sorting removes incidental row order.
rwassi_services_configuration <- function(run, ids, dates) {
  settings <- run$results$run_settings
  setting <- function(key) {
    if (!is.data.frame(settings) || !all(c("setting", "value") %in% names(settings))) return(NA_character_)
    x <- as.character(settings$value[settings$setting == key])
    if (length(x) != 1L || is.na(x) || !nzchar(x)) NA_character_ else x
  }
  inputs <- run$effective_inputs
  subset <- function(name) {
    x <- inputs[[name]]
    if (!is.data.frame(x) || !"WS_ID" %in% names(x)) return(NULL)
    x <- x[as.character(x$WS_ID) %in% ids, , drop = FALSE]
    x$WS_ID <- as.character(x$WS_ID)
    if (!setequal(x$WS_ID,ids)) return(NULL)
    if (name == "Soilinfo") names(x) <- toupper(names(x))
    if (all(c("Year", "Month") %in% names(x)))
      x <- x[paste(x$Year, x$Month) %in% paste(format(dates,"%Y"), as.integer(format(dates,"%m"))), , drop = FALSE]
    if (!nrow(x)) return(NULL)
    keys <- intersect(c("WS_ID", "Year", "Month"), names(x))
    x <- x[do.call(order, x[keys]), sort(names(x)), drop = FALSE]
    rownames(x) <- NULL
    x
  }
  list(Code = list(version=setting("software_version"), identity=setting("code_identity")),
    Mode = setting("daily_step"),
    PET = list(uploaded=setting("use_uploaded_pet"), adjustment=setting("pet_adj"),
      coefficients=if (is.null(inputs$ET_coefs)) setting("et_coefficients") else inputs$ET_coefs,
      table=if (identical(setting("use_uploaded_pet"),"TRUE")) subset("PET") else "not uploaded"),
    Parameters = subset("Soilinfo"), Initialization = setting("initialization"),
    Domain = list(ids=sort(ids), start=as.character(min(dates)), end=as.character(max(dates))),
    Land_cover = subset("Cellinfo"), LAI = subset("LAI"), Imperviousness = subset("Impinfo"))
}

#' Summarise calendar-year hydrology and a user-selected season
#' @param x Monthly indicators returned by `rwassi_services_monthly`.
#' @param months Months defining the season; cross-year seasons are grouped by calendar year.
#' @return Annual totals with explicit completeness flags and a baseflow fraction.
rwassi_services_annual <- function(x, months = 1:12) {
  months <- sort(unique(as.integer(months)))
  if (!length(months) || anyNA(months) || any(!months %in% 1:12)) stop("Select at least one month for the seasonal indicators.")
  do.call(rbind, lapply(split(x, x$Year), function(y) {
    season <- y[y$Month %in% months, , drop = FALSE]
    total <- sum(y$Water_yield_m3)
    season_ok <- all(months %in% season$Month)
    data.frame(WS_ID = y$WS_ID[1], Year = y$Year[1], Area_m2 = y$Area_m2[1],
      n_months = nrow(y), complete_year = setequal(y$Month, 1:12),
      Water_yield_mm = sum(y$Water_yield_mm), Water_yield_m3 = total,
      Baseflow_m3 = sum(y$Baseflow_m3),
      Baseflow_fraction = if (total > 0) sum(y$Baseflow_m3) / total else NA_real_,
      Season_months_reported = nrow(season), complete_season = season_ok,
      Season_water_yield_m3 = if (season_ok) sum(season$Water_yield_m3) else NA_real_,
      Season_baseflow_m3 = if (season_ok) sum(season$Baseflow_m3) else NA_real_)
  }))
}

#' Compare the same catchment on matching months, retaining signed differences
#' @param current,reference Monthly indicators for the current and reference runs.
#' @return Paired results; climate checks help interpret scenario differences.
rwassi_services_compare <- function(current, reference) {
  if (!identical(unique(current$WS_ID), unique(reference$WS_ID))) stop("Compare the same catchment in both runs.")
  if (!isTRUE(all.equal(current$Area_m2[1], reference$Area_m2[1], tolerance = 1e-8)))
    stop("Catchment areas differ between runs; volume differences cannot be compared here.")
  ca <- attr(current, "catchment_areas"); ra <- attr(reference, "catchment_areas")
  if (!is.null(ca) && !is.null(ra) &&
      (!setequal(names(ca), names(ra)) || !isTRUE(all.equal(ca[sort(names(ca))], ra[sort(names(ra))], tolerance = 1e-8))))
    stop("Selected catchments or their individual areas differ between runs.")
  p <- merge(current, reference, by = c("WS_ID", "Date", "Year", "Month"), suffixes = c("_current", "_reference"))
  if (!nrow(p)) stop("The runs have no overlapping months for this catchment.")
  ans <- data.frame(WS_ID = p$WS_ID, Date = p$Date, Year = p$Year, Month = p$Month,
    Area_m2 = p$Area_m2_current,
    Water_yield_mm = p$Water_yield_mm_current - p$Water_yield_mm_reference,
    Baseflow_mm = p$Baseflow_mm_current - p$Baseflow_mm_reference,
    Water_yield_m3 = p$Water_yield_m3_current - p$Water_yield_m3_reference,
    Baseflow_m3 = p$Baseflow_m3_current - p$Baseflow_m3_reference,
    Precipitation_matches = ifelse(is.finite(p$Precipitation_mm_current) & is.finite(p$Precipitation_mm_reference),
      abs(p$Precipitation_mm_current - p$Precipitation_mm_reference) < 1e-8, NA),
    Temperature_matches = ifelse(is.finite(p$Temperature_C_current) & is.finite(p$Temperature_C_reference),
      abs(p$Temperature_C_current - p$Temperature_C_reference) < 1e-8, NA))
  cc <- attr(current, "component_climate"); rc <- attr(reference, "component_climate")
  if (!is.null(cc) && !is.null(rc)) {
    climate <- merge(cc, rc, by = c("WS_ID", "Date"), suffixes = c("_current", "_reference"))
    for (v in c("Precipitation", "Temperature")) {
      name <- paste0(v, "_matches")
      ans[[name]] <- vapply(seq_len(nrow(ans)), function(i) {
        rows <- climate[climate$Date == ans$Date[i], , drop = FALSE]
        a <- rows[[paste0(v, "_current")]]; b <- rows[[paste0(v, "_reference")]]
        # FALSE takes precedence over unknown; never convert missing climate to zero.
        checks <- c(ans[[name]][i], ifelse(is.finite(a) & is.finite(b), abs(a - b) < 1e-8, NA))
        if (any(!checks, na.rm = TRUE)) FALSE else if (anyNA(checks)) NA else TRUE
      }, logical(1))
    }
  }
  current_config <- attr(current,"configuration"); reference_config <- attr(reference,"configuration")
  unknown <- function(x) is.null(x) || !length(x) ||
    if (is.list(x)) any(vapply(x, unknown, logical(1))) else anyNA(x)
  for (field in c("Code","Mode","PET","Parameters","Initialization","Domain","Land_cover","LAI","Imperviousness")) {
    a <- current_config[[field]]; b <- reference_config[[field]]
    ans[[paste0(field,"_status")]] <- if (unknown(a) || unknown(b)) "unknown" else
      if (isTRUE(all.equal(a,b,tolerance=1e-8,check.attributes=FALSE))) "match" else "different"
  }
  ans
}

#' Read reported abstractions without inferring missing months or water sources
#' @param path CSV with WS_ID, Year, Month, Sector and Abstraction_m3.
#' @return Validated records; one record per catchment, sector and month.
rwassi_services_abstractions <- function(path) {
  x <- utils::read.csv(path, colClasses = c(WS_ID = "character", Sector = "character"), check.names = FALSE)
  required <- c("WS_ID", "Year", "Month", "Sector", "Abstraction_m3")
  if (!all(required %in% names(x)) || !nrow(x)) stop("CSV needs WS_ID, Year, Month, Sector and Abstraction_m3.")
  if (anyNA(x[, required]) || any(!nzchar(trimws(x$WS_ID))) || any(!nzchar(trimws(x$Sector)))) stop("Abstraction fields cannot be empty.")
  for (nm in c("Year", "Month", "Abstraction_m3"))
    if (!is.numeric(x[[nm]]) || any(!is.finite(x[[nm]]))) stop(nm, " must contain finite numbers.")
  if (any(x$Year < 1 | x$Year > 9999 | x$Year != floor(x$Year)) || any(!x$Month %in% 1:12) || any(x$Abstraction_m3 < 0))
    stop("Use valid years, months 1–12 and non-negative abstraction volumes.")
  x$WS_ID <- trimws(x$WS_ID); x$Sector <- trimws(x$Sector)
  if (anyDuplicated(x[, c("WS_ID", "Year", "Month", "Sector")])) stop("Duplicate catchment/sector/month. Aggregate abstraction points before uploading.")
  x$Date <- as.Date(sprintf("%04d-%02d-01", x$Year, x$Month))
  x[order(x$WS_ID, x$Sector, x$Date), c(required, "Date")]
}

rwassi_services_ui <- function(id, allow_reference_upload = TRUE) {
  ns <- shiny::NS(id)
  shiny::tabPanel("Ecosystem services",
    shiny::div(class = "rwassi-services",
      shiny::tags$style(shiny::HTML(".rwassi-services .es-note {padding:12px 16px;background:#edf5fa;border-left:4px solid #277ca4;border-radius:8px;margin-bottom:16px;line-height:1.5;} .rwassi-services .es-chart {margin-top:12px;} .rwassi-services .es-status {margin:8px 0;line-height:1.5;} .rwassi-services .input-daterange {display:flex;flex-direction:column;align-items:stretch;gap:4px;} .rwassi-services .input-daterange input {width:100%;border-radius:8px;} .rwassi-services .input-daterange .input-group-addon {border:0;background:transparent;padding:0;}")),
      shiny::sidebarLayout(
        shiny::sidebarPanel(width = 3, class = "setup-panel",
          shiny::tags$h3("Water services"),
          shiny::tags$p(class = "section-note", "Explore a completed Simulation run or a loaded run bundle."),
          shiny::radioButtons(ns("scope"), "Spatial scope", choices = c("Single catchment" = "catchment",
            "Upstream of outlet (including outlet)" = "upstream"), selected = "catchment"),
          shiny::selectInput(ns("catchment"), "Catchment / outlet WS_ID", choices = NULL),
          shiny::fileInput(ns("routing_file"), "Upload routing CSV (FROM, TO)", accept = ".csv"),
          shiny::actionButton(ns("clear_routing"), "Clear uploaded routing"),
          shiny::uiOutput(ns("routing_status")),
          shiny::tags$p(class = "field-note", "For older runs without saved routing. Upload the full network for this run (e.g. the GEE job's spatial/Routing.csv). IDs must match the completed results. This affects this view only; it does not rerun the model. The same fallback is used for references without saved routing."),
          shiny::tags$p(class = "field-note", "Upstream scope uses the completed run's FROM/TO network. Local volumes are summed once; depths are area-weighted. All contributing catchments must have results."),
          shiny::dateRangeInput(ns("dates"), "Accounting period", start = Sys.Date(), end = Sys.Date()),
          shiny::selectInput(ns("months"), "Months for seasonal indicators", choices = stats::setNames(1:12, month.abb), selected = 1:12, multiple = TRUE),
          shiny::tags$p(class = "field-note", "Choose the local dry season if relevant. Seasonal totals are grouped by calendar year."),
          shiny::conditionalPanel("output.has_results === 'true'", ns = ns,
            shiny::downloadButton(ns("export"), "Download indicators (.zip)")),
          shiny::tags$hr(),
          shiny::tags$p(class = "field-note", "Volumes represent locally generated water before withdrawals. Channel travel times and reservoir operations are outside this calculation.")
        ),
        shiny::mainPanel(width = 9,
          shiny::div(class = "content-card",
            shiny::tags$h3("Water-related ecosystem services"),
            shiny::tags$p(class = "section-note", "An additional rWaSSI analysis workflow using completed WaSSI-based simulations. It does not change the core model theory or rerun the model."),
            shiny::div(class = "es-note", "Hydrological indicators support service estimation. A final SEEA EA service flow also needs an ecosystem contribution and identified users or beneficiaries."),
            shiny::fluidRow(
              shiny::column(7, shiny::uiOutput(ns("status")), shiny::uiOutput(ns("kpis"))),
              shiny::column(5, shiny::tags$h4("Catchment overview"),
                leaflet::leafletOutput(ns("overview"), height = "260px"),
                shiny::tags$p(class = "field-note", style = "margin:4px 0;",
                  shiny::tags$span(style = "color:#d97706;", "■ Outlet  "),
                  shiny::tags$span(style = "color:#168579;", "■ Selected  "),
                  shiny::tags$span(style = "color:#6b7280;", "■ Other")),
                shiny::actionLink(ns("zoom_selection"), "Zoom to selection"),
                shiny::uiOutput(ns("map_note")))
            )
          ),
          shiny::tabsetPanel(
            shiny::tabPanel("Hydrological indicators",
              shiny::conditionalPanel("output.has_results === 'true'", ns = ns,
                shiny::div(class = "content-card es-chart",
                  shiny::tags$h4("Monthly water yield and baseflow"),
                  plotly::plotlyOutput(ns("hydrology"), height = "320px"),
                  shiny::tags$h4("Calendar-year indicators"),
                  shiny::textOutput(ns("annual_scope")),
                  shiny::tags$p(class = "field-note", "Partial years are flagged. Mean annual cards use complete years only; incomplete seasons have no seasonal total."),
                  DT::DTOutput(ns("annual"))
                )
              )
            ),
            shiny::tabPanel("Compare runs",
              shiny::div(class = "content-card es-chart",
                shiny::tags$h4("Current run minus reference"),
                if (allow_reference_upload) shiny::tagList(
                  shiny::tags$p(class = "field-note", "A baseline is captured when a baseline run completes or is loaded in this session. For an older baseline, upload its completed run bundle here."),
                  shiny::selectInput(ns("reference_source"), "Reference run", choices = c("Baseline captured in this session" = "baseline", "Uploaded completed run bundle" = "upload")),
                  shiny::fileInput(ns("reference_file"), "Optional reference run (.rds)", accept = ".rds")
                ) else shiny::tags$p(class = "field-note", "Complete a baseline run in this session to compare it with a scenario."),
                shiny::textInput(ns("reference_note"), "Reference description", placeholder = "e.g. existing land cover, or a documented no-vegetation counterfactual"),
                shiny::conditionalPanel("output.has_results === 'true'", ns = ns,
                  shiny::uiOutput(ns("comparison_status")),
                  plotly::plotlyOutput(ns("comparison"), height = "300px"),
                  DT::DTOutput(ns("comparison_annual")),
                  shiny::downloadButton(ns("comparison_export"), "Download paired differences (.csv)")
                )
              )
            ),
            shiny::tabPanel("Water use",
              shiny::div(class = "content-card es-chart",
                shiny::tags$h4("Reported water abstractions"),
                shiny::tags$p("Add monthly abstraction records for the selected catchment(s) and named sectors. Sum multiple abstraction points within each catchment, sector and month before uploading. Upstream scope retains records for every selected contributing catchment."),
                shiny::fileInput(ns("abstraction_file"), "Abstraction records (.csv)", accept = ".csv"),
                shiny::downloadButton(ns("template"), "Download CSV template"),
                shiny::div(class = "es-note", "These are reported water-use flows. Their water source, upstream ecosystem contribution and suitability of water quality need separate evidence before they can represent a water-supply ecosystem service. Missing months are not treated as zero."),
                DT::DTOutput(ns("abstractions"))
              )
            ),
            shiny::tabPanel("SEEA EA interpretation",
              shiny::div(class = "content-card es-chart",
                shiny::tags$h4("What these results support"),
                shiny::tags$ul(
                  shiny::tags$li(shiny::tags$strong("Water supply: "), "link modelled water yield to actual abstractions, water quality and contributing ecosystems."),
                  shiny::tags$li(shiny::tags$strong("Baseline flow maintenance: "), "compare seasonal flow patterns with an explicit counterfactual and identify downstream beneficiaries."),
                  shiny::tags$li(shiny::tags$strong("Peak flow mitigation: "), "requires storm timing and flow routing. The daily calculation based on monthly forcing does not establish flood peaks."),
                  shiny::tags$li(shiny::tags$strong("River flood mitigation: "), "requires floodplain hydraulics, riparian structure and exposed people or assets."),
                  shiny::tags$li(shiny::tags$strong("Water purification and sediment retention: "), "require pollutant or sediment models and observations.")
                ),
                shiny::tags$h4("Accounting choices"),
                shiny::tags$p("For water supply, SEEA EA permits abstracted volume as a proxy when ecosystem contributions cannot be separately recorded. When regulation and purification contributions are recorded directly, record abstraction as an abiotic flow rather than counting the same contribution again as bundled water supply."),
                shiny::tags$p("A management baseline and a no-service counterfactual serve different purposes. SEEA EA uses bare land as the default baseline for water-flow regulation. A condition-account reference represents a separate concept. This tab does not construct or validate a counterfactual."),
                shiny::tags$p("Land-cover results need an explicit mapping to ecosystem types. Soil storage and baseflow are modelled hydrological quantities; they are not automatically separate final services. One soil-parameter set is applied across land-cover classes within each catchment."),
                shiny::tags$h4("Calculations"),
                shiny::tags$p("Water volume (m³) = water depth (mm) × effective catchment area (m²) / 1,000. Annual fluxes are sums. Baseflow fraction = annual baseflow / annual total water yield. Signed run differences use matching catchment-months only; they are scenario comparisons."),
                shiny::tags$p(shiny::tags$a("SEEA EA: Chapter 6 and Table 7.7", href = "https://seea.un.org/sites/seea.un.org/files/documents/EA/seea_ea_f124_web_9dec24.pdf", target = "_blank", rel = "noopener noreferrer")),
                shiny::tags$p(shiny::tags$a("UN biophysical modelling guidelines: sections 6.4.5–6.4.7", href = "https://ecosoc.un.org/sites/default/files/documents/2023/BG-3l-Biophysical-guidelines-E.pdf", target = "_blank", rel = "noopener noreferrer"))
              )
            )
          )
        )
      )
    )
  )
}

rwassi_services_server <- function(id, run, watershed = shiny::reactive(NULL), allow_reference_upload = TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    output$has_results <- shiny::renderText(if (is.null(run())) "false" else "true")
    shiny::outputOptions(output, "has_results", suspendWhenHidden = FALSE)
    baseline <- shiny::reactiveVal(NULL)
    uploaded_reference <- shiny::reactiveVal(NULL)
    reference_error <- shiny::reactiveVal(NULL)
    uploaded_routing <- shiny::reactiveVal(NULL)
    routing_error <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$routing_file, {
      uploaded_routing(NULL); routing_error(NULL)
      tryCatch({
        file <- input$routing_file
        path <- rwassi_uploaded_path(file, session)
        links <- utils::read.csv(path, colClasses = "character", check.names = FALSE)
        if (!all(c("FROM", "TO") %in% names(links)) || !nrow(links))
          stop("Choose a non-empty routing CSV with FROM and TO columns.")
        links <- links[c("FROM", "TO")]
        links[] <- lapply(links, trimws)
        if (anyNA(links) || any(!nzchar(unlist(links))) || anyDuplicated(links$FROM) || any(links$FROM == links$TO))
          stop("Routing must have non-empty IDs, unique FROM links and no self-links.")
        uploaded_routing(list(links = links, name = basename(file$name), md5 = unname(tools::md5sum(path))))
      }, error = function(e) routing_error(rwassi_error_text(e)))
    })
    shiny::observeEvent(input$clear_routing, {
      uploaded_routing(NULL); routing_error(NULL)
    })
    # Attach fallback to a local copy only; completed results/inputs stay unchanged.
    with_routing <- function(r) {
      if (!is.null(rwassi_services_routing(r))) return(r)
      if (!is.null(routing_error())) stop(routing_error())
      upload <- uploaded_routing()
      if (!is.null(upload)) {
        if (!input$catchment %in% c(upload$links$FROM, upload$links$TO))
          stop("The outlet WS_ID is not in the uploaded routing network. Upload the full network matching this run.")
        r$routing <- upload$links
      }
      r
    }
    routing_source <- function(r) {
      if (!is.null(rwassi_services_routing(r))) return("Completed run routing")
      upload <- uploaded_routing()
      if (is.null(upload)) "No routing loaded" else paste0("Uploaded fallback: ", upload$name, " (MD5: ", upload$md5, ")")
    }
    output$routing_status <- shiny::renderUI({
      if (is.null(run())) return(NULL)
      saved <- !is.null(rwassi_services_routing(run()))
      shiny::div(class = "es-status", routing_source(run()),
        if (saved && !is.null(uploaded_routing())) shiny::tags$p("Saved routing takes precedence; the upload is not used for this run."),
        if (!is.null(routing_error())) shiny::tags$p(routing_error()))
    })
    shiny::observeEvent(run(), {
      r <- run()
      uploaded_routing(NULL); routing_error(NULL)
      shiny::req(r)
      x <- r$results$Output_Watershed_monthly
      shiny::req(is.data.frame(x), nrow(x) > 0)
      ids <- unique(as.character(x$WS_ID))
      previous <- shiny::isolate(input$catchment)
      shiny::updateSelectInput(session, "catchment", choices = ids, selected = if (length(previous) == 1L && previous %in% ids) previous else ids[1])
      shiny::updateDateRangeInput(session, "dates", start = min(as.Date(x$Date)), end = max(as.Date(x$Date)))
      if (!isTRUE(r$results$run_is_scenario)) baseline(r)
    })
    shiny::observeEvent(input$reference_file, {
      # RDS files can carry arbitrary R objects, so hosted sessions never read them.
      shiny::req(allow_reference_upload, !rwassi_public_mode())
      uploaded_reference(NULL); reference_error(NULL)
      shiny::updateSelectInput(session, "reference_source", selected = "upload")
      tryCatch({
        b <- readRDS(rwassi_uploaded_path(input$reference_file, session))
        if (!identical(b$format, "rWaSSI_run_bundle") || !identical(b$schema_version, "1.0") || !isTRUE(b$current_run$results$run_complete))
          stop("Choose a completed rWaSSI run bundle (schema 1.0).")
        uploaded_reference(list(results = b$current_run$results, cellinfo = b$current_run$effective_inputs$Cellinfo,
          effective_inputs = b$current_run$effective_inputs,
          routing = b$routing))
      }, error = function(e) reference_error(rwassi_error_text(e)))
    })
    selected_ids <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(run()), "Run a simulation or load a completed run bundle to populate this tab."))
      shiny::req(input$catchment)
      tryCatch(if (identical(input$scope, "upstream")) rwassi_services_upstream(with_routing(run()), input$catchment) else as.character(input$catchment),
        error = function(e) shiny::validate(shiny::need(FALSE, rwassi_error_text(e))))
    })
    map_geometry <- shiny::reactive({
      shiny::req(run(), input$catchment)
      ids <- selected_ids()
      r <- run()
      boundary <- r$results$watershed
      if (is.null(boundary)) boundary <- watershed()
      tryCatch(rwassi_services_map_geometry(boundary,
        unique(as.character(r$results$Output_Watershed_monthly$WS_ID)), ids, input$catchment),
        error = function(e) shiny::validate(shiny::need(FALSE, rwassi_error_text(e))))
    })
    selection_bounds <- function(x) sf::st_bbox(x[x$Role != "Other run catchment", ])
    output$overview <- leaflet::renderLeaflet({
      x <- map_geometry()
      box <- selection_bounds(x)
      colors <- c("Outlet catchment" = "#d97706", "Selected contributing catchment" = "#168579", "Other run catchment" = "#9ca3af")
      leaflet::leaflet(x, options = leaflet::leafletOptions(scrollWheelZoom = FALSE)) |>
        leaflet::addProviderTiles("Esri.WorldGrayCanvas", group = "Light") |>
        leaflet::addProviderTiles("OpenStreetMap", group = "Streets") |>
        leaflet::addPolygons(layerId = ~WS_ID, color = unname(colors[x$Role]),
          weight = ifelse(x$Role == "Outlet catchment", 3, 1), fillColor = unname(colors[x$Role]),
          fillOpacity = ifelse(x$Role == "Other run catchment", 0.08, 0.4),
          label = paste0("WS_ID ", x$WS_ID, " — ", x$Role),
          highlightOptions = leaflet::highlightOptions(weight = 3, bringToFront = TRUE)) |>
        leaflet::addLayersControl(baseGroups = c("Light", "Streets"), options = leaflet::layersControlOptions(collapsed = TRUE)) |>
        leaflet::hideGroup("Streets") |>
        leaflet::fitBounds(as.numeric(box$xmin), as.numeric(box$ymin), as.numeric(box$xmax), as.numeric(box$ymax), options = list(padding = c(12, 12)))
    })
    shiny::observeEvent(input$zoom_selection, {
      box <- selection_bounds(map_geometry())
      leaflet::leafletProxy("overview", session) |>
        leaflet::fitBounds(as.numeric(box$xmin), as.numeric(box$ymin), as.numeric(box$xmax), as.numeric(box$ymax))
    })
    output$map_note <- shiny::renderUI({
      shiny::req(run())
      shiny::tags$div(class = "field-note",
        shiny::tags$p("Outlet = catchment polygon, not an exact pour point."),
        shiny::tags$details(shiny::tags$summary("Map source and CRS"),
          "WGS84 / Web Mercator display; online basemaps. Large boundaries may be simplified for display only.",
          if (is.null(run()$results$watershed)) "Using currently loaded boundaries matched by WS_ID (not saved with this older run)." else "Using boundaries saved with the completed run."))
    })
    monthly <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(run()), "Run a simulation or load a completed run bundle to populate this tab."))
      shiny::req(input$catchment, length(input$dates) == 2)
      # Resolve validation before unique() dispatch can wrap its message.
      ids <- selected_ids()
      tryCatch(rwassi_services_monthly(run(), ids, input$dates),
        error = function(e) shiny::validate(shiny::need(FALSE, rwassi_error_text(e))))
    })
    # Record the chosen mode, not just the count: a headwater's upstream scope
    # can legitimately contain only one catchment.
    annual_scope_columns <- function(x) {
      data.frame(Spatial_scope = if (identical(input$scope, "upstream")) "Upstream including outlet" else "Single catchment",
        Catchment_count = length(selected_ids()), x, check.names = FALSE)
    }
    annual <- shiny::reactive({
      shiny::validate(shiny::need(length(input$months) > 0, "Select months for seasonal indicators."))
      # Resolve Shiny validation before split() can wrap it as a method-selection error.
      x <- monthly()
      annual_scope_columns(rwassi_services_annual(x, input$months))
    })
    differences <- shiny::reactive({
      x <- monthly()
      if (identical(input$reference_source, "upload")) {
        if (!is.null(reference_error())) shiny::validate(shiny::need(FALSE, reference_error()))
        r <- uploaded_reference()
      } else r <- baseline()
      shiny::validate(shiny::need(!is.null(r), "Run a baseline in this session or upload a completed reference run."))
      selected <- selected_ids()
      tryCatch({
        ids <- if (identical(input$scope, "upstream")) rwassi_services_upstream(with_routing(r), input$catchment) else as.character(input$catchment)
        if (!setequal(ids, selected)) stop("The reference run has a different upstream catchment selection.")
        rwassi_services_compare(x, rwassi_services_monthly(r, selected, input$dates))
      },
        error = function(e) shiny::validate(shiny::need(FALSE, rwassi_error_text(e))))
    })
    abstractions <- shiny::reactive({
      shiny::req(input$abstraction_file)
      x <- tryCatch({
        file <- input$abstraction_file
        path <- rwassi_uploaded_path(file, session)
        rwassi_services_abstractions(path)
      },
        error = function(e) shiny::validate(shiny::need(FALSE, rwassi_error_text(e))))
      shiny::req(input$catchment, length(input$dates) == 2)
      x <- x[x$WS_ID %in% selected_ids() & x$Date >= as.Date(input$dates[1]) & x$Date <= as.Date(input$dates[2]), , drop = FALSE]
      shiny::validate(shiny::need(nrow(x) > 0, "No abstraction records match the selected catchment and period."))
      x
    })
    table <- function(x) {
      widget <- DT::datatable(x, rownames = FALSE, options = list(scrollX = TRUE, pageLength = 8))
      cols <- names(x)[vapply(x, is.numeric, logical(1))]
      cols <- setdiff(cols, c("WS_ID", "Year", "Month", "n_months", "Season_months_reported", "Catchment_count"))
      if (length(cols)) widget <- DT::formatRound(widget, cols, digits = 2)
      widget
    }
    output$status <- shiny::renderUI({
      if (is.null(run())) return(shiny::div(class = "es-status", "Run a simulation or load a completed run bundle to populate this tab."))
      x <- monthly()
      r <- run()$results
      shiny::div(class = "es-status", shiny::tags$strong(if (isTRUE(r$run_is_scenario)) "Scenario run" else "Baseline run"),
        paste0(if (identical(input$scope, "upstream")) " · Upstream of outlet " else " · Catchment ", input$catchment,
          " · ", length(selected_ids()), " catchment(s) · ", nrow(x), " months · ",
          formatC(x$Area_m2[1] / 1e6, format = "f", digits = 2, big.mark = ","), " km²"),
        if (identical(input$scope, "upstream")) shiny::tags$details(shiny::tags$summary("Selected WS_IDs"), paste(selected_ids(), collapse = ", ")))
    })
    output$kpis <- shiny::renderUI({
      if (is.null(run())) return(NULL)
      a <- annual(); complete <- a[a$complete_year, , drop = FALSE]
      season <- a[a$complete_season, , drop = FALSE]
      labels <- c("Mean annual water yield", "Mean selected-season baseflow", "Complete calendar years")
      values <- c(if (nrow(complete)) paste0(formatC(mean(complete$Water_yield_m3) / 1e6, format = "f", digits = 2, big.mark = ","), " million m³") else "No complete year",
        if (nrow(season)) paste0(formatC(mean(season$Season_baseflow_m3) / 1e6, format = "f", digits = 2, big.mark = ","), " million m³") else "No complete season", nrow(complete))
      shiny::div(class = "kpi-grid", lapply(seq_along(labels), function(i)
        shiny::div(class = "kpi-card", shiny::div(class = "kpi-label", labels[i]), shiny::div(class = "kpi-value", values[i]))))
    })
    output$hydrology <- plotly::renderPlotly({
      x <- monthly()
      plotly::plot_ly(x, x = ~Date, y = ~Water_yield_m3 / 1e6, type = "scatter", mode = "lines", name = "Total water yield", line = list(color = "#277ca4"),
        hovertemplate = "%{x|%Y-%m}<br>Water yield: %{y:,.2f} million m³<extra></extra>") |>
        plotly::add_trace(y = ~Baseflow_m3 / 1e6, name = "Baseflow", line = list(color = "#379780"),
          hovertemplate = "%{x|%Y-%m}<br>Baseflow: %{y:,.2f} million m³<extra></extra>") |>
        plotly::layout(yaxis = list(title = "Million m³ / month", tickformat = ",.2f"), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.12)) |>
        plotly::config(displaylogo = FALSE)
    })
    output$annual_scope <- shiny::renderText({
      shiny::req(input$catchment)
      ids <- selected_ids()
      if (identical(input$scope, "upstream"))
        paste0("Upstream of outlet ", input$catchment, " — ", length(ids),
          " catchment(s), including the outlet. WS_ID identifies the outlet; volumes sum local contributions and depths are area-weighted.")
      else paste0("Single catchment ", input$catchment, " only — no upstream aggregation.")
    })
    output$annual <- DT::renderDT(table(annual()))
    output$comparison_status <- shiny::renderUI({
      d <- differences()
      checks <- c(d$Precipitation_matches, d$Temperature_matches)
      note <- if (any(!checks, na.rm = TRUE)) "Precipitation or temperature differs: these changes include climate effects." else if (anyNA(checks)) "Climate comparability could not be fully checked." else "Precipitation and temperature match on paired months."
      shiny::div(class = "es-note", paste(nrow(d), "of", nrow(monthly()), "current-run months matched.", note,
        paste(paste(sub("_status$","",names(d)[grepl("_status$",names(d))]),
          unlist(d[1,grepl("_status$",names(d)),drop=FALSE]),sep=": "),collapse="; "),
        "Different settings may define an intended scenario; unknown metadata does not establish compatibility.",
        "Differences show a modelled scenario contrast. They do not by themselves establish an ecosystem-service contribution."))
    })
    output$comparison <- plotly::renderPlotly({
      d <- differences()
      plotly::plot_ly(d, x = ~Date, y = ~Baseflow_m3 / 1e6, type = "bar", name = "Baseflow change", marker = list(color = "#379780"),
        hovertemplate = "%{x|%Y-%m}<br>Baseflow change: %{y:,.2f} million m³<extra></extra>") |>
        plotly::add_trace(y = ~Water_yield_m3 / 1e6, type = "scatter", mode = "lines", name = "Water yield change", line = list(color = "#277ca4"),
          hovertemplate = "%{x|%Y-%m}<br>Water yield change: %{y:,.2f} million m³<extra></extra>") |>
        plotly::layout(yaxis = list(title = "Change, million m³ / month", tickformat = ",.2f", zeroline = TRUE), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.12)) |>
        plotly::config(displaylogo = FALSE)
    })
    output$comparison_annual <- DT::renderDT({
      shiny::validate(shiny::need(length(input$months) > 0, "Select months for seasonal indicators."))
      paired <- differences()
      d <- rwassi_services_annual(paired, input$months)
      # A ratio of signed differences is not a baseflow fraction.
      d$Baseflow_fraction <- NULL
      names(d) <- sub("^(Water_yield|Baseflow|Season_water_yield|Season_baseflow)_", "\\1_change_", names(d))
      table(annual_scope_columns(d))
    })
    output$abstractions <- DT::renderDT(table(abstractions()))
    output$template <- shiny::downloadHandler(filename = "Water_abstractions_template.csv", content = function(file)
      utils::write.csv(data.frame(WS_ID = character(), Year = integer(), Month = integer(), Sector = character(), Abstraction_m3 = numeric()), file, row.names = FALSE))
    output$comparison_export <- shiny::downloadHandler(filename = "Water_flow_paired_differences.csv", content = function(file) {
      d <- differences()
      names(d) <- sub("^(Water_yield|Baseflow)_", "\\1_change_", names(d))
      d$Reference_description <- if (is.null(input$reference_note)) "" else input$reference_note
      d$Spatial_scope <- if (identical(input$scope, "upstream")) "upstream_including_outlet" else "catchment"
      d$Selected_WS_IDs <- paste(selected_ids(), collapse = ";")
      d$Current_run_directory <- run()$results$run_dir
      r <- if (identical(input$reference_source, "upload")) uploaded_reference() else baseline()
      d$Reference_run_directory <- if (is.null(r$results$run_dir)) "" else r$results$run_dir
      d$Current_routing_source <- if (identical(input$scope, "upstream")) routing_source(run()) else "Not used (single catchment)"
      d$Reference_routing_source <- if (identical(input$scope, "upstream")) routing_source(r) else "Not used (single catchment)"
      utils::write.csv(d, file, row.names = FALSE)
    })
    output$export <- shiny::downloadHandler(filename = "Water_service_supporting_indicators.zip", content = function(file) {
      folder <- tempfile("water_services_"); dir.create(folder)
      on.exit(unlink(folder, recursive = TRUE))
      utils::write.csv(monthly(), file.path(folder, "Hydrology_monthly.csv"), row.names = FALSE)
      utils::write.csv(annual(), file.path(folder, "Hydrology_annual.csv"), row.names = FALSE)
      ids <- selected_ids(); cell <- run()$cellinfo
      utils::write.csv(cell[match(ids, as.character(cell$WS_ID)), c("WS_ID", "Area_m2"), drop = FALSE],
        file.path(folder, "Selected_catchments.csv"), row.names = FALSE)
      if (identical(input$scope, "upstream")) {
        upload <- uploaded_routing()
        if (is.null(rwassi_services_routing(run())) && !is.null(upload))
          utils::write.csv(upload$links, file.path(folder, "Routing_uploaded.csv"), row.names = FALSE)
      }
      if (!is.null(input$abstraction_file)) utils::write.csv(abstractions(), file.path(folder, "Reported_abstractions.csv"), row.names = FALSE)
      writeLines(c("rWaSSI: supporting hydrological indicators for SEEA EA water services",
        "Model foundation: established WaSSI theory. Indicator interpretation and export workflow: rWaSSI development using established accounting guidance.",
        paste("Catchment / outlet:", input$catchment),
        paste("Spatial scope:", if (identical(input$scope, "upstream")) "upstream including outlet" else "single catchment"),
        paste("Selected WS_IDs:", paste(selected_ids(), collapse = ", ")),
        paste("Routing source:", if (identical(input$scope, "upstream")) routing_source(run()) else "Not used (single catchment)"),
        paste("Period:", paste(input$dates, collapse = " to ")),
        paste("Season months:", paste(sort(as.integer(input$months)), collapse = ", ")),
        paste("Source run directory:", run()$results$run_dir),
        paste("Scenario run:", isTRUE(run()$results$run_is_scenario)),
        paste("Services module MD5:", unname(tools::md5sum("R/ecosystem_services.R"))),
        "Volume_m3 = depth_mm * effective catchment Area_m2 / 1000.",
        "Upstream volumes sum local catchment contributions once; depths/climate use area-weighted means.",
        "All selected catchments must have the same months; missing results/abstractions are not zero.",
        "Display values use two decimal places; exported numeric values retain full precision.",
        "Annual totals include flagged partial years. KPI annual means use complete calendar years only.",
        "Incomplete selected seasons are NA; cross-year seasons are grouped by calendar year.",
        "These are locally generated water fluxes before withdrawals, without travel-time routing.",
        "Reported abstractions are observations; missing records are not zero.",
        "Water quality, source-to-user connections, ecosystem-type mapping and counterfactual validity are unverified.",
        "Outputs are not final ecosystem-service accounts or monetary values.",
        "SEEA EA: https://seea.un.org/sites/seea.un.org/files/documents/EA/seea_ea_f124_web_9dec24.pdf"), file.path(folder, "README.txt"))
      zip::zipr(file, list.files(folder, full.names = TRUE))
    })
    invisible(list(selected_ids = selected_ids, monthly = monthly, annual = annual, differences = differences, abstractions = abstractions,
      map_geometry = map_geometry))
  })
}
