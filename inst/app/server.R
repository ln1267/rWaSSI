#
# Server logic for the rWaSSI catchment-modelling and analysis platform,
# combining the WaSSI model foundation with rWaSSI research workflows. Run the
# application by clicking 'Run App' above.
#librs<-c("dplyr","sf","zip","lubridate","raster","ggplot2","rgdal","rgeos","cartography","parallel","tidyr","reshape2")
library(dplyr)
library(sf)
library(zip)
library(lubridate)
library(raster)
library(ggplot2)
library(plotly)
library(cartography)
library(parallel)
library(tidyr)
library(reshape2)
library(leaflet)
library(hydroGOF)
library(hydromad)
library(shinyFiles)
library(hydroTSM)
# library(tidyr)
# library(tidyr)
library(shiny)
library(leaflet)
library(leaflet.extras)
library(shinythemes)
library(shinyFiles)

# Define server logic required to draw a histogram
function(input, output,session) {
  public_mode <- rwassi_public_mode()
  options(shiny.maxRequestSize = (if (public_mode) rwassi_public_limits()$max_upload_mb else 100) * 1024^2)
  if (public_mode) {
    # testServer() mock sessions have no upload registry and make no uploads.
    if (!inherits(session, "MockShinySession") && is.null(rwassi_upload_registry(session))) {
      stop("Public uploads are unavailable with Shiny ", utils::packageVersion("shiny"),
           ": its session upload registry has changed. Use the Shiny version in the deployment manifest.")
    }
    session_root <- tempfile("rwassi-session-")
    if (!dir.create(session_root, mode = "0700")) stop("Could not create session storage.")
    session$userData$rwassi_runtime_root <- session_root
    session$onSessionEnded(function() unlink(session_root, recursive = TRUE))
  } else {
    dir.create(rwassi_runtime_root(), recursive = TRUE, showWarnings = FALSE)
    shiny::addResourcePath("runtime_outputs", normalizePath(rwassi_runtime_root(), winslash = "/"))
  }

  # Define the info printing
  gee_startup <- reactiveVal(NULL)
  gee_url <- reactiveVal("http://127.0.0.1:8008")
  gee_rasters <- reactiveVal(NULL)
  gee_manifest <- reactiveVal(NULL)
  imported_routing <- reactiveVal(NULL)
  gee_import_status <- reactiveVal("")
  output$geeImportStatus <- renderText(gee_import_status())
  gee_status <- reactiveVal("Python environment and Earth Engine authentication must be configured once on this computer.")
  output$geeExtractorStatus <- renderText(gee_status())
  observeEvent(input$startGeeExtractor, {
    req(!public_mode)
    if (!is.null(gee_startup())) return()
    tryCatch({
      gee_startup(rwassi_start_gee(rwassi_app_root))
      gee_status("Starting GEE extractor services…")
    }, error = function(e) gee_status(rwassi_error_text(e)))
  })
  observe({
    startup <- gee_startup()
    if (is.null(startup)) return()
    invalidateLater(500, session)
    if (!file.exists(startup$result)) {
      if (as.numeric(difftime(Sys.time(), startup$started_at, units = "secs")) > 45) {
        gee_startup(NULL)
        gee_status(paste("GEE startup did not finish. Check", startup$log))
      }
      return()
    }
    result <- jsonlite::fromJSON(startup$result)
    gee_startup(NULL)
    gee_status(result$message)
    if (identical(result$status, "ready")) {
      gee_url(result$url)
      map_url <- paste0(result$url, "/?v=resume-1")
      showModal(modalDialog(title = "GEE upstream extractor", size = "l", easyClose = TRUE,
        tags$p(tags$a("Open map in a new tab", href = map_url, target = "_blank", rel = "noopener")),
        tags$iframe(src = map_url, title = "GEE upstream catchment map",
          style = "width:100%;height:70vh;border:0;"), footer = modalButton("Close")))
    }
  })
  inforprint<-reactiveValues(reading=NULL,
                            processing="Data process log:",
                            plotting="Plotting log: ",
                            simulating="Simulationg log: ",
                            simulplotting="Plotting log: ",
                            validating="Process log: ",
                            calibrating="Process log: ",
                            sensitivity="Process log: ",
                            plottingresult="Plotting log: ")
  val_compare_state <- reactiveValues(
    run_dir = "",
    html_path_monthly = "",
    html_href_monthly = "",
    csv_path_monthly = "",
    html_path_annual = "",
    html_href_annual = "",
    csv_path_annual = "",
    annual_year_type = "Calendar Year"
  )
  validation_cal_input <- reactiveVal(NULL)
  sensitivity_state <- reactiveValues(
    run_dir = "",
    ranking = NULL,
    metrics = NULL,
    diagnostics = NULL,
    status = "Run sensitivity to generate parameter screening results."
  )
  calibration_run_dir <- reactiveVal("")
  cal_metrics_matrix_state <- reactiveVal(data.frame(
    Period = character(0),
    N = integer(0),
    KGE = numeric(0),
    NSE = numeric(0),
    RMSE = numeric(0),
    PBIAS = numeric(0),
    stringsAsFactors = FALSE
  ))
  plot_input_preview_state <- reactiveValues(
    data = NULL,
    note = "Click 'Update chart' to load a data preview.",
    dataset = "",
    mode = ""
  )
  map_render_state <- reactiveValues(
    rendered_at = "",
    status = "Render a map to populate diagnostics and export files.",
    data_mode = "current",
    data_mode_label = "Current run",
    variable = "",
    variable_column = "",
    unit = "",
    map_sf = NULL,
    leaflet_sf = NULL,
    class_table = NULL,
    data_table = NULL,
    breaks = NULL,
    palette = "auto",
    palette_colors = NULL,
    break_method = "equal",
    bins = 6L,
    opacity = 0.8,
    lc_df = NULL,
    lc_plot_kind = "",
    lc_note = "Land-cover summary is not available yet.",
    export_dir = ""
  )
  # Messages feed the on-screen logs and the exported run logs.
  f_addinfo<-function(tab,content=NULL){
    inforprint[[tab]]<<-paste(inforprint[[tab]],rwassi_public_text(content),sep="\n")
  }

  f_report_error <- function(tab, context, e) {
    msg <- paste0("ERROR [", context, "]: ", rwassi_error_text(e))
    f_addinfo(tab, msg)
    failing_call <- conditionCall(e)
    if (!is.null(failing_call)) f_addinfo(tab, paste("Failing call:", paste(deparse(failing_call), collapse = " ")))
    showNotification(msg, type = "error", duration = NULL, closeButton = TRUE)
    # The host's log keeps real paths for diagnosis; visitors see the rewritten text.
    message("ERROR [", context, "]: ", conditionMessage(e))
  }

  f_safe_event <- function(tab, context, expr) {
    tryCatch(
      expr,
      error = function(e) {
        f_report_error(tab, context, e)
        if (identical(tab, "plotting")) {
          output$Plotinput <- renderPlotly({ f_message_plot(rwassi_error_text(e), "Input plot error") })
        }
        # Replace "Running sensitivity ..." so a failed run does not look hung.
        if (identical(tab, "sensitivity")) {
          sensitivity_state$status <- paste("Sensitivity failed:", rwassi_error_text(e))
        }
        NULL
      }
    )
  }

  f_load_watershed <- function(path, tab = "processing") {
    if (is.null(path) || !nzchar(path)) stop("Watershed file path is empty.")
    if (!file.exists(path)) stop(paste0("Watershed file does not exist: ", path))

    ext <- tolower(tools::file_ext(path))
    if (ext == "gml") {
      gml_base <- tools::file_path_sans_ext(path)
      xsd_path <- paste0(gml_base, ".xsd")
      if (!file.exists(xsd_path)) {
        f_addinfo(
          tab,
          "Note: .gml often needs a companion .xsd in the same folder. If load fails, use 'Choose watershed file' or convert to .gpkg."
        )
      }
    }

    ws <- f_read_Watershed(path)
    if (!inherits(ws, "sf") || nrow(ws) < 1) stop("Watershed file loaded but has no features.")
    rwassi_check_public_watersheds(nrow(ws))
    if (anyNA(ws$WS_ID) || anyDuplicated(ws$WS_ID)) stop("Catchments require valid unique WS_ID values.")
    display_ws <- f_leaflet_display_sf(ws)
    WatershedShp <<- ws
    WatershedLeafletShp <<- display_ws
    map_geometry_version(isolate(map_geometry_version()) + 1L)
    inputfnames$Basin <- path
    invisible(ws)
  }

  f_update_sim_date_range <- function() {
    if (!"Climate" %in% names(data_input)) return()
    if (!"Year" %in% names(data_input[["Climate"]])) return()
    yrange_climate <- range(data_input[["Climate"]]$Year, na.rm = TRUE)
    if (any(!is.finite(yrange_climate))) return()
    updateDateRangeInput(
      session,
      "dateSimulation",
      label = "Simulation period (requires 12 preceding forcing months)",
      start = paste(yrange_climate[1] + 1L, "-01-01", sep = ""),
      end = paste(yrange_climate[2], "-12-31", sep = "")
    )
  }

  f_update_sensitivity_date_range <- function() {
    if (!"Climate" %in% names(data_input)) return()
    if (!"Year" %in% names(data_input[["Climate"]])) return()
    yrange_climate <- range(data_input[["Climate"]]$Year, na.rm = TRUE)
    if (any(!is.finite(yrange_climate))) return()
    updateDateRangeInput(
      session,
      "sensDateRange",
      start = paste(yrange_climate[1], "-01-01", sep = ""),
      end = paste(yrange_climate[2], "-12-31", sep = "")
    )
  }

  has_shinywidgets <- requireNamespace("shinyWidgets", quietly = TRUE)

  f_split_csv <- function(x) {
    if (is.null(x)) return(character(0))
    x <- trimws(as.character(x))
    if (!nzchar(x)) return(character(0))
    vals <- trimws(unlist(strsplit(x, ",")))
    vals[nzchar(vals)]
  }

  f_soil_scenario_keys <- function() {
    c("uztwm", "uzfwm", "uzk", "zperc", "rexp", "lztwm", "lzfsm", "lzfpm", "lzsk", "lzpk", "pfree")
  }

  f_soil_sacramento_ranges <- function() {
    list(
      uztwm = c(1, 150),
      uzfwm = c(1, 150),
      uzk = c(0.1, 0.5),
      zperc = c(1, 250),
      rexp = c(0, 5),
      lztwm = c(1, 500),
      lzfsm = c(1, 1000),
      lzfpm = c(1, 1000),
      lzsk = c(0.01, 0.25),
      lzpk = c(0.0001, 0.25),
      pfree = c(0, 0.6)
    )
  }

  f_soil_param_pct_map <- function(params = NULL) {
    keys <- f_soil_scenario_keys()
    vals <- vapply(keys, function(sk) {
      nm <- paste0("soil_", sk, "_pct")
      vv <- if (!is.null(params) && !is.null(params[[nm]])) params[[nm]] else 0
      vv <- suppressWarnings(as.numeric(vv))
      if (length(vv) < 1 || is.na(vv[1])) 0 else vv[1]
    }, numeric(1))
    names(vals) <- keys
    vals
  }

  f_soil_param_change_strings <- function(params = NULL, applied_only = FALSE) {
    enabled <- if (!is.null(params) && !is.null(params$soil_enabled)) isTRUE(params$soil_enabled) else FALSE
    if (applied_only && !enabled) return(character(0))
    pct_map <- f_soil_param_pct_map(params)
    changed <- names(pct_map)[is.finite(pct_map) & abs(pct_map) > 1e-9]
    if (length(changed) < 1) return(character(0))
    vapply(changed, function(sk) paste0(sk, "=", sprintf("%+.1f", pct_map[[sk]]), "%"), character(1))
  }

  f_get_lc_columns <- function(df) {
    if (is.null(df) || ncol(df) < 1) return(character(0))
    grep("^(Lc_|IGBP_[0-9]+_|Source_)", names(df), value = TRUE)
  }

  f_update_picker_input <- function(input_id, choices, selected = NULL) {
    choice_labels <- names(choices)
    choices <- as.character(choices)
    if (!is.null(choice_labels)) names(choices) <- choice_labels
    choices <- choices[!duplicated(choices) & nzchar(choices)]
    selected <- as.character(selected)
    selected <- selected[selected %in% choices]
    if (has_shinywidgets) {
      shinyWidgets::updatePickerInput(session, input_id, choices = choices, selected = selected)
    } else {
      updateSelectizeInput(session, input_id, choices = choices, selected = selected, server = TRUE)
    }
  }

  f_update_mode_input <- function(input_id, selected) {
    if (has_shinywidgets) {
      shinyWidgets::updateRadioGroupButtons(session, input_id, selected = selected)
    } else {
      updateRadioButtons(session, input_id, selected = selected)
    }
  }

  f_update_switch_input <- function(input_id, value) {
    if (has_shinywidgets) {
      shinyWidgets::updateSwitchInput(session, input_id, value = value)
    } else {
      updateCheckboxInput(session, input_id, value = value)
    }
  }

  f_get_dataset_ws_choices <- function(dataset_name = input$daname2plot) {
    ds <- if (is.null(dataset_name)) "" else as.character(dataset_name)[1]
    ws <- character(0)
    if (nzchar(ds) && ds %in% names(data_input) && is.data.frame(data_input[[ds]]) && "WS_ID" %in% names(data_input[[ds]])) {
      ws <- as.character(data_input[[ds]]$WS_ID)
    }
    if (length(ws) < 1 && "Cellinfo" %in% names(data_input) && is.data.frame(data_input[["Cellinfo"]]) && "WS_ID" %in% names(data_input[["Cellinfo"]])) {
      ws <- as.character(data_input[["Cellinfo"]]$WS_ID)
    }
    ws <- sort(unique(ws[nzchar(ws)]))
    ws
  }

  f_get_soil_ws_choices <- function() {
    ws <- character(0)
    if (!is.null(data_input[["Soilinfo"]]) &&
        is.data.frame(data_input[["Soilinfo"]]) &&
        "WS_ID" %in% names(data_input[["Soilinfo"]])) {
      ws <- as.character(data_input[["Soilinfo"]][["WS_ID"]])
    }
    ws <- sort(unique(ws[nzchar(ws)]))
    ws
  }

  f_update_calibration_and_sensitivity_ws_choices <- function() {
    ws_choices <- f_get_soil_ws_choices()
    sel_cal <- isolate(input$Input_CalWSID)
    sel_sens <- isolate(input$Input_SensWSID)
    if (length(sel_cal) < 1 || is.null(sel_cal) || !as.character(sel_cal)[1] %in% ws_choices) {
      sel_cal <- if (length(ws_choices) > 0) ws_choices[1] else character(0)
    }
    if (length(sel_sens) < 1 || is.null(sel_sens) || !as.character(sel_sens)[1] %in% ws_choices) {
      sel_sens <- if (length(ws_choices) > 0) ws_choices[1] else character(0)
    }
    updateSelectizeInput(session, "Input_CalWSID", choices = ws_choices, selected = sel_cal, server = TRUE)
    updateSelectizeInput(session, "Input_SensWSID", choices = ws_choices, selected = sel_sens, server = TRUE)
  }

  f_metric_value <- function(metric, obs, sim) {
    metric <- toupper(trimws(as.character(metric)[1]))
    ok <- !is.na(obs) & !is.na(sim)
    if (sum(ok) < 2) return(NA_real_)
    oo <- suppressWarnings(as.numeric(obs[ok]))
    ss <- suppressWarnings(as.numeric(sim[ok]))
    if (metric == "KGE") return(f_KGE(oo, ss))
    if (metric == "NSE") return(f_NSE(oo, ss))
    if (metric == "RMSE") return(f_RMSE(oo, ss))
    if (metric == "PBIAS") return(f_Pbias(oo, ss))
    NA_real_
  }

  f_metric_score <- function(metric, value) {
    metric <- toupper(trimws(as.character(metric)[1]))
    vv <- suppressWarnings(as.numeric(value)[1])
    if (!is.finite(vv)) return(-Inf)
    if (metric == "RMSE") return(-vv)
    if (metric == "PBIAS") return(-abs(vv))
    vv
  }

  f_get_lai_pet_columns <- function(dataset_name) {
    if (is.null(dataset_name) || !dataset_name %in% c("LAI", "PET")) return(character(0))
    if (!dataset_name %in% names(data_input)) return(character(0))
    setdiff(names(data_input[[dataset_name]]), c("WS_ID", "Year", "Month"))
  }

  f_get_plot_variable_choices <- function(dataset_name = input$daname2plot) {
    ds <- if (is.null(dataset_name)) "" else as.character(dataset_name)[1]
    if (!nzchar(ds)) return(character(0))
    if (ds %in% c("LAI", "PET")) return(f_get_lai_pet_columns(ds))
    if (ds == "Climate") return(c("Ppt_mm", "Tavg_C"))
    if (!ds %in% names(data_input) || !is.data.frame(data_input[[ds]])) return(character(0))
    setdiff(names(data_input[[ds]]), c("WS_ID", "Year", "Month", "Date"))
  }

  f_update_plot_ws_choices <- function(dataset_name = input$daname2plot) {
    ws_choices <- f_get_dataset_ws_choices(dataset_name)
    selected_ws <- isolate(input$plotWsPicker)
    if (is.null(selected_ws) || length(selected_ws) < 1) selected_ws <- head(ws_choices, 1L)
    selected_ws <- as.character(selected_ws)
    selected_ws <- selected_ws[selected_ws %in% ws_choices]
    if (!length(selected_ws)) selected_ws <- head(ws_choices, 1L)
    f_update_picker_input("plotWsPicker", ws_choices, selected_ws)
    updateTextInput(session, "plotWatershedID", value = paste(selected_ws, collapse = ","))
  }

  f_update_plotvar_choices <- function(dataset_name = input$daname2plot) {
    ds <- if (is.null(dataset_name)) "" else as.character(dataset_name)[1]
    choices <- f_get_plot_variable_choices(ds)
    selected <- isolate(input$plotVarPicker)
    if (is.null(selected) || length(selected) < 1) selected <- isolate(input$plotvar)
    if (is.null(selected)) selected <- character(0)
    selected <- as.character(selected)
    selected <- selected[selected %in% choices]
    if (!length(selected)) selected <- head(choices, if (ds == "Climate") 2L else 3L)
    labelled_choices <- if (ds %in% c("LAI", "PET")) setNames(choices, rwassi_landcover_labels(choices)) else choices
    f_update_picker_input("plotVarPicker", labelled_choices, selected)
    updateSelectizeInput(session, "plotvar", choices = choices, selected = selected, server = FALSE)
  }

  f_update_scenario_lc_choices <- function() {
    lc_cols <- if ("Cellinfo" %in% names(data_input)) f_get_lc_columns(data_input[["Cellinfo"]]) else character(0)
    selected_from <- isolate(input$scenarioFromLC)
    selected_to <- isolate(input$scenarioToLC)
    if (is.null(selected_from) || !selected_from %in% lc_cols) {
      selected_from <- if (length(lc_cols) > 0) lc_cols[1] else character(0)
    }
    if (is.null(selected_to) || !selected_to %in% lc_cols) {
      remaining <- setdiff(lc_cols, selected_from)
      selected_to <- if (length(remaining) > 0) remaining[1] else selected_from
    }
    updateSelectizeInput(session, "scenarioFromLC", choices = lc_cols, selected = selected_from, server = TRUE)
    updateSelectizeInput(session, "scenarioToLC", choices = lc_cols, selected = selected_to, server = TRUE)
    ws_choices <- f_get_dataset_ws_choices("Cellinfo")
    selected_ws <- intersect(as.character(isolate(input$scenarioWsIds)), ws_choices)
    updateSelectizeInput(session, "scenarioWsIds", choices = ws_choices, selected = selected_ws, server = TRUE)
  }

  f_update_dynamic_input_choices <- function(dataset_name = input$daname2plot) {
    f_update_plot_ws_choices(dataset_name)
    f_update_plotvar_choices(dataset_name)
    tab <- if (length(dataset_name)) data_input[[dataset_name]] else NULL
    if (is.data.frame(tab) && "Year" %in% names(tab)) {
      yr <- range(tab$Year, na.rm = TRUE)
      current <- isolate(input$plotyrrange)
      selected <- if (length(current) == 2) c(max(yr[1], current[1]), min(yr[2], current[2])) else yr
      if (selected[1] > selected[2]) selected <- yr
      updateSliderInput(session, "plotyrrange", min = yr[1], max = yr[2], value = selected)
    }
    f_update_scenario_lc_choices()
    f_update_calibration_and_sensitivity_ws_choices()
  }

  f_message_plot <- function(msg, title = "Status") {
    plotly::plot_ly(type = "scatter", mode = "text", x = 0, y = 0, text = msg, showlegend = FALSE) |>
      plotly::layout(
        title = list(text = title),
        xaxis = list(visible = FALSE, zeroline = FALSE, showgrid = FALSE),
        yaxis = list(visible = FALSE, zeroline = FALSE, showgrid = FALSE)
      )
  }

  f_set_plot_input_preview <- function(df = NULL, note = "", dataset = "", mode = "") {
    plot_input_preview_state$chart_caption <- NULL
    plot_input_preview_state$data <- if (is.data.frame(df) && nrow(df) > 0) df else NULL
    note <- as.character(note)[1]
    if (!nzchar(note)) {
      note <- if (!is.null(plot_input_preview_state$data)) {
        paste0("Preview ready: ", nrow(plot_input_preview_state$data), " rows.")
      } else {
        "No preview rows are available."
      }
    }
    plot_input_preview_state$note <- note
    plot_input_preview_state$dataset <- as.character(dataset)[1]
    plot_input_preview_state$mode <- as.character(mode)[1]
  }

  f_message_leaflet <- function(msg) {
    leaflet() |>
      addTiles() |>
      addControl(
        html = paste0(
          "<div style='background:rgba(255,255,255,0.95);padding:8px 10px;border:1px solid #d9e3ef;border-radius:8px;max-width:280px;'>",
          msg,
          "</div>"
        ),
        position = "topright"
      )
  }

  f_map_variable_columns <- function() {
    c("P" = "prcp", "LAI" = "LAI", "T" = "temp", "Q" = "WaYldTot", "ET" = "aetTot", "Flow" = "flwTot", "AccFlow" = "accFlw", "GEP" = "GEP")
  }

  f_map_variable_units <- function() {
    c(
      "P" = "Precipitation (mm/yr)",
      "LAI" = "Leaf area index",
      "T" = "Temperature (C)",
      "Q" = "Water yield (mm/yr)",
      "ET" = "Evapotranspiration (mm/yr)",
      "Flow" = "Water supply (Million m3/yr)",
      "AccFlow" = "Accumulated water supply (Million m3/yr)",
      "GEP" = "Gross ecosystem productivity (g C m2)"
    )
  }

  f_map_data_mode_info <- function(mode_key = NULL) {
    mode_key <- if (is.null(mode_key) || !nzchar(mode_key)) as.character(input$mapDataMode)[1] else as.character(mode_key)[1]
    if (!mode_key %in% c("current", "diff")) mode_key <- "current"
    list(
      key = mode_key,
      label = ifelse(mode_key == "diff", "Scenario - Baseline (diff)", "Current run")
    )
  }

  f_map_palette_colors <- function(palette_key = "auto", n_bins = 6, var_key = "Q", data_mode = "current") {
    palette_key <- if (is.null(palette_key) || !nzchar(palette_key)) "auto" else as.character(palette_key)[1]
    if (!palette_key %in% c("auto", "blue_teal", "earth", "viridis", "spectral")) palette_key <- "auto"
    n_bins <- suppressWarnings(as.integer(n_bins))
    if (!is.finite(n_bins) || n_bins < 1) n_bins <- 1L

    auto_key <- if (identical(data_mode, "diff")) {
      "spectral"
    } else if (var_key %in% c("P", "ET", "Q", "Flow", "AccFlow", "GEP")) {
      "blue_teal"
    } else if (var_key %in% c("T")) {
      "spectral"
    } else {
      "earth"
    }
    if (palette_key == "auto") palette_key <- auto_key

    anchors <- switch(
      palette_key,
      blue_teal = c("#f7fbff", "#6baed6", "#08519c"),
      earth = c("#f4e3c1", "#c4975a", "#3f7f4c"),
      viridis = c("#440154", "#2a788e", "#7ad151", "#fde725"),
      spectral = c("#2166ac", "#f7f7f7", "#b2182b"),
      c("#f7fbff", "#6baed6", "#08519c")
    )
    grDevices::colorRampPalette(anchors)(n_bins)
  }

  f_landcover_colors <- function(n) {
    n <- max(1L, as.integer(n))
    set1 <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999")
    if (n <= length(set1)) return(set1[seq_len(n)])
    grDevices::hcl(h = seq(15, 375, length.out = n + 1L)[-1L], c = 85, l = 60)
  }

  # Large watershed files can contain millions of vertices, which stalls the
  # browser when Leaflet serialises every boundary. Simplify only the displayed
  # geometry; map values, tables and downloadable results retain full geometry.
  f_leaflet_display_sf <- function(x, max_vertices = 100000L) {
    if (is.null(x) || !inherits(x, "sf") || nrow(x) < 1) return(x)
    vertex_count <- tryCatch(nrow(sf::st_coordinates(x)), error = function(e) NA_integer_)
    out <- x
    if (is.finite(vertex_count) && vertex_count > max_vertices) {
      bb <- sf::st_bbox(out)
      tolerance <- max(abs(bb$xmax - bb$xmin), abs(bb$ymax - bb$ymin)) / 10000
      for (i in seq_len(4L)) {
        out <- sf::st_simplify(x, dTolerance = tolerance, preserveTopology = TRUE)
        n_out <- tryCatch(nrow(sf::st_coordinates(out)), error = function(e) NA_integer_)
        if (!is.finite(n_out) || n_out <= max_vertices) break
        tolerance <- tolerance * 2
      }
    }
    sf::st_transform(out, 4326)
  }

  f_build_map_readiness <- function() {
    map_geometry_version()
    mode_info <- f_map_data_mode_info()
    if (is.null(WatershedShp) || !inherits(WatershedShp, "sf") || nrow(WatershedShp) < 1) {
      return(list(
        status = "Blocked",
        headline = "Upload a watershed geometry in Result mapping before plotting.",
        detail = "Accepted formats are .geojson, .gpkg or .gml."
      ))
    }
    if (is.null(resultOutput$Output_Watershed_avg) || !is.data.frame(resultOutput$Output_Watershed_avg) || nrow(resultOutput$Output_Watershed_avg) < 1) {
      return(list(
        status = "Blocked",
        headline = "Run simulation first to generate watershed-average outputs for mapping.",
        detail = "No current-run watershed average output is available."
      ))
    }
    if (identical(mode_info$key, "diff")) {
      if (!isTRUE(resultOutput[["run_is_scenario"]])) {
        return(list(
          status = "Blocked",
          headline = "Diff mode requires the current run to be a scenario run.",
          detail = "Run a baseline simulation, then run scenario mode and re-plot."
        ))
      }
      if (is.null(resultOutput_baseline) ||
          is.null(resultOutput_baseline$Output_Watershed_avg) ||
          !is.data.frame(resultOutput_baseline$Output_Watershed_avg) ||
          nrow(resultOutput_baseline$Output_Watershed_avg) < 1) {
        return(list(
          status = "Blocked",
          headline = "No baseline watershed-average cache is available for diff mode.",
          detail = "Run a baseline simulation first in this session."
        ))
      }
    }
    list(
      status = "Ready",
      headline = "Result mapping inputs are ready.",
      detail = paste0("Mode: ", mode_info$label)
    )
  }

  f_build_map_dataset <- function(var_key = "Q", data_mode = "current") {
    vars_sel <- f_map_variable_columns()
    var_col <- vars_sel[[var_key]]
    if (is.null(var_col) || !nzchar(var_col)) {
      return(list(ok = FALSE, error = paste0("Unsupported map variable: ", var_key)))
    }

    mode_info <- f_map_data_mode_info(data_mode)
    ws_sf <- WatershedShp
    if (is.null(ws_sf) || !inherits(ws_sf, "sf") || nrow(ws_sf) < 1) {
      return(list(ok = FALSE, error = "Watershed geometry is missing. Upload it in Result mapping."))
    }
    if (!"WS_ID" %in% names(ws_sf)) {
      return(list(ok = FALSE, error = "Watershed geometry does not contain WS_ID."))
    }

    cur_avg <- resultOutput$Output_Watershed_avg
    if (is.null(cur_avg) || !is.data.frame(cur_avg) || nrow(cur_avg) < 1) {
      return(list(ok = FALSE, error = "Current run watershed-average output is missing. Run simulation first."))
    }
    if (!"WS_ID" %in% names(cur_avg)) {
      return(list(ok = FALSE, error = "Current run watershed-average output is missing WS_ID."))
    }
    if (!var_col %in% names(cur_avg)) {
      return(list(ok = FALSE, error = paste0("Variable ", var_key, " (", var_col, ") is unavailable in current run output.")))
    }

    ws_sf <- ws_sf |>
      mutate(WS_ID = as.character(WS_ID))
    cur_df <- cur_avg |>
      mutate(WS_ID = as.character(WS_ID))

    if (identical(mode_info$key, "diff")) {
      base_avg <- if (!is.null(resultOutput_baseline)) resultOutput_baseline$Output_Watershed_avg else NULL
      if (is.null(base_avg) || !is.data.frame(base_avg) || nrow(base_avg) < 1) {
        return(list(ok = FALSE, error = "Baseline watershed-average output is missing for diff mode."))
      }
      if (!all(c("WS_ID", var_col) %in% names(base_avg))) {
        return(list(ok = FALSE, error = paste0("Baseline output is missing required column(s): WS_ID and/or ", var_col, ".")))
      }
      base_df <- base_avg |>
        mutate(WS_ID = as.character(WS_ID))
      map_df <- inner_join(
        cur_df |>
          transmute(
            WS_ID = as.character(WS_ID),
            scenario_value = suppressWarnings(as.numeric(.data[[var_col]]))
          ),
        base_df |>
          transmute(
            WS_ID = as.character(WS_ID),
            baseline_value = suppressWarnings(as.numeric(.data[[var_col]]))
          ),
        by = "WS_ID"
      ) |>
        mutate(map_value = scenario_value - baseline_value)
      if (nrow(map_df) < 1) {
        return(list(ok = FALSE, error = "No overlapping WS_ID values found between scenario and baseline outputs."))
      }
    } else {
      map_df <- cur_df |>
        transmute(
          WS_ID = as.character(WS_ID),
          scenario_value = suppressWarnings(as.numeric(.data[[var_col]])),
          baseline_value = NA_real_,
          map_value = scenario_value
        )
    }

    map_sf <- ws_sf |>
      inner_join(map_df, by = "WS_ID")
    if (!inherits(map_sf, "sf") || nrow(map_sf) < 1) {
      return(list(ok = FALSE, error = "No matching WS_ID records between watershed geometry and map output data."))
    }

    list(
      ok = TRUE,
      mode = mode_info$key,
      mode_label = mode_info$label,
      var_col = var_col,
      map_df = map_df,
      map_sf = map_sf
    )
  }

  f_build_map_classes <- function(values, method = "equal", bins = 6, var_key = "Q", palette_choice = "auto", data_mode = "current") {
    vals <- suppressWarnings(as.numeric(values))
    vals[!is.finite(vals)] <- NA_real_
    valid_vals <- vals[is.finite(vals)]
    if (length(valid_vals) < 1) {
      return(list(ok = FALSE, error = "No valid numeric values are available for classing."))
    }

    bins <- suppressWarnings(as.integer(bins))
    if (!is.finite(bins) || bins < 2) bins <- 6L
    bins <- min(max(bins, 2L), 12L)
    method <- if (is.null(method) || !nzchar(method)) "equal" else as.character(method)[1]

    bks <- NULL
    if (length(unique(valid_vals)) > 1) {
      if (identical(method, "equal")) {
        bks <- seq(min(valid_vals), max(valid_vals), length.out = bins + 1L)
      } else if (identical(method, "quantile")) {
        bks <- stats::quantile(valid_vals, probs = seq(0, 1, length.out = bins + 1L), names = FALSE, na.rm = TRUE)
      } else {
        # Fisher-Jenks and related classInt methods can block Shiny for minutes
        # on large vectors. A deterministic quantile sample preserves the full
        # range while bounding classification work.
        break_values <- valid_vals
        if (length(break_values) > 500L) {
          break_values <- stats::quantile(
            break_values,
            probs = seq(0, 1, length.out = 500L),
            names = FALSE,
            na.rm = TRUE
          )
        }
        bks <- tryCatch(
          getBreaks(v = break_values, nclass = bins, method = method),
          error = function(e) NULL
        )
      }
    }
    if (is.null(bks) || length(unique(as.numeric(bks))) < 2) {
      bks <- pretty(range(valid_vals, na.rm = TRUE), n = bins)
    }
    bks <- sort(unique(as.numeric(bks)))
    if (length(bks) < 2) {
      eps <- max(abs(valid_vals[1]) * 0.01, 1e-6)
      bks <- c(valid_vals[1] - eps, valid_vals[1] + eps)
    }
    n_classes <- length(bks) - 1L
    if (n_classes < 1) {
      return(list(ok = FALSE, error = "Could not build valid class breaks."))
    }

    colors <- f_map_palette_colors(
      palette_key = palette_choice,
      n_bins = n_classes,
      var_key = var_key,
      data_mode = data_mode
    )

    labels <- vapply(seq_len(n_classes), function(i) {
      lo <- bks[i]
      hi <- bks[i + 1]
      paste0(rwassi_number_label(lo), " to ", rwassi_number_label(hi))
    }, character(1))
    # Rounded display boundaries can coincide for low-range variables. Keep
    # factor and legend labels unique without exposing more decimal places.
    if (anyDuplicated(labels)) {
      labels <- paste0(labels, " (class ", seq_along(labels), ")")
    }

    classes <- cut(vals, breaks = bks, include.lowest = TRUE, right = TRUE, labels = labels)
    class_factor <- factor(classes, levels = labels, ordered = TRUE)
    class_counts <- vapply(labels, function(lbl) sum(as.character(class_factor) == lbl, na.rm = TRUE), integer(1))
    class_table <- data.frame(
      class_index = seq_len(n_classes),
      lower = bks[seq_len(n_classes)],
      upper = bks[seq_len(n_classes) + 1],
      class_label = labels,
      count = class_counts,
      stringsAsFactors = FALSE
    )

    list(
      ok = TRUE,
      breaks = bks,
      labels = labels,
      class_factor = class_factor,
      class_table = class_table,
      colors = colors,
      color_map = setNames(colors, labels)
    )
  }

  f_mapping_runtime_dir <- function(run_stamp = NULL, date_tag = NULL) {
    rwassi_runtime_dir("mapping", run_stamp = run_stamp, date_tag = date_tag)
  }

  f_prepare_map_lc_summary <- function(var_key = "Q", data_mode = "current") {
    if (identical(data_mode, "diff")) {
      return(list(df = NULL, plot_kind = "", note = "Land-cover summary is not available for Scenario - Baseline diff mode in phase 1."))
    }
    vars_sel <- f_map_variable_columns()
    var_col <- vars_sel[[var_key]]
    if (is.null(var_col) || !nzchar(var_col)) {
      return(list(df = NULL, plot_kind = "", note = paste0("Unsupported map variable: ", var_key)))
    }
    if (is.null(resultOutput$Output_lc_avg) || !is.list(resultOutput$Output_lc_avg)) {
      return(list(df = NULL, plot_kind = "", note = "Land-cover average output is unavailable."))
    }

    if (var_col %in% names(resultOutput$Output_lc_avg)) {
      df <- resultOutput$Output_lc_avg[[var_col]] |>
        pivot_longer(cols = !"WS_ID", names_to = "LC", values_to = "value")
      return(list(df = df, plot_kind = "box", note = ""))
    }
    if (identical(var_key, "Flow") && "flw" %in% names(resultOutput$Output_lc_avg)) {
      df <- resultOutput$Output_lc_avg$flw |>
        dplyr::select(-WS_ID) |>
        summarise_all(.funs = sum) |>
        t()
      df <- data.frame("LC" = rownames(df), "value" = df[, 1], stringsAsFactors = FALSE) |>
        mutate(
          prop = value / sum(value) * 100,
          ypos = cumsum(prop) - 0.5 * prop
        )
      return(list(df = df, plot_kind = "bar", note = ""))
    }
    list(df = NULL, plot_kind = "", note = "Land-cover summary is not available for this mapped variable.")
  }

  f_set_val_plot_message <- function(msg) {
    output$outvalplot <- renderPlotly({
      f_message_plot(msg, title = "Validation")
    })
  }

  f_set_val_compare_message <- function(msg) {
    output$outValComparePlot <- renderPlotly({
      f_message_plot(msg, title = "Validation: Flow + Climate + Soil")
    })
  }

  f_set_cal_plot_message <- function(msg) {
    output$outCalplot <- renderPlotly({
      f_message_plot(msg, title = "Calibration")
    })
  }

  f_val_normalize_year_type <- function(year_type = NULL) {
    if (identical(as.character(year_type), "Water Year (Jul-Jun)")) {
      "Water Year (Jul-Jun)"
    } else {
      "Calendar Year"
    }
  }

  f_val_water_year <- function(date_val) {
    dt <- as.Date(date_val)
    ifelse(is.na(dt), NA_integer_, ifelse(month(dt) >= 7L, year(dt) + 1L, year(dt)))
  }

  f_val_year_start <- function(date_val, year_type = "Calendar Year") {
    dt <- as.Date(date_val)
    year_type <- f_val_normalize_year_type(year_type)
    start_year <- if (identical(year_type, "Water Year (Jul-Jun)")) {
      ifelse(is.na(dt), NA_integer_, ifelse(month(dt) >= 7L, year(dt), year(dt) - 1L))
    } else {
      ifelse(is.na(dt), NA_integer_, year(dt))
    }
    start_month <- if (identical(year_type, "Water Year (Jul-Jun)")) "07" else "01"
    out <- rep(as.Date(NA), length(dt))
    ok <- !is.na(start_year)
    if (any(ok)) {
      out[ok] <- as.Date(sprintf("%04d-%s-01", as.integer(start_year[ok]), start_month))
    }
    as.Date(out)
  }

  f_val_year_label <- function(date_val, year_type = "Calendar Year") {
    dt <- as.Date(date_val)
    year_type <- f_val_normalize_year_type(year_type)
    if (identical(year_type, "Water Year (Jul-Jun)")) {
      wy <- f_val_water_year(dt)
      ifelse(is.na(wy), NA_character_, paste0("FY", wy, " (Jul ", wy - 1L, "-Jun ", wy, ")"))
    } else {
      yy <- ifelse(is.na(dt), NA_integer_, year(dt))
      ifelse(is.na(yy), NA_character_, as.character(yy))
    }
  }

  f_val_year_definition <- function(year_type = "Calendar Year") {
    if (identical(f_val_normalize_year_type(year_type), "Water Year (Jul-Jun)")) {
      "Jul-Jun; label=FY end year"
    } else {
      "Jan-Dec; label=calendar year"
    }
  }

  f_val_year_suffix <- function(year_type = "Calendar Year") {
    if (identical(f_val_normalize_year_type(year_type), "Water Year (Jul-Jun)")) "wateryear" else "calendar"
  }

  f_validation_runtime_dir <- function(run_stamp = NULL, date_tag = NULL) {
    rwassi_runtime_dir("validation", run_stamp = run_stamp, date_tag = date_tag)
  }

  f_parse_dates_from_obs <- function(df) {
    if ("Date" %in% names(df)) {
      return(as.Date(df$Date))
    }
    if (all(c("Year", "Month", "Day") %in% names(df))) {
      return(as.Date(sprintf("%04d-%02d-%02d", as.integer(df$Year), as.integer(df$Month), as.integer(df$Day))))
    }
    if (all(c("Year", "Month") %in% names(df))) {
      return(as.Date(sprintf("%04d-%02d-01", as.integer(df$Year), as.integer(df$Month))))
    }
    NULL
  }

  f_get_simulated_ws_ids <- function() {
    ws_ids <- character(0)
    if (!is.null(resultOutput[["Watershed_output"]]) && is.data.frame(resultOutput[["Watershed_output"]])) {
      if ("WatershedID" %in% names(resultOutput[["Watershed_output"]])) {
        ws_ids <- unique(resultOutput[["Watershed_output"]][["WatershedID"]])
      } else if ("WS_ID" %in% names(resultOutput[["Watershed_output"]])) {
        ws_ids <- unique(resultOutput[["Watershed_output"]][["WS_ID"]])
      }
    }
    if (length(ws_ids) < 1 && "Cellinfo" %in% names(data_input) && "WS_ID" %in% names(data_input[["Cellinfo"]])) {
      ws_ids <- unique(data_input[["Cellinfo"]][["WS_ID"]])
    }
    ws_ids <- sort(unique(as.character(ws_ids)))
    ws_ids <- ws_ids[nzchar(ws_ids)]
    if (length(ws_ids) < 1) "" else paste(ws_ids, collapse = ",")
  }

  f_get_scenario_status <- function() {
    enabled <- isTRUE(resultOutput[["run_is_scenario"]])
    label <- if (enabled) {
      as.character(resultOutput[["scenario_label"]])
    } else {
      "Baseline"
    }
    if (length(label) < 1 || is.na(label) || !nzchar(label)) {
      label <- if (enabled) "Scenario" else "Baseline"
    }
    list(enabled = enabled, label = label)
  }

  f_write_key_value_csv <- function(path, items, values) {
    if (length(items) != length(values)) {
      stop("items and values must have the same length.")
    }
    df <- data.frame(
      item = as.character(items),
      value = as.character(values),
      stringsAsFactors = FALSE
    )
    write.csv(df, path, row.names = FALSE)
  }

  f_write_tab_log_csv <- function(path, tab_key) {
    if (is.null(inforprint[[tab_key]]) || !nzchar(inforprint[[tab_key]])) return(invisible(NULL))
    log_lines <- trimws(unlist(strsplit(as.character(inforprint[[tab_key]]), "\n", fixed = TRUE)))
    log_lines <- log_lines[nzchar(log_lines)]
    if (length(log_lines) < 1) return(invisible(NULL))
    log_df <- data.frame(
      line = seq_along(log_lines),
      message = log_lines,
      stringsAsFactors = FALSE
    )
    write.csv(log_df, path, row.names = FALSE)
    invisible(NULL)
  }

  f_flatten_value <- function(x) {
    if (is.null(x)) return("")
    if (is.data.frame(x)) {
      vals <- unlist(x, use.names = FALSE)
    } else if (is.list(x)) {
      vals <- unlist(x, recursive = TRUE, use.names = FALSE)
    } else {
      vals <- x
    }
    vals <- as.character(vals)
    vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
    if (length(vals) < 1) "" else paste(unique(vals), collapse = " | ")
  }

  f_collect_input_file_inventory <- function() {
    rows <- list()
    add_row <- function(category, label, file_name = "", file_path = "") {
      file_name <- trimws(as.character(file_name))
      file_path <- trimws(as.character(file_path))
      if ((!nzchar(file_name) || is.na(file_name)) && (!nzchar(file_path) || is.na(file_path))) return()
      rows[[length(rows) + 1]] <<- data.frame(
        category = category,
        label = label,
        file_name = ifelse(is.na(file_name), "", file_name),
        file_path = ifelse(is.na(file_path), "", file_path),
        stringsAsFactors = FALSE
      )
    }

    add_upload <- function(label, x) {
      if (is.null(x)) return()
      nm <- if ("name" %in% names(x)) f_flatten_value(x$name) else ""
      dp <- if (public_mode) "" else f_flatten_value(x$datapath)
      add_row("uploaded_file", label, nm, dp)
    }

    add_selected_path <- function(label, x) {
      p <- f_flatten_value(x)
      n <- if (nzchar(p)) basename(strsplit(p, " \\| ", fixed = FALSE)[[1]][1]) else ""
      add_row("selected_path", label, n, p)
    }

    # Uploaded input-table files.
    add_upload("Climate table", input$Input_climate)
    add_upload("LAI table", input$Input_LAI)
    add_upload("Cellinfo table", input$Input_cellinfo)
    add_upload("Soilinfo table", input$Input_soilinfo)
    add_upload("Impinfo table", input$Input_Impinfo)
    add_upload("PET table", input$Input_PETinfo)
    add_upload("Validation observations file", input$Input_Qobs)
    add_upload("Calibration observations file", input$Input_CalObs)

    # Uploaded/selected raster or vector files used during preprocessing.
    add_upload("Watershed upload", input$Input_Watershed)
    add_upload("DEM raster upload", input$Input_dem_raster)
    add_upload("Land-cover raster upload", input$Input_lc_raster)
    add_upload("Temperature raster upload", input$Input_temp_raster)
    add_upload("Precipitation raster upload", input$Input_precp_raster)
    add_upload("Soil raster upload", input$Input_soil_raster)
    add_upload("Impervious raster upload", input$Input_imp_raster)
    add_upload("LAI raster upload", input$Input_lai_raster)
    add_upload("LAI support raster upload", input$Input_lai_support)

    # Selected paths from shinyFileChoose. Public sessions select files only by
    # upload, recorded above by name, so server-side paths stay out of exports.
    if (!public_mode) {
      add_selected_path("Watershed selected path", inputfnames$Basin)
      add_selected_path("DEM selected path", inputfnames$DEM)
      add_selected_path("Temperature selected path", inputfnames$Temp)
      add_selected_path("Precipitation selected path", inputfnames$Prcp)
      add_selected_path("Land-cover selected path", inputfnames$Lc)
      add_selected_path("LAI support selected path", input$Input_lai_support_fpath)
      add_selected_path("Soil selected path", inputfnames$Soil)
      add_selected_path("LAI selected path", inputfnames$LAI)
      add_selected_path("Impervious selected path", inputfnames$Imp)
    }

    # Record GEE sources attached to the tables actually prepared, not a newer
    # imported job whose tables may have been kept rather than replaced.
    for (table in names(data_input)) {
      manifest <- attr(data_input[[table]], "gee_source")
      if (is.null(manifest)) next
      for (layer in names(manifest$rasters)) {
        path <- file.path(manifest$local_root, manifest$rasters[[layer]])
        add_row("gee_spatial_source", layer, basename(path), path)
      }
      path <- file.path(manifest$local_root, "app_manifest.json")
      add_row("gee_spatial_source", "GEE manifest", basename(path), path)
    }

    # Simulation-control files.
    add_upload("Routing network file", input$Input_routpar)
    network <- f_routing_network()
    if (!is.null(network) && !identical(network$kind, "upload"))
      add_selected_path("Imported routing topology source", network$source_path)
    add_upload("Routing parameter file", input$Input_routingpar)
    add_upload("ET model file", input$Input_ETmodel)
    add_upload("WUE model file", input$Input_WUEmodel)

    if (length(rows) < 1) {
      return(data.frame(
        category = character(0),
        label = character(0),
        file_name = character(0),
        file_path = character(0),
        stringsAsFactors = FALSE
      ))
    }
    bind_rows(rows) |>
      distinct(category, label, file_name, file_path, .keep_all = TRUE) |>
      arrange(category, label)
  }

  f_effective_scenario_params <- function() {
    as_num <- function(x, default = 0) {
      val <- suppressWarnings(as.numeric(x))
      if (!length(val) || !is.finite(val[1])) default else val[1]
    }
    as_int_optional <- function(x) {
      if (is.null(x)) return(NA_integer_)
      val <- trimws(as.character(x)[1])
      if (!nzchar(val)) return(NA_integer_)
      out <- suppressWarnings(as.integer(val))
      if (is.na(out)) NA_integer_ else out
    }

    preset <- if (is.null(input$scenarioPreset)) "Custom" else input$scenarioPreset
    soil_keys <- f_soil_scenario_keys()
    soil_pct_list <- setNames(
      lapply(soil_keys, function(sk) as_num(input[[paste0("scenarioSoil_", sk, "_pct")]], 0)),
      paste0("soil_", soil_keys, "_pct")
    )

    params <- c(list(
      preset = preset,
      scope = if (identical(input$scenarioScope, "selected")) "selected" else "all",
      ws_ids = if (identical(input$scenarioScope, "selected")) unique(as.character(input$scenarioWsIds)) else character(0),
      temp_delta = as_num(input$scenarioTempDelta, 0),
      temp_pct = as_num(input$scenarioTempPct, 0),
      prcp_pct = as_num(input$scenarioPrcpPct, 0),
      lai_pct = as_num(input$scenarioLaiPct, 0),
      pet_pct = as_num(input$scenarioPETPct, 0),
      start_year = as_int_optional(input$scenarioStartYear),
      imp_pct = as_num(input$scenarioImpPct, 0),
      from_lc = trimws(if (is.null(input$scenarioFromLC)) "" else input$scenarioFromLC),
      to_lc = trimws(if (is.null(input$scenarioToLC)) "" else input$scenarioToLC),
      shift_pct = as_num(input$scenarioLCShiftPct, 0),
      soil_enabled = isTRUE(input$scenarioSoilEnable)
    ), soil_pct_list)

    params
  }

  f_scenario_selection_issue <- function() {
    if (!identical(input$scenarioScope, "selected")) return(NULL)
    ids <- as.character(input$scenarioWsIds)
    if (!length(ids)) return("Select at least one scenario catchment.")
    unknown <- setdiff(ids, f_get_dataset_ws_choices("Cellinfo"))
    if (length(unknown)) return(paste0("Scenario catchment IDs are not in the loaded inputs: ", paste(unknown, collapse = ", "), "."))
    NULL
  }

  f_apply_management_scenario <- function(sim_data, params) {
    notes <- c()
    selected_only <- identical(params$scope, "selected")
    available_ws <- as.character(sim_data[["Cellinfo"]]$WS_ID)
    target_ws <- if (selected_only) intersect(params$ws_ids, available_ws) else unique(available_ws)
    if (selected_only && !length(params$ws_ids)) stop("Select at least one scenario catchment.")
    if (selected_only && !length(target_ws)) stop("None of the selected scenario catchments are in the simulation domain.")
    notes <- c(notes, if (selected_only) {
      paste0("Scenario applies to catchment IDs: ", paste(target_ws, collapse = ", "), ".")
    } else "Scenario applies to all included catchments.")
    outside_ws <- if (selected_only) setdiff(params$ws_ids, available_ws) else character(0)
    if (length(outside_ws)) {
      notes <- c(notes, paste0("Selected scenario catchments outside the simulation domain were skipped: ", paste(outside_ws, collapse = ", "), "."))
    }
    year_note <- if (!is.na(params$start_year)) {
      paste0("from ", params$start_year, " onward")
    } else {
      "for all years"
    }

    f_target_index <- function(df, dynamic = TRUE) {
      idx <- rep(TRUE, nrow(df))
      if (selected_only) {
        if (!"WS_ID" %in% names(df)) stop("Selected-catchment scenarios require WS_ID in each adjusted input table.")
        idx <- as.character(df$WS_ID) %in% target_ws
      }
      if (dynamic && !is.na(params$start_year) && "Year" %in% names(df)) {
        years <- suppressWarnings(as.integer(df$Year))
        idx <- idx & !is.na(years) & years >= params$start_year
      }
      idx
    }

    if ("Climate" %in% names(sim_data) && all(c("Ppt_mm", "Tavg_C") %in% names(sim_data[["Climate"]]))) {
      clim <- sim_data[["Climate"]]
      idx <- f_target_index(clim)
      if (sum(idx) > 0) {
        ppt_vals <- suppressWarnings(as.numeric(clim$Ppt_mm))
        t_vals <- suppressWarnings(as.numeric(clim$Tavg_C))
        ppt_vals[idx] <- pmax(0, ppt_vals[idx] * (1 + params$prcp_pct / 100))
        t_vals[idx] <- (t_vals[idx] + params$temp_delta) * (1 + params$temp_pct / 100)
        clim$Ppt_mm <- ppt_vals
        clim$Tavg_C <- t_vals
        sim_data[["Climate"]] <- clim
        notes <- c(notes, sprintf("Climate adjusted %s: Tavg %+0.1f C and %+0.1f%% scaling, Ppt %+0.1f%%.", year_note, params$temp_delta, params$temp_pct, params$prcp_pct))
      } else {
        notes <- c(notes, sprintf("Climate adjustment skipped: no rows match year filter (%s).", year_note))
      }
    }

    if ("PET" %in% names(sim_data) && params$pet_pct != 0) {
      pet_cols <- setdiff(names(sim_data[["PET"]]), c("WS_ID", "Year", "Month"))
      if (length(pet_cols) > 0) {
        idx <- f_target_index(sim_data[["PET"]])
        for (cc in pet_cols) {
          vals <- suppressWarnings(as.numeric(sim_data[["PET"]][[cc]]))
          vals[idx] <- pmax(0, vals[idx] * (1 + params$pet_pct / 100))
          sim_data[["PET"]][[cc]] <- vals
        }
        if (sum(idx) > 0) {
          notes <- c(notes, sprintf("Uploaded PET adjusted %s by %+0.1f%%.", year_note, params$pet_pct))
        } else {
          notes <- c(notes, sprintf("Uploaded PET adjustment skipped: no rows match year filter (%s).", year_note))
        }
      }
    }

    if ("LAI" %in% names(sim_data)) {
      lai_cols <- setdiff(names(sim_data[["LAI"]]), c("WS_ID", "Year", "Month"))
      if (length(lai_cols) > 0) {
        idx <- f_target_index(sim_data[["LAI"]])
        for (cc in lai_cols) {
          vals <- suppressWarnings(as.numeric(sim_data[["LAI"]][[cc]]))
          vals[idx] <- pmax(0, vals[idx] * (1 + params$lai_pct / 100))
          sim_data[["LAI"]][[cc]] <- vals
        }
        if (sum(idx) > 0) {
          notes <- c(notes, sprintf("LAI adjusted %s by %+0.1f%%.", year_note, params$lai_pct))
        } else {
          notes <- c(notes, sprintf("LAI adjustment skipped: no rows match year filter (%s).", year_note))
        }
      }
    }

    if ("Impinfo" %in% names(sim_data)) {
      imp_cols <- setdiff(names(sim_data[["Impinfo"]]), "WS_ID")
      if (length(imp_cols) > 0 && params$imp_pct != 0) {
        idx <- f_target_index(sim_data[["Impinfo"]], dynamic = FALSE)
        for (cc in imp_cols) {
          vals <- suppressWarnings(as.numeric(sim_data[["Impinfo"]][[cc]]))
          vals[idx] <- pmin(1, pmax(0, vals[idx] * (1 + params$imp_pct / 100)))
          sim_data[["Impinfo"]][[cc]] <- vals
        }
        notes <- c(notes, sprintf("Impervious ratio adjusted by %+0.1f%%.", params$imp_pct))
      }
    }

    if ("Cellinfo" %in% names(sim_data) && params$shift_pct > 0) {
      lc_cols <- f_get_lc_columns(sim_data[["Cellinfo"]])
      from_lc <- params$from_lc
      to_lc <- params$to_lc

      if (!nzchar(from_lc) || !nzchar(to_lc)) {
        notes <- c(notes, "Land-cover shift skipped: specify both source and target LC columns.")
      } else if (!(from_lc %in% lc_cols) || !(to_lc %in% lc_cols) || identical(from_lc, to_lc)) {
        notes <- c(notes, sprintf("Land-cover shift skipped: invalid LC columns (%s -> %s).", from_lc, to_lc))
      } else {
        idx <- f_target_index(sim_data[["Cellinfo"]], dynamic = FALSE)
        shift <- params$shift_pct / 100
        from_vals <- suppressWarnings(as.numeric(sim_data[["Cellinfo"]][[from_lc]]))
        to_vals <- suppressWarnings(as.numeric(sim_data[["Cellinfo"]][[to_lc]]))
        move <- pmin(pmax(from_vals[idx], 0), shift)
        from_vals[idx] <- pmax(0, from_vals[idx] - move)
        to_vals[idx] <- pmax(0, to_vals[idx] + move)
        sim_data[["Cellinfo"]][[from_lc]] <- from_vals
        sim_data[["Cellinfo"]][[to_lc]] <- to_vals

        # Normalize only changed rows so other catchments retain their baseline fractions.
        lc_mat <- as.matrix(sim_data[["Cellinfo"]][idx, lc_cols, drop = FALSE])
        lc_mat[is.na(lc_mat)] <- 0
        row_sum <- rowSums(lc_mat)
        row_sum[row_sum <= 0] <- 1
        lc_mat <- sweep(lc_mat, 1, row_sum, "/")
        sim_data[["Cellinfo"]][idx, lc_cols] <- as.data.frame(lc_mat)
        notes <- c(notes, sprintf("Land-cover shift applied: up to %.1f%% from %s to %s.", params$shift_pct, from_lc, to_lc))
      }
    }

    if (isTRUE(params$soil_enabled)) {
      soil_pct_map <- f_soil_param_pct_map(params)
      soil_changed_keys <- names(soil_pct_map)[is.finite(soil_pct_map) & abs(soil_pct_map) > 1e-9]
      if (length(soil_changed_keys) < 1) {
        notes <- c(notes, "Soil parameter scenario enabled, but all soil adjustments are 0%.")
      } else if (!("Soilinfo" %in% names(sim_data)) || !is.data.frame(sim_data[["Soilinfo"]])) {
        notes <- c(notes, "Soil parameter scenario enabled, but Soilinfo is unavailable; skipped.")
      } else {
        soil_df <- sim_data[["Soilinfo"]]
        idx <- f_target_index(soil_df, dynamic = FALSE)
        soil_cols_lower <- tolower(names(soil_df))
        soil_ranges <- f_soil_sacramento_ranges()
        changed_msgs <- character(0)
        clipped_msgs <- character(0)
        skipped_keys <- character(0)
        for (sk in soil_changed_keys) {
          col_idx <- which(soil_cols_lower == sk)
          if (length(col_idx) < 1) {
            skipped_keys <- c(skipped_keys, sk)
            next
          }
          range_def <- soil_ranges[[sk]]
          if (is.null(range_def) || length(range_def) != 2) {
            skipped_keys <- c(skipped_keys, sk)
            next
          }
          col_name <- names(soil_df)[col_idx[1]]
          pct <- soil_pct_map[[sk]]
          vals_raw <- suppressWarnings(as.numeric(soil_df[[col_name]]))
          vals_scaled <- vals_raw[idx] * (1 + pct / 100)
          vals <- vals_raw
          vals[idx] <- pmin(range_def[2], pmax(range_def[1], vals_scaled))
          clipped_n <- sum(is.finite(vals_scaled) & (vals_scaled < range_def[1] | vals_scaled > range_def[2]), na.rm = TRUE)
          if (clipped_n > 0) {
            clipped_msgs <- c(
              clipped_msgs,
              paste0(sk, " (", clipped_n, " clipped to [", format(range_def[1], scientific = FALSE), ", ", format(range_def[2], scientific = FALSE), "])")
            )
          }
          soil_df[[col_name]] <- vals
          changed_msgs <- c(changed_msgs, paste0(sk, "=", sprintf("%+.1f", pct), "%"))
        }
        sim_data[["Soilinfo"]] <- soil_df
        if (length(changed_msgs) > 0) {
          notes <- c(notes, paste0("Soil parameters adjusted: ", paste(changed_msgs, collapse = ", "), "."))
        }
        if (length(clipped_msgs) > 0) {
          notes <- c(notes, paste0("Soil parameters were clamped to Sacramento ranges: ", paste(clipped_msgs, collapse = "; "), "."))
        }
        if (length(skipped_keys) > 0) {
          notes <- c(notes, paste0("Soil adjustment skipped for missing Soilinfo column(s) or undefined bounds: ", paste(skipped_keys, collapse = ", "), "."))
        }
      }
    }

    list(data = sim_data, notes = notes, applied_ws_ids = target_ws)
  }

  f_parse_year_month_dates <- function(df) {
    if (is.null(df) || !is.data.frame(df) || !all(c("Year", "Month") %in% names(df))) {
      return(as.Date(character(0)))
    }
    yy <- suppressWarnings(as.integer(df$Year))
    mm <- suppressWarnings(as.integer(df$Month))
    bad_month <- is.na(mm) | mm < 1 | mm > 12
    # Parse unique months once instead of repeating date conversion for every HUC.
    keys <- sprintf("%04d-%02d-01", yy, mm)
    unique_keys <- unique(keys)
    out <- suppressWarnings(as.Date(unique_keys, format = "%Y-%m-%d"))[match(keys, unique_keys)]
    out[bad_month] <- as.Date(NA)
    out
  }

  f_build_input_coverage <- function(data_in) {
    coverage_rows <- list()
    datasets <- c("Climate", "LAI")
    for (ds in datasets) {
      if (!ds %in% names(data_in) || !is.data.frame(data_in[[ds]]) || nrow(data_in[[ds]]) < 1) next
      df <- data_in[[ds]]
      dates <- f_parse_year_month_dates(df)
      valid_dates <- dates[!is.na(dates)]
      coverage_rows[[length(coverage_rows) + 1]] <- data.frame(
        dataset = ds,
        start_date = if (length(valid_dates) > 0) as.character(min(valid_dates)) else "",
        end_date = if (length(valid_dates) > 0) as.character(max(valid_dates)) else "",
        records = nrow(df),
        ws_count = if ("WS_ID" %in% names(df)) length(unique(df$WS_ID[!is.na(df$WS_ID)])) else 0,
        invalid_dates = sum(is.na(dates)),
        stringsAsFactors = FALSE
      )
    }
    if (length(coverage_rows) < 1) {
      return(data.frame(
        dataset = character(0),
        start_date = character(0),
        end_date = character(0),
        records = integer(0),
        ws_count = integer(0),
        invalid_dates = integer(0),
        stringsAsFactors = FALSE
      ))
    }
    bind_rows(coverage_rows)
  }

  f_build_input_quality_table <- function(data_in) {
    rows <- list()
    add_q <- function(severity, dataset, check, message) {
      rows[[length(rows) + 1]] <<- data.frame(
        severity = severity,
        dataset = dataset,
        check = check,
        message = message,
        stringsAsFactors = FALSE
      )
    }

    required_tables <- c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo")
    required_cols <- list(
      Climate = c("WS_ID", "Year", "Month", "Ppt_mm", "Tavg_C"),
      LAI = c("WS_ID", "Year", "Month"),
      Cellinfo = c("WS_ID", "Area_m2"),
      Soilinfo = c("WS_ID"),
      Impinfo = c("WS_ID")
    )

    for (tbl in required_tables) {
      if (!tbl %in% names(data_in) || !is.data.frame(data_in[[tbl]]) || nrow(data_in[[tbl]]) < 1) {
        add_q("error", tbl, "Presence", paste0(tbl, " table is missing or empty."))
      } else {
        add_q("info", tbl, "Loaded", paste0("Loaded ", nrow(data_in[[tbl]]), " rows."))
      }
    }

    for (tbl in names(required_cols)) {
      if (!tbl %in% names(data_in) || !is.data.frame(data_in[[tbl]])) next
      miss <- setdiff(required_cols[[tbl]], names(data_in[[tbl]]))
      if (length(miss) > 0) {
        add_q("error", tbl, "Columns", paste0("Missing required columns: ", paste(miss, collapse = ", "), "."))
      } else {
        add_q("info", tbl, "Columns", "Required columns are present.")
      }
      if ("WS_ID" %in% names(data_in[[tbl]])) {
        wsid_na <- sum(is.na(data_in[[tbl]]$WS_ID))
        if (wsid_na > 0) add_q("error", tbl, "WS_ID", paste0("WS_ID has ", wsid_na, " missing value(s)."))
      }
    }

    ws_counts <- c()
    for (tbl in required_tables) {
      if (tbl %in% names(data_in) && is.data.frame(data_in[[tbl]]) && "WS_ID" %in% names(data_in[[tbl]])) {
        ws_counts[tbl] <- length(unique(data_in[[tbl]]$WS_ID[!is.na(data_in[[tbl]]$WS_ID)]))
      }
    }
    if (length(ws_counts) > 1 && length(unique(unname(ws_counts))) > 1) {
      count_msg <- paste(paste0(names(ws_counts), "=", ws_counts), collapse = "; ")
      add_q("error", "Cross-table", "WS_ID consistency", paste0("Different WS_ID counts across inputs: ", count_msg, "."))
    }

    if ("LAI" %in% names(data_in) && is.data.frame(data_in$LAI) &&
        "Cellinfo" %in% names(data_in) && is.data.frame(data_in$Cellinfo)) {
      lc_count_lai <- max(0, ncol(data_in$LAI) - 3)
      lc_count_cell <- ncol(data_in$Cellinfo) - length(which(names(data_in$Cellinfo) %in% c("WS_ID", "Latitude", "Longitude", "Elev_m", "Area_m2", "Flwlen_m")))
      if (lc_count_lai != lc_count_cell) {
        add_q(
          "error", "LAI/Cellinfo", "Land-cover columns",
          paste0("Land-cover column counts differ: LAI=", lc_count_lai, ", Cellinfo=", lc_count_cell, ".")
        )
      } else {
        add_q("info", "LAI/Cellinfo", "Land-cover columns", "Land-cover column counts are aligned.")
      }
    }

    if ("Soilinfo" %in% names(data_in) && is.data.frame(data_in$Soilinfo)) {
      pars_soil <- c("uztwm","uzfwm","uzk","zperc","rexp","lztwm","lzfsm","lzfpm","lzsk","lzpk","pfree")
      missing_soil <- setdiff(pars_soil, tolower(names(data_in$Soilinfo)))
      if (length(missing_soil) > 0) {
        add_q("error", "Soilinfo", "SAC-SMA parameters", paste0("Missing soil parameter(s): ", paste(missing_soil, collapse = ", "), "."))
      } else {
        add_q("info", "Soilinfo", "SAC-SMA parameters", "All soil parameters are present.")
      }
    }

    for (ds in c("Climate", "LAI")) {
      if (!ds %in% names(data_in) || !is.data.frame(data_in[[ds]]) || nrow(data_in[[ds]]) < 1) next
      dates <- f_parse_year_month_dates(data_in[[ds]])
      invalid_n <- sum(is.na(dates))
      if (invalid_n > 0) {
        add_q("error", ds, "Date parsing", paste0("Found ", invalid_n, " row(s) with invalid Year/Month."))
      } else {
        add_q("info", ds, "Date parsing", "Year/Month values are valid.")
      }
    }

    if (length(rows) < 1) {
      return(data.frame(
        severity = character(0),
        dataset = character(0),
        check = character(0),
        message = character(0),
        stringsAsFactors = FALSE
      ))
    }

    integrity <- rwassi_check_inputs(data_in)
    if (length(integrity)) add_q("error", "Cross-table", "Keyed integrity", paste(integrity, collapse = "; "))

    qa <- bind_rows(rows) |>
      distinct(severity, dataset, check, message, .keep_all = TRUE)
    qa$severity <- factor(qa$severity, levels = c("error", "warning", "info"))
    qa |>
      arrange(severity, dataset, check) |>
      mutate(severity = as.character(severity))
  }

  f_build_input_readiness <- function(data_in) {
    qa <- f_build_input_quality_table(data_in)
    has_error <- any(qa$severity == "error")
    has_warning <- any(qa$severity == "warning")

    status <- if (has_error) "Blocked" else if (has_warning) "Warnings" else "Ready"
    can_run <- !has_error
    headline <- if (status == "Ready") {
      "All required inputs passed core checks."
    } else if (status == "Warnings") {
      "Inputs are runnable but have warnings to review."
    } else {
      "Simulation is blocked until required input errors are fixed."
    }

    detail_rows <- qa |>
      filter(severity %in% c("error", "warning")) |>
      slice_head(n = 3)
    detail <- if (nrow(detail_rows) > 0) paste(detail_rows$message, collapse = " | ") else ""

    list(status = status, can_run = can_run, headline = headline, detail = detail, quality = qa)
  }

  f_build_input_kpis <- function(data_in) {
    readiness <- f_build_input_readiness(data_in)
    coverage <- f_build_input_coverage(data_in)

    ws_vals <- unique(unlist(lapply(data_in, function(df) {
      if (!is.data.frame(df) || !"WS_ID" %in% names(df)) return(NULL)
      as.character(df$WS_ID[!is.na(df$WS_ID)])
    })))
    ws_vals <- ws_vals[nzchar(ws_vals)]

    cov_label <- function(ds) {
      idx <- which(coverage$dataset == ds)
      if (length(idx) < 1) return("Not available")
      row <- coverage[idx[1], ]
      if (!nzchar(row$start_date) || !nzchar(row$end_date)) {
        return("Not available")
      }
      inv_note <- if (row$invalid_dates > 0) paste0(" (", row$invalid_dates, " invalid)") else ""
      paste0(row$start_date, " to ", row$end_date, inv_note)
    }

    kpi <- data.frame(
      label = c("Tables Loaded", "Watersheds", "Climate Coverage", "LAI Coverage", "Readiness"),
      value = c(
        as.character(length(data_in)),
        as.character(length(ws_vals)),
        cov_label("Climate"),
        cov_label("LAI"),
        readiness$status
      ),
      stringsAsFactors = FALSE
    )

    list(kpi = kpi, readiness = readiness, coverage = coverage)
  }

  f_status_chip_class <- function(severity) {
    if (identical(severity, "error")) return("status-chip status-chip-blocked")
    if (identical(severity, "warning")) return("status-chip status-chip-warning")
    "status-chip status-chip-ready"
  }

  f_readiness_banner_ui <- function(readiness, title_text = "Input Readiness") {
    status_class <- if (identical(readiness$status, "Ready")) {
      "status-ready"
    } else if (identical(readiness$status, "Warnings")) {
      "status-warning"
    } else {
      "status-blocked"
    }
    chip_class <- if (identical(readiness$status, "Ready")) {
      "status-chip status-chip-ready"
    } else if (identical(readiness$status, "Warnings")) {
      "status-chip status-chip-warning"
    } else {
      "status-chip status-chip-blocked"
    }

    tags$div(
      class = paste("status-banner", status_class),
      tags$span(class = chip_class, readiness$status),
      tags$strong(title_text),
      tags$div(style = "margin-top: 4px;", readiness$headline),
      if (nzchar(readiness$detail)) tags$div(style = "margin-top: 4px; font-size: 12px;", readiness$detail)
    )
  }

  f_kpi_cards_ui <- function(kpi_df) {
    if (is.null(kpi_df) || !is.data.frame(kpi_df) || nrow(kpi_df) < 1) return(NULL)
    tags$div(
      class = "kpi-grid",
      lapply(seq_len(nrow(kpi_df)), function(i) {
        tags$div(
          class = "kpi-card",
          tags$div(class = "kpi-label", kpi_df$label[i]),
          tags$div(class = "kpi-value", kpi_df$value[i])
        )
      })
    )
  }

  # Session-scoped mutable state (avoid cross-session globals).
  data_input <- list()
  input_rasters <- list()
  WatershedShp <- NULL
  WatershedLeafletShp <- NULL
  data_simulation <- list()
  Sim_dates <- list()
  resultOutput <- list(
    lc_output = list(),
    Watershed_output = list(),
    Output_lc_monthly = list(),
    Output_lc_annual = list(),
    Output_lc_avg = list()
  )
  resultOutput_baseline <- NULL
  warmup <- 12
  inputfnames <- reactiveValues(Basin = NULL, DEM = NULL, Temp = NULL, Prcp = NULL, Lc = NULL, Soil = NULL, LAI = NULL, Imp = NULL)
  input_health_version <- reactiveVal(0L)
  map_geometry_version <- reactiveVal(0L)
  run_result_version <- reactiveVal(0L)
  map_summary_state <- reactiveVal(NULL)

  f_bump_input_health <- function() {
    input_health_version(isolate(input_health_version()) + 1L)
    invisible(NULL)
  }

  f_compute_input_health <- reactive({
    input_health_version()
    f_build_input_kpis(data_input)
  })

  # Keep calculations and saved artifacts at full precision; format numeric
  # values only when presenting interactive tables.
  f_datatable <- function(data, ..., digits = 2L) {
    table <- DT::datatable(data, ...)
    numeric_cols <- which(vapply(data, function(x) is.numeric(x) && !inherits(x, c("Date", "POSIXt")), logical(1)))
    calendar_cols <- intersect(numeric_cols, which(names(data) %in% c("Year", "Month")))
    measure_cols <- setdiff(numeric_cols, calendar_cols)
    if (length(measure_cols) && is.null(digits)) {
      offset <- ncol(table$x$data) - ncol(data)
      renderer <- DT::JS("function(value, type) { if (type !== 'display' || value === null) return value; var n = Number(value); if (!Number.isFinite(n)) return value; var d = Math.abs(n) >= 10 ? 0 : Math.abs(n) >= 1 ? 1 : 2; return n.toLocaleString('en-US', {minimumFractionDigits: 0, maximumFractionDigits: d}); }")
      table$x$options$columnDefs <- c(list(list(targets = measure_cols - 1L + offset, render = renderer)), table$x$options$columnDefs)
    } else if (length(measure_cols)) table <- DT::formatRound(table, columns = measure_cols, digits = digits)
    # Calendar fields should read 2001 and 1, without decimals or thousands separators.
    if (length(calendar_cols)) table <- DT::formatRound(table, columns = calendar_cols, digits = 0, mark = "")
    table
  }

  source("R/carbon_server.R", local = TRUE)

  rwassi_services_server("water_services", reactive({
    run_result_version()
    if (!isTRUE(resultOutput$run_complete)) return(NULL)
    list(results = resultOutput, cellinfo = data_simulation$Cellinfo,
      effective_inputs = data_simulation,
      routing = resultOutput$routing_network)
  }), watershed = reactive({
    map_geometry_version()
    WatershedLeafletShp
  }), allow_reference_upload = !public_mode)

  f_bundle_settings <- function() {
    station_id <- if (is.null(input$StationID)) "" else as.character(input$StationID)[1]
    if (!nzchar(station_id)) {
      network <- f_routing_network()
      if (!is.null(network$outlet_ws_id)) station_id <- as.character(network$outlet_ws_id)
    }
    list(
      date_simulation = if (length(input$dateSimulation) == 2) as.character(as.Date(input$dateSimulation)) else character(0),
      carbon_mode = carbon_mode(),
      carbon_mapping = carbon_mapping(),
      daily_step = isTRUE(input$Input_RunStep),
      use_uploaded_pet = isTRUE(input$Input_RunPET),
      routing_method = if (is.null(input$Input_routingmethod)) "Area-weighted" else as.character(input$Input_routingmethod)[1],
      lai_gap_filling = attr(data_input$LAI, "seasonal_policy"),
      station_id = station_id
    )
  }

  f_routing_network <- function() {
    # A deliberately uploaded network overrides the automatic GEE/bundle network.
    path <- rwassi_uploaded_path(input$Input_routpar)
    if (!is.null(path)) return(list(links = rwassi_routing_links(read.csv(path)),
      kind = "upload", source_path = path))
    imported_routing()
  }

  f_export_input_tables <- function() {
    tables <- data_input
    fills <- attr(data_input$LAI, "seasonal_fills")
    donors <- attr(data_input$LAI, "seasonal_donors")
    if (is.data.frame(fills) && nrow(fills)) {
      tables$LAI_gap_fills <- fills
      if (is.data.frame(donors) && nrow(donors)) tables$LAI_gap_donors <- donors
      tables$LAI_coverage <- attr(data_input$LAI, "coverage")
      original <- data_input$LAI
      key <- paste(original$WS_ID, original$Year, original$Month)
      for (i in which(fills$filled)) {
        row <- match(paste(fills$WS_ID[i], fills$Year[i], fills$Month[i]), key)
        original[[fills$class[i]]][row] <- fills$original_value[i]
      }
      tables$LAI_original <- original
    }
    network <- f_routing_network()
    if (!is.null(network)) {
      tables$Routing <- network$links
      if (is.data.frame(network$outlets)) tables$Routing_outlets <- network$outlets
    }
    tables
  }

  f_input_bundle <- function() {
    if (length(data_input) < 1) stop("Load model input tables before creating an input bundle.")
    list(
      format = "rWaSSI_input_bundle",
      schema_version = "1.0",
      created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      inputs = data_input,
      watershed = WatershedShp,
      routing = f_routing_network(),
      settings = f_bundle_settings(),
      provenance = list(gee_sources = lapply(data_input, attr, which = "gee_source"),
        LAI_gap_filling = if (!is.null(attr(data_input$LAI, "seasonal_policy"))) {
          c(attr(data_input$LAI, "seasonal_policy"), list(
            fills = attr(data_input$LAI, "seasonal_fills"),
            donors = attr(data_input$LAI, "seasonal_donors")))
        } else NULL,
        raster_preparation = list(
        LAI_method = attr(data_input$LAI, "method"),
        LAI_coverage = attr(data_input$LAI, "coverage"),
        impervious_coverage = attr(data_input$Impinfo, "coverage")))
    )
  }

  f_current_run_bundle <- function() {
    if (!isTRUE(resultOutput[["run_complete"]])) stop("Run a simulation before downloading a current-run bundle.")
    bundle <- f_input_bundle()
    bundle$format <- "rWaSSI_run_bundle"
    if (!is.null(resultOutput$watershed)) bundle$watershed <- resultOutput$watershed
    bundle$current_run <- list(
      effective_inputs = data_simulation,
      simulation_dates = Sim_dates,
      run_settings = resultOutput[["run_settings"]],
      results = resultOutput,
      baseline_results = resultOutput_baseline
    )
    bundle
  }

  f_restore_bundle <- function(bundle) {
    if (!is.list(bundle) || !identical(bundle$schema_version, "1.0") ||
        !bundle$format %in% c("rWaSSI_input_bundle", "rWaSSI_run_bundle")) {
      stop("This is not a supported rWaSSI input or run bundle (schema 1.0).")
    }
    if (!is.list(bundle$inputs)) stop("The bundle has no input-table list.")
    input_check <- rwassi_check_inputs(bundle$inputs)
    if (length(input_check)) stop(paste(input_check, collapse = "\n"))
    current_run <- NULL
    if (identical(bundle$format, "rWaSSI_run_bundle")) {
      current_run <- bundle$current_run
      if (!is.list(current_run) || !is.list(current_run$results) ||
          !isTRUE(current_run$results$run_complete)) {
        stop("The run bundle does not contain a completed current run.")
      }
      if (!is.data.frame(current_run$results$Station_output) ||
          nrow(current_run$results$Station_output) < 1) {
        stop("The run bundle has no station output to restore.")
      }
      if (!is.data.frame(current_run$results$Output_Watershed_avg) ||
          nrow(current_run$results$Output_Watershed_avg) < 1) {
        stop("The run bundle has no watershed-average output to restore.")
      }
    }

    restored_routing <- bundle$routing
    if (!is.null(restored_routing)) restored_routing$links <- rwassi_routing_links(restored_routing$links)
    data_input <<- bundle$inputs
    imported_routing(restored_routing)
    data_simulation <<- list()
    Sim_dates <<- list()
    resultOutput <<- list(
      lc_output = list(),
      Watershed_output = list(),
      Output_lc_monthly = list(),
      Output_lc_annual = list(),
      Output_lc_avg = list()
    )
    resultOutput_baseline <<- NULL
    WatershedShp <<- NULL
    WatershedLeafletShp <<- NULL
    if (!is.null(bundle$watershed)) {
      if (!inherits(bundle$watershed, "sf") || nrow(bundle$watershed) < 1) {
        stop("The bundle watershed is not a non-empty sf object.")
      }
      WatershedShp <<- bundle$watershed
      WatershedLeafletShp <<- f_leaflet_display_sf(bundle$watershed)
    }
    map_geometry_version(isolate(map_geometry_version()) + 1L)

    if (!is.null(current_run)) {
      data_simulation <<- if (is.list(current_run$effective_inputs)) current_run$effective_inputs else bundle$inputs
      Sim_dates <<- if (is.list(current_run$simulation_dates)) current_run$simulation_dates else list()
      resultOutput <<- current_run$results
      # Legacy run bundles keep topology at the bundle level.
      if (is.null(resultOutput$routing_network)) resultOutput$routing_network <<- restored_routing
      if (is.null(resultOutput$watershed)) resultOutput$watershed <<- bundle$watershed
      resultOutput_baseline <<- current_run$baseline_results
      if (!is.null(Sim_dates$Start) && !is.null(Sim_dates$End)) {
        updateDateRangeInput(
          session,
          "plotSimDaterange",
          start = as.Date(Sim_dates$Start),
          end = as.Date(Sim_dates$End)
        )
      }
      inforprint$simulating <- "Loaded completed simulation results from the RDS run bundle."
      inforprint$simulplotting <- "Loaded results are ready. Select variables and click 'Update chart'."
    }
    run_result_version(isolate(run_result_version()) + 1L)

    f_update_sim_date_range()
    f_update_sensitivity_date_range()
    saved <- bundle$settings
    carbon_selected("")
    carbon_mapping(rwassi_carbon_template(rwassi_lc_names(data_input)))
    carbon_mode("water")
    if (is.list(saved) && is.data.frame(saved$carbon_mapping)) {
      restored <- saved$carbon_mapping
      lc <- rwassi_lc_names(data_input)
      if (!"LC_ID" %in% names(restored) || anyDuplicated(restored$LC_ID) ||
          !setequal(as.character(restored$LC_ID), lc)) stop("Saved carbon crosswalk does not match input columns.")
      restored <- restored[match(lc, restored$LC_ID), , drop = FALSE]
      rownames(restored) <- NULL
      # A carbon-ready bundle must still have a complete, sourced crosswalk.
      if (identical(saved$carbon_mode, "carbon")) restored <- rwassi_carbon_resolve(restored, lc, TRUE)
      carbon_mapping(restored)
      carbon_mode(if (identical(saved$carbon_mode, "carbon")) "carbon" else "water")
    }
    updateSelectInput(session, "carbonMode", selected = carbon_mode())
    if (is.list(saved)) {
      if (length(saved$date_simulation) == 2 && all(!is.na(as.Date(saved$date_simulation)))) {
        updateDateRangeInput(session, "dateSimulation", start = as.Date(saved$date_simulation[1]), end = as.Date(saved$date_simulation[2]))
      }
      if (!is.null(saved$daily_step)) updateCheckboxInput(session, "Input_RunStep", value = isTRUE(saved$daily_step))
      if (!is.null(saved$use_uploaded_pet)) updateCheckboxInput(session, "Input_RunPET", value = isTRUE(saved$use_uploaded_pet))
      if (!is.null(saved$routing_method) && nzchar(saved$routing_method)) {
        updateSelectInput(session, "Input_routingmethod", selected = saved$routing_method)
      }
      if (!is.null(saved$station_id)) updateTextInput(session, "StationID", value = saved$station_id)
      if (!is.null(saved$lai_gap_filling)) {
        updateCheckboxInput(session, "Input_lai_gap_fill", value = TRUE)
        updateNumericInput(session, "Input_lai_donor_first", value = min(saved$lai_gap_filling$donor_years))
        updateNumericInput(session, "Input_lai_donor_last", value = max(saved$lai_gap_filling$donor_years))
      }
    }
    f_update_dynamic_input_choices(input$daname2plot)
    f_bump_input_health()
    invisible(bundle$format)
  }

  f_sim_mode_state <- function() {
    mode <- if (is.null(input$simActionMode) || !nzchar(input$simActionMode)) "baseline" else as.character(input$simActionMode)[1]
    if (!mode %in% c("baseline", "scenario", "compare")) mode <- "baseline"
    list(
      mode = mode,
      scenario_enabled = mode %in% c("scenario", "compare"),
      compare_requested = identical(mode, "compare")
    )
  }

  f_validate_sim_request <- function() {
    issues <- list()
    add_issue <- function(severity, item, message) {
      issues[[length(issues) + 1]] <<- data.frame(
        severity = severity,
        item = item,
        message = message,
        stringsAsFactors = FALSE
      )
    }

    required_inputs <- c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo")
    for (tbl in required_inputs) {
      if (is.null(data_input[[tbl]]) || !is.data.frame(data_input[[tbl]]) || nrow(data_input[[tbl]]) < 1) {
        add_issue("error", tbl, paste0(tbl, " input table is missing or empty."))
      }
    }

    if (!is.null(input$dateSimulation) && length(input$dateSimulation) == 2) {
      dd <- as.Date(input$dateSimulation)
      if (any(is.na(dd)) || dd[1] > dd[2]) add_issue("error", "Simulation period", "Invalid simulation date range.")
    } else {
      add_issue("error", "Simulation period", "Simulation date range is required.")
    }

    sim_mode <- f_sim_mode_state()
    if (sim_mode$scenario_enabled) {
      selection_issue <- f_scenario_selection_issue()
      if (!is.null(selection_issue)) add_issue("error", "Scenario catchments", selection_issue)
    }
    if (sim_mode$compare_requested) {
      if (is.null(resultOutput_baseline) || is.null(resultOutput_baseline$Station_output)) {
        add_issue("warning", "Compare mode", "No baseline run found; run will fall back to scenario-only outputs.")
      }
    }

    if (!is.null(input$StationID) && !nzchar(trimws(as.character(input$StationID)))) {
      add_issue("warning", "Station ID", "Station ID is blank; default interpretation may be invalid.")
    }

    carbon_issue <- f_carbon_issue()
    if (!is.null(carbon_issue)) add_issue("error", "Carbon parameters", carbon_issue)

    if (length(issues) < 1) {
      add_issue("info", "Status", "Simulation configuration is ready.")
    }
    bind_rows(issues)
  }

  f_build_run_events_df <- function(log_text) {
    if (is.null(log_text) || !nzchar(as.character(log_text))) {
      return(data.frame(severity = "info", event = "No simulation events yet.", stringsAsFactors = FALSE))
    }
    lines <- trimws(unlist(strsplit(as.character(log_text), "\n", fixed = TRUE)))
    lines <- lines[nzchar(lines)]
    if (length(lines) < 1) {
      return(data.frame(severity = "info", event = "No simulation events yet.", stringsAsFactors = FALSE))
    }
    sev <- vapply(lines, function(x) {
      if (grepl("ERROR|!!! ERROR", x, ignore.case = TRUE)) return("error")
      if (grepl("Warning|!!! Warning", x, ignore.case = TRUE)) return("warning")
      "info"
    }, character(1))
    data.frame(severity = sev, event = lines, stringsAsFactors = FALSE)
  }

  f_build_sim_context <- function() {
    sim_mode <- f_sim_mode_state()
    rs <- resultOutput[["run_settings"]]
    if (is.null(rs) || !is.data.frame(rs) || nrow(rs) < 1) {
      ws_count <- if (!is.null(data_input$Cellinfo) && is.data.frame(data_input$Cellinfo) && "WS_ID" %in% names(data_input$Cellinfo)) {
        length(unique(data_input$Cellinfo$WS_ID))
      } else 0
      return(data.frame(
        item = c("mode", "station_id", "date_start", "date_end", "ws_count", "routing_method", "pet_adj"),
        value = c(
          sim_mode$mode,
          as.character(ifelse(is.null(input$StationID), "", input$StationID)),
          if (length(input$dateSimulation) >= 1) format(input$dateSimulation[1], "%Y-%m-%d") else "",
          if (length(input$dateSimulation) >= 2) format(input$dateSimulation[2], "%Y-%m-%d") else "",
          as.character(ws_count),
          as.character(ifelse(is.null(input$Input_routingmethod), "", input$Input_routingmethod)),
          as.character(ifelse(is.null(input$Input_pet_adj), 1, input$Input_pet_adj))
        ),
        stringsAsFactors = FALSE
      ))
    }
    as_df <- rs |>
      dplyr::filter(setting %in% c("run_mode", "scenario_label", "scenario_scope", "scenario_applied_ws_count", "scenario_applied_ws_ids", "station_id", "simulation_start", "simulation_end", "selected_ws_count", "routing_method", "pet_adj")) |>
      dplyr::rename(item = setting, value = value)
    if (nrow(as_df) < 1) {
      as_df <- data.frame(item = "status", value = "Run settings unavailable.", stringsAsFactors = FALSE)
    }
    as_df
  }

  f_validate_plot_request <- function() {
    issues <- list()
    add_issue <- function(severity, item, message) {
      issues[[length(issues) + 1]] <<- data.frame(severity = severity, item = item, message = message, stringsAsFactors = FALSE)
    }
    if (f_get_plot_input_mode() %in% c("scenario", "compare")) {
      selection_issue <- f_scenario_selection_issue()
      if (!is.null(selection_issue)) add_issue("error", "Scenario catchments", selection_issue)
    }
    ds <- if (is.null(input$daname2plot)) "" else as.character(input$daname2plot)[1]
    if (!nzchar(ds) || is.null(data_input[[ds]]) || !is.data.frame(data_input[[ds]]) || nrow(data_input[[ds]]) < 1) {
      add_issue("error", "Dataset", paste0("Selected dataset '", ds, "' is unavailable or empty."))
    }
    yrr <- input$plotyrrange
    if (ds %in% c("Climate", "LAI", "PET") && (is.null(yrr) || length(yrr) != 2 || any(!is.finite(yrr)) || yrr[1] > yrr[2])) {
      add_issue("error", "Year range", "Invalid year range.")
    }
    months_sel <- input$plotmonths
    if (ds %in% c("Climate", "LAI", "PET") && (is.null(months_sel) || length(months_sel) < 1)) {
      add_issue("error", "Months", "Select at least one month.")
    }
    ws_sel <- input$plotWsPicker
    if (is.null(ws_sel) || length(ws_sel) < 1) {
      add_issue("warning", "Watersheds", "No watershed selected; the first available watershed will be used.")
    }
    if (length(ws_sel) > 12) add_issue("error", "Watersheds", "Choose up to 12 watersheds per plot.")
    if (identical(input$plotwsidstyle, "facet") && length(ws_sel) > 4 && ds %in% c("Climate", "LAI", "PET")) add_issue("error", "Facets", "For more than four watersheds, choose Colour with series grouped by watershed.")
    if (ds %in% c("LAI", "PET")) {
      vars_sel <- input$plotVarPicker
      if (is.null(vars_sel) || length(vars_sel) < 1) {
        add_issue("info", "Variables", "No variables selected; all available variables will be plotted.")
      }
    }
    if (length(issues) < 1) add_issue("info", "Status", "Plot request is valid.")
    bind_rows(issues)
  }

  f_get_plot_input_mode <- function() {
    if (isTRUE(input$plotCompareToggle)) return("compare")
    mode <- if (is.null(input$plotInputScenarioView) || !nzchar(input$plotInputScenarioView)) {
      "baseline"
    } else {
      as.character(input$plotInputScenarioView)[1]
    }
    if (!mode %in% c("baseline", "scenario", "compare")) mode <- "baseline"
    mode
  }

  f_get_plot_watershed_ids <- function(dataset_name = input$daname2plot) {
    choices <- f_get_dataset_ws_choices(dataset_name)
    ws <- as.character(input$plotWsPicker)
    ws <- ws[ws %in% choices]
    if (length(ws)) unique(ws) else head(choices, 1L)
  }

  f_build_plot_input_summary_df <- function() {
    ds <- if (is.null(input$daname2plot)) "" else as.character(input$daname2plot)[1]
    if (!nzchar(ds) || is.null(data_input[[ds]]) || !is.data.frame(data_input[[ds]]) || nrow(data_input[[ds]]) < 1) {
      return(data.frame(metric = "status", value = "No plot dataset loaded.", stringsAsFactors = FALSE))
    }
    df <- data_input[[ds]]
    ws_sel <- f_get_plot_watershed_ids(ds)
    if (length(ws_sel) > 0 && "WS_ID" %in% names(df)) {
      df <- df[as.character(df$WS_ID) %in% ws_sel, , drop = FALSE]
    }
    yrr <- input$plotyrrange
    months_sel <- suppressWarnings(as.integer(input$plotmonths))
    if (all(c("Year", "Month") %in% names(df))) {
      if (!is.null(yrr) && length(yrr) == 2 && all(is.finite(yrr))) {
        df <- df[df$Year >= yrr[1] & df$Year <= yrr[2], , drop = FALSE]
      }
      df <- df[df$Month %in% months_sel, , drop = FALSE]
    }
    out <- list()
    plot_mode <- f_get_plot_input_mode()
    out[[1]] <- data.frame(metric = "dataset", value = ds, stringsAsFactors = FALSE)
    out[[2]] <- data.frame(metric = "preset", value = as.character(ifelse(is.null(input$plotPreset), "custom", input$plotPreset)), stringsAsFactors = FALSE)
    out[[3]] <- data.frame(metric = "scenario_view", value = plot_mode, stringsAsFactors = FALSE)
    if (plot_mode %in% c("scenario", "compare")) {
      scenario_params <- f_effective_scenario_params()
      soil_changes <- f_soil_param_change_strings(scenario_params, applied_only = TRUE)
      out[[length(out) + 1]] <- data.frame(metric = "scenario_preset", value = as.character(scenario_params$preset), stringsAsFactors = FALSE)
      out[[length(out) + 1]] <- data.frame(metric = "scenario_scope", value = scenario_params$scope, stringsAsFactors = FALSE)
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_catchment_ids",
        value = if (scenario_params$scope == "selected") paste(scenario_params$ws_ids, collapse = ",") else "all",
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_start_year",
        value = ifelse(is.na(scenario_params$start_year), "all", as.character(scenario_params$start_year)),
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_climate",
        value = paste0(
          "TempDelta=", sprintf("%+.1f", scenario_params$temp_delta), "C; ",
          "TempScale=", sprintf("%+.1f", scenario_params$temp_pct), "%; ",
          "Prcp=", sprintf("%+.1f", scenario_params$prcp_pct), "%"
        ),
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_vegetation_pet",
        value = paste0(
          "LAI=", sprintf("%+.1f", scenario_params$lai_pct), "%; ",
          "PET=", sprintf("%+.1f", scenario_params$pet_pct), "%"
        ),
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_impervious_lc_shift",
        value = paste0(
          "Impervious=", sprintf("%+.1f", scenario_params$imp_pct), "%; ",
          "Shift=", sprintf("%+.1f", scenario_params$shift_pct), "% (",
          ifelse(nzchar(scenario_params$from_lc), scenario_params$from_lc, "NA"),
          " -> ",
          ifelse(nzchar(scenario_params$to_lc), scenario_params$to_lc, "NA"),
          ")"
        ),
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_soil_enabled",
        value = ifelse(isTRUE(scenario_params$soil_enabled), "true", "false"),
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_soil_nonzero_count",
        value = ifelse(isTRUE(scenario_params$soil_enabled), as.character(length(soil_changes)), "0"),
        stringsAsFactors = FALSE
      )
      out[[length(out) + 1]] <- data.frame(
        metric = "scenario_soil_changes",
        value = ifelse(isTRUE(scenario_params$soil_enabled) && length(soil_changes) > 0, paste(soil_changes, collapse = ", "), "none"),
        stringsAsFactors = FALSE
      )
    }
    out[[length(out) + 1]] <- data.frame(metric = "watersheds_selected", value = as.character(length(ws_sel)), stringsAsFactors = FALSE)
    out[[length(out) + 1]] <- data.frame(metric = "rows_after_filters", value = as.character(nrow(df)), stringsAsFactors = FALSE)
    vars_selected <- input$plotVarPicker
    if (is.null(vars_selected) || length(vars_selected) < 1) vars_selected <- input$plotvar
    vars_selected <- unique(as.character(vars_selected))
    vars_selected <- vars_selected[nzchar(vars_selected)]
    out[[length(out) + 1]] <- data.frame(
      metric = "variables_selected",
      value = ifelse(length(vars_selected) > 0, paste(vars_selected, collapse = ","), "all/default"),
      stringsAsFactors = FALSE
    )
    if ("WS_ID" %in% names(df)) {
      out[[length(out) + 1]] <- data.frame(metric = "watersheds_in_filtered_data", value = as.character(length(unique(df$WS_ID))), stringsAsFactors = FALSE)
    }
    if (all(c("Year", "Month") %in% names(df)) && nrow(df) > 0) {
      dd <- suppressWarnings(as.Date(sprintf("%04d-%02d-01", as.integer(df$Year), as.integer(df$Month))))
      dd <- dd[!is.na(dd)]
      if (length(dd) > 0) {
        out[[length(out) + 1]] <- data.frame(metric = "date_start", value = as.character(min(dd)), stringsAsFactors = FALSE)
        out[[length(out) + 1]] <- data.frame(metric = "date_end", value = as.character(max(dd)), stringsAsFactors = FALSE)
      }
    }
    if (nrow(df) < 1) {
      out[[length(out) + 1]] <- data.frame(metric = "status", value = "No rows remain after filters.", stringsAsFactors = FALSE)
    }
    bind_rows(out)
  }

  f_build_station_plot_summary_df <- function() {
    if (is.null(resultOutput[["Station_output"]]) ||
        !is.data.frame(resultOutput[["Station_output"]]) ||
        nrow(resultOutput[["Station_output"]]) < 1) {
      return(data.frame(run = "Current", variable = "status", min = NA_real_, median = NA_real_, max = NA_real_, missing = NA_integer_, note = "No simulation output available.", stringsAsFactors = FALSE))
    }
    if (!"Date" %in% names(resultOutput[["Station_output"]])) {
      return(data.frame(run = "Current", variable = "status", min = NA_real_, median = NA_real_, max = NA_real_, missing = NA_integer_, note = "Simulation output is missing Date.", stringsAsFactors = FALSE))
    }

    vars_map <- c("P" = "prcp", "Q_total" = "WaYldTot", "ET" = "aetTot", "PET" = "PET", "PET_hamon" = "PET_hamon", "Q_baseflow" = "WYBase", "Q_interflow" = "WYInter", "Q_surfaceflow" = "WYSurface", "GEP" = "GEP")
    upper_selected <- "UPPER_stack" %in% input$plotvars
    lower_selected <- "LOWER_stack" %in% input$plotvars
    sel_vars <- unname(vars_map[input$plotvars])
    sel_vars <- sel_vars[!is.na(sel_vars)]
    if (upper_selected) sel_vars <- c(sel_vars, "uztwc", "uzfwc")
    if (lower_selected) sel_vars <- c(sel_vars, "lztwc", "lzfpc", "lzfsc")
    sel_vars <- unique(sel_vars)
    sel_vars <- sel_vars[sel_vars %in% names(resultOutput[["Station_output"]])]
    if (length(sel_vars) < 1) {
      return(data.frame(run = "Current", variable = "status", min = NA_real_, median = NA_real_, max = NA_real_, missing = NA_integer_, note = "No selected variables found in simulation output.", stringsAsFactors = FALSE))
    }

    plot_dates <- as.Date(input$plotSimDaterange)
    df_cur <- resultOutput[["Station_output"]]
    if (!is.null(plot_dates) && length(plot_dates) == 2 && !any(is.na(plot_dates))) {
      df_cur <- df_cur |>
        dplyr::filter(Date >= plot_dates[1] & Date <= plot_dates[2])
    }

    summarize_vars <- function(df, run_label) {
      bind_rows(lapply(sel_vars, function(vn) {
        vv <- suppressWarnings(as.numeric(df[[vn]]))
        data.frame(
          run = run_label,
          variable = vn,
          min = if (all(is.na(vv))) NA_real_ else min(vv, na.rm = TRUE),
          median = if (all(is.na(vv))) NA_real_ else stats::median(vv, na.rm = TRUE),
          max = if (all(is.na(vv))) NA_real_ else max(vv, na.rm = TRUE),
          missing = sum(is.na(vv)),
          note = "",
          stringsAsFactors = FALSE
        )
      }))
    }

    out <- summarize_vars(df_cur, "Current")
    if (isTRUE(resultOutput[["run_is_scenario"]]) &&
        !is.null(resultOutput_baseline) &&
        is.data.frame(resultOutput_baseline$Station_output) &&
        nrow(resultOutput_baseline$Station_output) > 0) {
      df_base <- resultOutput_baseline$Station_output
      if (!is.null(plot_dates) && length(plot_dates) == 2 && !any(is.na(plot_dates)) && "Date" %in% names(df_base)) {
        df_base <- df_base |>
          dplyr::filter(Date >= plot_dates[1] & Date <= plot_dates[2])
      }
      out <- bind_rows(out, summarize_vars(df_base, "Baseline"))
    }
    out
  }

  f_set_val_plot_message("Run validation to generate the plot.")
  f_set_val_compare_message("Run validation to generate the interactive Flow + Climate + Soil comparison.")
  f_set_cal_plot_message("Run calibration to generate the plot.")

  output$sensitivityStatusCard <- renderUI({
    status_txt <- if (is.null(sensitivity_state$status)) "" else as.character(sensitivity_state$status)
    if (!nzchar(status_txt)) status_txt <- "Run sensitivity to generate parameter screening results."
    ready <- !is.null(sensitivity_state$ranking) && is.data.frame(sensitivity_state$ranking) && nrow(sensitivity_state$ranking) > 0
    tags$div(class = ifelse(ready, "status-banner status-ready", "status-banner status-warning"), status_txt)
  })

  output$outSensitivityRanking <- renderPlotly({
    rr <- sensitivity_state$ranking
    if (is.null(rr) || !is.data.frame(rr) || nrow(rr) < 1) {
      return(f_message_plot("Run sensitivity to generate ranking plots.", title = "Sensitivity Ranking"))
    }
    if ("metric" %in% names(rr)) {
      plt <- rr |>
        ggplot(aes(x = reorder(parameter, mu_star), y = mu_star, fill = metric, text = paste0("metric=", metric, "<br>parameter=", parameter, "<br>mu*=", round(mu_star, 4)))) +
        geom_col(position = "dodge") +
        coord_flip() +
        labs(x = "Parameter", y = "mu*", title = "Site-specific Morris ranking by metric", fill = "Metric") +
        theme_ning(size.axis = 10, size.title = 12)
      return(ggplotly(plt, tooltip = "text"))
    }
    plt <- rr |>
      ggplot(aes(x = reorder(parameter, mu_star), y = mu_star, text = paste0("parameter=", parameter, "<br>mu*=", round(mu_star, 4), "<br>sigma=", round(sigma, 4)))) +
      geom_col(fill = "#2a6e9f") +
      coord_flip() +
      labs(x = "Parameter", y = "mu*", title = "Global Morris aggregated ranking") +
      theme_ning(size.axis = 10, size.title = 12)
    ggplotly(plt, tooltip = "text")
  })

  f_download_run <- function(filename, directory) {
    downloadHandler(
      filename = function() filename,
      content = function(file) {
        run_dir <- directory()
        req(nzchar(run_dir), dir.exists(run_dir))
        zip::zipr(file, list.files(run_dir, full.names = TRUE), root = run_dir)
      },
      contentType = "application/zip"
    )
  }
  output$downloadValidation <- f_download_run("rWaSSI_validation.zip", function() val_compare_state$run_dir)
  output$downloadCalibration <- f_download_run("rWaSSI_calibration.zip", calibration_run_dir)
  output$downloadSensitivity <- f_download_run("rWaSSI_sensitivity.zip", function() sensitivity_state$run_dir)
  output$calibrationDownloadControl <- renderUI({
    if (public_mode && nzchar(calibration_run_dir())) {
      downloadButton("downloadCalibration", "Download calibration files (.zip)")
    }
  })
  output$sensitivityDownloadControl <- renderUI({
    if (public_mode && nzchar(sensitivity_state$run_dir)) {
      downloadButton("downloadSensitivity", "Download sensitivity files (.zip)")
    }
  })

  output$outValCompareLink <- renderUI({
    if (public_mode) {
      if (!nzchar(val_compare_state$run_dir)) {
        return(tags$span(class = "muted-note", "Run validation to generate comparison HTML and CSV files."))
      }
      return(downloadButton("downloadValidation", "Download validation files (.zip)"))
    }
    href_monthly <- if (is.null(val_compare_state$html_href_monthly)) "" else as.character(val_compare_state$html_href_monthly)
    href_annual <- if (is.null(val_compare_state$html_href_annual)) "" else as.character(val_compare_state$html_href_annual)
    csv_path_monthly <- if (is.null(val_compare_state$csv_path_monthly)) "" else as.character(val_compare_state$csv_path_monthly)
    csv_path_annual <- if (is.null(val_compare_state$csv_path_annual)) "" else as.character(val_compare_state$csv_path_annual)
    run_dir <- if (is.null(val_compare_state$run_dir)) "" else as.character(val_compare_state$run_dir)
    annual_year_type <- f_val_normalize_year_type(val_compare_state$annual_year_type)
    active_scale <- if (is.null(input$plotValScale)) "Monthly" else as.character(input$plotValScale)
    selected_year_type <- f_val_normalize_year_type(input$plotValYearType)

    if (!nzchar(href_monthly) && !nzchar(href_annual)) {
      return(tags$span(class = "muted-note", "Run validation to generate comparison HTML and CSV files."))
    }
    tags$div(
      if (nzchar(href_monthly)) {
        tags$a("Open latest validation comparison HTML (Monthly)", href = href_monthly, target = "_blank")
      } else {
        tags$span(class = "muted-note", "Monthly comparison HTML is unavailable.")
      },
      tags$br(),
      if (nzchar(href_annual)) {
        tags$a(
          paste0("Open latest validation comparison HTML (Annual: ", annual_year_type, ")"),
          href = href_annual,
          target = "_blank"
        )
      } else {
        tags$span(class = "muted-note", "Annual comparison HTML is unavailable.")
      },
      tags$br(),
      tags$span(class = "muted-note", paste0("Run folder: ", run_dir)),
      tags$br(),
      tags$span(class = "muted-note", paste0("CSV (monthly): ", ifelse(nzchar(csv_path_monthly), basename(csv_path_monthly), "(not available)"))),
      tags$br(),
      tags$span(class = "muted-note", paste0("CSV (annual): ", ifelse(nzchar(csv_path_annual), basename(csv_path_annual), "(not available)"))),
      tags$br(),
      tags$span(
        class = "muted-note",
        paste0(
          "Active comparison view: ",
          active_scale,
          if (identical(active_scale, "Annual")) paste0(" / ", selected_year_type) else ""
        )
      )
    )
  })

  output$inputReadinessBanner <- renderUI({
    input_health_version()
    health <- f_compute_input_health()
    f_readiness_banner_ui(health$readiness, title_text = "Input Readiness")
  })

  output$inputReadinessBannerPrep <- renderUI({
    input_health_version()
    if (!length(data_input)) return(div(class = "status-banner status-message",
      "No model input tables yet. Select your source files and process them, or load prepared tables under Upload tables."))
    health <- f_compute_input_health()
    f_readiness_banner_ui(health$readiness, title_text = "Simulation readiness")
  })

  output$simReadinessBanner <- renderUI({
    input_health_version()
    input$simActionMode
    input$dateSimulation
    input$StationID
    health <- f_compute_input_health()
    issues <- f_validate_sim_request()
    has_error <- any(issues$severity == "error")
    has_warning <- any(issues$severity == "warning")
    status <- if (!health$readiness$can_run || has_error) "Blocked" else if (has_warning) "Warnings" else "Ready"
    headline <- if (status == "Ready") {
      "Simulation is ready to run."
    } else if (status == "Warnings") {
      "Simulation can run with warnings."
    } else {
      "Simulation is blocked until required issues are fixed."
    }
    detail <- issues |>
      dplyr::filter(severity %in% c("error", "warning")) |>
      dplyr::slice_head(n = 3) |>
      dplyr::pull(message) |>
      paste(collapse = " | ")
    f_readiness_banner_ui(list(status = status, headline = headline, detail = detail), title_text = "Simulation Readiness")
  })

  output$inputSummaryKpis <- renderUI({
    input_health_version()
    health <- f_compute_input_health()
    f_kpi_cards_ui(health$kpi)
  })

  output$inputSummaryKpisPrep <- renderUI({
    input_health_version()
    health <- f_compute_input_health()
    f_kpi_cards_ui(health$kpi)
  })

  f_make_input_coverage_plot <- function() {
    cov <- f_build_input_coverage(data_input)
    if (!is.data.frame(cov) || nrow(cov) < 1) {
      return(f_message_plot("Upload/read inputs to view climate/LAI coverage.", title = "Input Coverage"))
    }
    cov <- cov |>
      mutate(
        start = as.Date(start_date),
        end = as.Date(end_date),
        dataset = factor(dataset, levels = rev(unique(dataset))),
        hover = paste0(
          "Dataset: ", dataset,
          "<br>Start: ", ifelse(nzchar(start_date), start_date, "NA"),
          "<br>End: ", ifelse(nzchar(end_date), end_date, "NA"),
          "<br>Records: ", records,
          "<br>WS_ID count: ", ws_count,
          "<br>Invalid dates: ", invalid_dates
        )
      ) |>
      filter(!is.na(start), !is.na(end))

    if (nrow(cov) < 1) {
      return(f_message_plot("No valid Year/Month ranges found for Climate/LAI.", title = "Input Coverage"))
    }

    p_cov <- ggplot(cov, aes(y = dataset, x = start, xend = end, yend = dataset, color = dataset, text = hover)) +
      geom_segment(linewidth = 6, lineend = "round", alpha = 0.8) +
      geom_point(aes(x = start), size = 2.6) +
      geom_point(aes(x = end), size = 2.6) +
      labs(x = "Date", y = NULL) +
      theme_ning(size.axis = 10, size.title = 11) +
      theme(legend.position = "none")
    ggplotly(p_cov, tooltip = "text")
  }

  output$inputCoveragePlot <- renderPlotly({
    input_health_version()
    f_make_input_coverage_plot()
  })

  output$inputCoveragePlotPrep <- renderPlotly({
    input_health_version()
    tryCatch(f_make_input_coverage_plot(), error = function(e) {
      isolate({
        f_report_error("processing", "Input coverage plot", e)
        prep_action_status$process <- list(type = "error", message = paste("Coverage plot failed:", rwassi_error_text(e)))
      })
      f_message_plot(rwassi_error_text(e), title = "Input coverage plot error")
    })
  })

  output$inputFileInventoryTable <- DT::renderDT({
    input_health_version()
    inv <- f_collect_input_file_inventory()
    if (!is.data.frame(inv) || nrow(inv) < 1) {
      inv <- data.frame(Status = "No input files have been uploaded/selected yet.", stringsAsFactors = FALSE)
    }
    f_datatable(
      inv,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 8, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  }, server = FALSE)

  output$inputQualityTable <- DT::renderDT({
    input_health_version()
    qa <- f_compute_input_health()$readiness$quality
    if (!is.data.frame(qa) || nrow(qa) < 1) {
      qa <- data.frame(severity = "info", dataset = "Input", check = "Status", message = "No checks available yet.", stringsAsFactors = FALSE)
    }
    qa <- qa |>
      mutate(
        severity_badge = paste0("<span class='", f_status_chip_class(severity), "'>", toupper(severity), "</span>")
      ) |>
      dplyr::select(severity_badge, dataset, check, message)

    f_datatable(
      qa,
      rownames = FALSE,
      escape = FALSE,
      options = list(pageLength = 10, autoWidth = TRUE, scrollX = TRUE, dom = "tip"),
      colnames = c("Severity", "Dataset", "Check", "Message")
    )
  }, server = FALSE)

  output$downloadInputQaReport <- downloadHandler(
    filename = function() paste0("Input_QA_", format(Sys.Date(), "%Y%m%d"), ".zip"),
    content = function(file) {
      tmp_dir <- tempfile("input_qa_")
      dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
      health <- f_compute_input_health()
      write.csv(health$kpi, file.path(tmp_dir, "input_kpis.csv"), row.names = FALSE)
      write.csv(health$readiness$quality, file.path(tmp_dir, "input_quality_checks.csv"), row.names = FALSE)
      write.csv(health$coverage, file.path(tmp_dir, "input_coverage.csv"), row.names = FALSE)
      write.csv(f_collect_input_file_inventory(), file.path(tmp_dir, "input_file_inventory.csv"), row.names = FALSE)
      zip::zipr(zipfile = file, files = list.files(tmp_dir, full.names = TRUE), root = tmp_dir)
    }
  )

  observe({
    input_health_version()
    input$simActionMode
    input$dateSimulation
    input$StationID
    input$plotWsPicker
    issues <- f_validate_sim_request()
    has_sim_error <- any(issues$severity == "error")
    sim_err_msg <- issues |>
      dplyr::filter(severity == "error") |>
      dplyr::slice_head(n = 2) |>
      dplyr::pull(message)
    readiness <- f_build_input_readiness(data_input)
    disable_reason <- c()
    if (!readiness$can_run) disable_reason <- c(disable_reason, readiness$detail)
    if (has_sim_error) disable_reason <- c(disable_reason, sim_err_msg)
    disable_reason <- paste(disable_reason[nzchar(disable_reason)], collapse = " | ")
    if (!nzchar(disable_reason)) disable_reason <- ""
    disable_flag <- !readiness$can_run || has_sim_error
    session$sendCustomMessage(
      "toggle_button_state",
      list(id = "runSimulation", disabled = disable_flag, title = disable_reason)
    )
  })

  observeEvent(input$simActionMode, {
    mode_state <- f_sim_mode_state()
    updateCheckboxInput(session, "scenarioEnable", value = mode_state$scenario_enabled)
    run_label <- switch(input$simActionMode, scenario = "Run scenario",
                        compare = "Run comparison", "Run baseline")
    updateActionButton(session, "runSimulation", label = run_label)
  }, ignoreInit = FALSE)

  observeEvent(input$simQuickPreset, {
    preset_map <- c(
      none = "Custom",
      drought = "Drought adaptation (hotter, drier, greener)",
      reforest = "Reforestation & restoration",
      urban = "Urban expansion"
    )
    quick <- if (is.null(input$simQuickPreset) || !nzchar(input$simQuickPreset)) "none" else as.character(input$simQuickPreset)[1]
    if (!quick %in% names(preset_map)) quick <- "none"
    updateSelectInput(session, "scenarioPreset", selected = preset_map[[quick]])
    if (!identical(quick, "none")) {
      f_update_mode_input("simActionMode", selected = "scenario")
      updateCheckboxInput(session, "scenarioEnable", value = TRUE)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$plotPreset, {
    preset <- if (is.null(input$plotPreset)) "custom" else as.character(input$plotPreset)[1]
    if (identical(preset, "climate_quick")) {
      updateSelectInput(session, "daname2plot", selected = "Climate")
      updateCheckboxInput(session, "plotannualinput", value = FALSE)
      updateSelectInput(session, "plotwsidstyle", selected = "facet")
    } else if (identical(preset, "lai_lc")) {
      updateSelectInput(session, "daname2plot", selected = "LAI")
      updateCheckboxInput(session, "plotannualinput", value = FALSE)
      updateSelectInput(session, "plotGroupBy", selected = "landcover")
      updateSelectInput(session, "plotwsidstyle", selected = "color")
    } else if (identical(preset, "pet_trend")) {
      updateSelectInput(session, "daname2plot", selected = "PET")
      updateCheckboxInput(session, "plotannualinput", value = FALSE)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$plotCompareToggle, {
    mode <- if (isTRUE(input$plotCompareToggle)) "compare" else "baseline"
    updateSelectInput(session, "plotInputScenarioView", selected = mode)
  }, ignoreInit = FALSE)

  observeEvent(input$plotWsPicker, {
    ws <- as.character(input$plotWsPicker)
    ws <- ws[nzchar(ws)]
    updateTextInput(session, "plotWatershedID", value = paste(ws, collapse = ","))
  }, ignoreInit = FALSE)

  observeEvent(input$plotVarPicker, {
    vv <- as.character(input$plotVarPicker)
    vv <- vv[nzchar(vv)]
    updateSelectizeInput(session, "plotvar", selected = vv, server = FALSE)
  }, ignoreInit = FALSE)

  observeEvent(input$plotReset, {
    updateSelectInput(session, "plotPreset", selected = "custom")
    updateSelectInput(session, "daname2plot", selected = "Climate")
    f_update_switch_input("plotCompareToggle", FALSE)
    updateSelectInput(session, "plotInputScenarioView", selected = "baseline")
    updateCheckboxInput(session, "plotannualinput", value = FALSE)
    updateSelectInput(session, "plotwsidstyle", selected = "color")
    updateSelectInput(session, "plotGroupBy", selected = "landcover")
    updateCheckboxInput(session, "plotShowPoints", value = FALSE)
    updateSliderInput(session, "plotyrrange", value = c(2000, 2010))
    updateCheckboxGroupInput(session, "plotmonths", selected = 1:12)
    f_update_dynamic_input_choices("Climate")
    output$Plotinput <- renderPlotly({
      f_message_plot("Filters were reset. Click 'Update chart' to render a new view.", title = "Input Data Plot")
    })
    f_set_plot_input_preview(
      df = NULL,
      note = "Filters were reset. Click 'Update chart' to refresh preview data.",
      dataset = "Climate",
      mode = "baseline"
    )
  })

  output$plotInputContextCard <- renderUI({
    input_health_version()
    issues <- f_validate_plot_request()
    has_error <- any(issues$severity == "error")
    has_warning <- any(issues$severity == "warning")
    status <- if (has_error) "Blocked" else if (has_warning) "Warnings" else "Ready"
    headline <- if (status == "Ready") {
      "Plot request is ready."
    } else if (status == "Warnings") {
      "Plot request can proceed, but review warnings."
    } else {
      "Plot request is blocked until input issues are resolved."
    }
    detail <- issues |>
      dplyr::filter(severity %in% c("error", "warning")) |>
      dplyr::slice_head(n = 2) |>
      dplyr::pull(message) |>
      paste(collapse = " | ")
    banner <- f_readiness_banner_ui(
      list(status = status, headline = headline, detail = detail),
      title_text = "Plot Request"
    )
    summary_df <- f_build_plot_input_summary_df()
    kpi_metric_ids <- c(
      "dataset",
      "preset",
      "scenario_view",
      "scenario_preset",
      "scenario_scope",
      "scenario_catchment_ids",
      "scenario_start_year",
      "scenario_soil_enabled",
      "scenario_soil_nonzero_count",
      "watersheds_selected",
      "rows_after_filters"
    )
    kpi_df <- summary_df |>
      dplyr::filter(metric %in% kpi_metric_ids) |>
      dplyr::mutate(label = gsub("_", " ", metric), value = as.character(value)) |>
      dplyr::select(label, value)
    tags$div(
      banner,
      f_kpi_cards_ui(kpi_df)
    )
  })

  output$plotInputSummaryTable <- DT::renderDT({
    input_health_version()
    dd <- f_build_plot_input_summary_df()
    if (!is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(metric = "status", value = "No summary available.", stringsAsFactors = FALSE)
    }
    f_datatable(
      dd,
      rownames = FALSE,
      options = list(pageLength = 8, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$plotInputWarningsTable <- DT::renderDT({
    input_health_version()
    dd <- f_validate_plot_request()
    if (!is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(severity = "info", item = "Status", message = "No warnings.", stringsAsFactors = FALSE)
    }
    dd <- dd |>
      mutate(severity_badge = paste0("<span class='", f_status_chip_class(severity), "'>", toupper(severity), "</span>")) |>
      dplyr::select(severity_badge, item, message)
    f_datatable(
      dd,
      rownames = FALSE,
      escape = FALSE,
      options = list(pageLength = 8, autoWidth = TRUE, scrollX = TRUE, dom = "tip"),
      colnames = c("Severity", "Item", "Message")
    )
  })

  output$plotInputPreviewCard <- renderUI({
    note <- if (is.null(plot_input_preview_state$note)) "" else as.character(plot_input_preview_state$note)
    dataset <- if (is.null(plot_input_preview_state$dataset)) "" else as.character(plot_input_preview_state$dataset)
    mode <- if (is.null(plot_input_preview_state$mode)) "" else as.character(plot_input_preview_state$mode)
    tags$div(
      class = "status-banner status-ready",
      if (nzchar(dataset)) paste0("Dataset: ", dataset) else "Dataset: (none)",
      tags$br(),
      if (nzchar(mode)) paste0("Scenario view: ", mode) else "Scenario view: baseline",
      tags$br(),
      if (nzchar(note)) note else "Click 'Update chart' to load a preview."
    )
  })

  output$plotInputPreviewTable <- DT::renderDT({
    dd <- plot_input_preview_state$data
    if (!is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(Status = "No preview available. Click 'Update chart'.", stringsAsFactors = FALSE)
      return(
        f_datatable(
          dd,
          rownames = FALSE,
          options = list(pageLength = 5, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
        )
      )
    }

    if (nrow(dd) > 500) dd <- head(dd, 500)
    f_datatable(
      dd,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$printWatershedinfo <- renderPrint({
    dd <- plot_input_preview_state$data
    if (!is.data.frame(dd) || nrow(dd) < 1) {
      cat("No preview data are available yet.\n")
      return()
    }
    cat("Rows in preview:", nrow(dd), "\n")
    if ("WS_ID" %in% names(dd)) {
      ws_vals <- unique(as.character(dd$WS_ID))
      ws_vals <- ws_vals[nzchar(ws_vals)]
      cat("Unique WS_ID count:", length(ws_vals), "\n")
      if (length(ws_vals) > 0) cat("WS_ID sample:", paste(head(ws_vals, 15), collapse = ", "), "\n")
    } else {
      cat("WS_ID is not present in this preview dataset.\n")
    }
    if ("Date" %in% names(dd)) {
      dd_date <- suppressWarnings(as.Date(dd$Date))
      dd_date <- dd_date[!is.na(dd_date)]
      if (length(dd_date) > 0) {
        cat("Date span:", as.character(min(dd_date)), "to", as.character(max(dd_date)), "\n")
      }
    } else if ("Year" %in% names(dd)) {
      yrs <- suppressWarnings(as.integer(dd$Year))
      yrs <- yrs[is.finite(yrs)]
      if (length(yrs) > 0) {
        cat("Year span:", min(yrs), "to", max(yrs), "\n")
      }
    }
  })

  output$simRunContextCard <- renderUI({
    input_health_version()
    run_result_version()
    input$runSimulation
    input$simActionMode
    input$StationID
    input$dateSimulation
    input$Input_routingmethod
    input$Input_pet_adj
    ctx <- f_build_sim_context()
    if (!is.data.frame(ctx) || nrow(ctx) < 1) {
      return(tags$div(class = "status-banner status-warning", "Run context is not available yet."))
    }
    kpi_df <- ctx |>
      dplyr::mutate(
        label = tools::toTitleCase(gsub("_", " ", as.character(item))),
        value = as.character(value)
      ) |>
      dplyr::select(label, value)
    tags$div(
      tags$h4("Run Context"),
      f_kpi_cards_ui(kpi_df)
    )
  })

  output$simScenarioDiffCard <- renderUI({
    run_result_version()
    input$runSimulation
    baseline_ready <- !is.null(resultOutput_baseline) &&
      is.data.frame(resultOutput_baseline$Station_output) &&
      nrow(resultOutput_baseline$Station_output) > 0
    scenario_ready <- isTRUE(resultOutput[["run_is_scenario"]]) &&
      is.data.frame(resultOutput[["Station_output"]]) &&
      nrow(resultOutput[["Station_output"]]) > 0
    if (!scenario_ready) {
      return(tags$div(class = "status-banner status-warning", "Run a scenario simulation to populate scenario-vs-baseline differences."))
    }
    if (!baseline_ready) {
      return(tags$div(class = "status-banner status-warning", "Baseline run is not available. Compare mode will fallback to scenario-only plots."))
    }
    tags$div(class = "status-banner status-ready", "Baseline and scenario outputs are available for comparison. The plot below shows Scenario - Baseline.")
  })

  output$simScenarioDiffPlot <- renderPlotly({
    run_result_version()
    input$runSimulation
    input$plotvars
    input$plotScaleOutput
    input$plotSimDaterange

    baseline_ready <- !is.null(resultOutput_baseline) &&
      is.data.frame(resultOutput_baseline$Station_output) &&
      nrow(resultOutput_baseline$Station_output) > 0
    scenario_ready <- isTRUE(resultOutput[["run_is_scenario"]]) &&
      is.data.frame(resultOutput[["Station_output"]]) &&
      nrow(resultOutput[["Station_output"]]) > 0
    if (!scenario_ready) {
      return(f_message_plot("Run a scenario simulation to generate a difference plot.", title = "Scenario - Baseline Difference"))
    }
    if (!baseline_ready) {
      return(f_message_plot("Run a baseline simulation first, then run scenario to compute differences.", title = "Scenario - Baseline Difference"))
    }

    ds <- resultOutput[["Station_output"]]
    db <- resultOutput_baseline$Station_output
    if (!all(c("Date") %in% names(ds)) || !all(c("Date") %in% names(db))) {
      return(f_message_plot("Date column is missing in baseline/scenario outputs.", title = "Scenario - Baseline Difference"))
    }
    ds <- ds |> mutate(Date = as.Date(Date))
    db <- db |> mutate(Date = as.Date(Date))
    if (all(is.na(ds$Date)) || all(is.na(db$Date))) {
      return(f_message_plot("Baseline/scenario dates are invalid.", title = "Scenario - Baseline Difference"))
    }

    plot_dates <- as.Date(input$plotSimDaterange)
    if (!is.null(plot_dates) && length(plot_dates) == 2 && !any(is.na(plot_dates))) {
      ds <- ds |> filter(Date >= plot_dates[1] & Date <= plot_dates[2])
      db <- db |> filter(Date >= plot_dates[1] & Date <= plot_dates[2])
    }

    vars_sel <- c("P" = "prcp", "Q_total" = "WaYldTot", "ET" = "aetTot", "PET" = "PET", "PET_hamon" = "PET_hamon", "Q_baseflow" = "WYBase", "Q_interflow" = "WYInter", "Q_surfaceflow" = "WYSurface", "GEP" = "GEP")
    upper_selected <- "UPPER_stack" %in% input$plotvars
    lower_selected <- "LOWER_stack" %in% input$plotvars
    outputlevels <- c("WaYldTot", "WYBase", "WYInter", "WYSurface", "rain", "prcp", "aetTot", "PET", "PET_hamon", "GEP", "lztwc", "uztwc", "uzfwc", "lzfpc", "lzfsc")
    outputlabels <- c("Total flow", "Base flow", "Interflow", "Surface flow", "Effective rainfall", "Precipitation", "Evapotranspiration", "Potential ET", "Hamon PET", "Gross ecosystem productivity", "LZTWC", "UZTWC", "UZFWC", "LZFPC", "LZFSC")
    label_map <- setNames(outputlabels, outputlevels)

    sel_vars <- unname(vars_sel[input$plotvars])
    sel_vars <- sel_vars[!is.na(sel_vars)]
    if (upper_selected) sel_vars <- c(sel_vars, "uztwc", "uzfwc")
    if (lower_selected) sel_vars <- c(sel_vars, "lztwc", "lzfpc", "lzfsc")
    sel_vars <- unique(sel_vars)
    sel_vars <- intersect(sel_vars, intersect(names(ds), names(db)))
    if (length(sel_vars) < 1) {
      return(f_message_plot("Select at least one variable available in both baseline and scenario outputs.", title = "Scenario - Baseline Difference"))
    }

    scale_sel <- if (is.null(input$plotScaleOutput)) "Monthly" else as.character(input$plotScaleOutput)[1]
    if (!scale_sel %in% c("Monthly", "Annual", "Monthly average")) scale_sel <- "Monthly"

    if (identical(scale_sel, "Annual")) {
      ds_agg <- ds |>
        mutate(Year = year(Date)) |>
        group_by(Year) |>
        summarise(across(all_of(sel_vars), ~if (cur_column() %in% c("uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")) mean(.x, na.rm = TRUE) else sum(.x, na.rm = TRUE)), .groups = "drop")
      db_agg <- db |>
        mutate(Year = year(Date)) |>
        group_by(Year) |>
        summarise(across(all_of(sel_vars), ~if (cur_column() %in% c("uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")) mean(.x, na.rm = TRUE) else sum(.x, na.rm = TRUE)), .groups = "drop")
      cmp <- inner_join(ds_agg, db_agg, by = "Year", suffix = c("_scenario", "_baseline"))
      x_col <- "Year"
    } else if (identical(scale_sel, "Monthly average")) {
      ds_agg <- ds |>
        mutate(Month = month(Date)) |>
        group_by(Month) |>
        summarise(across(all_of(sel_vars), ~mean(.x, na.rm = TRUE)), .groups = "drop")
      db_agg <- db |>
        mutate(Month = month(Date)) |>
        group_by(Month) |>
        summarise(across(all_of(sel_vars), ~mean(.x, na.rm = TRUE)), .groups = "drop")
      cmp <- inner_join(ds_agg, db_agg, by = "Month", suffix = c("_scenario", "_baseline"))
      x_col <- "Month"
    } else {
      ds_agg <- ds |> dplyr::select(Date, all_of(sel_vars))
      db_agg <- db |> dplyr::select(Date, all_of(sel_vars))
      cmp <- inner_join(ds_agg, db_agg, by = "Date", suffix = c("_scenario", "_baseline"))
      x_col <- "Date"
    }

    if (!is.data.frame(cmp) || nrow(cmp) < 1) {
      return(f_message_plot("No overlapping baseline/scenario records found for the selected date range.", title = "Scenario - Baseline Difference"))
    }

    diff_cols <- character(0)
    for (vv in sel_vars) {
      sc_col <- paste0(vv, "_scenario")
      bl_col <- paste0(vv, "_baseline")
      df_col <- paste0(vv, "_diff")
      cmp[[df_col]] <- suppressWarnings(as.numeric(cmp[[sc_col]]) - as.numeric(cmp[[bl_col]]))
      diff_cols <- c(diff_cols, df_col)
    }

    dplot <- cmp |>
      pivot_longer(cols = all_of(diff_cols), names_to = "Variable", values_to = "Diff") |>
      mutate(
        Variable = gsub("_diff$", "", Variable),
        VariableLabel = ifelse(Variable %in% names(label_map), label_map[Variable], Variable)
      )

    dplot$Value <- dplot$Diff
    dplot$Variable <- dplot$VariableLabel
    dplot$Run <- "Scenario − baseline"
    rwassi_simulation_chart(dplot, data.frame(), scale_sel, difference = TRUE)
  })

  output$simRunChecklist <- renderUI({
    input_health_version()
    input$runSimulation
    input$simActionMode
    input$StationID
    input$dateSimulation
    dd <- f_validate_sim_request()
    if (!is.data.frame(dd) || nrow(dd) < 1) return(NULL)
    tags$div(
      class = "table-wrap",
      tags$h4("Checklist"),
      tags$ul(
        lapply(seq_len(nrow(dd)), function(i) {
          tags$li(
            HTML(paste0(
              "<span class='", f_status_chip_class(dd$severity[i]), "'>",
              toupper(dd$severity[i]), "</span> ",
              "<strong>", dd$item[i], ":</strong> ",
              dd$message[i]
            ))
          )
        })
      )
    )
  })

  output$simRunEventsTable <- DT::renderDT({
    log_text <- inforprint$simulating
    dd <- f_build_run_events_df(log_text)
    dd <- dd |>
      mutate(severity_badge = paste0("<span class='", f_status_chip_class(severity), "'>", toupper(severity), "</span>")) |>
      dplyr::select(severity_badge, event)
    f_datatable(
      dd,
      rownames = FALSE,
      escape = FALSE,
      options = list(pageLength = 10, autoWidth = TRUE, scrollX = TRUE, dom = "tip"),
      colnames = c("Severity", "Event")
    )
  })

  output$simPlotSummaryTable <- DT::renderDT({
    input$plotsimOut
    dd <- f_build_station_plot_summary_df()
    f_datatable(
      dd,
      rownames = FALSE,
      options = list(pageLength = 8, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$calMetricsMatrixTable <- DT::renderDT({
    dd <- cal_metrics_matrix_state()
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(
        Period = "Status",
        N = NA_integer_,
        KGE = NA_real_,
        NSE = NA_real_,
        RMSE = NA_real_,
        PBIAS = NA_real_,
        note = "Run calibration to generate metrics.",
        stringsAsFactors = FALSE
      )
    }
    f_datatable(
      dd,
      rownames = FALSE,
      options = list(pageLength = 6, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$outSensitivityRankTable <- DT::renderDT({
    dd <- sensitivity_state$ranking
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(status = "Run sensitivity to populate ranking results.", stringsAsFactors = FALSE)
    }
    f_datatable(
      dd,
      rownames = FALSE,
      options = list(pageLength = 12, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$outSensitivityMetricTable <- DT::renderDT({
    dd <- sensitivity_state$metrics
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(status = "Site-specific mode will populate metric tables.", stringsAsFactors = FALSE)
    }
    f_datatable(
      dd,
      rownames = FALSE,
      options = list(pageLength = 12, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$outSensitivityDiagTable <- DT::renderDT({
    dd <- sensitivity_state$diagnostics
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(status = "No sensitivity diagnostics yet.", stringsAsFactors = FALSE)
    }
    f_datatable(
      dd,
      rownames = FALSE,
      options = list(pageLength = 8, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$mapReadinessBanner <- renderUI({
    rd <- f_build_map_readiness()
    f_readiness_banner_ui(rd, title_text = "Map Readiness")
  })

  output$mapVariableSummary <- renderUI({
    sm <- map_summary_state()
    if (is.null(sm)) {
      return(
        tags$div(
          class = "status-banner status-warning",
          "Plot a map to view selected-variable statistics."
        )
      )
    }
    tags$div(
      class = "kpi-grid",
      tags$div(class = "kpi-card", tags$div(class = "kpi-label", "Mode"), tags$div(class = "kpi-value", ifelse(is.null(sm$mode), "Current run", sm$mode))),
      tags$div(class = "kpi-card", tags$div(class = "kpi-label", "Variable"), tags$div(class = "kpi-value", sm$var)),
      tags$div(class = "kpi-card", tags$div(class = "kpi-label", "Min / Median / Max"), tags$div(class = "kpi-value", sm$stats)),
      tags$div(class = "kpi-card", tags$div(class = "kpi-label", "Missing"), tags$div(class = "kpi-value", as.character(sm$missing))),
      tags$div(class = "kpi-card", tags$div(class = "kpi-label", "Break Method"), tags$div(class = "kpi-value", sm$break_method))
    )
  })

  output$mapClassTable <- DT::renderDT({
    dd <- map_render_state$class_table
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(status = "Render a map to view class breaks and counts.", stringsAsFactors = FALSE)
    }
    f_datatable(
      dd, digits = NULL,
      rownames = FALSE,
      options = list(pageLength = 8, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$outMapDataTable <- DT::renderDT({
    dd <- map_render_state$data_table
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1) {
      dd <- data.frame(status = "Render a map to view watershed mapped values.", stringsAsFactors = FALSE)
    }
    f_datatable(
      dd, digits = NULL,
      rownames = FALSE,
      options = list(pageLength = 10, autoWidth = TRUE, scrollX = TRUE, dom = "tip")
    )
  })

  output$outresulthist <- renderPlotly({
    dd <- map_render_state$data_table
    if (is.null(dd) || !is.data.frame(dd) || nrow(dd) < 1 || !"map_value" %in% names(dd)) {
      return(f_message_plot("Render a map to view mapped-value distribution.", title = "Map Histogram"))
    }
    dd_valid <- dd |>
      mutate(map_value = suppressWarnings(as.numeric(map_value))) |>
      filter(is.finite(map_value))
    if (nrow(dd_valid) < 1) {
      return(f_message_plot("No valid numeric mapped values are available.", title = "Map Histogram"))
    }
    p <- ggplot(dd_valid, aes(x = map_value)) +
      geom_histogram(aes(y = after_stat(density)), bins = 20, colour = "black", fill = "white") +
      geom_density(alpha = 0.2, fill = "#FF6666") +
      labs(x = map_render_state$unit, y = "Density") +
      theme_ning()
    ggplotly(p)
  })

  output$outresultmap <- renderLeaflet({
    msf <- map_render_state$leaflet_sf
    if (is.null(msf)) msf <- map_render_state$map_sf
    if (is.null(msf) || !inherits(msf, "sf") || nrow(msf) < 1) {
      return(f_message_leaflet("Render a map to view spatial output."))
    }

    class_colors <- map_render_state$palette_colors
    if (is.null(class_colors) || length(class_colors) < 1) {
      return(f_message_leaflet("Map classes are unavailable for the current selection."))
    }
    if (!"No data" %in% names(class_colors)) {
      class_colors <- c(class_colors, "No data" = "#bdbdbd")
    }

    legend_colors <- rwassi_map_legend_colors(class_colors, input$mapLegendOrder)

    show_boundaries <- isTRUE(input$mapShowBoundaries)
    show_labels <- isTRUE(input$mapShowLabels)
    stroke_col <- ifelse(show_boundaries, "#666666", "transparent")
    stroke_wt <- ifelse(show_boundaries, 0.8, 0)
    fill_opacity <- suppressWarnings(as.numeric(map_render_state$opacity))
    if (!is.finite(fill_opacity)) fill_opacity <- 0.8
    fill_opacity <- min(max(fill_opacity, 0.2), 1)

    leaflet() |>
      addTiles(group = "OSM (default)") |>
      addProviderTiles("Esri.WorldImagery", group = "Esri.Imagery") |>
      addPolygons(
        data = msf,
        group = map_render_state$variable,
        weight = stroke_wt,
        color = stroke_col,
        opacity = 1,
        fillColor = ~ifelse(map_class %in% names(class_colors), class_colors[map_class], "#bdbdbd"),
        fillOpacity = fill_opacity,
        popup = ~map_popup,
        label = if (show_labels) ~paste0("WS_ID: ", WS_ID) else NULL,
        highlightOptions = highlightOptions(color = "white", weight = 2, bringToFront = TRUE)
      ) |>
      addLegend(
        position = "bottomright",
        colors = unname(legend_colors),
        labels = names(legend_colors),
        title = map_render_state$unit,
        opacity = 1
      ) |>
      addLayersControl(
        baseGroups = c("OSM (default)", "Esri.Imagery"),
        overlayGroups = c(map_render_state$variable),
        options = layersControlOptions(collapsed = FALSE)
      )
  })

  output$outresultboxbar <- renderPlotly({
    df <- map_render_state$lc_df
    if (is.null(df) || !is.data.frame(df) || nrow(df) < 1) {
      msg <- ifelse(nzchar(map_render_state$lc_note), map_render_state$lc_note, "No land-cover summary is available.")
      return(f_message_plot(msg, title = "Land-cover Summary"))
    }

    lc_available <- unique(as.character(df$LC))
    lc_selected <- intersect(as.character(input$lcnames), lc_available)
    if (length(lc_selected) < 1) lc_selected <- lc_available
    df <- df |>
      filter(as.character(LC) %in% lc_selected) |>
      mutate(LC = factor(as.character(LC), levels = lc_selected))

    kind <- if (is.null(map_render_state$lc_plot_kind)) "" else as.character(map_render_state$lc_plot_kind)
    p <- if (identical(kind, "bar")) {
      ggplot(df, aes(x = LC, y = value)) +
        geom_bar(stat = "identity", color = "gray50", fill = "#6baed6") +
        coord_flip() +
        geom_text(aes(y = max(value), label = paste0(round(prop, 1), "%")), color = "black") +
        labs(y = "Water supply (million m3/yr)", x = "Land cover") +
        theme_ning(size.axis = 10, size.title = 12)
    } else {
      ggplot(df, aes(x = LC, y = value, fill = LC)) +
        geom_boxplot(outlier.shape = NA) +
        scale_fill_manual(values = f_landcover_colors(length(unique(df$LC))), name = "Land cover") +
        labs(x = "Land cover", y = map_render_state$unit) +
        theme_ning(size.axis = 10, size.title = 12) +
        theme(legend.position = "none")
    }

    ggplotly(p)
  })

  # Tab: Upload data----
  ## Action: Print reading infor ----
  output$printreadinginfo<-renderPrint({
    if(!is.null(inforprint$reading)) print(inforprint$reading)
  })
  output$printsummary <- renderPrint({
    if (length(data_input) < 1) {
      cat("No input tables loaded yet.")
    }
  })
  ## Action: Print the uploaded file names ----
  observeEvent(input$readdata,{
    f_safe_event("reading", "Read input data", {
    print(input$Input_climate)
    if(is.null(c(input$Input_climate,input$Input_LAI,input$Input_cellinfo,input$Input_soilinfo,input$Input_Impinfo,input$Input_PETinfo))) {
      inforprint$reading<-"!!! Warining: You need to select at least one file!"
      return()
    }
    inforprint$reading<-"Reading input data ..."
    if (!is.null(input$Input_climate)) data_input[["Climate"]]<<-read.csv(rwassi_uploaded_path(input$Input_climate), check.names = FALSE)
    if (!is.null(input$Input_LAI)) data_input[["LAI"]]<<-read.csv(rwassi_uploaded_path(input$Input_LAI), check.names = FALSE)
    if (!is.null(input$Input_cellinfo)) data_input[["Cellinfo"]]<<-read.csv(rwassi_uploaded_path(input$Input_cellinfo), check.names = FALSE)
    if (!is.null(input$Input_soilinfo)) data_input[["Soilinfo"]]<<-read.csv(rwassi_uploaded_path(input$Input_soilinfo), check.names = FALSE)
    if (!is.null(input$Input_Impinfo)) data_input[["Impinfo"]]<<-read.csv(rwassi_uploaded_path(input$Input_Impinfo), check.names = FALSE)

    # User PET
    if (!is.null(input$Input_PETinfo)) data_input[["PET"]]<<-read.csv(rwassi_uploaded_path(input$Input_PETinfo), check.names = FALSE)

    f_update_sim_date_range()
    f_update_sensitivity_date_range()
    inforprint$reading<-"Finished reading all the input data ..."
    output$printsummary<-renderPrint({
      for (i in 1:length(data_input)){
        var<-names(data_input)[i]
        df<-data_input[[i]]
        print(paste0(var," data----"))
        print(head(df))
        print(summary(df))
      }
    })
    # Check all the input files (legacy checker guarded for partial uploads).
    cchek <- tryCatch(
      f_checkInput(data_input),
      error = function(e) paste0("Input check note: ", rwassi_error_text(e))
    )
    if(!is.null(cchek) && length(cchek) > 0){
      inforprint$reading <- paste(cchek, collapse = "\n")
    }
    f_update_dynamic_input_choices(input$daname2plot)
    f_bump_input_health()
    })
  })

  observeEvent(input$loadExample, {
    req(public_mode)
    f_safe_event("reading", "Load synthetic example", {
      f_restore_bundle(readRDS(rWaSSI::example_bundle()))
      inforprint$reading <- "Loaded the six-watershed example. Open Simulation to run it."
    })
  })

  observeEvent(input$Input_RdsBundle, {
    req(!public_mode)
    f_safe_event("reading", "Load RDS bundle", {
      bundle_file <- rwassi_uploaded_path(input$Input_RdsBundle)
      if (is.null(bundle_file) || !nzchar(bundle_file)) stop("No RDS bundle was uploaded.")
      bundle <- readRDS(bundle_file)
      bundle_format <- f_restore_bundle(bundle)
      inforprint$reading <- paste0(
        "Loaded ", bundle_format,
        if (identical(bundle_format, "rWaSSI_run_bundle")) {
          ". Inputs, controls and completed results were restored; plots and mapping are ready without rerunning."
        } else {
          ". Input tables and saved controls are ready for review or rerun."
        },
        if (!is.null(WatershedShp)) " Watershed geometry was restored." else " No watershed geometry was stored in this bundle."
      )
    })
  })

  output$downloadInputBundle <- downloadHandler(
    filename = function() paste0("rWaSSI_input_bundle_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
    content = function(file) saveRDS(f_input_bundle(), file, compress = "gzip"),
    contentType = "application/octet-stream"
  )

  # Tab: Process data----

# # Select file by name
#   filepaths<-reactiveValues(laifname=NULL)
#   volumes = getVolumes()
#   observe({
#     shinyFileChoose(input, "Input_lai_fpath", roots = volumes, session = session)
#
#     if(!is.null(input$Input_lai_fpath)){
#       # browser()
#       file_selected<-parseFilePaths(volumes, input$Input_lai_fpath)
#       filepaths$laifname <- renderText(as.character(file_selected$datapath))
#     }
#   })

#print(filepaths$laifname)
  ## Print: Print the processig infor ----
  output$printprocessinginfo<-renderPrint({
    if(!is.null(inforprint$processing)) writeLines(inforprint$processing)
  })

  ## Action: Read Watershed shapefile ----
  #if (!exists("WatershedShp")) WatershedShp<-NULL

  ## Select the watershed file
  if (!public_mode) shinyFileChoose(input, 'Input_Watershed1',session=session, root=c(root='./'))

  observeEvent(input$Input_Watershed1, {
    req(!public_mode)
    f_raster_action("process", "Load catchment boundaries", {
      inRaster <- parseFilePaths(roots=c(root='./'), input$Input_Watershed1)
      if (is.null(inRaster) || nrow(inRaster) < 1) {
        "No new boundary file selected; current boundaries are kept."
      } else {
      basin_path <- inRaster$datapath[[1]]
      print(basin_path)
      f_addinfo("processing", paste0("Loading watershed: ", basin_path))
      f_load_watershed(basin_path, tab = "processing")
      "Loaded catchment boundaries."
      }
    })
  })

  observeEvent(input$Input_Watershed,{
    f_raster_action("process", "Upload catchment boundaries", {
      inforprint$processing<-"Processing log: "
      path <- rwassi_uploaded_path(input$Input_Watershed)
      if (!length(path) || !nzchar(path)) {
        stop("No boundary file was uploaded. Select a boundary in group 1.")
      }
      f_addinfo("processing","Reading watershed file ...")
      f_load_watershed(path, tab = "processing")
      "Loaded the uploaded catchment boundaries."
    })
  })

  ## Action: Read raster data  ----
  # Get the temp raster file
  if (!public_mode) shinyFileChoose(input, 'Input_temp_raster1',session=session, root=c(root='./'))
  observeEvent(input$Input_temp_raster1, {
    req(!public_mode)
    inRaster <- parseFilePaths(roots=c(root='./'), input$Input_temp_raster1)
    inputfnames$Temp<-inRaster$datapath
    print(inputfnames$Temp)
  })
  observeEvent(input$Input_temp_raster, {
    inputfnames$Temp <- rwassi_uploaded_path(input$Input_temp_raster)
  })

  # Get the precp raster file
  if (!public_mode) shinyFileChoose(input, 'Input_precp_raster1',session=session, root=c(root='./'))

  observeEvent(input$Input_precp_raster1, {
    req(!public_mode)
    inRaster <- parseFilePaths(roots=c(root='./'), input$Input_precp_raster1)
    inputfnames$Prcp<-inRaster$datapath
    print(inputfnames$Prcp)
  })
  observeEvent(input$Input_precp_raster, {
    inputfnames$Prcp <- rwassi_uploaded_path(input$Input_precp_raster)
  })

  ## Select the lc raster file
  if (!public_mode) shinyFileChoose(input, 'Input_lc_raster1',session=session, root=c(root='./'))

  observeEvent(input$Input_lc_raster1, {
    req(!public_mode)
    inRaster <- parseFilePaths(roots=c(root='./'), input$Input_lc_raster1)
    inputfnames$Lc<-inRaster$datapath
    print(inputfnames$Lc)
  })

  observeEvent(input$Input_lc_raster, {
    inputfnames$Lc <- rwassi_uploaded_path(input$Input_lc_raster)
  })

  ## Select the dem raster file
  if (!public_mode) shinyFileChoose(input, 'Input_dem_raster1',session=session, root=c(root='./'))

  observeEvent(input$Input_dem_raster1, {
    req(!public_mode)
    inRaster <- parseFilePaths(roots=c(root='./'), input$Input_dem_raster1)
    inputfnames$DEM<-inRaster$datapath
    print(inputfnames$DEM)
  })

  observeEvent(input$Input_dem_raster, {
    inputfnames$DEM <- rwassi_uploaded_path(input$Input_dem_raster)
  })

  ## Select the Soil raster file
  if (!public_mode) shinyFileChoose(input, 'Input_soil_raster1',session=session, root=c(root='./'))

  observeEvent(input$Input_soil_raster1, {
    req(!public_mode)
    inRaster <- parseFilePaths(roots=c(root='./'), input$Input_soil_raster1)
    inputfnames$Soil<-inRaster$datapath
    print(inputfnames$Soil)
  })
  observeEvent(input$Input_soil_raster, {
    inputfnames$Soil <- rwassi_uploaded_path(input$Input_soil_raster)
  })

  ## Select the Impervious raster file
  if (!public_mode) shinyFileChoose(input, 'Input_imp_raster1',session=session, root=c(root='./'))

  observeEvent(input$Input_imp_raster1, {
    req(!public_mode)
    inRaster <- parseFilePaths(roots=c(root='./'), input$Input_imp_raster1)
    inputfnames$Imp<-inRaster$datapath
    print(inputfnames$Imp)
  })
  observeEvent(input$Input_imp_raster, {
    inputfnames$Imp <- rwassi_uploaded_path(input$Input_imp_raster)
  })

  prep_action_status <- reactiveValues(
    process = list(type = "message", message = "Choose source files, then click Process inputs."),
    preview = list(type = "message", message = "Choose a layer and click Update preview. Boundaries can be viewed on their own.")
  )
  prep_preview <- reactiveVal(NULL)
  prep_preview_key <- reactiveVal(NULL)
  prep_preview_cache <- NULL

  # Catch warnings as well as errors while constructing the result, not later
  # inside a renderer. Completed processing steps remain available on failure.
  f_raster_action <- function(action, context, expr) {
    describe <- if (is.function(context)) context else function() context
    warnings <- character()
    completed <- FALSE
    prep_action_status[[action]] <- list(type = "message", message = paste(describe(), "— working…"))
    if (action == "process") on.exit(f_bump_input_health(), add = TRUE)
    result <- tryCatch(withCallingHandlers({
      value <- expr
      completed <- TRUE
      value
    }, warning = function(w) {
      msg <- paste0("WARNING [", describe(), "]: ", rwassi_error_text(w))
      warnings <<- c(warnings, msg)
      f_addinfo("processing", msg)
      invokeRestart("muffleWarning")
    }), error = function(e) {
      f_report_error("processing", describe(), e)
      advice <- if (action == "process") "Processing stopped at this step. Earlier completed tables are kept; fix the issue and run again." else
        "Preview failed. The last successful map is kept; check the selected file and settings, then retry."
      f_addinfo("processing", advice)
      prep_action_status[[action]] <- list(type = "error", message = paste(rwassi_error_text(e), advice))
      NULL
    })
    if (completed) {
      message <- paste(result, if (length(warnings)) paste0(length(warnings), " warning(s). See Processing log for details."))
      prep_action_status[[action]] <- list(type = if (length(warnings)) "warning" else "ready", message = message)
      f_addinfo("processing", message)
      showNotification(message, type = if (length(warnings)) "warning" else "message", duration = if (length(warnings)) NULL else 6)
    }
    invisible(result)
  }
  f_prep_status_ui <- function(status) {
    div(class = paste("status-banner", paste0("status-", status$type)), role = "status", status$message)
  }
  output$prepProcessStatus <- renderUI(f_prep_status_ui(prep_action_status$process))
  output$prepExportActions <- renderUI({
    input_health_version()
    if (!length(data_input)) return(NULL)
    div(class = "raster-result-actions",
      downloadButton("downloadInputData", "Download tables (.zip)"),
      if (!public_mode) actionButton("saveInputData", "Save CSVs locally"))
  })
  output$prepPreviewStatus <- renderUI({
    status <- prep_action_status$preview
    key <- prep_preview_key()
    if (!is.null(key) && !identical(key, f_preview_key()) && status$type != "error") {
      status <- list(type = "warning", message = "Preview settings or sources changed. Click Update preview to refresh the map.")
    }
    f_prep_status_ui(status)
  })

  # This renderer only returns a finished widget; action errors are handled above.
  output$Watershedrastermap <- renderLeaflet({
    map_geometry_version()
    widget <- prep_preview()
    if (!is.null(widget)) return(widget)
    tryCatch(rwassi_preview_map(WatershedLeafletShp), error = function(e) {
      isolate({
        f_report_error("processing", "Catchment map", e)
        prep_action_status$preview <- list(type = "error", message = rwassi_error_text(e))
      })
      rwassi_preview_map()
    })
  })

  output$prntraster <- renderPrint({
    input_health_version()
    if (!length(data_input)) return("No input tables loaded yet.")
    for (name in names(data_input)) {
      cat(name, "table\n")
      print(head(data_input[[name]]))
      print(summary(data_input[[name]]))
    }
  })

  # Resolve only the active source method; hidden inputs must not take precedence.
  observeEvent(input$importGeeJob, {
    req(!public_mode)
    tryCatch({
      job <- trimws(input$geeImportJobId)
      manifest <- rwassi_gee_spatial_manifest(gee_url(), job)
      if (!identical(manifest$format, "rWaSSI_spatial_inputs")) stop("Unsupported spatial input manifest.")
      paths <- lapply(manifest$rasters, function(path) file.path(manifest$local_root, path))
      boundary <- file.path(manifest$local_root, manifest$boundary)
      if (!all(file.exists(c(boundary,unlist(paths))))) stop("Some job files are unavailable to this rWaSSI process. Run both apps on the same computer.")
      routing <- rwassi_gee_routing(manifest, sf::st_read(boundary, quiet = TRUE)$WS_ID)
      f_load_watershed(boundary, tab = "processing")
      imported_routing(routing)
      gee_rasters(paths)
      gee_manifest(manifest)
      updateRadioButtons(session, "rasterSourceMode", selected = "gee")
      updateTextInput(session, "yearStartClimate", value = as.character(manifest$first_year))
      updateTextInput(session, "yearStartLai", value = as.character(manifest$first_year))
      # Another job's processing choices are not authorization to fill this job.
      updateCheckboxInput(session, "Input_lai_gap_fill", value = FALSE)
      updateNumericInput(session, "Input_lai_donor_first", value = manifest$first_year)
      updateNumericInput(session, "Input_lai_donor_last", value = manifest$last_year)
      updateTextInput(session, "Input_nonveg_codes", value = paste(manifest$nonvegetated_codes,collapse=","))
      updateSelectInput(session, "Input_imp_units", selected = manifest$impervious_units)
      if (!is.null(routing)) updateTextInput(session, "StationID", value = as.character(routing$outlet_ws_id))
      gee_import_status(paste("Loaded",nrow(WatershedShp),"catchment(s) and spatial sources for",manifest$first_year,"to",manifest$last_year,
        "at",manifest$resolution_m,"m.",
        if (!is.null(routing)) paste("Routing:", nrow(routing$links), "internal links; outlet WS_ID", routing$outlet_ws_id,
          "(a separate routing upload overrides this network).") else "Routing unavailable from this API; restart the GEE API to enable it.",
        "Click Process inputs; select Replace for any existing tables. Seasonal LAI filling is optional in group 3."))
    }, error = function(e) gee_import_status(paste("Import failed:", rwassi_error_text(e))))
  })
  f_prep_raster_sources <- function(mode = input$rasterSourceMode) {
    if (public_mode) mode <- "upload"
    if (identical(mode, "gee")) {
      paths <- gee_rasters()
      if (is.null(paths)) paths <- setNames(rep(list(NULL),8),c("Temp","Prcp","Lc","DEM","Soil","Imp","LAI","Support"))
      return(paths)
    }
    source_path <- function(upload_id, local_id = NULL, path_id = NULL, legacy = NULL) {
      if (is.null(mode)) {
        if (!is.null(legacy)) return(legacy)
        path <- if (is.null(path_id)) NULL else input[[path_id]]
        if (length(path) && nzchar(trimws(path)) && path != "~") return(path)
        return(rwassi_uploaded_path(input[[upload_id]]))
      }
      if (identical(mode, "upload")) return(rwassi_uploaded_path(input[[upload_id]]))
      if (!is.null(path_id)) {
        path <- trimws(input[[path_id]])
        if (!length(path) || !nzchar(path) || path == "~") return(NULL)
        return(path)
      }
      selected <- parseFilePaths(roots = c(root = './'), input[[local_id]])
      if (!nrow(selected)) return(NULL)
      selected$datapath[[1]]
    }
    list(
      Temp = source_path("Input_temp_raster", "Input_temp_raster1", legacy = inputfnames$Temp),
      Prcp = source_path("Input_precp_raster", "Input_precp_raster1", legacy = inputfnames$Prcp),
      Lc = source_path("Input_lc_raster", "Input_lc_raster1", legacy = inputfnames$Lc),
      DEM = source_path("Input_dem_raster", "Input_dem_raster1", legacy = inputfnames$DEM),
      Soil = source_path("Input_soil_raster", "Input_soil_raster1", legacy = inputfnames$Soil),
      Imp = source_path("Input_imp_raster", "Input_imp_raster1", legacy = inputfnames$Imp),
      LAI = source_path("Input_lai_raster", path_id = "Input_lai_fpath"),
      Support = source_path("Input_lai_support", path_id = "Input_lai_support_fpath")
    )
  }
  prep_raster_sources <- reactive(f_prep_raster_sources())

  prep_source_notice <- reactive({
    input_health_version()
    paths <- prep_raster_sources()
    needed <- character()
    if (!"Climate" %in% names(data_input) || isTRUE(input$updateClimate)) needed <- c(needed, "Temp", "Prcp")
    if (!"Cellinfo" %in% names(data_input) || isTRUE(input$updateLc)) needed <- c(needed, "Lc")
    if (!"LAI" %in% names(data_input) || isTRUE(input$updateLai)) needed <- c(needed, "Lc", "LAI")
    if (!"Soilinfo" %in% names(data_input) || isTRUE(input$updateSoil)) needed <- c(needed, "Soil")
    if (!"Impinfo" %in% names(data_input) || isTRUE(input$updateImp)) needed <- c(needed, "Lc", "Imp")
    missing <- unique(needed)[vapply(paths[unique(needed)], is.null, logical(1))]
    if (!length(missing)) return(NULL)
    labels <- c(Temp = "temperature", Prcp = "precipitation", Lc = "land cover", LAI = "monthly LAI", Soil = "soil", Imp = "imperviousness")
    mode <- if (identical(input$rasterSourceMode, "gee")) "GEE job" else if (identical(input$rasterSourceMode, "local")) "Choose local files" else "Upload files"
    other_mode <- if (identical(input$rasterSourceMode, "local")) "upload" else "local"
    other_paths <- f_prep_raster_sources(other_mode)
    hidden <- missing[vapply(other_paths[missing], function(path) length(path) > 0, logical(1))]
    paste0("Source files still needed in ", mode, ": ", paste(labels[missing], collapse = ", "),
      ". Expand groups 2–4 to select them. Existing tables are kept unless Replace is checked.",
      if (length(hidden)) paste0(" Files for ", paste(labels[hidden], collapse = ", "),
        " are selected in the other file mode; switch modes to use them."))
  })
  output$prepSourceReadiness <- renderUI({
    notice <- prep_source_notice()
    if (is.null(notice)) return(NULL)
    div(class = "status-banner status-warning", notice)
  })

  output$prepBoundaryStatus <- renderText({
    map_geometry_version()
    if (is.null(WatershedShp)) "No boundaries loaded" else "Boundaries loaded"
  })
  output$prepBoundaryFiles <- renderUI({
    path <- inputfnames$Basin
    if (is.null(path)) return(NULL)
    name <- if (identical(path, rwassi_uploaded_path(input$Input_Watershed))) input$Input_Watershed$name else basename(path)
    tags$p(class = "field-note", paste("Loaded boundary:", name))
  })

  # Source counts are distinct from loaded tables; selecting a file is not validation.
  f_prep_group_outputs <- function(group, keys, tables = character(), extra_keys = character()) {
    output[[paste0("prep", group, "Status")]] <- renderText({
      input_health_version()
      paths <- prep_raster_sources()
      selected <- sum(vapply(paths[keys], function(path) length(path) > 0, logical(1)))
      paste0("Sources ", selected, "/", length(keys),
        if (length(tables)) paste0(" · Tables ", sum(tables %in% names(data_input)), "/", length(tables)))
    })
    output[[paste0("prep", group, "Files")]] <- renderUI({
      paths <- prep_raster_sources()
      upload_ids <- c(Temp = "Input_temp_raster", Prcp = "Input_precp_raster", Lc = "Input_lc_raster",
        DEM = "Input_dem_raster", Soil = "Input_soil_raster", Imp = "Input_imp_raster",
        LAI = "Input_lai_raster", Support = "Input_lai_support")
      labels <- c(Temp = "Temperature", Prcp = "Precipitation", Lc = "Land cover", DEM = "Elevation",
        Soil = "Soil", Imp = "Imperviousness", LAI = "LAI", Support = "LAI support")
      selected_keys <- c(keys, extra_keys)
      selected_keys <- selected_keys[vapply(paths[selected_keys], function(path) length(path) > 0, logical(1))]
      if (!length(selected_keys)) return(tags$p(class = "field-note", "No source files selected."))
      tags$ul(class = "raster-file-list", lapply(selected_keys, function(key) {
        # Public mode has no source selector; every file there is an upload.
        uploaded <- public_mode || identical(input$rasterSourceMode, "upload")
        name <- if (uploaded) input[[upload_ids[[key]]]]$name else basename(paths[[key]])
        tags$li(paste0(labels[[key]], ": ", name))
      }))
    })
  }
  f_prep_group_outputs("Climate", c("Temp", "Prcp"), "Climate")
  f_prep_group_outputs("Vegetation", c("Lc", "LAI"), c("Cellinfo", "LAI"), "Support")
  f_prep_group_outputs("Surface", c("Soil", "Imp"), c("Soilinfo", "Impinfo"))
  f_prep_group_outputs("Elevation", "DEM")

  f_prep_replace_output <- function(name, table, input_id) {
    output[[name]] <- renderUI({
      input_health_version()
      if (!table %in% names(data_input)) return(NULL)
      checkboxInput(input_id, paste("Replace existing", table, "table"), isolate(isTRUE(input[[input_id]])))
    })
  }
  f_prep_replace_output("prepClimateReplace", "Climate", "updateClimate")
  f_prep_replace_output("prepLcReplace", "Cellinfo", "updateLc")
  f_prep_replace_output("prepLaiReplace", "LAI", "updateLai")
  f_prep_replace_output("prepSoilReplace", "Soilinfo", "updateSoil")
  f_prep_replace_output("prepImpReplace", "Impinfo", "updateImp")

  observe({
    paths <- prep_raster_sources()
    labels <- c(Temp = "Temperature", Prcp = "Precipitation", Lc = "Land cover",
      LAI = "LAI", Soil = "Soil parameter", Imp = "Imperviousness", DEM = "Elevation")
    keys <- names(labels)[vapply(paths[names(labels)], function(path) length(path) > 0, logical(1))]
    choices <- c("Catchment boundaries" = "boundary", setNames(keys, labels[keys]))
    selected <- isolate(input$prepPreviewLayer)
    if (is.null(selected) || !selected %in% choices) selected <- if (length(keys)) keys[1] else "boundary"
    updateSelectInput(session, "prepPreviewLayer", choices = choices, selected = selected)
  })
  f_preview_key <- function() {
    key <- if (is.null(input$prepPreviewLayer)) "boundary" else input$prepPreviewLayer
    path <- if (key == "boundary") NULL else prep_raster_sources()[[key]]
    info <- if (length(path)) file.info(path) else NULL
    list(layer = key, path = path, size = info$size, modified = info$mtime,
      band = input$prepPreviewBand, summary = input$prepPreviewSummary,
      climate_year = input$yearStartClimate, lai_year = input$yearStartLai,
      geometry = map_geometry_version())
  }

  observeEvent(input$processrasters, {
    processing_step <- "source selection"
    inforprint$processing <- "Processing log:"
    f_raster_action("process", function() paste("Process raster inputs /", processing_step), {
      paths <- prep_raster_sources()
      selected <- names(paths)[vapply(paths, function(path) length(path) > 0, logical(1))]
      mode <- if (identical(input$rasterSourceMode, "gee")) "GEE job" else if (identical(input$rasterSourceMode, "local")) "Choose local files" else "Upload files"
      f_addinfo("processing", paste0("File selection: ", mode, "; sources selected: ",
        if (length(selected)) paste(selected, collapse = ", ") else "none", "."))
      if (!length(selected)) {
        notice <- prep_source_notice()
        if (!is.null(notice)) warning(notice, call. = FALSE)
        "No new raster files selected. Existing input tables are kept."
      } else {
        processing_step <- "catchment boundaries"
        if (is.null(WatershedShp)) {
          if (is.null(inputfnames$Basin)) stop("Load a catchment boundary in group 1 before processing rasters.")
          f_load_watershed(inputfnames$Basin, tab = "processing")
        }
        # Assign each table only after its entire calculation succeeds. Independent
        # completed tables are retained if a later step fails.
        steps <- list(
          Climate = list(label = "climate", keys = c("Temp", "Prcp"), replace = input$updateClimate, calculate = function() {
            year <- suppressWarnings(as.numeric(input$yearStartClimate))
            if (length(year) != 1 || !is.finite(year) || year != floor(year) || year < 1 || year > 9999) stop("Enter a valid first year for monthly climate bands in group 2.")
            t <- f_sta_shp_nc(paths$Temp, WatershedShp, varname = "Tavg_C", yr.start = year, zonal_field = "WS_ID", plot = FALSE)
            p <- f_sta_shp_nc(paths$Prcp, WatershedShp, varname = "Ppt_mm", yr.start = year, zonal_field = "WS_ID", plot = FALSE)
            key <- c("WS_ID", "Year", "Month")
            t <- t[do.call(order, t[key]), ]; p <- p[do.call(order, p[key]), ]
            if (!isTRUE(all.equal(t[key], p[key], check.attributes = FALSE)) || anyDuplicated(t[key]) || anyDuplicated(p[key])) {
              stop("Temperature and precipitation must contain the same catchments and monthly bands. Check both stacks and their first year.")
            }
            merge(p, t, by = key) |> arrange(WS_ID, Year, Month)
          }),
          Cellinfo = list(label = "catchment properties", keys = "Lc", replace = input$updateLc, calculate = function() {
            f_cellinfo(classfname = paths$Lc, Watersheds = WatershedShp, byfield = "WS_ID", demfname = paths$DEM)
          }),
          LAI = list(label = "LAI", keys = c("Lc", "LAI"), replace = input$updateLai, calculate = function() {
            year <- suppressWarnings(as.numeric(input$yearStartLai))
            if (length(year) != 1 || !is.finite(year) || year != floor(year) || year < 1 || year > 9999) stop("Enter a valid first year for monthly LAI bands in group 3.")
            codes <- if (is.null(input$Input_nonveg_codes)) "" else input$Input_nonveg_codes
            nonveg <- trimws(strsplit(codes, ",", fixed = TRUE)[[1]])
            nonveg <- nonveg[nzchar(nonveg)]
            if (length(nonveg) && any(!grepl("^-?[0-9]+$", nonveg))) stop("Nonvegetated land-cover codes must be integers.")
            lai <- f_landlai_new(lcfname = paths$Lc, laifname = paths$LAI, Watersheds = WatershedShp,
              byfield = "WS_ID", yr.start = year, supportfname = paths$Support, nonvegetated_codes = as.integer(nonveg))
            qc <- attr(lai, "coverage")
            low <- sum(qc$accepted_area_day_fraction < 0.1 & !qc$structural_zero, na.rm = TRUE)
            f_addinfo("processing", "LAI uses native-pixel class-area weights; missing retrievals are retained.")
            if (any(qc$inactive_class)) f_addinfo("processing", "Classes with zero area in a subcatchment use inactive zero placeholders, not observations or gap fills.")
            if (low > 0) warning(paste(low, "LAI class-months have less than 10% accepted support (audit flag). Review the coverage before simulation."), call. = FALSE)
            lai
          }),
          Soilinfo = list(label = "soil", keys = "Soil", replace = input$updateSoil, calculate = function() {
            f_soilinfo(soilfname = paths$Soil, Watersheds = WatershedShp)
          }),
          Impinfo = list(label = "imperviousness", keys = c("Lc", "Imp"), replace = input$updateImp, calculate = function() {
            hru_lc_imp(impname = paths$Imp, classname = paths$Lc, shp = WatershedShp, byfield = "WS_ID",
              units = if (is.null(input$Input_imp_units)) "fraction" else input$Input_imp_units)
          })
        )
        completed <- character()
        withProgress(message = "Processing raster inputs", value = 0, {
          for (table in names(steps)) {
            step <- steps[[table]]
            processing_step <- step$label
            incProgress(1 / length(steps), detail = step$label)
            if (table %in% names(data_input) && !isTRUE(step$replace)) {
              f_addinfo("processing", paste("Keeping existing", table, "table."))
              next
            }
            missing <- step$keys[vapply(paths[step$keys], is.null, logical(1))]
            if (length(missing)) {
              labels <- c(Temp = "temperature", Prcp = "precipitation", Lc = "land cover",
                LAI = "monthly LAI", Soil = "soil parameters", Imp = "imperviousness")
              warning(paste0("Skipped ", table, ": select ", paste(labels[missing], collapse = ", "),
                " source files in groups 2–4, or load a prepared table."), call. = FALSE)
              next
            }
            f_addinfo("processing", paste("Processing", table, "…"))
            result <- step$calculate()
            if (identical(input$rasterSourceMode, "gee")) {
              result <- rwassi_gee_class_names(result, gee_manifest())
              attr(result, "gee_source") <- gee_manifest()
            }
            data_input[[table]] <<- result
            if (table == "LAI" && identical(input$rasterSourceMode, "gee") && isTRUE(input$Input_lai_gap_fill)) {
              processing_step <- "seasonal LAI gap filling"
              years <- c(input$Input_lai_donor_first, input$Input_lai_donor_last)
              if (length(years) != 2L || any(!is.finite(years)) || any(years != floor(years)) ||
                  years[1] > years[2] || years[1] < min(result$Year) || years[2] > max(result$Year))
                stop("Choose an ordered, whole-year donor interval within the imported LAI years.")
              filled <- rwassi_fill_lai_seasonal(result, attr(result, "coverage"), seq.int(years[1], years[2]))
              data_input[[table]] <<- filled$LAI
              count <- if (nrow(filled$fills)) sum(filled$fills$filled) else 0L
              f_addinfo("processing", paste("Seasonal LAI filling:", count,
                "missing class-months filled from", years[1], "to", years[2],
                "using at least two original same-catchment/class/calendar-month estimates; existing values and retrieval coverage unchanged."))
              if (nrow(filled$fills) && any(filled$fills$filled & filled$fills$low_support_donor))
                warning(paste(sum(filled$fills$filled & filled$fills$low_support_donor),
                  "LAI fills use low-support donors; see LAI_gap_fills and LAI_gap_donors in the input export."), call. = FALSE)
              if (nrow(filled$fills) && any(!filled$fills$filled))
                warning(paste(sum(!filled$fills$filled),
                  "LAI gaps remain missing: fewer than two eligible seasonal donors. These still block simulation."), call. = FALSE)
            }
            completed <- c(completed, table)
            f_addinfo("processing", paste("Finished", table, "—", nrow(result), "rows."))
          }
        })
        processing_step <- "updating input controls"
        f_update_sim_date_range()
        f_update_dynamic_input_choices(input$daname2plot)
        f_update_sensitivity_date_range()
        if (length(completed)) paste("Processed:", paste(completed, collapse = ", "), ". Review input readiness below.") else
          "No tables were changed. Existing tables are kept."
      }
    })
  })

  observeEvent(input$plotrasterdata, {
    preview_step <- "source selection"
    f_raster_action("preview", function() paste("Preview raster inputs /", preview_step), {
      key <- f_preview_key()
      if (!is.null(prep_preview_cache) && identical(key, prep_preview_cache$key)) {
        prep_preview(prep_preview_cache$widget)
        prep_preview_key(key)
        prep_preview_cache$note
      } else {
        layer <- key$layer
        preview_step <- layer
        categorical <- identical(layer, "Lc")
        display <- NULL
        title <- "Catchment boundaries"
        note <- "Catchment boundaries only."
        withProgress(message = "Preparing map preview", value = 0.1, {
          if (layer != "boundary") {
            summary <- if (layer %in% c("Temp", "Prcp", "LAI") && identical(key$summary, "mean")) "mean" else "band"
            display <- rwassi_preview_raster(key$path, WatershedShp,
              band = if (layer %in% c("Temp", "Prcp", "LAI", "Soil")) key$band else 1,
              summary = summary, categorical = categorical)
            title <- switch(layer, Temp = "Temperature (°C)", Prcp = "Precipitation (mm/month)",
              LAI = "LAI", Lc = "Land-cover code", Soil = paste("Soil:", display$band_name),
              Imp = "Imperviousness (source units)", DEM = "Elevation (source units)")
            period <- if (summary == "mean") paste("Available-month mean over all", display$bands, "bands") else paste("Band", if (layer %in% c("Lc", "Imp", "DEM")) 1 else key$band, "of", display$bands)
            if (summary == "band" && layer %in% c("Temp", "Prcp", "LAI")) {
              year <- suppressWarnings(as.numeric(if (layer == "LAI") key$lai_year else key$climate_year))
              if (length(year) != 1 || !is.finite(year) || year != floor(year) || year < 1 || year > 9999) stop("Enter the first year of monthly bands in the source group to label the preview date.")
              date <- seq(as.Date(sprintf("%04d-01-01", year)), by = "month", length.out = as.integer(key$band))[as.integer(key$band)]
              period <- paste(period, "—", format(date, "%Y-%m"), "(from supplied first year)")
            }
            note <- paste0(title, ". ", period, ". Native resolution: ", paste(signif(display$native_res, 5), collapse = " × "), " ", display$crs_units, ".",
              if (display$factor > 1) paste0(" Display reduced by ", display$factor, " using ", if (categorical) "majority classes" else "cell means", "; small features may be hidden.") else " Native cells retained.",
              " NoData is transparent. Model processing uses the original rasters.")
          }
          preview_step <- "map drawing"
          incProgress(0.6, detail = "Drawing selected layer")
          widget <- rwassi_preview_map(WatershedLeafletShp, display, title, categorical)
        })
        prep_preview_cache <<- list(key = key, widget = widget, note = note)
        prep_preview(widget)
        prep_preview_key(key)
        note
      }
    })
  })
  observeEvent(input$prepPreviewReset, {
    f_raster_action("preview", "Reset map view", {
      if (is.null(WatershedLeafletShp)) stop("Load catchment boundaries to reset the map extent.")
      box <- sf::st_bbox(WatershedLeafletShp)
      leafletProxy("Watershedrastermap", session) |>
        fitBounds(as.numeric(box["xmin"]), as.numeric(box["ymin"]), as.numeric(box["xmax"]), as.numeric(box["ymax"]))
      "Map fitted to the catchments."
    })
  })

  ## SaveAction: save the processed input data  ----
  observeEvent(input$saveInputData,{
    req(!public_mode)
    f_raster_action("process", "Save processed input data", {
   if (!length(data_input)) stop("No processed input tables are available to save. Process rasters or load prepared tables first.")
   dir.create(file.path("runtime_outputs", "inputs"), recursive = TRUE, showWarnings = FALSE)
   tables <- f_export_input_tables()
   for (var in names(tables)){

      write.csv(tables[[var]], file.path("runtime_outputs", "inputs", paste0(var, ".csv")), row.names=F)

   }

    paste0("Saved ", paste(names(tables), collapse = ", "), " to runtime_outputs/inputs.")

    })
    })

  ## ExportAction: save the processed input data  ----
    output$downloadInputData <- downloadHandler(

      # This function returns a string which tells the client
      # browser what name to use when saving the file.
      filename = function() {

        paste("Inputs", "zip", sep=".")
      },

      # This function should write data to a file given to it by
      # the argument 'file'.
      content = function(fname) {

        req(length(data_input) > 0)
        export_dir <- tempfile("rwassi_input_export_")
        dir.create(export_dir)
        on.exit(unlink(export_dir, recursive = TRUE), add = TRUE)
        tables <- f_export_input_tables()
        fs <- vapply(names(tables), function(name) {
          path <- file.path(export_dir, paste0(name, ".csv"))
          write.csv(tables[[name]], path, row.names = FALSE)
          path
        }, character(1))
        withProgress(message = 'Compressing files ...', value = 0.5,{
        zip::zipr(zipfile=fname,files=fs)
        })

      },
      contentType="application/zip"
    )

  # Tab: Plot input data----
  ## Print: Print the processig infor ----
  output$printplottinginfo<-renderPrint({
    if(!is.null(inforprint$plotting)) writeLines(inforprint$plotting)
  })

  output$inputChartTitle <- renderUI({
    title <- switch(plot_input_preview_state$dataset,
      LAI = "Leaf area index", Climate = "Climate forcing", PET = "Potential evapotranspiration",
      Cellinfo = if (!identical(input$plotCellinfoType, "properties")) "Land-cover composition" else "Catchment properties",
      Soilinfo = "Soil parameters", Impinfo = "Impervious cover", "Input data")
    div(class = "chart-heading", tags$h3(title),
      tags$p(class = "chart-meta", plot_input_preview_state$chart_caption))
  })

  observeEvent(input$daname2plot, {
    f_update_dynamic_input_choices(input$daname2plot)
  }, ignoreInit = FALSE)

  output$Plotinput <- renderPlotly({
    f_message_plot("Select filters and click 'Update chart' to render the input plot.", title = "Input Data Plot")
  })

  ## Plot: Plot selected input data ----
  observeEvent(input$plotdata,{
        f_safe_event("plotting", "Plot selected input data", {
        inforprint$plotting<-"Plotting log: "

        data2plot<-input$daname2plot
        plot_checks <- f_validate_plot_request()
        if (any(plot_checks$severity == "error")) {
          for (msg in plot_checks$message[plot_checks$severity == "error"]) {
            f_addinfo("plotting", paste0("!!! ERROR: ", msg))
          }
          f_set_plot_input_preview(
            df = NULL,
            note = "Plot request is blocked. Review 'Warnings / Notes'.",
            dataset = data2plot,
            mode = f_get_plot_input_mode()
          )
          output$Plotinput <- renderPlotly({
            f_message_plot("Plot request is blocked. Review 'Warnings / Notes' for required fixes.", title = "Input Data Plot")
          })
          return()
        }
        Watershedids <- f_get_plot_watershed_ids(data2plot)

       # plotWatershedname<-strsplit(input$Watershednames,",")[[1]]
        yr.start<-input$plotyrrange[1]; yr.end<-input$plotyrrange[2]
        plotmonths<-input$plotmonths
        plot_input_mode <- f_get_plot_input_mode()
        plotwsidstyle <- if (is.null(input$plotwsidstyle) || !nzchar(input$plotwsidstyle)) {
          "facet"
        } else {
          as.character(input$plotwsidstyle)[1]
        }
        if (!plotwsidstyle %in% c("facet", "color", "shape", "both")) plotwsidstyle <- "facet"
        style_labels <- c(
          facet = "Separate panels",
          color = "Colour",
          shape = "Shape",
          both = "Colour and shape"
        )

        print(paste0("Print data ....",data2plot))
        f_addinfo("plotting",paste0("Printing ",data2plot," data ..."))
        f_addinfo("plotting", paste0("Chart layout: ", style_labels[[plotwsidstyle]]))
        plot_mode_label <- c(
          baseline = "Baseline only",
          scenario = "Scenario only",
          compare = "Baseline + Scenario"
        )
        f_addinfo("plotting", paste0("Input scenario view: ", plot_mode_label[[plot_input_mode]]))

        plot_tables <- list(Baseline = data_input)
        if (plot_input_mode %in% c("scenario", "compare")) {
          scenario_params_plot <- f_effective_scenario_params()
          scenario_preview <- f_apply_management_scenario(data_input, scenario_params_plot)
          plot_tables$Scenario <- scenario_preview$data
          soil_changes_plot <- f_soil_param_change_strings(scenario_params_plot, applied_only = TRUE)
          soil_preview_text <- if (!isTRUE(scenario_params_plot$soil_enabled)) {
            "off"
          } else if (length(soil_changes_plot) < 1) {
            "enabled (all 0%)"
          } else {
            paste(soil_changes_plot, collapse = "; ")
          }
          f_addinfo(
            "plotting",
            paste0(
              "Scenario preview parameters: StartYear=",
              ifelse(is.na(scenario_params_plot$start_year), "all", as.character(scenario_params_plot$start_year)),
              ", Temp=", sprintf("%+.1f", scenario_params_plot$temp_delta), "C, ",
              "TempScale=", sprintf("%+.1f", scenario_params_plot$temp_pct), "%, ",
              "Prcp=", sprintf("%+.1f", scenario_params_plot$prcp_pct), "%, ",
              "PET=", sprintf("%+.1f", scenario_params_plot$pet_pct), "%, ",
              "LAI=", sprintf("%+.1f", scenario_params_plot$lai_pct), "%, ",
              "Soil=", soil_preview_text, "."
            )
          )
          if (length(scenario_preview$notes) > 0) {
            for (msg in scenario_preview$notes) f_addinfo("plotting", paste0("[Scenario preview] ", msg))
          }
        }

        active_sources <- switch(
          plot_input_mode,
          baseline = c("Baseline"),
          scenario = c("Scenario"),
          compare = c("Baseline", "Scenario")
        )

        if (!all(vapply(active_sources, function(src) data2plot %in% names(plot_tables[[src]]), logical(1)))) {
          f_addinfo("plotting","!!! ERROR: Selected dataset is not available in the active source table.")
          f_set_plot_input_preview(
            df = NULL,
            note = "Selected dataset is unavailable for the chosen scenario preview mode.",
            dataset = data2plot,
            mode = plot_input_mode
          )
          output$Plotinput <- renderPlotly({
            f_message_plot("Selected dataset is unavailable for the chosen scenario preview mode.", title = "Input Data Plot")
          })
          return()
        }

        has_ws <- vapply(active_sources, function(src) {
          tab <- plot_tables[[src]][[data2plot]]
          "WS_ID" %in% names(tab) && sum(as.character(tab$WS_ID) %in% as.character(Watershedids), na.rm = TRUE) > 0
        }, logical(1))
        if (!all(has_ws)) {
          f_addinfo("plotting",paste0("!!! Warning: No WatershedID: ",paste(Watershedids,collapse=",")))
          f_set_plot_input_preview(
            df = NULL,
            note = "No matching watershed IDs were found for the selected dataset.",
            dataset = data2plot,
            mode = plot_input_mode
          )
          output$Plotinput <- renderPlotly({
            f_message_plot("No matching watershed IDs were found in the selected dataset.", title = "Input Data Plot")
          })
          return()
        }
        f_addinfo("plotting",paste0("Printed WatershedID: ",paste(Watershedids,collapse=",")))

        df_list <- list()
        for (src in active_sources) {
          src_df <- plot_tables[[src]][[data2plot]]
          if(data2plot %in% c("Cellinfo","Soilinfo","Impinfo")){
            src_plot_df <- src_df |>
              filter(as.character(WS_ID) %in% as.character(Watershedids))
          } else {
            src_plot_df <- src_df |>
              filter(as.character(WS_ID) %in% as.character(Watershedids))|>
              mutate(WS_ID=factor(paste0("WS_ID = ",WS_ID)))|>
              filter(Year>=yr.start & Year<=yr.end)|>
              filter(Month %in% plotmonths)
            if (nrow(src_plot_df) > 0) {
              src_plot_df <- src_plot_df |>
                mutate(Date=as.Date(paste0(Year,"-",Month,"-","01")))
            }
          }
          if (nrow(src_plot_df) > 0) {
            src_plot_df$ScenarioType <- factor(src, levels = c("Baseline", "Scenario"))
            df_list[[length(df_list) + 1]] <- src_plot_df
          }
        }
        if (length(df_list) < 1) {
          f_addinfo("plotting","!!! Warning: No data in this time period!")
          if ("Year" %in% names(data_input[[data2plot]])) {
            f_addinfo("plotting",paste0("You can plot priod of ",paste(range(data_input[[data2plot]]$Year),collapse = " - ")))
          }
          f_set_plot_input_preview(
            df = NULL,
            note = "No rows matched the selected year/month/watershed filters.",
            dataset = data2plot,
            mode = plot_input_mode
          )
          output$Plotinput <- renderPlotly({
            f_message_plot("No data found for the selected years/months/watersheds.", title = "Input Data Plot")
          })
          return()
        }
        df <- bind_rows(df_list)
        preview_priority_cols <- c("ScenarioType", "WS_ID", "Year", "Month", "Date")
        preview_priority_cols <- preview_priority_cols[preview_priority_cols %in% names(df)]
        preview_other_cols <- setdiff(names(df), preview_priority_cols)
        df_preview <- df |>
          dplyr::select(all_of(c(preview_priority_cols, preview_other_cols)))
        preview_limit <- 500L
        preview_rows <- nrow(df_preview)
        if (preview_rows > preview_limit) {
          df_preview <- head(df_preview, preview_limit)
        }
        f_set_plot_input_preview(
          df = df_preview,
          note = paste0(
            "Showing ", nrow(df_preview), " of ", preview_rows,
            " filtered rows (table cap = ", preview_limit, ")."
          ),
          dataset = data2plot,
          mode = plot_input_mode
        )

        if (data2plot == "Cellinfo" && !identical(input$plotCellinfoType, "properties")) {
          lc_vars <- names(df)[names(df) %in% unique(c(
            f_get_lc_columns(df), f_get_lai_pet_columns("LAI"),
            grep("^(IGBP_[0-9]+_|Source_)", names(df), value = TRUE)))]
          display_names <- f_split_csv(input$varnames)
          if (!length(display_names)) {
            mapping <- carbon_mapping()
            display_names <- as.character(mapping$LC_Name[match(lc_vars, mapping$LC_ID)])
            missing_names <- is.na(display_names) | !nzchar(display_names)
            display_names[missing_names] <- lc_vars[missing_names]
          }
          if (length(display_names) != length(lc_vars)) stop("Supply one display name per land-cover column, or leave display names empty.")
          chart <- plotly::plotly_build(rwassi_cellinfo_pie(df, lc_vars, display_names))
          plot_input_preview_state$chart_caption <- paste0(length(unique(df$WS_ID)),
            " watershed(s) · ", length(lc_vars), " land-cover classes · Share of catchment area")
          output$Plotinput <- renderPlotly({ chart })
          return()
        }
        selected_vars <- input$plotVarPicker
        if (!length(selected_vars)) selected_vars <- f_get_plot_variable_choices(data2plot)
        selected_vars <- intersect(selected_vars, names(df))
        annual <- isTRUE(input$plotannualinput)
        chart_data <- rwassi_input_plot_data(df, data2plot, selected_vars, annual)
        plot_input_preview_state$chart_caption <- paste(Filter(nzchar, c(
          paste0(length(unique(chart_data$WS_ID)), " watershed", if (length(unique(chart_data$WS_ID)) != 1L) "s" else ""),
          paste0(length(selected_vars), " variable", if (length(selected_vars) != 1L) "s" else ""),
          if (data2plot %in% c("Climate", "LAI", "PET")) paste(range(chart_data$X), collapse = " to ") else "Static inputs",
          if (annual && data2plot == "LAI") "Annual means (selected months)" else if (annual && data2plot %in% c("Climate", "PET")) "Annual totals / means (selected months)" else "")), collapse = " · ")
        if (annual && "n_months" %in% names(chart_data) && any(chart_data$n_months < 12L)) {
          f_addinfo("plotting", "Totals/means include only selected available months; hover shows the month count.")
        }
        group_by <- if (identical(input$plotGroupBy, "watershed")) "watershed" else "landcover"
        display_names <- f_split_csv(input$varnames)
        if (!length(display_names) && data2plot %in% c("LAI", "PET")) {
          mapping <- carbon_mapping()
          display_names <- as.character(mapping$LC_Name[match(selected_vars, mapping$LC_ID)])
          display_names[is.na(display_names) | !nzchar(display_names)] <- selected_vars[is.na(display_names) | !nzchar(display_names)]
        }
        palette_levels <- if (data2plot %in% c("LAI", "PET") && group_by == "landcover" && plotwsidstyle != "facet") {
          f_get_plot_variable_choices(data2plot)
        } else paste0("WS_ID = ", f_get_dataset_ws_choices(data2plot))
        chart <- rwassi_input_chart(chart_data, data2plot, annual, plotwsidstyle, display_names,
          group_by, isTRUE(input$plotShowPoints), palette_levels)
        # Force widget conversion now so errors are caught by the event's error handler.
        chart <- plotly::plotly_build(chart)
        output$Plotinput <- renderPlotly({ chart })
      })
  })
  # Tab: simulation----
  ## Print: Print the simulation infor ----
  output$printsimulatinginfo<-renderPrint({

    if(!is.null(inforprint$simulating)) writeLines(inforprint$simulating)
  })

  observeEvent(input$scenarioPreset, {
    req(input$scenarioPreset)
    reverse_map <- c(
      "Drought adaptation (hotter, drier, greener)" = "drought",
      "Reforestation & restoration" = "reforest",
      "Urban expansion" = "urban"
    )
    quick_val <- if (input$scenarioPreset %in% names(reverse_map)) reverse_map[[input$scenarioPreset]] else "none"
    updateSelectInput(session, "simQuickPreset", selected = quick_val)
    if (input$scenarioPreset == "Custom") return()

    if (input$scenarioPreset == "Drought adaptation (hotter, drier, greener)") {
      updateSliderInput(session, "scenarioTempDelta", value = 2.0)
      updateSliderInput(session, "scenarioTempPct", value = 0)
      updateSliderInput(session, "scenarioPrcpPct", value = -10)
      updateSliderInput(session, "scenarioLaiPct", value = 10)
      updateSliderInput(session, "scenarioPETPct", value = 10)
      updateSliderInput(session, "scenarioImpPct", value = -5)
      updateSliderInput(session, "scenarioLCShiftPct", value = 5)
    } else if (input$scenarioPreset == "Reforestation & restoration") {
      updateSliderInput(session, "scenarioTempDelta", value = 1.0)
      updateSliderInput(session, "scenarioTempPct", value = 0)
      updateSliderInput(session, "scenarioPrcpPct", value = 5)
      updateSliderInput(session, "scenarioLaiPct", value = 20)
      updateSliderInput(session, "scenarioPETPct", value = -5)
      updateSliderInput(session, "scenarioImpPct", value = -10)
      updateSliderInput(session, "scenarioLCShiftPct", value = 10)
    } else if (input$scenarioPreset == "Urban expansion") {
      updateSliderInput(session, "scenarioTempDelta", value = 2.5)
      updateSliderInput(session, "scenarioTempPct", value = 0)
      updateSliderInput(session, "scenarioPrcpPct", value = -5)
      updateSliderInput(session, "scenarioLaiPct", value = -15)
      updateSliderInput(session, "scenarioPETPct", value = 15)
      updateSliderInput(session, "scenarioImpPct", value = 20)
      updateSliderInput(session, "scenarioLCShiftPct", value = 10)
    }
  }, ignoreInit = TRUE)

  ## Action: Run model ----
  observeEvent(input$runSimulation, {
    f_safe_event("simulating", "Run simulation", {

    carbon_issue <- f_carbon_issue()
    if (!is.null(carbon_issue)) stop(carbon_issue)
    if (f_sim_mode_state()$scenario_enabled) {
      selection_issue <- f_scenario_selection_issue()
      if (!is.null(selection_issue)) stop(selection_issue)
    }
    resultOutput <<- list(lc_output = list(), Watershed_output = list(),
                          Output_lc_monthly = list(), Output_lc_annual = list(), Output_lc_avg = list())
    inforprint$simulating<-"Processing log:"

    withProgress(message = 'In process ...', value = 0,{

    incProgress(0.1, detail = paste("preparing input for simulation..."))

    required_inputs <- c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo")
    missing_inputs <- required_inputs[vapply(
      required_inputs,
      function(x) is.null(data_input[[x]]) || !is.data.frame(data_input[[x]]) || nrow(data_input[[x]]) < 1,
      logical(1)
    )]
    if (length(missing_inputs) > 0) {
      f_addinfo(
        "simulating",
        paste0(
          "!!! ERROR: Missing required input table(s): ",
          paste(missing_inputs, collapse = ", "),
          ". Load these files in 'Read input data' before running simulation."
        )
      )
      return()
    }

    required_cols <- list(
      Climate = c("WS_ID", "Year", "Month", "Ppt_mm", "Tavg_C"),
      LAI = c("WS_ID", "Year", "Month"),
      Cellinfo = c("WS_ID", "Area_m2"),
      Soilinfo = c("WS_ID"),
      Impinfo = c("WS_ID")
    )
    for (tbl in names(required_cols)) {
      missing_cols <- setdiff(required_cols[[tbl]], names(data_input[[tbl]]))
      if (length(missing_cols) > 0) {
        f_addinfo(
          "simulating",
          paste0(
            "!!! ERROR: Missing required column(s) in ",
            tbl,
            ": ",
            paste(missing_cols, collapse = ", ")
          )
        )
        return()
      }
    }

    Sim_dates[["Start"]]<<-as.Date(format(input$dateSimulation[1],"%Y-%m-01"))
    Sim_dates[["End"]]<<-as.Date(format(input$dateSimulation[2],"%Y-%m-01"))

    # Only use year of the input
    # Sim_dates[["Start"]]<<-as.Date(paste0(format(input$dateSimulation[1],"%Y"),"-01-01"))
    # Sim_dates[["End"]]<<-as.Date(paste0(format(input$dateSimulation[2],"%Y"),"-12-01"))
    Sim_dates[["Seq_date"]]<<-seq.Date((Sim_dates[["Start"]]-years(1)),Sim_dates[["End"]],by = "month")

    climate_sel<-data_input[["Climate"]]|>
      filter(WS_ID==unique(WS_ID)[1])|>
      mutate(Date=as.Date(paste0(Year,"-",Month,"-","01")))
    if (nrow(climate_sel) < 1 || all(is.na(climate_sel$Date))) {
      f_addinfo("simulating", "!!! ERROR: Climate input is empty or has invalid Year/Month values.")
      return()
    }
    daterange_climate<-range(climate_sel$Date)
    # Check the input dataset
    if(daterange_climate[1]>Sim_dates[["Start"]] | daterange_climate[2]< Sim_dates[["End"]]){
      f_addinfo("simulating",paste0("!!! ERROR: You can select simulation data
      for the period of ",paste(range(climate_sel$Date),collapse="-")))
      return()
    }

    input_errors <- rwassi_check_inputs(data_input, Sim_dates$Seq_date, isTRUE(input$Input_RunPET))
    if (length(input_errors)) stop(paste(input_errors, collapse = "\n"))
    if (!identical(input$Input_routingmethod, "Area-weighted")) stop("Only area-weighted aggregation is supported.")

    # Climate time range
    Sim_dates[["Start_climate"]] <<- daterange_climate[1]
    Sim_dates[["End_climate"]] <<- daterange_climate[2]

    # LAI time range
    lai_sel<-data_input[["LAI"]]|>
      filter(WS_ID==unique(WS_ID)[1])|>
      mutate(Date=as.Date(paste0(Year,"-",Month,"-","01")))
    if (nrow(lai_sel) < 1 || all(is.na(lai_sel$Date))) {
      f_addinfo("simulating", "!!! ERROR: LAI input is empty or has invalid Year/Month values.")
      return()
    }
    daterange_lai<-range(lai_sel$Date)
    Sim_dates[["Start_lai"]]<<-daterange_lai[1]
    Sim_dates[["End_lai"]]<<-daterange_lai[2]
    Lc_Nos<-length(lai_sel[1,])-4
    print(paste0("There are ",Lc_Nos," land cover types."))

    data_simulation<<-data_input

    # Select HUCs for simulation
    StationID <- suppressWarnings(as.numeric(input$StationID))
    if (length(StationID) != 1 || !is.finite(StationID) || StationID < 0 || StationID != floor(StationID))
      stop("Enter a valid outlet WS_ID (or 0 for all catchments).")
    routpar<-NULL
    network <- f_routing_network()
    if (!is.null(network) && identical(network$kind, "gee"))
      rwassi_routing_links(network$links, data_simulation$Cellinfo$WS_ID)
    if (!is.null(network) && nrow(network$links)) routpar <- f_stream_level_pete(network$links)
    ws_all <- data_simulation$Cellinfo$WS_ID
    if (StationID != 0 && !StationID %in% ws_all)
      stop("Outlet WS_ID ", StationID, " is not in the catchment table (Cellinfo).")
    if (!is.null(routpar)) {
      routing_note <- rwassi_check_routing_domain(network$links, ws_all, if (StationID == 0) ws_all else StationID)
      if (length(routing_note)) f_addinfo("simulating", routing_note)
    }

    hru_flowlen<-NULL
    if(StationID==0) {
      WatershedID_sel <- data_simulation[["Cellinfo"]]$WS_ID
      f_addinfo("simulating","No Station is provided, so that all HUCs are used in the simulation!")
    }else if(is.null(routpar)){
      f_addinfo("simulating","!!! Warning: Flow routing file is not provided!")

      WatershedID_sel<-c(StationID)
      ## Subset each file
      data_simulation<<-lapply(data_simulation, function(x) subset(x,WS_ID %in% WatershedID_sel))

      f_addinfo("simulating",paste0("As no flow routing file is provided,
                                    only the selected WatershedID = ",WatershedID_sel, " is used for the simulation!"))

      #return()
    }else{
       WatershedID_sel<-f_upstreamHUCs(WS_ID =StationID ,routpar=routpar)
       WatershedID_sel<-c(WatershedID_sel,StationID)
       ## Subset each file
       data_simulation<<-lapply(data_simulation, function(x) subset(x,WS_ID %in% WatershedID_sel))

       f_addinfo("simulating",paste0("There are ",length(WatershedID_sel),
                                    " HRUs in the upstreams of the station are selected for the simulation!"))
    }

    # Update flow_len
    if("Flwlen_m" %in% names(data_simulation[["Cellinfo"]])) hru_flowlen<-data_simulation[["Cellinfo"]]$Flwlen_m

    # get the number of selected HUCs
    data_simulation[["WS_ID"]]<<-WatershedID_sel
    NoWatersheds<-length(WatershedID_sel)
    rwassi_check_public_watersheds(NoWatersheds)
    pet_adj_run <- suppressWarnings(as.numeric(input$Input_pet_adj))
    if (!is.finite(pet_adj_run)) pet_adj_run <- 1
    pet_adj_run <- max(0, pet_adj_run)
    data_simulation[["pet_adj"]] <<- pet_adj_run

    # Apply management scenario adjustments (climate + vegetation) before simulation.
    sim_mode <- f_sim_mode_state()
    scenario_enabled <- isTRUE(sim_mode$scenario_enabled)
    compare_requested <- isTRUE(sim_mode$compare_requested)
    if (compare_requested) {
      if (is.null(resultOutput_baseline) || is.null(resultOutput_baseline$Station_output)) {
        f_addinfo("simulating", "Compare mode requested without an existing baseline run. Proceeding with scenario-only outputs.")
      } else {
        f_addinfo("simulating", "Compare mode requested. Baseline run was found and will be used in comparison plots.")
      }
    }
    scenario_label <- "Baseline"
    scenario_params <- list(
      preset = "Custom",
      scope = "all",
      ws_ids = character(0),
      applied_ws_ids = character(0),
      temp_delta = 0,
      temp_pct = 0,
      prcp_pct = 0,
      lai_pct = 0,
      pet_pct = 0,
      start_year = NA_integer_,
      imp_pct = 0,
      from_lc = "",
      to_lc = "",
      shift_pct = 0,
      soil_enabled = FALSE,
      soil_uztwm_pct = 0,
      soil_uzfwm_pct = 0,
      soil_uzk_pct = 0,
      soil_zperc_pct = 0,
      soil_rexp_pct = 0,
      soil_lztwm_pct = 0,
      soil_lzfsm_pct = 0,
      soil_lzfpm_pct = 0,
      soil_lzsk_pct = 0,
      soil_lzpk_pct = 0,
      soil_pfree_pct = 0
    )
    scenario_out <- list(data = data_simulation, notes = character(0))
    if (scenario_enabled) {
      scenario_params <- f_effective_scenario_params()
      scenario_out <- f_apply_management_scenario(data_simulation, scenario_params)
      scenario_params$applied_ws_ids <- scenario_out$applied_ws_ids
      data_simulation <<- scenario_out$data
      scenario_label <- scenario_params$preset
      soil_changes_run <- f_soil_param_change_strings(scenario_params, applied_only = TRUE)
      soil_run_text <- if (!isTRUE(scenario_params$soil_enabled)) {
        "off"
      } else if (length(soil_changes_run) < 1) {
        "enabled (all 0%)"
      } else {
        paste(soil_changes_run, collapse = "; ")
      }
      f_addinfo(
        "simulating",
        paste0(
          "Scenario applied [", scenario_params$preset, "] ",
          "Temp=", sprintf("%+.1f", scenario_params$temp_delta), "C, ",
          "TempScale=", sprintf("%+.1f", scenario_params$temp_pct), "%, ",
          "Prcp=", sprintf("%+.1f", scenario_params$prcp_pct), "%, ",
          "PET=", sprintf("%+.1f", scenario_params$pet_pct), "%, ",
          "LAI=", sprintf("%+.1f", scenario_params$lai_pct), "%, ",
          "Impervious=", sprintf("%+.1f", scenario_params$imp_pct), "%, ",
          "Soil=", soil_run_text, ", ",
          "StartYear=", ifelse(is.na(scenario_params$start_year), "all", as.character(scenario_params$start_year)), "."
        )
      )
      if (length(scenario_out$notes) > 0) {
        for (msg in scenario_out$notes) f_addinfo("simulating", msg)
      }
    } else {
      f_addinfo("simulating", "Scenario adjustments are disabled.")
    }
    f_addinfo("simulating", paste0("Selected WS_ID count: ", NoWatersheds))
    f_addinfo("simulating", paste0("Selected WS_IDs: ", paste(WatershedID_sel, collapse = ",")))
    f_addinfo("simulating", paste0("Scenario enabled: ", ifelse(scenario_enabled, "Yes", "No")))
    f_addinfo("simulating", paste0("Run mode: ", sim_mode$mode))
    f_addinfo("simulating", paste0("Dec-Feb ET cap pet_adj: ", format(pet_adj_run, trim = TRUE)))
    if (scenario_enabled) {
      f_addinfo("simulating", paste0("Scenario preset: ", scenario_label))
    }

    run_dir <- rwassi_runtime_dir("simulation")
    resultOutput[["run_dir"]] <<- run_dir
    input_file_inventory <- f_collect_input_file_inventory()
    write.csv(input_file_inventory, file.path(run_dir, "Output_input_file_inventory.csv"), row.names = FALSE)
    resultOutput[["Output_input_file_inventory"]] <<- input_file_inventory
    if (nrow(input_file_inventory) > 0) {
      f_addinfo(
        "simulating",
        paste0(
          "Input file inventory saved to: ",
          normalizePath(file.path(run_dir, "Output_input_file_inventory.csv"), winslash = "/", mustWork = FALSE)
        )
      )
      for (ii in seq_len(nrow(input_file_inventory))) {
        file_name_txt <- if (nzchar(input_file_inventory$file_name[ii])) {
          input_file_inventory$file_name[ii]
        } else {
          "(name unavailable)"
        }
        file_path_txt <- if (nzchar(input_file_inventory$file_path[ii])) {
          input_file_inventory$file_path[ii]
        } else {
          "(path unavailable)"
        }
        f_addinfo(
          "simulating",
          paste0(
            "Input file [", input_file_inventory$category[ii], "] ",
            input_file_inventory$label[ii], ": ",
            file_name_txt, " | ", file_path_txt
          )
        )
      }
    } else {
      f_addinfo("simulating", "Input file inventory is empty (no uploaded/selected file paths detected).")
    }

    run_settings <- data.frame(
      setting = c(
        "run_timestamp",
        "run_mode",
        "simulation_start",
        "simulation_end",
        "daily_step",
        "use_uploaded_pet",
        "pet_adj",
        "routing_method",
        "station_id",
        "selected_ws_count",
        "selected_ws_ids",
        "scenario_enabled",
        "scenario_label",
        "scenario_scope",
        "scenario_selected_ws_ids",
        "scenario_applied_ws_count",
        "scenario_applied_ws_ids",
        "scenario_start_year",
        "scenario_temp_delta_c",
        "scenario_temp_scale_pct",
        "scenario_prcp_pct",
        "scenario_lai_pct",
        "scenario_pet_pct",
        "scenario_imp_pct",
        "scenario_from_lc",
        "scenario_to_lc",
        "scenario_lc_shift_pct",
        "scenario_soil_enabled",
        "scenario_soil_uztwm_pct",
        "scenario_soil_uzfwm_pct",
        "scenario_soil_uzk_pct",
        "scenario_soil_zperc_pct",
        "scenario_soil_rexp_pct",
        "scenario_soil_lztwm_pct",
        "scenario_soil_lzfsm_pct",
        "scenario_soil_lzfpm_pct",
        "scenario_soil_lzsk_pct",
        "scenario_soil_lzpk_pct",
        "scenario_soil_pfree_pct"
      ),
      value = c(
        format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
        as.character(sim_mode$mode),
        as.character(Sim_dates[["Start"]]),
        as.character(Sim_dates[["End"]]),
        as.character(isTRUE(input$Input_RunStep)),
        as.character(isTRUE(input$Input_RunPET)),
        as.character(pet_adj_run),
        as.character(input$Input_routingmethod),
        as.character(StationID),
        as.character(NoWatersheds),
        paste(WatershedID_sel, collapse = ","),
        as.character(scenario_enabled),
        as.character(scenario_label),
        if (scenario_enabled) scenario_params$scope else "none",
        paste(scenario_params$ws_ids, collapse = ","),
        as.character(length(scenario_params$applied_ws_ids)),
        paste(scenario_params$applied_ws_ids, collapse = ","),
        ifelse(is.na(scenario_params$start_year), "all", as.character(scenario_params$start_year)),
        as.character(scenario_params$temp_delta),
        as.character(scenario_params$temp_pct),
        as.character(scenario_params$prcp_pct),
        as.character(scenario_params$lai_pct),
        as.character(scenario_params$pet_pct),
        as.character(scenario_params$imp_pct),
        as.character(scenario_params$from_lc),
        as.character(scenario_params$to_lc),
        as.character(scenario_params$shift_pct),
        as.character(isTRUE(scenario_params$soil_enabled)),
        as.character(scenario_params$soil_uztwm_pct),
        as.character(scenario_params$soil_uzfwm_pct),
        as.character(scenario_params$soil_uzk_pct),
        as.character(scenario_params$soil_zperc_pct),
        as.character(scenario_params$soil_rexp_pct),
        as.character(scenario_params$soil_lztwm_pct),
        as.character(scenario_params$soil_lzfsm_pct),
        as.character(scenario_params$soil_lzfpm_pct),
        as.character(scenario_params$soil_lzsk_pct),
        as.character(scenario_params$soil_lzpk_pct),
        as.character(scenario_params$soil_pfree_pct)
      ),
      stringsAsFactors = FALSE
    )
    write.csv(run_settings, file.path(run_dir, "Output_run_settings.csv"), row.names = FALSE)

    # All simulation and warm-up months were checked above; no silent gap filling.

    # date vectors
    jdate_index <- as.numeric(format(Sim_dates[["Seq_date"]], "%m"))
    jdate <-  c(15,46,76,107,137,168,198,229,259,290,321,351)
    Sim_dates[["jdate"]]<<-jdate[jdate_index]
    Sim_dates[["dateDays"]]<<-sapply(Sim_dates[["Seq_date"]],numberOfDays)

     # Load coefficients for SUN's ET and carbon calculation
    data_simulation[["ET_coefs"]]<<-NULL
    data_simulation[["WUE_coefs"]]<<-NULL
    print("Processing ET parameters")
    if(! is.null(input$Input_ETmodel)) {
      ET_coefs<-read.csv(rwassi_uploaded_path(input$Input_ETmodel),nrows = Lc_Nos)
      names(ET_coefs)<-c("LC_ID","Intercept","P_coef","PET_coef","LAI_coef","P_PET_coef","P_LAI_coef","PET_LAI_coef","IGBP","LC_Name")
      data_simulation[["ET_coefs"]]<<-ET_coefs
      f_addinfo("simulating","User defined ET model is read.")
    }
    if (identical(carbon_mode(), "carbon")) {
      data_simulation[["WUE_coefs"]] <<- rwassi_carbon_resolve(carbon_mapping(), rwassi_lc_names(data_simulation), TRUE)
      write.csv(data_simulation[["WUE_coefs"]], file.path(run_dir, "Carbon_crosswalk.csv"), row.names = FALSE)
      f_addinfo("simulating", "Confirmed carbon coefficients matched by land-cover column ID.")
    }
    run_settings <- rbind(run_settings, data.frame(setting = "carbon_mode", value = carbon_mode()))
    write.csv(run_settings, file.path(run_dir, "Output_run_settings.csv"), row.names = FALSE)

    ## PET parameters
    par_petHamon<- rep(1,NoWatersheds)

    incProgress(0.2, detail = paste("runing simulation..."))
    # Run the model
    print("runing the simulation")
    f_addinfo("simulating","Runing simulation ...")
    # get the real simulate period result

    # Bind identity to the completed run, including imported legacy runs' unknowns.
    code_files <- rwassi_code_files()
    identity <- paste(paste(code_files, unname(tools::md5sum(code_files)), sep="="), collapse=";")
    run_settings <- rbind(run_settings, data.frame(
      setting=c("software_version", "code_identity", "initialization", "et_coefficients"),
      value=c(as.character(read.dcf("DESCRIPTION")[1,"Version"]), identity,
        if (isTRUE(input$Input_RunStep)) "native: default 0.5-capacity soil; zero snow" else "monthly R: full-capacity soil; zero snow",
        if (is.null(data_simulation$ET_coefs)) "default" else "effective table")))
    write.csv(run_settings, file.path(run_dir, "Output_run_settings.csv"), row.names = FALSE)
    resultOutput[["run_settings"]] <<- run_settings
    rwassi_snapshot(run_dir, data_simulation, Sim_dates,
                    list(DailyStep = isTRUE(input$Input_RunStep), runPET = isTRUE(input$Input_RunPET),
                         routing = "Area-weighted", routing_network = network, run_settings = run_settings))
    if (!is.null(network)) {
      write.csv(network$links, file.path(run_dir, "Routing.csv"), row.names = FALSE)
      if (is.data.frame(network$outlets))
        write.csv(network$outlets, file.path(run_dir, "Routing_outlets.csv"), row.names = FALSE)
    }
    result <- rwassi_run(WatershedID_sel, data_simulation, Sim_dates,
                         DailyStep = isTRUE(input$Input_RunStep), runPET = isTRUE(input$Input_RunPET),
                         cores = if (NoWatersheds >= 50L) min(mcores, 4L) else 1L)
    print("Finished runing the simulation")

    incProgress(0.4, detail = paste("Processing output..."))
    # process the result for HUC level
    lc_out<-lapply(result, "[[","lc_output")
    vars<-names(lc_out[[1]])
    lc_out<-lapply(vars, function(x) lapply(lc_out, "[[",x))
    names(lc_out)<-vars
    resultOutput[["lc_output"]]<<-lc_out
    print("Finished processing the Lc level output")

    # process the result for HUC level
    out<-lapply(result, "[[","output")
    Watershed_out<-lapply(names(out[[1]]), function(x) sapply(out, "[[",x))
    names(Watershed_out)<-names(out[[1]])
    resultOutput[["Watershed_output"]]<<-Watershed_out
    resultOutput[["routing_network"]] <<- network
    resultOutput[["watershed"]] <<- WatershedShp
    print("Finished processing the HUC level output")

    # Align spatial weights to the actual model result order.
    hru_area <- data_simulation$Cellinfo$Area_m2[match(WatershedID_sel, data_simulation$Cellinfo$WS_ID)]
    Station_out <- as.data.frame(sapply(Watershed_out, function(x) apply(x, 1, weighted.mean, hru_area)))
    Station_out$Date <- seq(Sim_dates$Start, Sim_dates$End, by = "month")
    resultOutput[["Station_output"]] <<- Station_out

    if (is.null(resultOutput[["Station_output"]]) || !is.data.frame(resultOutput[["Station_output"]])) {
      f_addinfo("simulating","!!! ERROR: Station output was not generated. Check routing settings and required inputs.")
      return()
    }

    f_addinfo("simulating","Finished simulation! ^_^")

    # save the original whole result list
    save(resultOutput, file=file.path(run_dir, "resultOutput.Rdata"))

    incProgress(0.1, detail = paste("saving data for the whole Watershed!"))
    # process station output
    ## Monthly
    resultOutput[["Station_output"]]|>
      dplyr::select(Date,prcp,rain,temp,LAI,PET,PET_hamon, aetTot,
                    WaYldTot, WYSurface,WYInter,WYBase,everything())|>
      write.csv(file.path(run_dir, "Output_outlet_monthly_TS.csv"),row.names=F)

    ## Annual
    annual_output <- rwassi_annual(resultOutput[["Station_output"]])
    annual_output|>
      write.csv(file.path(run_dir, "Output_outlet_annual_TS.csv"),row.names=F)
    # save annual station annual output the result list
    resultOutput[["Output_station_annual"]]<<-annual_output

    incProgress(0.1, detail = paste("saving data for each HUC!"))
    # Process output for each HUC
    f_ReshapebyWatershedID<-function(da,WatershedIDs,seq_dates){
      out<- da|>
        do.call(what = rbind)|>
        as.data.frame()
      names(out)<-WatershedIDs
      out[["Date"]]=seq_dates
      out[["Variable"]]=rep(names(da),each=length(seq_dates))
      return(out)
    }

    WatershedIDs<-data_simulation$WS_ID
    seq_dates<-seq(Sim_dates$Start,Sim_dates$End,by="month")

    ## Watershed monthly output
    .a<-f_ReshapebyWatershedID(da=resultOutput[["Watershed_output"]],
                           WatershedIDs=WatershedIDs,
                           seq_dates=seq_dates)
    Output_WatershedID<-.a|>
      melt(id=c("Date","Variable"))|>
      dplyr::rename(WS_ID=variable)|>
      mutate(WS_ID=as.numeric(as.character(WS_ID)))|>
      dcast(WS_ID+Date~Variable)|>
      dplyr::select(WS_ID,Date,prcp,rain,temp,LAI,PET,PET_hamon, aetTot,
                    WaYldTot, WYSurface,WYInter, WYBase,everything())
    Output_WatershedID|>
      write.csv(file.path(run_dir, "Output_WatershedID_monthly_TS.csv"),row.names=F)
    resultOutput[["Output_Watershed_monthly"]]<<- Output_WatershedID

    ## Watershed annual output
    Output_WatershedID_ann <- rwassi_annual(Output_WatershedID, groups = "WS_ID")
    Output_WatershedID_ann|>
      write.csv(file.path(run_dir, "Output_WatershedID_annual_TS.csv"),row.names=F)
    resultOutput[["Output_Watershed_annual"]]<<- Output_WatershedID_ann

    ## Watershed long term annual avg output
    Output_WatershedID_avg<-Output_WatershedID_ann|>
      filter(complete_year)|>
      dplyr::select(-Year, -n_months, -complete_year)|>
      group_by(WS_ID)|>
      summarise_all(.funs = mean,na.rm=T)

    if (!is.null(routpar) && !nrow(Output_WatershedID_avg)) {
      f_addinfo("simulating", paste("Note: accumulated flow (accFlw) is the mean over complete calendar years,",
        "and this period has none. Simulate at least one January-December year to calculate it."))
    }
    if(!is.null(routpar)){
      print("flow routing for the Watershed avg")
      ## flow routing
      # convert water yield to flow (million m3)
      Output_WatershedID_avg<-merge(Output_WatershedID_avg,data_input$Cellinfo[c("WS_ID","Area_m2")],by="WS_ID")|>
        mutate(flwTot=WaYldTot*Area_m2/1000/1000000)|>
        dplyr::select(-Area_m2)

      Output_WatershedID_avg["accFlw"]<-hrurouting(Flwdata = Output_WatershedID_avg,routpar =routpar,mc_cores = mcores)
      Output_WatershedID_avg<-Output_WatershedID_avg|>
        dplyr::select(WS_ID,prcp,rain,temp,LAI,PET,PET_hamon,aetTot,
                    WaYldTot,flwTot,accFlw,WYSurface,WYInter, WYBase,everything())
    }
    Output_WatershedID_avg|>
      write.csv(file.path(run_dir, "Output_WatershedID_avg.csv"),row.names=F)
    resultOutput[["Output_Watershed_avg"]]<<- Output_WatershedID_avg

    incProgress(0.1, detail = paste("saving data for each Land cover!"))
    print("processing data for the each lc")
#browser()
    # Process output for each land cover
    f_ReshapebyLc<-function(da,Lcs,Output_WatershedID){
      out<- da|>
        do.call(what = rbind)|>
        as.data.frame()
      names(out)<-Lcs
      out<-cbind(data.frame(WS_ID = rep(WatershedID_sel, each = length(seq_dates)),
                            Date = rep(seq_dates, times = length(WatershedID_sel))), out)
      return(out)
    }
    Lcs<-rwassi_lc_names(data_simulation)

    for(var in names(resultOutput[["lc_output"]])){
      lc_mon_output<-f_ReshapebyLc(da=resultOutput[["lc_output"]][[var]],
                                   Lcs=Lcs,
                                   Output_WatershedID=Output_WatershedID)
      resultOutput[["Output_lc_monthly"]][[var]]<<- lc_mon_output
      lc_mon_output|>
        write.csv(file.path(run_dir, paste0("Output_Lc_monthly_TS_",var,".csv")),row.names=F)

      dd_mon<-lc_mon_output|>
        mutate(Year=as.integer(format(Date,"%Y")))|>
        dplyr::select(-Date)
      if(var %in% rwassi_flux_names){
        dd_ann <- rwassi_annual(lc_mon_output, "WS_ID", fluxes = Lcs)
        resultOutput[["Output_lc_annual"]][[var]]<<- dd_ann
        dd_ann|>
          write.csv(file.path(run_dir, paste0("Output_Lc_annual_TS_",var,".csv")),row.names=F)

        dd_avg<-dd_ann |>
          filter(complete_year) |>
          group_by(WS_ID) |>
          dplyr::select(-Year, -n_months, -complete_year)|>
          summarise_all(.funs = mean)
        resultOutput[["Output_lc_avg"]][[var]]<<- dd_avg
        dd_avg|>
          write.csv(file.path(run_dir, paste0("Output_Lc_avg_",var,".csv")),row.names=F)

        if(var=="WaYldTot"){
          #browser()
          LC_area<-data_simulation$Cellinfo
          LC_area[, Lcs] <- LC_area[, Lcs, drop = FALSE] / rowSums(LC_area[, Lcs, drop = FALSE])
          for(lc in Lcs) LC_area[[lc]]<-LC_area[[lc]]*LC_area[["Area_m2"]]
          dd_avg_flw<-merge(dd_avg,LC_area,by="WS_ID",all.x=T,suffixes=c(".WaYld",".area"))

          # convert water yield to flow (million m3)
          for(lc in Lcs) dd_avg_flw[[lc]]<-dd_avg_flw[[paste0(lc,".WaYld")]]*dd_avg_flw[[paste0(lc,".area")]]/1000/1000000

          dd_avg_flw<-dd_avg_flw[,c("WS_ID",Lcs)]
          resultOutput[["Output_lc_avg"]][["flw"]]<<- dd_avg_flw
          dd_avg_flw|>
            write.csv(file.path(run_dir, "Output_Lc_avg_flw_Mm3.csv"),row.names=F)
          if(!is.null(routpar)){
            print("flow routing for the each LC avg")
            # routing flow of each vegetation class of all HUC12s
            for (lc in Lcs){
              print(paste0("finished flow routing for lc = ",lc))
              ww<-dd_avg_flw
              ww$flwTot<-ww[[lc]]
              dd_avg_flw[lc]<-hrurouting(Flwdata = ww,routpar =routpar,mc_cores = mcores)
            }
            resultOutput[["Output_lc_avg"]][["accFlw"]]<<- dd_avg_flw
            dd_avg_flw|>
              write.csv(file.path(run_dir, "Output_Lc_avg_accFlw_Mm3.csv"),row.names=F)
          }
        }

      }else{
        dd_ann <- rwassi_annual(lc_mon_output, "WS_ID", fluxes = character())

        resultOutput[["Output_lc_annual"]][[var]]<<- dd_ann
        dd_ann|>
          write.csv(file.path(run_dir, paste0("Output_Lc_annual_TS_",var,".csv")),row.names=F)

        dd_avg<-dd_ann |>
          filter(complete_year) |>
          group_by(WS_ID) |>
          dplyr::select(-Year, -n_months, -complete_year)|>
          summarise_all(.funs = mean)
        resultOutput[["Output_lc_avg"]][[var]]<<- dd_avg
        dd_avg|> write.csv(file.path(run_dir, paste0("Output_Lc_avg_",var,".csv")),row.names=F)
      }

    }

    # Keep run metadata for plotting and scenario comparisons.
    resultOutput[["run_is_scenario"]] <<- scenario_enabled
    resultOutput[["scenario_label"]] <<- scenario_label
    resultOutput[["scenario_params"]] <<- if (scenario_enabled) scenario_params else NULL
    resultOutput[["scenario_notes"]] <<- if (scenario_enabled) scenario_out$notes else character(0)
    resultOutput[["run_settings"]] <<- run_settings
    if (!scenario_enabled) {
      resultOutput_baseline <<- list(
        Station_output = resultOutput[["Station_output"]],
        Output_Watershed_avg = resultOutput[["Output_Watershed_avg"]],
        label = "Baseline",
        date_start = Sim_dates[["Start"]],
        date_end = Sim_dates[["End"]]
      )
      f_addinfo("simulating", "Baseline outputs were saved for future scenario comparison plots.")
    } else if (is.null(resultOutput_baseline) || is.null(resultOutput_baseline$Station_output)) {
      f_addinfo("simulating", "No baseline run is saved yet. Run once with scenario disabled to compare baseline vs scenario.")
    }

    # save the reshsaped whole result list
    save(resultOutput, file=file.path(run_dir, "resultOutput_final.Rdata"))

    f_addinfo("simulating","Finished saving temp output! ^_^")
    sim_log_lines <- unlist(strsplit(inforprint$simulating, "\n", fixed = TRUE))
    sim_log_lines <- sim_log_lines[nzchar(sim_log_lines)]
    if (length(sim_log_lines) > 0) {
      sim_log_df <- data.frame(
        line = seq_along(sim_log_lines),
        message = sim_log_lines,
        stringsAsFactors = FALSE
      )
      write.csv(sim_log_df, file.path(run_dir, "Output_simulation_log.csv"), row.names = FALSE)
      resultOutput[["Output_simulation_log"]] <<- sim_log_df
    } else {
      sim_log_df <- data.frame(line = integer(0), message = character(0), stringsAsFactors = FALSE)
      write.csv(sim_log_df, file.path(run_dir, "Output_simulation_log.csv"), row.names = FALSE)
      resultOutput[["Output_simulation_log"]] <<- sim_log_df
    }

    pro_log_parts <- list(
      run_settings |>
        transmute(section = "run_settings", item = setting, value = value),
      input_file_inventory |>
        transmute(
          section = "input_files",
          item = paste0(category, " | ", label),
          value = paste0(file_name, ifelse(nzchar(file_path), paste0(" | ", file_path), ""))
        ),
      data.frame(
        section = "messages",
        item = paste0("line_", seq_along(sim_log_lines)),
        value = sim_log_lines,
        stringsAsFactors = FALSE
      )
    )
    pro_log_df <- bind_rows(pro_log_parts)
    write.csv(pro_log_df, file.path(run_dir, "Output_simulation_pro_log.csv"), row.names = FALSE)
    resultOutput[["Output_simulation_pro_log"]] <<- pro_log_df

    pro_log_txt <- c(
      "rWaSSI Simulation Pro Log",
      paste0("generated_at=", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
      "",
      "[Run settings]",
      paste0(run_settings$setting, "=", run_settings$value),
      "",
      "[Input files]",
      if (nrow(input_file_inventory) > 0) {
        paste0(
          input_file_inventory$category, " | ",
          input_file_inventory$label, " | ",
          ifelse(nzchar(input_file_inventory$file_name), input_file_inventory$file_name, "(name unavailable)"), " | ",
          ifelse(nzchar(input_file_inventory$file_path), input_file_inventory$file_path, "(path unavailable)")
        )
      } else {
        "None"
      },
      "",
      "[Messages]",
      if (length(sim_log_lines) > 0) sim_log_lines else "None"
    )
    writeLines(pro_log_txt, file.path(run_dir, "Output_simulation_pro_log.txt"))
    writeLines("complete", file.path(run_dir, "RUN_COMPLETE.txt"))
    resultOutput[["run_complete"]] <<- TRUE
    run_result_version(isolate(run_result_version()) + 1L)
    save(resultOutput, file = file.path(run_dir, "resultOutput_final.Rdata"))

    })
    print("Finished!")
  if(!is.null(Sim_dates$Start)){
    updateDateRangeInput(session, "plotSimDaterange",
                         label = "Plot date range",
                         start =Sim_dates$Start,
                         end = Sim_dates$End
    )
    }
  })
})


  ## Print: Print the simulation infor ----
  output$printsimplotinfo<-renderPrint({

    if(!is.null(inforprint$simulplotting)) writeLines(inforprint$simulplotting)
  })

  output$SimOutplot <- renderPlotly({
    f_message_plot("Run simulation, then click 'Update chart' to view station results.", title = "Simulation Output")
  })

  ## PlotAction: Plot model result----
  observeEvent(input$plotsimOut,{
    f_safe_event("simulplotting", "Plot simulation output", {
    inforprint$simulplotting<-"Plotting log: "
    plot_dates<-as.Date(c(input$plotSimDaterange[1],input$plotSimDaterange[2]))
    if (any(is.na(plot_dates))) {
      f_addinfo("simulplotting", "Select a valid plotting date range.")
      output$SimOutplot <- renderPlotly({
        f_message_plot("Select a valid plotting date range.", title = "Simulation Output")
      })
      return()
    }

    if (is.null(resultOutput[["Station_output"]]) ||
        !is.data.frame(resultOutput[["Station_output"]]) ||
        nrow(resultOutput[["Station_output"]]) < 1) {
      f_addinfo("simulplotting", "No simulation output is available. Run simulation first.")
      output$SimOutplot <- renderPlotly({
        f_message_plot("No simulation output is available. Run simulation first.", title = "Simulation Output")
      })
      return()
    }
    if (!"Date" %in% names(resultOutput[["Station_output"]])) {
      f_addinfo("simulplotting", "Simulation output is missing Date column and cannot be plotted.")
      output$SimOutplot <- renderPlotly({
        f_message_plot("Simulation output is missing Date column.", title = "Simulation Output")
      })
      return()
    }

    output_monthly<- resultOutput[["Station_output"]]|>
      mutate(Year=as.integer(format(Date,"%Y")),
             Month=as.integer(format(Date,"%m")))
    daterange_output<-range(output_monthly$Date)
    # Check the input dataset
    if(daterange_output[1]>plot_dates[1] | daterange_output[2]<plot_dates[2]){
      f_addinfo("simulplotting",paste0("!!! ERROR: You can only select the period of ",paste(range(daterange_output),collapse="-")))
      output$SimOutplot <- renderPlotly({
        f_message_plot(paste0("Select dates within available period: ", paste(range(daterange_output), collapse = " to "), "."), title = "Simulation Output")
      })
      return()
    }

    df<-resultOutput[["Station_output"]]|>
      filter(Date>=plot_dates[1] & Date<=plot_dates[2])

    vars_sel<-c("P"="prcp","Q_total"="WaYldTot","ET"="aetTot","PET"="PET","PET_hamon"="PET_hamon","Q_baseflow"="WYBase","Q_interflow"="WYInter","Q_surfaceflow"="WYSurface","GEP"="GEP")
    upper_selected <- "UPPER_stack" %in% input$plotvars
    lower_selected <- "LOWER_stack" %in% input$plotvars
    outputlevels<-c("WaYldTot","WYBase","WYInter","WYSurface","rain","prcp","aetTot","PET","PET_hamon","GEP")
    outputlabels<-c("Total flow","Base flow","Interflow","Surface flow","Effective rainfall","Precipitation","Evapotranspiration","Potential ET","Hamon PET","Gross ecosystem productivity")
    label_map <- setNames(outputlabels, outputlevels)
    sel_vars <- unname(vars_sel[input$plotvars])
    sel_vars <- sel_vars[!is.na(sel_vars)]
    missing_sel_vars <- setdiff(sel_vars, names(df))
    if (length(missing_sel_vars) > 0) {
      f_addinfo("simulplotting", paste0("Warning: Variables not found in output and skipped: ", paste(missing_sel_vars, collapse = ",")))
      sel_vars <- setdiff(sel_vars, missing_sel_vars)
    }

    upper_available <- upper_selected && all(c("uztwc", "uzfwc") %in% names(df))
    if (upper_selected && !upper_available) {
      f_addinfo("simulplotting", "Warning: Could not find both uztwc and uzfwc in output; skipping upper-zone storage shade.")
    }
    lower_available <- lower_selected && all(c("lztwc", "lzfpc", "lzfsc") %in% names(df))
    if (lower_selected && !lower_available) {
      f_addinfo("simulplotting", "Warning: Could not find lztwc, lzfpc, and lzfsc in output; skipping lower-zone storage shade.")
    }

    if(length(sel_vars) < 1 && !upper_available && !lower_available){
      f_addinfo("simulplotting","Select at least one variable for plotting.")
      output$SimOutplot <- renderPlotly({
        f_message_plot("Select at least one simulation variable for plotting.", title = "Simulation Output")
      })
      return()
    }

    f_prepare_station_plot_df <- function(df_in, plot_scale, run_label) {
      if (length(sel_vars) < 1) {
        return(data.frame(
          Date = as.Date(character()),
          Year = integer(),
          Month = integer(),
          Variable = character(),
          Value = numeric(),
          Run = character(),
          stringsAsFactors = FALSE
        ))
      }
      if(plot_scale=="Annual"){
        df_out <- df_in |>
          mutate(Year=year(Date)) |>
          group_by(Year) |>
          summarise(across(all_of(sel_vars), ~sum(.x, na.rm = TRUE)), .groups = "drop") |>
          pivot_longer(cols = all_of(sel_vars), names_to = "Variable", values_to = "Value") |>
          mutate(Run = run_label, Variable=ifelse(Variable %in% names(label_map), label_map[Variable], Variable))
      }else if (plot_scale=="Monthly average"){
        df_out <- df_in |>
          mutate(Month=month(Date)) |>
          group_by(Month) |>
          summarise(across(all_of(sel_vars), ~mean(.x, na.rm = TRUE)), .groups = "drop") |>
          pivot_longer(cols = all_of(sel_vars), names_to = "Variable", values_to = "Value") |>
          mutate(Run = run_label, Variable=ifelse(Variable %in% names(label_map), label_map[Variable], Variable))
      }else{
        df_out <- df_in |>
          dplyr::select(Date, all_of(sel_vars)) |>
          pivot_longer(cols = all_of(sel_vars), names_to = "Variable", values_to = "Value") |>
          mutate(Run = run_label, Variable=ifelse(Variable %in% names(label_map), label_map[Variable], Variable))
      }
      df_out
    }

    f_prepare_storage_shade_df <- function(df_in, plot_scale, run_label) {
      if (!"Date" %in% names(df_in)) return(data.frame())
      has_upper <- upper_selected && all(c("uztwc", "uzfwc") %in% names(df_in))
      has_lower <- lower_selected && all(c("lztwc", "lzfpc", "lzfsc") %in% names(df_in))
      if (!has_upper && !has_lower) return(data.frame())

      storage_cols <- c()
      if (has_upper) storage_cols <- c(storage_cols, "uztwc", "uzfwc")
      if (has_lower) storage_cols <- c(storage_cols, "lztwc", "lzfpc", "lzfsc")

      if (plot_scale == "Annual") {
        dd <- df_in |>
          mutate(Year = year(Date)) |>
          group_by(Year) |>
          summarise(across(all_of(storage_cols), ~mean(as.numeric(.x), na.rm = TRUE)), .groups = "drop") |>
          mutate(Month = NA_integer_, Date = as.Date(NA))
      } else if (plot_scale == "Monthly average") {
        dd <- df_in |>
          mutate(Month = month(Date)) |>
          group_by(Month) |>
          summarise(across(all_of(storage_cols), ~mean(as.numeric(.x), na.rm = TRUE)), .groups = "drop") |>
          mutate(Year = NA_integer_, Date = as.Date(NA))
      } else {
        dd <- df_in |>
          dplyr::select(Date, all_of(storage_cols)) |>
          mutate(Year = NA_integer_, Month = NA_integer_)
      }

      if (!is.data.frame(dd) || nrow(dd) < 1) return(data.frame())
      for (cc in storage_cols) {
        dd[[cc]] <- pmax(suppressWarnings(as.numeric(dd[[cc]])), 0)
      }

      if (has_upper && has_lower) {
        dd <- dd |>
          mutate(
            b1 = lzfsc,
            b2 = lzfsc + lzfpc,
            b3 = lzfsc + lzfpc + lztwc,
            b4 = lzfsc + lzfpc + lztwc + uzfwc,
            b5 = lzfsc + lzfpc + lztwc + uzfwc + uztwc
          )
        return(bind_rows(
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Storage stack", Layer = "LZFSC", ymin = 0, ymax = b1),
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Storage stack", Layer = "LZFPC", ymin = b1, ymax = b2),
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Storage stack", Layer = "LZTWC", ymin = b2, ymax = b3),
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Storage stack", Layer = "UZFWC", ymin = b3, ymax = b4),
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Storage stack", Layer = "UZTWC", ymin = b4, ymax = b5)
        ))
      }

      if (has_upper) {
        dd <- dd |>
          mutate(
            b1 = uzfwc,
            b2 = uzfwc + uztwc
          )
        return(bind_rows(
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Upper zone storage", Layer = "UZFWC", ymin = 0, ymax = b1),
          dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Upper zone storage", Layer = "UZTWC", ymin = b1, ymax = b2)
        ))
      }

      dd <- dd |>
        mutate(
          b1 = lzfsc,
          b2 = lzfsc + lzfpc,
          b3 = lzfsc + lzfpc + lztwc
        )
      bind_rows(
        dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Lower zone storage", Layer = "LZFSC", ymin = 0, ymax = b1),
        dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Lower zone storage", Layer = "LZFPC", ymin = b1, ymax = b2),
        dd |> transmute(Date, Year, Month, Run = run_label, Variable = "Lower zone storage", Layer = "LZTWC", ymin = b2, ymax = b3)
      )
    }

    compare_ready <- isTRUE(resultOutput[["run_is_scenario"]]) &&
      !is.null(resultOutput_baseline) &&
      !is.null(resultOutput_baseline$Station_output)

    if (compare_ready) {
      baseline_dates <- range(resultOutput_baseline$Station_output$Date)
      if (baseline_dates[1] > plot_dates[1] || baseline_dates[2] < plot_dates[2]) {
        compare_ready <- FALSE
        f_addinfo("simulplotting","Baseline run exists but does not cover selected dates; plotting scenario only.")
      }
    }

    output$SimOutplot <- renderPlotly({
      input$plotsimOut

      if (compare_ready) {
        df_base <- resultOutput_baseline$Station_output |>
          filter(Date>=plot_dates[1] & Date<=plot_dates[2])
        run_label <- if(is.null(resultOutput[["scenario_label"]])) "Scenario" else as.character(resultOutput[["scenario_label"]])
        df_plot <- bind_rows(
          f_prepare_station_plot_df(df_base, input$plotScaleOutput, "Baseline"),
          f_prepare_station_plot_df(df, input$plotScaleOutput, run_label)
        )
        df_shade <- bind_rows(
          f_prepare_storage_shade_df(df_base, input$plotScaleOutput, "Baseline"),
          f_prepare_storage_shade_df(df, input$plotScaleOutput, run_label)
        )

        if (nrow(df_shade) > 0) {
          df_shade <- df_shade |>
            mutate(FillGroup = paste(Run, Variable, Layer, sep = " - "))
        }

        if (nrow(df_plot) < 1 && nrow(df_shade) < 1) {
          return(f_message_plot("No selected variables are available for the selected date range.", title = "Simulation Output"))
        }

        rwassi_simulation_chart(df_plot, df_shade, input$plotScaleOutput)
      } else {
        df_plot <- f_prepare_station_plot_df(df, input$plotScaleOutput, "Current")
        df_shade <- bind_rows(
          f_prepare_storage_shade_df(df, input$plotScaleOutput, "Current")
        )
        if (nrow(df_shade) > 0) {
          df_shade <- df_shade |>
            mutate(FillGroup = paste(Variable, Layer, sep = " - "))
        }

        if (nrow(df_plot) < 1 && nrow(df_shade) < 1) {
          return(f_message_plot("No selected variables are available for the selected date range.", title = "Simulation Output"))
        }

        rwassi_simulation_chart(df_plot, df_shade, input$plotScaleOutput)
      }
    })
  })
})

  ## ExportAction: save the processed input data  ----
  output$downloadoutputData <- downloadHandler(

    # This function returns a string which tells the client
    # browser what name to use when saving the file.
    filename = function() {
      f_addinfo("simulating","Files are downloaded! ^_^")
      paste("Outputs", "zip", sep=".")
    },

    # This function should write data to a file given to it by
    # the argument 'file'.
    content = function(fname) {

      withProgress(message = 'Compressing files ...', value = 0.5,{
        req(isTRUE(resultOutput[["run_complete"]]))
        run_dir <- resultOutput[["run_dir"]]
        fs <- list.files(run_dir, full.names = TRUE)
        bundle_dir <- tempfile("rwassi_outputs_bundle_")
        dir.create(bundle_dir, recursive = TRUE, showWarnings = FALSE)
        on.exit(unlink(bundle_dir, recursive = TRUE), add = TRUE)

        if (length(fs) > 0) {
          file.copy(fs, bundle_dir, overwrite = TRUE, recursive = TRUE)
        }

        run_is_scenario <- isTRUE(resultOutput[["run_is_scenario"]])
        scenario_label <- if (is.null(resultOutput[["scenario_label"]])) "" else as.character(resultOutput[["scenario_label"]])
        metadata <- data.frame(
          item = c("run_is_scenario", "scenario_label", "exported_at"),
          value = c(as.character(run_is_scenario), scenario_label, format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
          stringsAsFactors = FALSE
        )
        write.csv(metadata, file.path(bundle_dir, "Run_metadata.csv"), row.names = FALSE)
        if (!is.null(resultOutput[["run_settings"]]) && is.data.frame(resultOutput[["run_settings"]])) {
          write.csv(resultOutput[["run_settings"]], file.path(bundle_dir, "Run_settings.csv"), row.names = FALSE)
        }

        if (run_is_scenario) {
          if (!is.null(resultOutput[["Station_output"]]) && is.data.frame(resultOutput[["Station_output"]])) {
            write.csv(resultOutput[["Station_output"]], file.path(bundle_dir, "Output_outlet_monthly_TS_scenario.csv"), row.names = FALSE)
          }

          scenario_params <- resultOutput[["scenario_params"]]
          if (!is.null(scenario_params) && length(scenario_params) > 0) {
            params_df <- data.frame(
              parameter = names(scenario_params),
              value = vapply(scenario_params, function(x) paste(as.character(x), collapse = ","), character(1)),
              stringsAsFactors = FALSE
            )
            write.csv(params_df, file.path(bundle_dir, "Scenario_parameters.csv"), row.names = FALSE)
          }

          scenario_notes <- resultOutput[["scenario_notes"]]
          if (!is.null(scenario_notes) && length(scenario_notes) > 0) {
            writeLines(as.character(scenario_notes), file.path(bundle_dir, "Scenario_notes.txt"))
          }

          if (!is.null(resultOutput_baseline) &&
              !is.null(resultOutput_baseline$Station_output) &&
              is.data.frame(resultOutput_baseline$Station_output)) {

            baseline_station <- resultOutput_baseline$Station_output
            write.csv(baseline_station, file.path(bundle_dir, "Output_outlet_monthly_TS_baseline.csv"), row.names = FALSE)

            if (!is.null(resultOutput[["Station_output"]]) && is.data.frame(resultOutput[["Station_output"]])) {
              scenario_station <- resultOutput[["Station_output"]]

              ds <- scenario_station |>
                mutate(Date = as.Date(Date))
              db <- baseline_station |>
                mutate(Date = as.Date(Date))
              common_dates <- sort(intersect(ds$Date, db$Date))

              if (length(common_dates) > 0) {
                ds <- ds |>
                  filter(Date %in% common_dates) |>
                  arrange(Date)
                db <- db |>
                  filter(Date %in% common_dates) |>
                  arrange(Date)

                cmp <- merge(
                  ds |> rename_with(~paste0(.x, "_scenario"), -Date),
                  db |> rename_with(~paste0(.x, "_baseline"), -Date),
                  by = "Date",
                  all = FALSE
                )

                shared_cols <- intersect(setdiff(names(ds), "Date"), setdiff(names(db), "Date"))
                for (cc in shared_cols) {
                  s_col <- paste0(cc, "_scenario")
                  b_col <- paste0(cc, "_baseline")
                  if (s_col %in% names(cmp) && b_col %in% names(cmp) &&
                      is.numeric(cmp[[s_col]]) && is.numeric(cmp[[b_col]])) {
                    cmp[[paste0(cc, "_delta")]] <- cmp[[s_col]] - cmp[[b_col]]
                  }
                }

                write.csv(cmp, file.path(bundle_dir, "Output_outlet_monthly_TS_scenario_vs_baseline.csv"), row.names = FALSE)
              }
            }
          }
        }

        files_to_zip <- dir(bundle_dir, full.names = TRUE)
        if (length(files_to_zip) < 1) {
          stop("No output files available for download.")
        }
        zip::zipr(zipfile = fname, files = files_to_zip)
      })

    },
    contentType="application/zip"
  )

  output$downloadCurrentRunBundle <- downloadHandler(
    filename = function() paste0("rWaSSI_current_run_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
    content = function(file) saveRDS(f_current_run_bundle(), file, compress = "gzip"),
    contentType = "application/octet-stream"
  )

  ## Action: calibrarion and validation----

  ## Print: Print the validation info ----
  output$printplotvalinfo<-renderPrint({
    if(!is.null(inforprint$validating)) writeLines(inforprint$validating)
  })

  ## PlotAction: Plot result maps  ----
  observeEvent(input$plotvalresult,{
    f_safe_event("validating", "Run validation plotting", {

    inforprint$validating<-"Processing log: "
    val_compare_state$run_dir <- ""
    val_compare_state$html_path_monthly <- ""
    val_compare_state$html_href_monthly <- ""
    val_compare_state$csv_path_monthly <- ""
    val_compare_state$html_path_annual <- ""
    val_compare_state$html_href_annual <- ""
    val_compare_state$csv_path_annual <- ""
    val_compare_state$annual_year_type <- "Calendar Year"
    f_set_val_compare_message("Run validation to generate the interactive Flow + Climate + Soil comparison.")
    if(is.null(input$Input_Qobs)){

      f_addinfo("validating","An observation data is required.")
      f_set_val_plot_message("Validation observations are required.")

    }else{
      print(head(read.csv(rwassi_uploaded_path(input$Input_Qobs))))

      streamflow_val<-read.csv(rwassi_uploaded_path(input$Input_Qobs))
      if(!"Date" %in% names(streamflow_val)){
        streamflow_val<-streamflow_val|>
          mutate(Date=as.Date(paste0(Year,"-",Month,"-01")))
      }else{
        streamflow_val<-streamflow_val|>
          mutate(Date=as.Date(Date))
      }
      if (anyNA(streamflow_val$Date) || anyDuplicated(format(streamflow_val$Date, "%Y-%m"))) stop("Validation requires one valid observation per month.")
      streamflow_val$Date <- as.Date(format(streamflow_val$Date, "%Y-%m-01"))
      station_area_input <- if (!is.null(input$Input_StationArea_val) &&
        nzchar(trimws(as.character(input$Input_StationArea_val)[1]))) {
        input$Input_StationArea_val
      } else {
        input$Input_StationArea
      }
      if (is.null(station_area_input)) station_area_input <- ""

      # Normalize observed flow column name for validation input.
      if(!"Q_obs_mm" %in% names(streamflow_val)){
        if("Q_obs_m3s" %in% names(streamflow_val)){
          area_m2 <- suppressWarnings(as.numeric(station_area_input))
          if(is.na(area_m2) || area_m2 <= 0){
            f_addinfo("validating","Station area (m2) is required when Q_obs_m3s is used.")
            f_set_val_plot_message("Station area (m2) is required for Q_obs_m3s.")
            return()
          }
          streamflow_val <- streamflow_val |>
            mutate(
              Days = days_in_month(Date),
              Q_obs_mm = as.numeric(Q_obs_m3s) * 1000 * 24 * Days * 3600 / area_m2
            ) |>
            dplyr::select(-Days)
        }else if("Q" %in% names(streamflow_val)){
          streamflow_val <- streamflow_val |>
            mutate(Q_obs_mm = Q)
        }else if("Q_obs" %in% names(streamflow_val)){
          streamflow_val <- streamflow_val |>
            mutate(Q_obs_mm = Q_obs)
        }
      }

      if(!"Q_obs_mm" %in% names(streamflow_val)){
        f_addinfo("validating","Observed flow column is missing. Provide one of: Q_obs_mm, Q, Q_obs, or Q_obs_m3s.")
        f_set_val_plot_message("Observed flow column is missing.")
        return()
      }
      streamflow_val <- streamflow_val |>
        mutate(Q_obs_mm = suppressWarnings(as.numeric(Q_obs_mm)))
      if(sum(!is.na(streamflow_val$Q_obs_mm)) < 2){
        f_addinfo("validating","Observed flow values are not numeric or insufficient for plotting.")
        f_set_val_plot_message("Observed flow values are not numeric or insufficient.")
        return()
      }

      print(head(streamflow_val))
      f_addinfo("validating","Flow obs is read.")
      # StationID<-input$WatershedID_val
      # cellinfo<-data_input$Cellinfo

      # stations<-data.frame("StationID"=c(217,394,284,402,503),"StationName"=c("Heishui","Sangping", "Shaba" ,"Zagunao" ,"Zipingpu"))
      #
      # StationID<-503
      # for (StationID in stations$StationID){

        #print(StationID)

        # WatershedID_sel<-f_upstreamHUCs(WatershedID =StationID ,routpar=routpar)
        # WatershedID_sel<-c(WatershedID_sel,StationID)

        # cell_sel<-cellinfo|>
        #   filter(WatershedID %in% WatershedID_sel)|>
        #   mutate(Area_ratio=Area_m2/sum(Area_m2))
        # flwTot_mon<-resultOutput$Station_output|>
        #   filter(WatershedID %in% WatershedID_sel)|>
        #   merge(cell_sel[c("WatershedID","Area_ratio")],by="WatershedID")

        # for (i in c(3:19)) flwTot_mon[[i]]<-flwTot_mon[[i]] * flwTot_mon$Area_ratio
        # Station_out<-flwTot_mon|>
        #   dplyr::select(-WatershedID,-Area_ratio)|>
        #   group_by(Date)|>
        #   summarise_all(.funs =sum )|>
        #   mutate(Date=as.Date(Date))|>
        #   filter(Date>="1990-01-01")
        if (is.null(resultOutput$Station_output) ||
            !is.data.frame(resultOutput$Station_output) ||
            nrow(resultOutput$Station_output) < 1) {
          f_addinfo("validating","Simulation output is unavailable. Run simulation first.")
          f_set_val_plot_message("Simulation output is unavailable. Run simulation first.")
          return()
        }

        Station_out<-resultOutput$Station_output[c("Date","prcp","rain","temp","PET","LAI","aetTot","WaYldTot")]
        names(Station_out)<-c("Date","Prcp_mm","Rainfall_mm","Tmean_C","PET_mm","LAI","AET","Q_sim_mm")
        Station_out<-merge(Station_out,streamflow_val[c("Date","Q_obs_mm")],by="Date")
        Station_out <- Station_out |>
          mutate(
            Q_sim_mm = suppressWarnings(as.numeric(Q_sim_mm)),
            Q_obs_mm = suppressWarnings(as.numeric(Q_obs_mm))
          ) |>
          filter(!is.na(Q_sim_mm), !is.na(Q_obs_mm))
        if(nrow(Station_out) < 2){
          f_addinfo("validating","No overlapping valid simulation/observation data after merge by Date.")
          f_set_val_plot_message("No overlapping simulation/observation data.")
          return()
        }
        validation_dir <- f_validation_runtime_dir()
        write.csv(Station_out,file.path(validation_dir,"Station_out.csv"),row.names = F)
        # Retain every simulated month for calibration warm-up, even where Q is missing.
        cal_source_df <- resultOutput$Station_output |>
          transmute(Date = as.Date(Date), Prcp_mm = as.numeric(prcp),
                    PET_mm = as.numeric(PET)) |>
          left_join(streamflow_val |> dplyr::select(Date, Q_obs_mm), by = "Date") |>
          arrange(Date)
        cal_source_path <- file.path(validation_dir, "Calibration_input_from_validation.csv")
        write.csv(cal_source_df, cal_source_path, row.names = FALSE, na = "")
        year_coverage <- Station_out |>
          mutate(Year = if (identical(f_val_normalize_year_type(input$plotValYearType), "Water Year (Jul-Jun)")) f_val_water_year(Date) else year(Date)) |>
          group_by(Year) |>
          summarise(paired_months = n_distinct(format(Date, "%Y-%m")), .groups = "drop") |>
          mutate(complete_year = paired_months == 12L)
        write.csv(year_coverage, file.path(validation_dir, "Annual_observation_coverage.csv"), row.names = FALSE)
        if (any(!year_coverage$complete_year)) f_addinfo("validating", "Incomplete paired years are excluded from annual skill metrics; see Annual_observation_coverage.csv.")


        outlet_files <- c("Output_outlet_monthly_TS.csv", "Output_outlet_annual_TS.csv")
        copied_outlet_files <- character(0)
        missing_outlet_files <- character(0)
        for (fname in outlet_files) {
          src <- file.path(resultOutput[["run_dir"]], fname)
          dest <- file.path(validation_dir, fname)
          if (file.exists(src)) {
            ok <- file.copy(src, dest, overwrite = TRUE)
            if (isTRUE(ok)) {
              copied_outlet_files <- c(copied_outlet_files, fname)
            } else {
              f_addinfo("validating", paste0("Warning: Failed to copy ", fname, " into validation output folder."))
            }
          } else {
            missing_outlet_files <- c(missing_outlet_files, fname)
          }
        }
        if (length(copied_outlet_files) > 0) {
          f_addinfo(
            "validating",
            paste0(
              "Copied outlet time-series files to validation folder: ",
              paste(copied_outlet_files, collapse = ", ")
            )
          )
        }
        if (length(missing_outlet_files) > 0) {
          f_addinfo(
            "validating",
            paste0(
              "Warning: Missing expected outlet file(s) in the simulation run folder: ",
              paste(missing_outlet_files, collapse = ", "),
              ". Run simulation first to regenerate them."
            )
          )
        }

        Simulated<-Station_out$Q_sim_mm
        Observed<-Station_out$Q_obs_mm
        #browser()
        stationname<-"" #stations$StationName[stations$StationID==StationID]
        val_pdf <- file.path(validation_dir, "Q_station_validation.pdf")
        pdf(val_pdf, width = 9, height = 6)
        plot_error <- tryCatch({
          ggof(sim=as.numeric(Simulated), obs=as.numeric(Observed),dates=as.Date(Station_out$Date),cex=c(0.5,1),cex.axis=1.2, cex.lab=1.5,
               ylab = "Flow (mm)",main = stationname,ftype = "ma",FUN = "sum",gofs=c("RMSE", "PBIAS", "NSE", "R2", "KGE"))
          NULL
        }, error = function(e) rwassi_error_text(e))
        dev.off()
        if (!is.null(plot_error)) {
          unlink(val_pdf)
          f_addinfo("validating", paste0("Optional diagnostic PDF skipped: ", plot_error))
        }
        scenario_status <- f_get_scenario_status()
        scenario_params <- resultOutput[["scenario_params"]]
        scenario_detail <- ""
        pet_adj_validation <- as.character(ifelse(is.null(input$Input_pet_adj), 1, input$Input_pet_adj))
        if (!is.null(resultOutput[["run_settings"]]) && is.data.frame(resultOutput[["run_settings"]])) {
          pet_idx <- which(as.character(resultOutput[["run_settings"]]$setting) == "pet_adj")
          if (length(pet_idx) > 0) {
            pet_val <- as.character(resultOutput[["run_settings"]]$value[pet_idx[1]])
            if (nzchar(pet_val)) pet_adj_validation <- pet_val
          }
        }
        if (isTRUE(scenario_status$enabled) && !is.null(scenario_params) && length(scenario_params) > 0) {
          scenario_detail <- paste(
            vapply(names(scenario_params), function(nm) {
              paste0(nm, "=", paste(as.character(scenario_params[[nm]]), collapse = ","))
            }, character(1)),
            collapse = "; "
          )
          f_addinfo("validating", paste0("Scenario settings: ", scenario_detail))
        }
        val_year_type <- f_val_normalize_year_type(input$plotValYearType)
        val_year_definition <- f_val_year_definition(val_year_type)
        annual_suffix <- f_val_year_suffix(val_year_type)
        validation_settings_df <- data.frame(
          item = c(
            "created_at", "observation_unit", "station_area_m2",
            "plot_scale", "plot_year_type", "annual_definition", "plot_type", "obs_rows_raw", "rows_used",
            "date_start", "date_end", "simulated_ws_ids", "pet_adj",
            "scenario_enabled", "scenario_label", "scenario_settings_detail"
          ),
          value = c(
            format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
            as.character(input$unit_obs),
            as.character(station_area_input),
            as.character(input$plotValScale),
            val_year_type,
            val_year_definition,
            as.character(input$plotValStyle),
            as.character(nrow(streamflow_val)),
            as.character(nrow(Station_out)),
            as.character(min(Station_out$Date, na.rm = TRUE)),
            as.character(max(Station_out$Date, na.rm = TRUE)),
            f_get_simulated_ws_ids(),
            pet_adj_validation,
            as.character(scenario_status$enabled),
            as.character(scenario_status$label),
            scenario_detail
          ),
          stringsAsFactors = FALSE
        )
        write.csv(validation_settings_df, file.path(validation_dir, "Validation_run_settings.csv"), row.names = FALSE)
        validation_file_inventory <- f_collect_input_file_inventory()
        write.csv(validation_file_inventory, file.path(validation_dir, "Validation_input_file_inventory.csv"), row.names = FALSE)
        f_addinfo("validating", paste0("Validation outputs saved to: ", normalizePath(validation_dir, winslash = "/", mustWork = FALSE)))

        output$outvalplot <- renderPlotly({
          df_plot <- Station_out |>
            mutate(Date = as.Date(Date)) |>
            filter(!is.na(Date), !is.na(Q_sim_mm), !is.na(Q_obs_mm)) |>
            arrange(Date)

          if (identical(input$plotValScale, "Annual")) {
            val_year_type_plot <- f_val_normalize_year_type(input$plotValYearType)
            df_plot <- df_plot |>
              mutate(
                Year = if (identical(val_year_type_plot, "Water Year (Jul-Jun)")) f_val_water_year(Date) else year(Date),
                YearLabel = f_val_year_label(Date, year_type = val_year_type_plot),
                YearTickLabel = if (identical(val_year_type_plot, "Water Year (Jul-Jun)")) paste0("FY", Year) else as.character(Year)
              ) |>
              group_by(Year) |>
              summarise(
                n_months = n_distinct(format(Date, "%Y-%m")),
                Q_sim_mm = sum(Q_sim_mm, na.rm = TRUE),
                Q_obs_mm = sum(Q_obs_mm, na.rm = TRUE),
                YearLabel = dplyr::first(YearLabel),
                YearTickLabel = dplyr::first(YearTickLabel),
                .groups = "drop"
              ) |>
              filter(n_months == 12L) |>
              arrange(Year)
          }

          Simulated <- as.numeric(df_plot$Q_sim_mm)
          Observed <- as.numeric(df_plot$Q_obs_mm)
          valid <- which(!is.na(Simulated) & !is.na(Observed))
          if (length(valid) < 2) {
            return(f_message_plot("Not enough valid points to compute validation metrics.", title = "Validation"))
          }
          rmse_val <- round(f_RMSE(obs = Observed[valid], sim = Simulated[valid]), 3)
          nse_val <- round(f_NSE(obs = Observed[valid], sim = Simulated[valid]), 3)
          pbias_val <- round(f_Pbias(obs = Observed[valid], sim = Simulated[valid]), 3)
          metric_text <- paste0("RMSE=", rmse_val, ", NSE=", nse_val, ", PBIAS=", pbias_val, "%")
          flow_label <- if (identical(input$plotValScale, "Annual")) "Flow (mm/year)" else "Flow (mm/month)"

          if (identical(input$plotValStyle, "Scatter")) {
            df_scatter <- df_plot[valid, , drop = FALSE]
            ref_min <- min(c(df_scatter$Q_obs_mm, df_scatter$Q_sim_mm), na.rm = TRUE)
            ref_max <- max(c(df_scatter$Q_obs_mm, df_scatter$Q_sim_mm), na.rm = TRUE)
            if (!is.finite(ref_min) || !is.finite(ref_max)) {
              return(f_message_plot("Unable to render scatter plot for validation.", title = "Validation"))
            }
            if (isTRUE(all.equal(ref_min, ref_max))) {
              ref_min <- ref_min - 1
              ref_max <- ref_max + 1
            }
            if ("Year" %in% names(df_scatter)) {
              tooltip_year <- if ("YearLabel" %in% names(df_scatter)) df_scatter$YearLabel else as.character(df_scatter$Year)
              df_scatter$Tooltip <- paste0("Year: ", tooltip_year)
            } else {
              df_scatter$Tooltip <- paste0("Date: ", format(df_scatter$Date, "%Y-%m"))
            }

            return(rwassi_validation_chart(df_scatter, annual = identical(input$plotValScale, "Annual"),
              scatter = TRUE, metrics = metric_text))
          }
          rwassi_validation_chart(df_plot, annual = identical(input$plotValScale, "Annual"),
            metrics = metric_text,
            year_title = if (identical(f_val_normalize_year_type(input$plotValYearType), "Water Year (Jul-Jun)")) "Water year (Jul–Jun)" else "Year")
        })

        # Build and persist interactive validation comparison:
        # upper soil stack, lower soil stack, climate (grouped bars + LAI), and flow panel.
        compare_df <- Station_out |>
          dplyr::select(Date, Prcp_mm, PET_mm, AET, LAI, Q_sim_mm, Q_obs_mm) |>
          mutate(
            Date = as.Date(Date),
            Prcp_mm = suppressWarnings(as.numeric(Prcp_mm)),
            PET_mm = suppressWarnings(as.numeric(PET_mm)),
            AET = suppressWarnings(as.numeric(AET)),
            LAI = suppressWarnings(as.numeric(LAI)),
            Q_sim_mm = suppressWarnings(as.numeric(Q_sim_mm)),
            Q_obs_mm = suppressWarnings(as.numeric(Q_obs_mm))
          ) |>
          arrange(Date)

        storage_vars <- c("uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")
        storage_df <- NULL
        outlet_monthly_path <- file.path(validation_dir, "Output_outlet_monthly_TS.csv")
        if (file.exists(outlet_monthly_path)) {
          out_mon <- read.csv(outlet_monthly_path, stringsAsFactors = FALSE, check.names = FALSE)
          if ("Date" %in% names(out_mon)) out_mon$Date <- as.Date(out_mon$Date)
          keep_cols <- unique(c("Date", intersect(storage_vars, names(out_mon))))
          if (all(c("Date") %in% keep_cols) && length(keep_cols) > 1) {
            storage_df <- out_mon[, keep_cols, drop = FALSE]
            f_addinfo("validating", "Using Output_outlet_monthly_TS.csv for validation storage comparison traces.")
          } else {
            f_addinfo("validating", "Warning: Output_outlet_monthly_TS.csv is missing storage columns; trying in-memory fallback.")
          }
        } else {
          f_addinfo("validating", "Warning: Output_outlet_monthly_TS.csv was not found in run folder; trying in-memory fallback.")
        }

        if (is.null(storage_df) && is.data.frame(resultOutput$Station_output) && nrow(resultOutput$Station_output) > 0) {
          src <- resultOutput$Station_output
          if ("Date" %in% names(src)) src$Date <- as.Date(src$Date)
          keep_cols <- unique(c("Date", intersect(storage_vars, names(src))))
          if (all(c("Date") %in% keep_cols) && length(keep_cols) > 1) {
            storage_df <- src[, keep_cols, drop = FALSE]
            f_addinfo("validating", "Using in-memory station output as storage fallback for validation comparison traces.")
          }
        }

        if (!is.null(storage_df)) {
          compare_df <- merge(compare_df, storage_df, by = "Date", all.x = TRUE, sort = TRUE)
        } else {
          f_addinfo("validating", "Warning: Storage traces are unavailable; rendering climate + flow panels only.")
          for (vv in storage_vars) compare_df[[vv]] <- NA_real_
        }
        for (vv in storage_vars) {
          if (!vv %in% names(compare_df)) compare_df[[vv]] <- NA_real_
          compare_df[[vv]] <- suppressWarnings(as.numeric(compare_df[[vv]]))
        }
        compare_df$flow_change_obs_minus_sim_mm <- compare_df$Q_obs_mm - compare_df$Q_sim_mm

        f_scale_lai_for_compare <- function(df_in, scale_label = "monthly") {
          df_out <- df_in
          if (is.null(df_out) || !is.data.frame(df_out)) return(df_out)
          if (!"LAI_scaled_for_climate_axis" %in% names(df_out)) df_out$LAI_scaled_for_climate_axis <- NA_real_
          df_out$LAI_scaled_for_climate_axis <- NA_real_
          climate_bar_vars <- c("Prcp_mm", "AET", "PET_mm")
          climate_present <- climate_bar_vars[climate_bar_vars %in% names(df_out)]
          climate_valid <- climate_present[vapply(climate_present, function(vv) any(is.finite(df_out[[vv]]), na.rm = TRUE), logical(1))]
          if (length(climate_valid) < 1) {
            f_addinfo("validating", paste0("Warning: None of Prcp_mm/AET/PET_mm had valid values for ", scale_label, " climate panel."))
          }
          if ("LAI" %in% names(df_out) && any(is.finite(df_out$LAI), na.rm = TRUE) && length(climate_valid) > 0) {
            climate_max <- suppressWarnings(max(unlist(lapply(climate_valid, function(vv) df_out[[vv]])), na.rm = TRUE))
            lai_max <- suppressWarnings(max(df_out$LAI, na.rm = TRUE))
            if (is.finite(climate_max) && climate_max > 0 && is.finite(lai_max) && lai_max > 0) {
              lai_scale <- 0.85 * climate_max / lai_max
              df_out$LAI_scaled_for_climate_axis <- df_out$LAI * lai_scale
            } else {
              f_addinfo("validating", paste0("Warning: Could not scale LAI for ", scale_label, " climate panel due to non-positive maxima."))
            }
          } else {
            f_addinfo("validating", paste0("Warning: LAI is unavailable or climate bars are unavailable for ", scale_label, " climate panel; LAI line omitted."))
          }
          df_out
        }

        f_build_annual_compare_df <- function(df_in, year_type = "Calendar Year") {
          if (is.null(df_in) || !is.data.frame(df_in) || nrow(df_in) < 1) {
            return(data.frame())
          }
          year_type <- f_val_normalize_year_type(year_type)
          df_base <- df_in |>
            mutate(
              Date = as.Date(Date),
              Year = if (identical(year_type, "Water Year (Jul-Jun)")) f_val_water_year(Date) else year(Date),
              YearStartDate = f_val_year_start(Date, year_type = year_type),
              YearLabel = f_val_year_label(Date, year_type = year_type),
              YearTickLabel = if (identical(year_type, "Water Year (Jul-Jun)")) paste0("FY", Year) else as.character(Year)
            ) |>
            filter(!is.na(Date), !is.na(Year), !is.na(YearStartDate))

          sum_cols <- intersect(c("Prcp_mm", "AET", "PET_mm", "Q_sim_mm", "Q_obs_mm"), names(df_base))
          mean_cols <- intersect(c("LAI", "uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc"), names(df_base))
          df_ann <- df_base |>
            group_by(Year, YearStartDate, YearLabel, YearTickLabel) |>
            summarise(
              n_months = n_distinct(format(Date, "%Y-%m")),
              paired_months = sum(is.finite(Q_obs_mm) & is.finite(Q_sim_mm)),
              across(any_of(sum_cols), ~if (length(.x) == 12L && all(is.finite(.x))) sum(.x) else NA_real_),
              across(any_of(mean_cols), ~mean(.x, na.rm = TRUE)),
              .groups = "drop"
            ) |>
            arrange(YearStartDate) |>
            mutate(Date = as.Date(YearStartDate))
          if (all(c("Q_obs_mm", "Q_sim_mm") %in% names(df_ann))) {
            df_ann$flow_change_obs_minus_sim_mm <- df_ann$Q_obs_mm - df_ann$Q_sim_mm
          } else {
            df_ann$flow_change_obs_minus_sim_mm <- NA_real_
          }
          df_ann |>
            dplyr::select(Date, Year, YearLabel, YearTickLabel, dplyr::everything(), -YearStartDate)
        }

        f_build_compare_plot <- function(df_in, scale_mode = "Monthly", year_type = "Calendar Year") {
          if (is.null(df_in) || !is.data.frame(df_in) || nrow(df_in) < 1 || !"Date" %in% names(df_in)) {
            return(NULL)
          }
          df_plot <- df_in |>
            mutate(Date = as.Date(Date)) |>
            arrange(Date)
          if (nrow(df_plot) < 1) return(NULL)

          climate_unit <- if (identical(scale_mode, "Annual")) "mm/year" else "mm/month"
          flow_unit <- if (identical(scale_mode, "Annual")) "mm/year" else "mm/month"
          soil_line_colors <- c(
            uztwc = "#1f78b4",
            uzfwc = "#6baed6",
            lztwc = "#33a02c",
            lzfpc = "#b2df8a",
            lzfsc = "#ff7f00"
          )
          soil_fill_colors <- c(
            uztwc = "rgba(31,120,180,0.45)",
            uzfwc = "rgba(107,174,214,0.40)",
            lztwc = "rgba(51,160,44,0.40)",
            lzfpc = "rgba(178,223,138,0.38)",
            lzfsc = "rgba(255,127,0,0.34)"
          )
          climate_labels <- c(Prcp_mm = "Precipitation", AET = "ET", PET_mm = "PET")
          climate_colors <- c(Prcp_mm = "rgba(76,120,168,0.50)", AET = "rgba(84,179,69,0.45)", PET_mm = "rgba(230,132,27,0.45)")
          climate_bar_vars <- c("Prcp_mm", "AET", "PET_mm")
          climate_present <- climate_bar_vars[climate_bar_vars %in% names(df_plot)]
          climate_valid <- climate_present[vapply(climate_present, function(vv) any(is.finite(df_plot[[vv]]), na.rm = TRUE), logical(1))]
          has_lai_scaled <- "LAI_scaled_for_climate_axis" %in% names(df_plot) && any(is.finite(df_plot$LAI_scaled_for_climate_axis), na.rm = TRUE)

          panel_list <- list()
          panel_tags <- character(0)

          upper_order_top_to_bottom <- c("uztwc", "uzfwc")
          upper_valid <- upper_order_top_to_bottom[vapply(upper_order_top_to_bottom, function(vv) vv %in% names(df_plot) && any(is.finite(df_plot[[vv]]), na.rm = TRUE), logical(1))]
          if (length(upper_valid) > 0) {
            p_top_upper <- plotly::plot_ly(df_plot, x = ~Date)
            for (vv in rev(upper_valid)) {
              p_top_upper <- p_top_upper |>
                plotly::add_trace(
                  y = df_plot[[vv]],
                  name = toupper(vv),
                  type = "scatter",
                  mode = "lines",
                  stackgroup = "upper_soil",
                  line = list(width = 1.2, color = soil_line_colors[[vv]]),
                  fillcolor = soil_fill_colors[[vv]]
                )
            }
            p_top_upper <- p_top_upper |>
              plotly::layout(yaxis = list(title = "Upper Soil Water (mm)"))
            panel_list <- c(panel_list, list(p_top_upper))
            panel_tags <- c(panel_tags, "upper")
          }

          lower_order_top_to_bottom <- c("lztwc", "lzfpc", "lzfsc")
          lower_valid <- lower_order_top_to_bottom[vapply(lower_order_top_to_bottom, function(vv) vv %in% names(df_plot) && any(is.finite(df_plot[[vv]]), na.rm = TRUE), logical(1))]
          if (length(lower_valid) > 0) {
            p_top_lower <- plotly::plot_ly(df_plot, x = ~Date)
            for (vv in rev(lower_valid)) {
              p_top_lower <- p_top_lower |>
                plotly::add_trace(
                  y = df_plot[[vv]],
                  name = toupper(vv),
                  type = "scatter",
                  mode = "lines",
                  stackgroup = "lower_soil",
                  line = list(width = 1.2, color = soil_line_colors[[vv]]),
                  fillcolor = soil_fill_colors[[vv]]
                )
            }
            p_top_lower <- p_top_lower |>
              plotly::layout(yaxis = list(title = "Lower Soil Water (mm)"))
            panel_list <- c(panel_list, list(p_top_lower))
            panel_tags <- c(panel_tags, "lower")
          }

          if (length(climate_valid) > 0 || has_lai_scaled) {
            p_mid <- plotly::plot_ly(df_plot, x = ~Date)
            for (vv in climate_valid) {
              p_mid <- p_mid |>
                plotly::add_bars(
                  y = df_plot[[vv]],
                  name = climate_labels[[vv]],
                  marker = list(color = climate_colors[[vv]])
                )
            }
            if (has_lai_scaled) {
              p_mid <- p_mid |>
                plotly::add_lines(
                  y = ~LAI_scaled_for_climate_axis,
                  name = "LAI (scaled)",
                  line = list(color = "#e45756", width = 2)
                )
            }
            p_mid <- p_mid |>
              plotly::layout(
                barmode = "group",
                yaxis = list(title = paste0("Climate Flux (", climate_unit, ")"))
              )
            panel_list <- c(panel_list, list(p_mid))
            panel_tags <- c(panel_tags, "climate")
          }

          has_flow <- ("Q_obs_mm" %in% names(df_plot) && any(is.finite(df_plot$Q_obs_mm), na.rm = TRUE)) ||
            ("Q_sim_mm" %in% names(df_plot) && any(is.finite(df_plot$Q_sim_mm), na.rm = TRUE))
          if (has_flow) {
            p_bottom <- plotly::plot_ly(df_plot, x = ~Date)
            if ("flow_change_obs_minus_sim_mm" %in% names(df_plot) && any(is.finite(df_plot$flow_change_obs_minus_sim_mm), na.rm = TRUE)) {
              p_bottom <- p_bottom |>
                plotly::add_bars(
                  y = ~flow_change_obs_minus_sim_mm,
                  name = "Q_obs - Q_sim",
                  marker = list(color = "rgba(127,127,127,0.45)")
                )
            }
            if ("Q_obs_mm" %in% names(df_plot) && any(is.finite(df_plot$Q_obs_mm), na.rm = TRUE)) {
              p_bottom <- p_bottom |>
                plotly::add_lines(
                  y = ~Q_obs_mm,
                  name = "Observed flow",
                  line = list(color = "#0072B2", width = 1.9)
                )
            }
            if ("Q_sim_mm" %in% names(df_plot) && any(is.finite(df_plot$Q_sim_mm), na.rm = TRUE)) {
              p_bottom <- p_bottom |>
                plotly::add_lines(
                  y = ~Q_sim_mm,
                  name = "Simulated flow",
                  line = list(color = "#D55E00", width = 1.8, dash = "dash")
                )
            }
            p_bottom <- p_bottom |>
              plotly::layout(yaxis = list(title = paste0("Flow (", flow_unit, ")")))
            panel_list <- c(panel_list, list(p_bottom))
            panel_tags <- c(panel_tags, "flow")
          }

          if (length(panel_list) < 1) {
            return(NULL)
          }
          desired_panel_order <- c("climate", "flow", "upper", "lower")
          panel_reorder_idx <- unlist(lapply(desired_panel_order, function(tag) which(panel_tags == tag)), use.names = FALSE)
          if (length(panel_reorder_idx) == length(panel_list)) {
            panel_list <- panel_list[panel_reorder_idx]
            panel_tags <- panel_tags[panel_reorder_idx]
          }

          base_heights <- c(upper = 0.22, lower = 0.22, climate = 0.21, flow = 0.35)
          panel_heights <- as.numeric(base_heights[panel_tags])
          panel_heights <- panel_heights / sum(panel_heights)
          compare_fig <- do.call(
            plotly::subplot,
            c(panel_list, list(nrows = length(panel_list), shareX = TRUE, titleY = TRUE, heights = panel_heights, margin = 0.02))
          )
          xaxis_key <- if (length(panel_list) == 1) "xaxis" else paste0("xaxis", length(panel_list))
          title_text <- if (identical(scale_mode, "Annual")) {
            paste0("Validation Run (Annual - ", f_val_normalize_year_type(year_type), "): Flow + Precipitation/ET/PET + Soil Storage")
          } else {
            "Validation Run: Flow + Precipitation/ET/PET + Soil Storage"
          }
          xaxis_title <- if (identical(scale_mode, "Annual")) {
            if (identical(f_val_normalize_year_type(year_type), "Water Year (Jul-Jun)")) "Water Year (Jul-Jun)" else "Year"
          } else {
            "Date"
          }
          layout_args <- list(
            title = list(text = title_text, x = 0),
            font = list(family = "Arial, sans-serif", size = 12, color = "#243746"),
            paper_bgcolor = "white", plot_bgcolor = "white",
            hovermode = "x unified", showlegend = TRUE,
            legend = list(orientation = "h", x = 0, y = -.12),
            margin = list(b = 110, l = 80, t = 75, r = 30)
          )
          xaxis_args <- list(title = xaxis_title)
          if (identical(scale_mode, "Annual") && "YearTickLabel" %in% names(df_plot)) {
            tick_df <- df_plot |>
              dplyr::select(Date, YearTickLabel) |>
              dplyr::distinct() |>
              dplyr::arrange(Date)
            if (nrow(tick_df) > 0) {
              xaxis_args$tickmode <- "array"
              xaxis_args$tickvals <- tick_df$Date
              xaxis_args$ticktext <- tick_df$YearTickLabel
            }
          }
          layout_args[[xaxis_key]] <- xaxis_args
          plotly::config(do.call(plotly::layout, c(list(compare_fig), layout_args)), displaylogo = FALSE,
            toImageButtonOptions = list(format = "svg", filename = "rWaSSI_validation_context"))
        }

        compare_df <- f_scale_lai_for_compare(compare_df, scale_label = "monthly")
        compare_csv_path_monthly <- file.path(validation_dir, "Validation_flow_precip_et_pet_soil_monthly.csv")
        write.csv(compare_df, compare_csv_path_monthly, row.names = FALSE)
        f_addinfo("validating", paste0("Saved validation comparison CSV (monthly): ", normalizePath(compare_csv_path_monthly, winslash = "/", mustWork = FALSE)))

        compare_df_annual <- f_build_annual_compare_df(compare_df, year_type = val_year_type)
        compare_df_annual <- f_scale_lai_for_compare(compare_df_annual, scale_label = "annual")
        compare_csv_path_annual <- file.path(validation_dir, paste0("Validation_flow_precip_et_pet_soil_annual_", annual_suffix, ".csv"))
        write.csv(compare_df_annual, compare_csv_path_annual, row.names = FALSE)
        f_addinfo("validating", paste0("Saved validation comparison CSV (annual): ", normalizePath(compare_csv_path_annual, winslash = "/", mustWork = FALSE)))

        compare_fig_monthly <- f_build_compare_plot(compare_df, scale_mode = "Monthly", year_type = val_year_type)
        compare_fig_annual <- f_build_compare_plot(compare_df_annual, scale_mode = "Annual", year_type = val_year_type)

        if (is.null(compare_fig_monthly) && is.null(compare_fig_annual)) {
          f_set_val_compare_message("No valid data are available to build the validation Flow + Climate + Soil comparison.")
        } else {
          output$outValComparePlot <- renderPlotly({
            selected_scale <- if (is.null(input$plotValScale)) "Monthly" else as.character(input$plotValScale)
            if (identical(selected_scale, "Annual")) {
              requested_year_type <- f_val_normalize_year_type(input$plotValYearType)
              if (!identical(requested_year_type, val_compare_state$annual_year_type)) {
                return(f_message_plot(
                  paste0(
                    "Annual comparison was generated for ",
                    val_compare_state$annual_year_type,
                    ". Re-run validation to apply ",
                    requested_year_type,
                    "."
                  ),
                  title = "Validation: Flow + Climate + Soil"
                ))
              }
              if (is.null(compare_fig_annual)) {
                return(f_message_plot("Annual comparison is unavailable for the current run.", title = "Validation: Flow + Climate + Soil"))
              }
              return(compare_fig_annual)
            }
            if (is.null(compare_fig_monthly)) {
              return(f_message_plot("Monthly comparison is unavailable for the current run.", title = "Validation: Flow + Climate + Soil"))
            }
            compare_fig_monthly
          })

          compare_html_path_monthly <- file.path(validation_dir, "Validation_flow_precip_et_pet_soil_interactive.html")
          compare_html_path_annual <- file.path(validation_dir, paste0("Validation_flow_precip_et_pet_soil_interactive_annual_", annual_suffix, ".html"))
          html_saved_monthly <- FALSE
          html_saved_annual <- FALSE

          if (requireNamespace("htmlwidgets", quietly = TRUE)) {
            if (!is.null(compare_fig_monthly)) {
              tryCatch(
                {
                  htmlwidgets::saveWidget(compare_fig_monthly, file = compare_html_path_monthly, selfcontained = FALSE)
                  html_saved_monthly <- TRUE
                },
                error = function(e) {
                  f_addinfo("validating", paste0("Warning: Failed to save monthly interactive comparison HTML: ", rwassi_error_text(e)))
                }
              )
            }
            if (!is.null(compare_fig_annual)) {
              tryCatch(
                {
                  htmlwidgets::saveWidget(compare_fig_annual, file = compare_html_path_annual, selfcontained = FALSE)
                  html_saved_annual <- TRUE
                },
                error = function(e) {
                  f_addinfo("validating", paste0("Warning: Failed to save annual interactive comparison HTML: ", rwassi_error_text(e)))
                }
              )
            }
          } else {
            f_addinfo("validating", "Warning: htmlwidgets package is unavailable; skipped interactive comparison HTML export.")
          }

          val_compare_state$run_dir <- normalizePath(validation_dir, winslash = "/", mustWork = FALSE)
          val_compare_state$annual_year_type <- val_year_type
          val_compare_state$csv_path_monthly <- normalizePath(compare_csv_path_monthly, winslash = "/", mustWork = FALSE)
          val_compare_state$csv_path_annual <- normalizePath(compare_csv_path_annual, winslash = "/", mustWork = FALSE)

          if (isTRUE(html_saved_monthly)) {
            val_compare_state$html_path_monthly <- normalizePath(compare_html_path_monthly, winslash = "/", mustWork = FALSE)
            val_compare_state$html_href_monthly <- if (public_mode) "" else rwassi_runtime_href(compare_html_path_monthly)
            f_addinfo("validating", paste0("Saved validation comparison HTML (monthly): ", normalizePath(compare_html_path_monthly, winslash = "/", mustWork = FALSE)))
          } else {
            val_compare_state$html_path_monthly <- ""
            val_compare_state$html_href_monthly <- ""
          }

          if (isTRUE(html_saved_annual)) {
            val_compare_state$html_path_annual <- normalizePath(compare_html_path_annual, winslash = "/", mustWork = FALSE)
            val_compare_state$html_href_annual <- if (public_mode) "" else rwassi_runtime_href(compare_html_path_annual)
            f_addinfo("validating", paste0("Saved validation comparison HTML (annual): ", normalizePath(compare_html_path_annual, winslash = "/", mustWork = FALSE)))
          } else {
            val_compare_state$html_path_annual <- ""
            val_compare_state$html_href_annual <- ""
          }
        }

        validation_log_lines <- trimws(unlist(strsplit(as.character(inforprint$validating), "\n", fixed = TRUE)))
        validation_log_lines <- validation_log_lines[nzchar(validation_log_lines)]
        validation_log_df <- data.frame(
          line = seq_along(validation_log_lines),
          message = validation_log_lines,
          stringsAsFactors = FALSE
        )
        write.csv(validation_log_df, file.path(validation_dir, "Validation_log.csv"), row.names = FALSE)

        validation_pro_log_df <- bind_rows(
          validation_settings_df |>
            transmute(section = "run_settings", item = item, value = value),
          validation_file_inventory |>
            transmute(
              section = "input_files",
              item = paste0(category, " | ", label),
              value = paste0(file_name, ifelse(nzchar(file_path), paste0(" | ", file_path), ""))
            ),
          validation_log_df |>
            transmute(section = "messages", item = paste0("line_", line), value = message)
        )
        write.csv(validation_pro_log_df, file.path(validation_dir, "Validation_pro_log.csv"), row.names = FALSE)

        validation_pro_txt <- c(
          "rWaSSI Validation Pro Log",
          paste0("generated_at=", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
          "",
          "[Run settings]",
          paste0(validation_settings_df$item, "=", validation_settings_df$value),
          "",
          "[Input files]",
          if (nrow(validation_file_inventory) > 0) {
            paste0(
              validation_file_inventory$category, " | ",
              validation_file_inventory$label, " | ",
              ifelse(nzchar(validation_file_inventory$file_name), validation_file_inventory$file_name, "(name unavailable)"), " | ",
              ifelse(nzchar(validation_file_inventory$file_path), validation_file_inventory$file_path, "(path unavailable)")
            )
          } else {
            "None"
          },
          "",
          "[Messages]",
          if (length(validation_log_lines) > 0) validation_log_lines else "None"
        )
        writeLines(validation_pro_txt, file.path(validation_dir, "Validation_pro_log.txt"))
        validation_cal_input(list(
          data = cal_source_df, path = normalizePath(cal_source_path, winslash = "/"),
          validation_dir = normalizePath(validation_dir, winslash = "/"),
          station_area_m2 = if (length(station_area_input)) as.character(station_area_input)[1] else ""
        ))

    }
    })

  })

  f_sensitivity_runtime_dir <- function(run_stamp = NULL, date_tag = NULL) {
    rwassi_runtime_dir("sensitivity", run_stamp = run_stamp, date_tag = date_tag)
  }

  f_parse_sensitivity_obs <- function(path, area_m2 = NA_real_, obs_unit = "mm") {
    obs <- read.csv(path)
    obs_dates <- f_parse_dates_from_obs(obs)
    if (is.null(obs_dates)) stop("Observed flow file is missing Date or Year/Month fields.")
    obs_unit <- tolower(trimws(as.character(obs_unit)[1]))
    if (!obs_unit %in% c("mm", "m3/s")) obs_unit <- "mm"
    obs <- obs |>
      mutate(Date = as.Date(obs_dates)) |>
      filter(!is.na(Date)) |>
      arrange(Date) |>
      distinct(Date, .keep_all = TRUE)
    if (!"Q_obs_mm" %in% names(obs)) {
      if ("Q_obs_m3s" %in% names(obs)) {
        if (!is.finite(area_m2) || area_m2 <= 0) {
          stop("Station area (m2) is required for Q_obs_m3s conversion.")
        }
        obs <- obs |>
          mutate(
            Days = days_in_month(Date),
            Q_obs_mm = suppressWarnings(as.numeric(Q_obs_m3s)) * 1000 * 24 * Days * 3600 / area_m2
          ) |>
          dplyr::select(-Days)
      } else if ("Q" %in% names(obs)) {
        q_vals <- suppressWarnings(as.numeric(obs$Q))
        if (identical(obs_unit, "m3/s")) {
          if (!is.finite(area_m2) || area_m2 <= 0) {
            stop("Station area (m2) is required for m3/s conversion.")
          }
          obs <- obs |>
            mutate(
              Days = days_in_month(Date),
              Q_obs_mm = q_vals * 1000 * 24 * Days * 3600 / area_m2
            ) |>
            dplyr::select(-Days)
        } else {
          obs <- obs |> mutate(Q_obs_mm = q_vals)
        }
      } else if ("Q_obs" %in% names(obs)) {
        q_vals <- suppressWarnings(as.numeric(obs$Q_obs))
        if (identical(obs_unit, "m3/s")) {
          if (!is.finite(area_m2) || area_m2 <= 0) {
            stop("Station area (m2) is required for m3/s conversion.")
          }
          obs <- obs |>
            mutate(
              Days = days_in_month(Date),
              Q_obs_mm = q_vals * 1000 * 24 * Days * 3600 / area_m2
            ) |>
            dplyr::select(-Days)
        } else {
          obs <- obs |> mutate(Q_obs_mm = q_vals)
        }
      } else {
        stop("Observed flow column is missing. Provide Q_obs_mm, Q_obs_m3s, Q, or Q_obs.")
      }
    }
    obs |>
      transmute(Date = as.Date(Date), Q_obs_mm = suppressWarnings(as.numeric(Q_obs_mm))) |>
      filter(!is.na(Date), !is.na(Q_obs_mm))
  }

  f_prepare_sensitivity_context <- function(sim_start, sim_end, ws_ids, warmup_months = 12) {
    required_inputs <- c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo")
    missing_inputs <- required_inputs[vapply(
      required_inputs,
      function(x) is.null(data_input[[x]]) || !is.data.frame(data_input[[x]]) || nrow(data_input[[x]]) < 1,
      logical(1)
    )]
    if (length(missing_inputs) > 0) {
      stop(paste0("Missing required input table(s): ", paste(missing_inputs, collapse = ", ")))
    }
    ws_ids <- as.character(ws_ids)
    ws_ids <- ws_ids[nzchar(ws_ids)]
    if (length(ws_ids) < 1) stop("No WS_ID selected for sensitivity run.")

    sim_data <- lapply(data_input, function(x) {
      if (is.data.frame(x) && "WS_ID" %in% names(x)) {
        subset(x, as.character(WS_ID) %in% ws_ids)
      } else {
        x
      }
    })
    for (nm in names(sim_data)) {
      if (is.data.frame(sim_data[[nm]]) && "WS_ID" %in% names(sim_data[[nm]])) {
        sim_data[[nm]]$WS_ID <- as.character(sim_data[[nm]]$WS_ID)
      }
    }
    sim_data[["WS_ID"]] <- ws_ids

    sim_dates <- list()
    sim_dates[["Start"]] <- as.Date(format(sim_start, "%Y-%m-01"))
    sim_dates[["End"]] <- as.Date(format(sim_end, "%Y-%m-01"))
    if (is.na(sim_dates[["Start"]]) || is.na(sim_dates[["End"]]) || sim_dates[["Start"]] > sim_dates[["End"]]) {
      stop("Sensitivity date range is invalid.")
    }
    warmup_months <- suppressWarnings(as.integer(warmup_months))
    if (!is.finite(warmup_months) || warmup_months < 1) warmup_months <- 12L
    sim_dates[["Seq_date"]] <- seq.Date((sim_dates[["Start"]] %m-% months(warmup_months)), sim_dates[["End"]], by = "month")

    fill_monthly <- function(df, value_cols) {
      df <- df |>
        mutate(
          Year = as.integer(Year),
          Month = as.integer(Month)
        ) |>
        dplyr::select(WS_ID, Year, Month, all_of(value_cols))
      date_cur <- as.Date(sprintf("%04d-%02d-01", df$Year, df$Month))
      range_cur <- range(date_cur, na.rm = TRUE)
      dates_gap <- as.Date(character(0))
      if (min(sim_dates[["Seq_date"]]) < range_cur[1]) {
        dates_gap <- c(dates_gap, seq(min(sim_dates[["Seq_date"]]), range_cur[1] - months(1), by = "month"))
      }
      if (max(sim_dates[["Seq_date"]]) > range_cur[2]) {
        dates_gap <- c(dates_gap, seq(range_cur[2] + months(1), max(sim_dates[["Seq_date"]]), by = "month"))
      }
      dates_gap <- sort(unique(dates_gap))
      if (length(dates_gap) < 1) {
        return(df |> arrange(WS_ID, Year, Month))
      }
      monthly <- df |>
        group_by(WS_ID, Month) |>
        summarise(across(all_of(value_cols), ~mean(suppressWarnings(as.numeric(.x)), na.rm = TRUE)), .groups = "drop")
      fill_df <- data.frame(WS_ID = rep(ws_ids, each = length(dates_gap)), Date = rep(dates_gap, times = length(ws_ids))) |>
        mutate(Year = as.integer(format(Date, "%Y")), Month = as.integer(format(Date, "%m"))) |>
        left_join(monthly, by = c("WS_ID", "Month")) |>
        dplyr::select(WS_ID, Year, Month, all_of(value_cols))
      bind_rows(df, fill_df) |>
        arrange(WS_ID, Year, Month)
    }

    climate_cols <- c("Ppt_mm", "Tavg_C")
    if (!all(climate_cols %in% names(sim_data[["Climate"]]))) {
      stop("Climate must include Ppt_mm and Tavg_C.")
    }
    sim_data[["Climate"]] <- fill_monthly(sim_data[["Climate"]], climate_cols)
    climate_date <- seq.Date(
      min(as.Date(sprintf("%04d-%02d-01", sim_data[["Climate"]]$Year, sim_data[["Climate"]]$Month)), na.rm = TRUE),
      max(as.Date(sprintf("%04d-%02d-01", sim_data[["Climate"]]$Year, sim_data[["Climate"]]$Month)), na.rm = TRUE),
      by = "month"
    )
    sim_dates[["climate_index"]] <- which(climate_date %in% sim_dates[["Seq_date"]])
    if (length(sim_dates[["climate_index"]]) != length(sim_dates[["Seq_date"]])) {
      stop("Climate coverage does not span sensitivity date range.")
    }

    lai_cols <- setdiff(names(sim_data[["LAI"]]), c("WS_ID", "Year", "Month"))
    if (length(lai_cols) < 1) stop("LAI table has no land-cover columns.")
    sim_data[["LAI"]] <- fill_monthly(sim_data[["LAI"]], lai_cols)
    lai_date <- seq.Date(
      min(as.Date(sprintf("%04d-%02d-01", sim_data[["LAI"]]$Year, sim_data[["LAI"]]$Month)), na.rm = TRUE),
      max(as.Date(sprintf("%04d-%02d-01", sim_data[["LAI"]]$Year, sim_data[["LAI"]]$Month)), na.rm = TRUE),
      by = "month"
    )
    sim_dates[["lai_index"]] <- which(lai_date %in% sim_dates[["Seq_date"]])
    if (length(sim_dates[["lai_index"]]) != length(sim_dates[["Seq_date"]])) {
      stop("LAI coverage does not span sensitivity date range.")
    }

    if ("PET" %in% names(sim_data) && is.data.frame(sim_data[["PET"]])) {
      pet_cols <- setdiff(names(sim_data[["PET"]]), c("WS_ID", "Year", "Month"))
      if (length(pet_cols) > 0) {
        sim_data[["PET"]] <- fill_monthly(sim_data[["PET"]], pet_cols)
        pet_date <- seq.Date(
          min(as.Date(sprintf("%04d-%02d-01", sim_data[["PET"]]$Year, sim_data[["PET"]]$Month)), na.rm = TRUE),
          max(as.Date(sprintf("%04d-%02d-01", sim_data[["PET"]]$Year, sim_data[["PET"]]$Month)), na.rm = TRUE),
          by = "month"
        )
        sim_dates[["PET_index"]] <- which(pet_date %in% sim_dates[["Seq_date"]])
      }
    }

    jdate_index <- as.numeric(format(sim_dates[["Seq_date"]], "%m"))
    jdate <- c(15,46,76,107,137,168,198,229,259,290,321,351)
    sim_dates[["jdate"]] <- jdate[jdate_index]
    sim_dates[["dateDays"]] <- sapply(sim_dates[["Seq_date"]], numberOfDays)
    sim_data[["ET_coefs"]] <- NULL
    sim_data[["WUE_coefs"]] <- NULL
    list(data = sim_data, dates = sim_dates)
  }

  observeEvent(input$runSensitivity, {
    f_safe_event("sensitivity", "Run sensitivity", {
      inforprint$sensitivity <- "Processing log:"
      sensitivity_state$status <- "Running sensitivity ..."
      sensitivity_state$ranking <- NULL
      sensitivity_state$metrics <- NULL
      sensitivity_state$diagnostics <- NULL

      if (!requireNamespace("sensitivity", quietly = TRUE)) {
        msg <- "Missing R package 'sensitivity'. Install it (e.g., install.packages('sensitivity')) and rerun."
        f_addinfo("sensitivity", msg)
        sensitivity_state$status <- msg
        return()
      }

      mode <- if (is.null(input$sensMode) || !nzchar(input$sensMode)) "global" else as.character(input$sensMode)[1]
      if (!mode %in% c("global", "site")) mode <- "global"
      ws_choices <- f_get_soil_ws_choices()
      if (length(ws_choices) < 1) {
        msg <- "No Soilinfo WS_ID values are available for sensitivity."
        f_addinfo("sensitivity", msg)
        sensitivity_state$status <- msg
        return()
      }
      ws_ids <- if (mode == "global") {
        ws_choices
      } else {
        ws_sel <- if (is.null(input$Input_SensWSID)) "" else trimws(as.character(input$Input_SensWSID)[1])
        if (!nzchar(ws_sel)) ws_sel <- ws_choices[1]
        if (!ws_sel %in% ws_choices) {
          msg <- paste0("Invalid site WS_ID for sensitivity: ", ws_sel)
          f_addinfo("sensitivity", msg)
          sensitivity_state$status <- msg
          return()
        }
        ws_sel
      }

      sens_dates <- as.Date(input$sensDateRange)
      if (length(sens_dates) < 2 || any(is.na(sens_dates))) {
        msg <- "Sensitivity date range is invalid."
        f_addinfo("sensitivity", msg)
        sensitivity_state$status <- msg
        return()
      }
      sim_start <- as.Date(format(sens_dates[1], "%Y-%m-01"))
      sim_end <- as.Date(format(sens_dates[2], "%Y-%m-01"))
      if (sim_start > sim_end) {
        msg <- "Sensitivity start date must be before end date."
        f_addinfo("sensitivity", msg)
        sensitivity_state$status <- msg
        return()
      }

      traj <- suppressWarnings(as.integer(input$sensTrajectories))
      if (!is.finite(traj) || traj < 2) traj <- 4L
      levels <- suppressWarnings(as.integer(input$sensLevels))
      if (!is.finite(levels) || levels < 3) levels <- 4L
      grid_jump <- suppressWarnings(as.integer(input$sensGridJump))
      if (!is.finite(grid_jump) || grid_jump < 1) grid_jump <- max(1L, floor(levels / 2))
      if (grid_jump >= levels) grid_jump <- levels - 1L
      if (public_mode) {
        limits <- rwassi_public_limits()
        if (traj > limits$max_morris_trajectories || levels > limits$max_morris_levels) {
          stop("The hosted app allows up to ", limits$max_morris_trajectories, " Morris trajectories and ",
               limits$max_morris_levels, " levels. Install rWaSSI locally for larger screens.", call. = FALSE)
        }
        rwassi_check_public_watersheds(length(ws_ids))
      }
      seed <- suppressWarnings(as.integer(input$sensSeed))
      if (!is.finite(seed) || seed < 1) seed <- 20260304L

      f_addinfo("sensitivity", paste0("Mode=", mode, "; WS count=", length(ws_ids), "; trajectories=", traj, "; levels=", levels, "; seed=", seed))

      obs_site <- NULL
      if (mode == "site") {
        obs_path <- rwassi_uploaded_path(input$Input_SensObs)
        if (!length(obs_path) || !nzchar(obs_path)) {
          msg <- "Site-specific sensitivity requires observed flow file."
          f_addinfo("sensitivity", msg)
          sensitivity_state$status <- msg
          return()
        }
        area_m2 <- suppressWarnings(as.numeric(input$Input_SensStationArea))
        obs_site <- tryCatch(
          f_parse_sensitivity_obs(
            obs_path,
            area_m2 = area_m2,
            obs_unit = input$unit_SensObs
          ),
          error = function(e) e
        )
        if (inherits(obs_site, "error") || !is.data.frame(obs_site) || nrow(obs_site) < 2) {
          obs_err <- if (inherits(obs_site, "error")) rwassi_error_text(obs_site) else "insufficient usable records."
          msg <- paste0("Observed flow parsing failed for site-specific sensitivity: ", obs_err)
          f_addinfo("sensitivity", msg)
          sensitivity_state$status <- msg
          return()
        }
      }

      sens_context <- tryCatch(
        f_prepare_sensitivity_context(
          sim_start = sim_start,
          sim_end = sim_end,
          ws_ids = ws_ids,
          warmup_months = input$sensWarmupMonths
        ),
        error = function(e) e
      )
      if (inherits(sens_context, "error")) {
        msg <- paste0("Sensitivity input preparation failed: ", rwassi_error_text(sens_context))
        f_addinfo("sensitivity", msg)
        sensitivity_state$status <- msg
        return()
      }

      soil_ranges <- f_sacramento_ranges_calibration()
      par_names <- names(soil_ranges)
      lower <- vapply(soil_ranges, function(x) x[1], numeric(1))
      upper <- vapply(soil_ranges, function(x) x[2], numeric(1))

      set.seed(seed)
      morris_obj <- sensitivity::morris(
        model = NULL,
        factors = par_names,
        r = traj,
        design = list(type = "oat", levels = levels, grid.jump = grid_jump),
        binf = lower,
        bsup = upper
      )
      X <- as.data.frame(morris_obj$X)
      if (!is.data.frame(X) || nrow(X) < 1) {
        msg <- "Morris design generation returned no samples."
        f_addinfo("sensitivity", msg)
        sensitivity_state$status <- msg
        return()
      }
      f_addinfo("sensitivity", paste0("Morris design samples: ", nrow(X)))

      ws_dates <- seq(sens_context$dates$Start, sens_context$dates$End, by = "month")
      daily_step <- isTRUE(input$Input_RunStep)
      run_pet <- isTRUE(input$Input_RunPET)
      pet_adj_sens <- suppressWarnings(as.numeric(input$Input_pet_adj))
      if (!is.finite(pet_adj_sens)) pet_adj_sens <- 1
      pet_adj_sens <- max(0, pet_adj_sens)
      global_response_rows <- list()
      site_metric_rows <- list()

      eval_fun <- function(sample_vals, sample_id) {
        sim_data_i <- sens_context$data
        sim_data_i$pet_adj <- pet_adj_sens
        soil_df <- sim_data_i$Soilinfo
        soil_col_lc <- tolower(names(soil_df))
        for (pp in par_names) {
          idx <- which(soil_col_lc == pp)
          if (length(idx) < 1) next
          soil_df[[idx[1]]] <- suppressWarnings(as.numeric(sample_vals[[pp]]))
        }
        sim_data_i$Soilinfo <- soil_df

        ws_res <- lapply(ws_ids, function(ws) {
          tryCatch(
            WaSSI(ws, datain = sim_data_i, sim.dates = sens_context$dates, DailyStep = daily_step, runPET = run_pet),
            error = function(e) NULL
          )
        })

        if (mode == "global") {
          rows <- lapply(seq_along(ws_res), function(i) {
            rr <- ws_res[[i]]
            if (is.null(rr) || is.null(rr$output) || !is.data.frame(rr$output) || !"WaYldTot" %in% names(rr$output)) return(NULL)
            qq <- suppressWarnings(as.numeric(rr$output$WaYldTot))
            if (length(qq) < 1 || all(is.na(qq))) return(NULL)
            dd <- data.frame(Date = ws_dates[seq_len(min(length(ws_dates), length(qq)))], Q_total = qq[seq_len(min(length(ws_dates), length(qq)))])
            ann <- dd |>
              mutate(Year = as.integer(format(Date, "%Y"))) |>
              group_by(Year) |>
              summarise(Q_total = sum(Q_total, na.rm = TRUE), .groups = "drop")
            if (nrow(ann) < 1) return(NULL)
            data.frame(sample_id = sample_id, WS_ID = ws_ids[i], annual_mean_q_total = mean(ann$Q_total, na.rm = TRUE), stringsAsFactors = FALSE)
          })
          rows_df <- bind_rows(rows)
          if (!is.data.frame(rows_df) || nrow(rows_df) < 1) {
            return(list(ok = FALSE, error = "No valid global responses from WaSSI run."))
          }
          agg_val <- mean(rows_df$annual_mean_q_total, na.rm = TRUE)
          rows_df$global_response_agg <- agg_val
          global_response_rows[[length(global_response_rows) + 1]] <<- rows_df
          return(list(ok = TRUE, global_response = agg_val))
        }

        rr <- ws_res[[1]]
        if (is.null(rr) || is.null(rr$output) || !is.data.frame(rr$output) || !"WaYldTot" %in% names(rr$output)) {
          return(list(ok = FALSE, error = "Site simulation failed."))
        }
        qq <- suppressWarnings(as.numeric(rr$output$WaYldTot))
        if (length(qq) < 1 || all(is.na(qq))) {
          return(list(ok = FALSE, error = "Site simulation produced no flow values."))
        }
        sim_df <- data.frame(
          Date = ws_dates[seq_len(min(length(ws_dates), length(qq)))],
          Q_sim_mm = qq[seq_len(min(length(ws_dates), length(qq)))],
          stringsAsFactors = FALSE
        )
        cmp <- inner_join(obs_site, sim_df, by = "Date")
        if (!is.data.frame(cmp) || nrow(cmp) < 2) {
          return(list(ok = FALSE, error = "Insufficient overlap between observed and simulated flow."))
        }
        metric_names <- c("KGE", "NSE", "RMSE", "PBIAS")
        metric_vals <- vapply(metric_names, function(mm) f_metric_value(mm, cmp$Q_obs_mm, cmp$Q_sim_mm), numeric(1))
        site_metric_rows[[length(site_metric_rows) + 1]] <<- data.frame(
          sample_id = sample_id,
          WS_ID = ws_ids[1],
          overlap_n = nrow(cmp),
          KGE = metric_vals["KGE"],
          NSE = metric_vals["NSE"],
          RMSE = metric_vals["RMSE"],
          PBIAS = metric_vals["PBIAS"],
          stringsAsFactors = FALSE
        )
        list(ok = TRUE, metrics = as.list(metric_vals))
      }

      sens_out <- WaSSI_sensitivity(
        X = X,
        eval_fun = eval_fun,
        mode = mode,
        metric_names = c("KGE", "NSE", "RMSE", "PBIAS"),
        design_obj = morris_obj
      )

      sensitivity_dir <- f_sensitivity_runtime_dir()
      ranking_df <- sens_out$ranking
      effects_df <- sens_out$elementary_effects
      diag_df <- sens_out$diagnostics
      settings_df <- data.frame(
        item = c(
          "created_at", "mode", "method", "date_start", "date_end",
          "warmup_months", "trajectories", "levels", "grid_jump", "seed",
          "ws_count", "ws_ids", "daily_step", "run_pet", "pet_adj"
        ),
        value = c(
          format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
          mode,
          "Morris",
          as.character(sim_start),
          as.character(sim_end),
          as.character(input$sensWarmupMonths),
          as.character(traj),
          as.character(levels),
          as.character(grid_jump),
          as.character(seed),
          as.character(length(ws_ids)),
          paste(ws_ids, collapse = ","),
          as.character(daily_step),
          as.character(run_pet),
          as.character(pet_adj_sens)
        ),
        stringsAsFactors = FALSE
      )
      write.csv(settings_df, file.path(sensitivity_dir, "Sensitivity_run_settings.csv"), row.names = FALSE)
      if (is.data.frame(ranking_df) && nrow(ranking_df) > 0) {
        write.csv(ranking_df, file.path(sensitivity_dir, "Sensitivity_rankings.csv"), row.names = FALSE)
      }
      if (is.data.frame(effects_df) && nrow(effects_df) > 0) {
        write.csv(effects_df, file.path(sensitivity_dir, "Sensitivity_elementary_effects.csv"), row.names = FALSE)
      }
      if (is.data.frame(diag_df) && nrow(diag_df) > 0) {
        write.csv(diag_df, file.path(sensitivity_dir, "Sensitivity_diagnostics.csv"), row.names = FALSE)
      }
      if (mode == "global") {
        global_df <- bind_rows(global_response_rows)
        if (is.data.frame(global_df) && nrow(global_df) > 0) {
          write.csv(global_df, file.path(sensitivity_dir, "Sensitivity_global_response.csv"), row.names = FALSE)
        }
        sensitivity_state$metrics <- global_df
      } else {
        site_df <- bind_rows(site_metric_rows)
        if (is.data.frame(site_df) && nrow(site_df) > 0) {
          write.csv(site_df, file.path(sensitivity_dir, "Sensitivity_site_metrics.csv"), row.names = FALSE)
        }
        metric_matrix <- if (is.data.frame(ranking_df) && nrow(ranking_df) > 0 && "metric" %in% names(ranking_df)) {
          ranking_df |>
            dplyr::select(metric, parameter, mu_star) |>
            tidyr::pivot_wider(names_from = metric, values_from = mu_star) |>
            arrange(parameter)
        } else {
          site_df
        }
        sensitivity_state$metrics <- metric_matrix
      }

      sensitivity_state$run_dir <- normalizePath(sensitivity_dir, winslash = "/", mustWork = FALSE)
      sensitivity_state$ranking <- ranking_df
      sensitivity_state$diagnostics <- diag_df
      sensitivity_state$status <- rwassi_public_text(paste0("Sensitivity run completed. Output folder: ", sensitivity_state$run_dir))
      f_addinfo("sensitivity", sensitivity_state$status)
    })
  })

  f_cal_source <- reactive({
    if (identical(input$calDataSource, "validation")) {
      saved <- validation_cal_input()
      if (is.null(saved)) return(NULL)
      return(c(saved, list(kind = "validation", label = "Latest validation result")))
    }
    upload <- input$Input_CalObs
    if (is.null(upload) || is.null(upload$datapath) || !nzchar(upload$datapath)) return(NULL)
    path <- rwassi_uploaded_path(upload)
    list(data = read.csv(path), path = path,
         kind = "file", label = upload$name)
  })

  output$calValidationSourceStatus <- renderUI({
    saved <- validation_cal_input()
    if (is.null(saved)) return(tags$p(class = "field-note", "Run Validation with observed flow first. Its monthly precipitation, PET and observed flow will then be available here."))
    tags$p(class = "field-note", paste0(
      "Latest validation: ", nrow(saved$data), " monthly forcing rows (",
      sum(is.finite(saved$data$Q_obs_mm)), " observed-flow months). Source: ", rwassi_public_text(saved$validation_dir),
      ". Choose a calibration period after the required warm-up months."
    ))
  })

  observeEvent(f_cal_source(),{
    f_safe_event("calibrating", "Update calibration date ranges from observations", {
      source <- f_cal_source()
      if (is.null(source)) return()
      obs_dates <- f_parse_dates_from_obs(source$data)
      if (is.null(obs_dates)) return()
      obs_dates <- sort(unique(obs_dates[!is.na(obs_dates)]))
      if (length(obs_dates) < 2) return()

      data_start <- as.Date(format(obs_dates[1], "%Y-%m-01"))
      data_end <- as.Date(format(obs_dates[length(obs_dates)], "%Y-%m-01"))
      warmup_months <- suppressWarnings(as.integer(input$Input_warmup))
      if (length(warmup_months) != 1 || is.na(warmup_months) || warmup_months < 1) warmup_months <- 12L
      if (length(obs_dates) < warmup_months + 3L) {
        f_addinfo("calibrating", paste0("The selected source has ", length(obs_dates),
          " months; at least ", warmup_months + 3L, " are needed for warm-up and a calibration period."))
        return()
      }
      split_idx <- floor(length(obs_dates) * 0.8)
      split_idx <- min(max(split_idx, warmup_months + 2L), length(obs_dates) - 1L)
      cal_start <- as.Date(format(obs_dates[warmup_months + 1L], "%Y-%m-01"))
      cal_end <- as.Date(format(obs_dates[split_idx], "%Y-%m-01"))
      val_start <- as.Date(format(obs_dates[split_idx + 1], "%Y-%m-01"))

      updateDateRangeInput(session, "plotCalDaterange", start = cal_start, end = cal_end)
      updateDateRangeInput(session, "plotValDaterange", start = val_start, end = data_end)
      f_addinfo("calibrating", paste0("Date ranges auto-set from ", source$label,
        " (forcing begins ", data_start, "): calibration ", cal_start, " to ", cal_end,
        "; validation ", val_start, " to ", data_end, "."))
    })
  })

  ## Print: Print the calibration infor ----
  output$printcalplotresultinfo<-renderPrint({
    if(!is.null(inforprint$calibrating)) writeLines(inforprint$calibrating)
  })

  output$printsensitivityinfo<-renderPrint({
    if(!is.null(inforprint$sensitivity)) writeLines(inforprint$sensitivity)
  })

  ## PlotAction: Plot calibratioon result maps  ----
  observeEvent(input$plotCalResult,{
    f_safe_event("calibrating", "Run calibration", {

    inforprint$calibrating<-"Processing log: "
    source <- f_cal_source()
    if(is.null(source)){

      msg <- if (identical(input$calDataSource, "validation"))
        "Run Validation with observed flow first, or upload a calibration CSV." else
        "A calibration CSV is required."
      f_addinfo("calibrating", msg)
      f_set_cal_plot_message(msg)

    }else{
      streamflow_cal <- source$data
      f_addinfo("calibrating", paste0("Calibration data source: ", source$label, "."))

      # Parse Date robustly from Date or Year/Month[/Day] inputs.
      obs_dates <- f_parse_dates_from_obs(streamflow_cal)
      if(is.null(obs_dates)){
        f_addinfo("calibrating","Date information is missing. Provide Date or Year/Month[/Day].")
        f_set_cal_plot_message("Date information is missing in calibration observations.")
        return()
      }
      streamflow_cal <- streamflow_cal |>
        mutate(Date = obs_dates)

      streamflow_cal <- streamflow_cal |> arrange(Date)
      if (anyNA(streamflow_cal$Date) || anyDuplicated(streamflow_cal$Date)) stop("Calibration dates must be valid and unique.")
      if(nrow(streamflow_cal) < 3){
        f_addinfo("calibrating","Insufficient valid observations after parsing dates.")
        f_set_cal_plot_message("Insufficient valid observations after date parsing.")
        return()
      }

      # Normalize observed flow column for calibration input.
      if(!"Q_obs_mm" %in% names(streamflow_cal)){
        if("Q_obs_m3s" %in% names(streamflow_cal)){
          area_m2 <- suppressWarnings(as.numeric(input$Input_StationArea))
          if(is.na(area_m2) || area_m2 <= 0){
            f_addinfo("calibrating","Input_StationArea (m2) is required when Q_obs_m3s is used.")
            f_set_cal_plot_message("Input_StationArea (m2) is required for Q_obs_m3s.")
            return()
          }
          streamflow_cal <- streamflow_cal |>
            mutate(
              Days = days_in_month(Date),
              Q_obs_mm = suppressWarnings(as.numeric(Q_obs_m3s)) * 1000 * 24 * Days * 3600 / area_m2
            ) |>
            dplyr::select(-Days)
        }else if("Q" %in% names(streamflow_cal)){
          streamflow_cal <- streamflow_cal |>
            mutate(Q_obs_mm = Q)
        }else if("Q_obs" %in% names(streamflow_cal)){
          streamflow_cal <- streamflow_cal |>
            mutate(Q_obs_mm = Q_obs)
        }else{
          f_addinfo("calibrating","Observed flow column is missing. Provide Q_obs_mm, Q_obs_m3s, Q, or Q_obs.")
          f_set_cal_plot_message("Observed flow column is missing.")
          return()
        }
      }

      prcp_col <- if("Rainfall_mm" %in% names(streamflow_cal)) "Rainfall_mm" else if("Prcp_mm" %in% names(streamflow_cal)) "Prcp_mm" else NA_character_
      if(is.na(prcp_col) || !"PET_mm" %in% names(streamflow_cal)){
        f_addinfo("calibrating","Missing required forcing columns. Provide Prcp_mm (or Rainfall_mm) and PET_mm.")
        f_set_cal_plot_message("Missing Prcp_mm/Rainfall_mm or PET_mm.")
        return()
      }

      data_in <- streamflow_cal |>
        transmute(
          Date = as.Date(Date),
          P = suppressWarnings(as.numeric(.data[[prcp_col]])),
          E = suppressWarnings(as.numeric(PET_mm)),
          Q = suppressWarnings(as.numeric(Q_obs_mm))
        ) |>
        arrange(Date)
      data_in$Q[!is.finite(data_in$Q)] <- NA_real_
      rwassi_check_calibration(data_in)
      f_addinfo("calibrating", "This fits the hydromad Sacramento component. Rerun full rWaSSI and evaluate held-out observations before claiming predictive validation.")
      if(nrow(data_in) < 3){
        f_addinfo("calibrating","Not enough numeric rows after cleaning Prcp/PET/Q observations.")
        f_set_cal_plot_message("Not enough numeric rows after cleaning calibration data.")
        return()
      }
      f_addinfo("calibrating","Flow obs is read.")

      # Set and validate calibration period.
      data_min <- min(data_in$Date, na.rm = TRUE)
      data_max <- max(data_in$Date, na.rm = TRUE)
      cal_input <- as.Date(input$plotCalDaterange)
      if(length(cal_input) < 2 || any(is.na(cal_input))){
        f_addinfo("calibrating","Calibration date range is not valid.")
        f_set_cal_plot_message("Calibration date range is not valid.")
        return()
      }
      cal_start <- as.Date(format(max(cal_input[1], data_min), "%Y-%m-01"))
      cal_end <- as.Date(format(min(cal_input[2], data_max), "%Y-%m-01"))
      if(cal_start > cal_end){
        f_addinfo("calibrating",paste0("Calibration dates are outside data range [", data_min, ", ", data_max, "]."))
        f_set_cal_plot_message("Calibration dates are outside the available data range.")
        return()
      }
      n_cal <- sum(data_in$Date >= cal_start & data_in$Date <= cal_end, na.rm = TRUE)
      if(n_cal < 2){
        f_addinfo("calibrating","Calibration period has insufficient data (<2 rows).")
        f_set_cal_plot_message("Calibration period has insufficient data.")
        return()
      }
      cal_dates <- format(c(cal_start, cal_end), "%Y-%m-01")

      # Set and validate optional validation period.
      validation <- FALSE
      warmup_eff <- suppressWarnings(as.integer(input$Input_warmup))
      if(is.na(warmup_eff) || warmup_eff < 1) warmup_eff <- warmup
      val_dates <- format(as.Date(input$plotValDaterange), "%Y-%m-01")
      if(isTRUE(input$Input_validate)){
        val_input <- as.Date(input$plotValDaterange)
        if(length(val_input) < 2 || any(is.na(val_input))){
          f_addinfo("calibrating","Validation dates are invalid; validation is skipped.")
        }else{
          val_start <- as.Date(format(max(val_input[1], data_min), "%Y-%m-01"))
          val_end <- as.Date(format(min(val_input[2], data_max), "%Y-%m-01"))
          val_idx <- which(data_in$Date >= val_start & data_in$Date <= val_end)
          n_val <- length(val_idx)
          if(val_start <= cal_end || val_start > val_end || n_val < 2 || val_idx[1] <= warmup_eff){
            f_addinfo("calibrating","Validation is skipped (period overlaps calibration or has insufficient data).")
          }else{
            validation <- TRUE
            val_dates <- format(c(val_start, val_end), "%Y-%m-01")
          }
        }
      }else{
        f_addinfo("calibrating","Validation is skipped.")
      }

      stationname="StationName"
      warmup <- warmup_eff
      stationname <- input$Input_Stationname
      if (public_mode) stationname <- gsub("[^a-zA-Z0-9_.-]", "_", stationname)
      cal_year<-list("Calibration"=cal_dates,"Validation"=val_dates)
      fit_method_sel <- if (is.null(input$calFitMethod) || !nzchar(input$calFitMethod)) "sce_optim" else as.character(input$calFitMethod)[1]
      metric_sel <- if (is.null(input$calObjectiveMetric) || !nzchar(input$calObjectiveMetric)) "KGE" else as.character(input$calObjectiveMetric)[1]
      group_sel <- if (is.null(input$calSoilParamGroup) || !nzchar(input$calSoilParamGroup)) "Full" else as.character(input$calSoilParamGroup)[1]
      cal_wsid <- if (is.null(input$Input_CalWSID)) "" else trimws(as.character(input$Input_CalWSID)[1])
      ws_choices <- f_get_soil_ws_choices()
      if (length(ws_choices) < 1) {
        f_addinfo("calibrating", "Soilinfo WS_ID values are not available. Load Soilinfo before calibration.")
        f_set_cal_plot_message("Soilinfo WS_ID values are required for calibration.")
        return()
      }
      if (!nzchar(cal_wsid)) {
        cal_wsid <- ws_choices[1]
        f_addinfo("calibrating", paste0("Calibration WS_ID not selected; defaulted to ", cal_wsid, "."))
      }
      if (!cal_wsid %in% ws_choices) {
        f_addinfo("calibrating", paste0("Invalid calibration WS_ID: ", cal_wsid))
        f_set_cal_plot_message("Calibration WS_ID must exist in Soilinfo.")
        return()
      }
      et_placeholder <- list(
        enabled = isTRUE(input$calEtPlaceholderEnable),
        fields = if (is.null(input$calEtPlaceholderParams)) "" else as.character(input$calEtPlaceholderParams)[1],
        mode = "placeholder"
      )

      if (validation) {
        print(cal_year)
      } else {
        print(list("Calibration" = cal_dates, "Validation" = "Skipped"))
      }
      f_addinfo("calibrating","Calibrating ...")
      f_addinfo("calibrating", paste0(
        "Calibration config: method=", fit_method_sel,
        ", metric=", metric_sel,
        ", group=", group_sel,
        ", WS_ID=", cal_wsid, "."
      ))

      cal_result<-WaSSI_calibration(
        data_in,
        validation=validation,
        stationname=stationname,
        warmup=warmup,
        Sim_year=cal_year,
        fit_method = fit_method_sel,
        objective_metric = metric_sel,
        param_group = group_sel,
        calibration_ws_id = cal_wsid,
        soilinfo = data_input$Soilinfo,
        et_placeholder = et_placeholder
      )

      if (!is.null(cal_result$fit_summary) && nzchar(cal_result$fit_summary)) {
        f_addinfo("calibrating", cal_result$fit_summary)
      }
      if (!is.null(cal_result$fit_notes) && length(cal_result$fit_notes) > 0) {
        for (msg in unique(cal_result$fit_notes)) {
          f_addinfo("calibrating", paste0("Fit note: ", msg))
        }
      }
      cal_msg <- if (is.null(cal_result$nse_cal) || !nzchar(cal_result$nse_cal)) {
        "Calibration: not computed."
      } else {
        paste("Calibration: ", cal_result$nse_cal)
      }
      val_msg <- if (is.null(cal_result$nse_val) || !nzchar(cal_result$nse_val)) {
        "Validation: skipped or not computed."
      } else {
        paste("Validation: ", cal_result$nse_val)
      }
      f_addinfo("calibrating", cal_msg)
      f_addinfo("calibrating", val_msg)
      if (!is.null(cal_result$output_dir) && nzchar(cal_result$output_dir)) {
        f_addinfo("calibrating", paste0("Calibration outputs saved to: ", normalizePath(cal_result$output_dir, winslash = "/", mustWork = FALSE)))
        write.csv(data_in, file.path(cal_result$output_dir, "Calibration_input_used.csv"), row.names = FALSE, na = "")
        calibration_run_dir(cal_result$output_dir)
      }
      if (!is.null(cal_result$metrics_matrix) && is.data.frame(cal_result$metrics_matrix)) {
        cal_metrics_matrix_state(cal_result$metrics_matrix)
      } else {
        cal_metrics_matrix_state(data.frame(
          Period = "Status",
          N = NA_integer_,
          KGE = NA_real_,
          NSE = NA_real_,
          RMSE = NA_real_,
          PBIAS = NA_real_,
          note = "Calibration metrics matrix not available.",
          stringsAsFactors = FALSE
        ))
      }

      cal_plot_df <- NULL
      if (!is.null(cal_result$output_dir) && nzchar(cal_result$output_dir)) {
        cal_csv <- file.path(cal_result$output_dir, paste0("Q_", stationname, "_calibration.csv"))
        if (!file.exists(cal_csv)) {
          alt_csv <- list.files(cal_result$output_dir, pattern = "^Q_.*_calibration\\.csv$", full.names = TRUE)
          if (length(alt_csv) > 0) cal_csv <- alt_csv[1]
        }
        if (file.exists(cal_csv)) {
          tmp_df <- read.csv(cal_csv)
          if (all(c("Date", "Q", "Q_sim", "Period") %in% names(tmp_df))) {
            cal_plot_df <- tmp_df |>
              mutate(
                Date = as.Date(Date),
                Q_obs_mm = suppressWarnings(as.numeric(Q)),
                Q_sim_mm = suppressWarnings(as.numeric(Q_sim)),
                Period = as.character(Period)
              ) |>
              filter(!is.na(Date), !is.na(Q_obs_mm), !is.na(Q_sim_mm))
          }
        }
      }

      calibration_settings_df <- data.frame(item = character(0), value = character(0), stringsAsFactors = FALSE)
      calibration_file_inventory <- data.frame(
        category = character(0),
        label = character(0),
        file_name = character(0),
        file_path = character(0),
        stringsAsFactors = FALSE
      )
      if (!is.null(cal_result$output_dir) && nzchar(cal_result$output_dir)) {
        scenario_status <- f_get_scenario_status()
        # Record uploads by their original name; hosted runs omit server upload paths.
        uploaded_source <- identical(source$kind, "file")
        source_name <- if (uploaded_source) as.character(source$label) else basename(source$path)
        source_record_path <- if (uploaded_source && public_mode) "" else rwassi_public_text(as.character(source$path))
        calibration_settings_df <- data.frame(
          item = c(
            "created_at", "station_name", "calibration_data_source", "calibration_source_path",
            "observation_unit", "station_area_m2",
            "warmup_months", "calibration_start", "calibration_end",
            "validation_requested", "validation_executed", "validation_start", "validation_end",
            "plot_scale", "plot_type", "obs_rows_used",
            "simulated_ws_ids", "scenario_enabled", "scenario_label",
            "fit_method", "fit_summary",
            "fit_method_requested", "objective_metric", "soil_param_group", "calibration_ws_id",
            "et_calibration_placeholder_enabled", "et_calibration_placeholder_fields"
          ),
          value = c(
            format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
            as.character(stationname),
            as.character(source$kind),
            source_record_path,
            if (identical(source$kind, "validation")) "mm" else as.character(input$unit_CalObs),
            if (identical(source$kind, "validation")) source$station_area_m2 else as.character(input$Input_StationArea),
            as.character(warmup_eff),
            as.character(cal_dates[1]),
            as.character(cal_dates[2]),
            as.character(isTRUE(input$Input_validate)),
            as.character(validation),
            if (validation) as.character(val_dates[1]) else "",
            if (validation) as.character(val_dates[2]) else "",
            as.character(input$plotCalScale),
            as.character(input$plotCalStyle),
            as.character(nrow(data_in)),
            f_get_simulated_ws_ids(),
            as.character(scenario_status$enabled),
            as.character(scenario_status$label),
            ifelse(is.null(cal_result$fit_method), "", as.character(cal_result$fit_method)),
            ifelse(is.null(cal_result$fit_summary), "", as.character(cal_result$fit_summary)),
            as.character(fit_method_sel),
            as.character(metric_sel),
            as.character(group_sel),
            as.character(cal_wsid),
            as.character(isTRUE(et_placeholder$enabled)),
            as.character(et_placeholder$fields)
          ),
          stringsAsFactors = FALSE
        )
        write.csv(calibration_settings_df, file.path(cal_result$output_dir, "Calibration_run_settings.csv"), row.names = FALSE)
        calibration_file_inventory <- f_collect_input_file_inventory()
        calibration_file_inventory <- rbind(calibration_file_inventory, data.frame(
          category = "calibration", label = "Selected calibration data source",
          file_name = source_name, file_path = source_record_path,
          stringsAsFactors = FALSE
        ))
        write.csv(calibration_file_inventory, file.path(cal_result$output_dir, "Calibration_input_file_inventory.csv"), row.names = FALSE)
      }

      output$outCalplot <- renderPlotly({
        if (!is.null(cal_plot_df) && is.data.frame(cal_plot_df) && nrow(cal_plot_df) > 1) {
          df_plot <- cal_plot_df |>
            mutate(
              Period = ifelse(is.na(Period) | !nzchar(Period), "Calibration", Period)
            ) |>
            arrange(Date)

          if (identical(input$plotCalScale, "Annual")) {
            df_plot <- df_plot |>
              mutate(Year = year(Date)) |>
              group_by(Period, Year) |>
              summarise(
                Q_obs_mm = sum(Q_obs_mm, na.rm = TRUE),
                Q_sim_mm = sum(Q_sim_mm, na.rm = TRUE),
                .groups = "drop"
              )
          }

          metric_title <- paste(
            c(
              if (!is.null(cal_result$nse_cal) && nzchar(cal_result$nse_cal)) paste0("Calibration ", cal_result$nse_cal),
              if (!is.null(cal_result$nse_val) && nzchar(cal_result$nse_val)) paste0("Validation ", cal_result$nse_val)
            ),
            collapse = "; "
          )
          if (!nzchar(metric_title)) metric_title <- "NSE not available."
          flow_label <- if (identical(input$plotCalScale, "Annual")) "Flow (mm/year)" else "Flow (mm/month)"

          if (identical(input$plotCalStyle, "Scatter")) {
            if ("Year" %in% names(df_plot)) {
              df_plot$Tooltip <- paste0("Period: ", df_plot$Period, "<br>Year: ", df_plot$Year)
            } else {
              df_plot$Tooltip <- paste0("Period: ", df_plot$Period, "<br>Date: ", format(df_plot$Date, "%Y-%m"))
            }
            p <- ggplot(df_plot, aes(x = Q_obs_mm, y = Q_sim_mm, text = Tooltip)) +
              geom_abline(intercept = 0, slope = 1, color = "#666666", linetype = "dashed") +
              geom_point(color = "#2a6e9f", alpha = 0.8, size = 2) +
              facet_grid(Period ~ ., scales = "free") +
              theme_ning(size.axis = 9, size.title = 11) +
              labs(
                title = paste0("Calibration/Validation Scatter (", metric_title, ")"),
                x = paste0("Observed ", flow_label),
                y = paste0("Simulated ", flow_label)
              )
            return(ggplotly(p, tooltip = c("x", "y", "text")))
          }

          df_long <- df_plot |>
            mutate(Period = factor(Period, levels = c("Calibration", "Validation"))) |>
            pivot_longer(cols = c("Q_obs_mm", "Q_sim_mm"), names_to = "Source", values_to = "Flow_mm") |>
            mutate(Source = ifelse(Source == "Q_obs_mm", "Observed", "Simulated"))

          p <- if (identical(input$plotCalScale, "Annual")) {
            ggplot(df_long, aes(x = Year, y = Flow_mm, color = Source)) +
              geom_line() +
              geom_point(size = 1.4) +
              facet_grid(Period ~ ., scales = "free_y") +
              theme_ning(size.axis = 9, size.title = 11) +
              labs(
                title = paste0("Calibration/Validation (", metric_title, ")"),
                x = "Year",
                y = flow_label,
                color = "Source"
              )
          } else {
            ggplot(df_long, aes(x = Date, y = Flow_mm, color = Source)) +
              geom_line() +
              facet_grid(Period ~ ., scales = "free_y") +
              scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
              theme_ning(size.axis = 9, size.title = 11) +
              labs(
                title = paste0("Calibration/Validation (", metric_title, ")"),
                x = "Date",
                y = flow_label,
                color = "Source"
              )
          }
          return(ggplotly(p))
        }

        tryCatch(
          ggplotly(cal_result$fig),
          error = function(e) {
            msg <- paste0("Calibration plot conversion failed: ", rwassi_error_text(e))
            f_addinfo("calibrating", msg)
            f_message_plot(msg, title = "Calibration")
          }
        )
      })
      if (!is.null(cal_result$output_dir) && nzchar(cal_result$output_dir)) {
        calibration_log_lines <- trimws(unlist(strsplit(as.character(inforprint$calibrating), "\n", fixed = TRUE)))
        calibration_log_lines <- calibration_log_lines[nzchar(calibration_log_lines)]
        calibration_log_df <- data.frame(
          line = seq_along(calibration_log_lines),
          message = calibration_log_lines,
          stringsAsFactors = FALSE
        )
        write.csv(calibration_log_df, file.path(cal_result$output_dir, "Calibration_log.csv"), row.names = FALSE)

        calibration_pro_log_df <- bind_rows(
          calibration_settings_df |>
            transmute(section = "run_settings", item = item, value = value),
          calibration_file_inventory |>
            transmute(
              section = "input_files",
              item = paste0(category, " | ", label),
              value = paste0(file_name, ifelse(nzchar(file_path), paste0(" | ", file_path), ""))
            ),
          calibration_log_df |>
            transmute(section = "messages", item = paste0("line_", line), value = message)
        )
        write.csv(calibration_pro_log_df, file.path(cal_result$output_dir, "Calibration_pro_log.csv"), row.names = FALSE)

        calibration_pro_txt <- c(
          "rWaSSI Calibration Pro Log",
          paste0("generated_at=", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
          "",
          "[Run settings]",
          if (nrow(calibration_settings_df) > 0) paste0(calibration_settings_df$item, "=", calibration_settings_df$value) else "None",
          "",
          "[Input files]",
          if (nrow(calibration_file_inventory) > 0) {
            paste0(
              calibration_file_inventory$category, " | ",
              calibration_file_inventory$label, " | ",
              ifelse(nzchar(calibration_file_inventory$file_name), calibration_file_inventory$file_name, "(name unavailable)"), " | ",
              ifelse(nzchar(calibration_file_inventory$file_path), calibration_file_inventory$file_path, "(path unavailable)")
            )
          } else {
            "None"
          },
          "",
          "[Messages]",
          if (length(calibration_log_lines) > 0) calibration_log_lines else "None"
        )
        writeLines(calibration_pro_txt, file.path(cal_result$output_dir, "Calibration_pro_log.txt"))
      }

    }
    })

  })
  ## Action: Read Watershed shapefile for plotting ----
  #if (!exists("WatershedShp")) WatershedShp<-NULL
  observeEvent(input$Input_Watershed2,{
    f_safe_event("plottingresult", "Read watershed for result mapping", {
    inforprint$plottingresult<-"Processing log: "
    path <- rwassi_uploaded_path(input$Input_Watershed2)
    if (!length(path) || !nzchar(path)) {
      f_addinfo("plottingresult","No watershed file uploaded for result mapping.")
      return()
    }
    f_addinfo("plottingresult","Reading watershed file ...")
    f_load_watershed(path, tab = "plottingresult")
    f_addinfo("plottingresult","Finished processing the uploaded watershed file.")
    })
  })
  ## Print: Print the plottingresult infor ----
  output$printplotresultinfo<-renderPrint({
    if(!is.null(inforprint$plottingresult)) writeLines(inforprint$plottingresult)
  })

  ## PlotAction: Plot result maps  ----
  observeEvent(input$plotresultmap,{
    f_safe_event("plottingresult", "Plot result map", {
      inforprint$plottingresult <- "Processing log:"
      map_summary_state(NULL)

      readiness <- f_build_map_readiness()
      if (!identical(readiness$status, "Ready")) {
        map_render_state$status <- readiness$headline
        map_render_state$map_sf <- NULL
        map_render_state$class_table <- NULL
        map_render_state$data_table <- NULL
        map_render_state$lc_df <- NULL
        map_render_state$lc_plot_kind <- ""
        map_render_state$lc_note <- readiness$detail
        f_addinfo("plottingresult", readiness$headline)
        if (!is.null(readiness$detail) && nzchar(readiness$detail)) f_addinfo("plottingresult", readiness$detail)
        return()
      }

      var_key <- if (is.null(input$mapvars) || !nzchar(input$mapvars)) "Q" else as.character(input$mapvars)[1]
      mode_info <- f_map_data_mode_info(input$mapDataMode)
      palette_key <- if (is.null(input$mapPalette) || !nzchar(input$mapPalette)) "auto" else as.character(input$mapPalette)[1]
      bins <- suppressWarnings(as.integer(input$mapBins))
      if (!is.finite(bins)) bins <- 6L
      bins <- min(max(bins, 2L), 12L)
      break_method <- if (is.null(input$mapbrkmethod) || !nzchar(input$mapbrkmethod)) "equal" else as.character(input$mapbrkmethod)[1]
      fill_opacity <- suppressWarnings(as.numeric(input$mapOpacity))
      if (!is.finite(fill_opacity)) fill_opacity <- 0.8
      fill_opacity <- min(max(fill_opacity, 0.2), 1)

      map_data_out <- f_build_map_dataset(var_key = var_key, data_mode = mode_info$key)
      if (!isTRUE(map_data_out$ok)) {
        map_render_state$status <- map_data_out$error
        map_render_state$map_sf <- NULL
        map_render_state$class_table <- NULL
        map_render_state$data_table <- NULL
        map_render_state$lc_df <- NULL
        map_render_state$lc_plot_kind <- ""
        map_render_state$lc_note <- map_data_out$error
        f_addinfo("plottingresult", map_data_out$error)
        return()
      }

      class_out <- f_build_map_classes(
        values = map_data_out$map_sf$map_value,
        method = break_method,
        bins = bins,
        var_key = var_key,
        palette_choice = palette_key,
        data_mode = mode_info$key
      )
      if (!isTRUE(class_out$ok)) {
        map_render_state$status <- class_out$error
        map_render_state$map_sf <- NULL
        map_render_state$class_table <- NULL
        map_render_state$data_table <- NULL
        map_render_state$lc_df <- NULL
        map_render_state$lc_plot_kind <- ""
        map_render_state$lc_note <- class_out$error
        f_addinfo("plottingresult", class_out$error)
        return()
      }

      map_units <- f_map_variable_units()
      unit_label <- map_units[[var_key]]
      if (is.null(unit_label) || !nzchar(unit_label)) unit_label <- var_key
      if (identical(mode_info$key, "diff")) unit_label <- paste0("Delta ", unit_label)

      map_sf <- map_data_out$map_sf |>
        mutate(
          map_value = suppressWarnings(as.numeric(map_value)),
          scenario_value = suppressWarnings(as.numeric(scenario_value)),
          baseline_value = suppressWarnings(as.numeric(baseline_value)),
          map_class = as.character(class_out$class_factor)
        )
      map_sf$map_class[is.na(map_sf$map_class)] <- "No data"

      value_label <- rwassi_number_label(map_sf$map_value)
      scenario_label <- rwassi_number_label(map_sf$scenario_value)
      baseline_label <- rwassi_number_label(map_sf$baseline_value)

      map_sf$map_popup <- if (identical(mode_info$key, "diff")) {
        paste0(
          "<b>WS_ID:</b> ", map_sf$WS_ID,
          "<br><b>Mode:</b> ", mode_info$label,
          "<br><b>", var_key, " (Diff):</b> ", value_label,
          "<br><b>Scenario:</b> ", scenario_label,
          "<br><b>Baseline:</b> ", baseline_label,
          "<br><b>Class:</b> ", map_sf$map_class,
          "<br><b>Unit:</b> ", unit_label
        )
      } else {
        paste0(
          "<b>WS_ID:</b> ", map_sf$WS_ID,
          "<br><b>Mode:</b> ", mode_info$label,
          "<br><b>", var_key, ":</b> ", value_label,
          "<br><b>Class:</b> ", map_sf$map_class,
          "<br><b>Unit:</b> ", unit_label
        )
      }

      class_table <- class_out$class_table |>
        mutate(
          class_color = class_out$color_map[class_label],
          mode = mode_info$label,
          variable = var_key,
          break_method = break_method
        )
      data_table <- map_sf |>
        st_drop_geometry() |>
        transmute(
          WS_ID = as.character(WS_ID),
          map_value = as.numeric(map_value),
          scenario_value = as.numeric(scenario_value),
          baseline_value = as.numeric(baseline_value),
          class_label = as.character(map_class),
          mode = mode_info$label,
          variable = var_key,
          unit = unit_label
        )

      leaflet_base <- WatershedLeafletShp
      if (is.null(leaflet_base) || !inherits(leaflet_base, "sf")) {
        leaflet_base <- f_leaflet_display_sf(WatershedShp)
        WatershedLeafletShp <<- leaflet_base
      }
      leaflet_sf <- leaflet_base |>
        mutate(WS_ID = as.character(WS_ID)) |>
        dplyr::select(WS_ID) |>
        inner_join(st_drop_geometry(map_sf), by = "WS_ID")
      if (!inherits(leaflet_sf, "sf") || nrow(leaflet_sf) < 1) {
        leaflet_sf <- f_leaflet_display_sf(map_sf)
      }

      lc_out <- f_prepare_map_lc_summary(var_key = var_key, data_mode = mode_info$key)
      if (is.data.frame(lc_out$df) && nrow(lc_out$df) > 0 && "LC" %in% names(lc_out$df)) {
        lc_choices <- unique(as.character(lc_out$df$LC))
        lc_selected <- intersect(as.character(isolate(input$lcnames)), lc_choices)
        if (length(lc_selected) < 1) lc_selected <- lc_choices
        updateSelectizeInput(
          session,
          "lcnames",
          choices = lc_choices,
          selected = lc_selected,
          server = TRUE
        )
      } else {
        updateSelectizeInput(session, "lcnames", choices = character(0), selected = character(0), server = TRUE)
      }
      map_render_state$rendered_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
      map_render_state$status <- "Map rendered successfully."
      map_render_state$data_mode <- mode_info$key
      map_render_state$data_mode_label <- mode_info$label
      map_render_state$variable <- var_key
      map_render_state$variable_column <- map_data_out$var_col
      map_render_state$unit <- unit_label
      map_render_state$map_sf <- map_sf
      map_render_state$leaflet_sf <- leaflet_sf
      map_render_state$class_table <- class_table
      map_render_state$data_table <- data_table
      map_render_state$breaks <- class_out$breaks
      map_render_state$palette <- palette_key
      map_render_state$palette_colors <- c(class_out$color_map, "No data" = "#bdbdbd")
      map_render_state$break_method <- break_method
      map_render_state$bins <- bins
      map_render_state$opacity <- fill_opacity
      map_render_state$lc_df <- lc_out$df
      map_render_state$lc_plot_kind <- lc_out$plot_kind
      map_render_state$lc_note <- lc_out$note

      valid_values <- data_table$map_value[is.finite(data_table$map_value)]
      map_summary_state(list(
        mode = mode_info$label,
        var = var_key,
        stats = if (length(valid_values) > 0) {
          paste(rwassi_number_label(c(min(valid_values), stats::median(valid_values), max(valid_values))), collapse = " / ")
        } else {
          "NA / NA / NA"
        },
        missing = sum(!is.finite(data_table$map_value)),
        break_method = break_method
      ))

      f_addinfo("plottingresult", paste0("Map rendered for variable=", var_key, ", mode=", mode_info$label, "."))
      f_addinfo("plottingresult", paste0("Classing method=", break_method, ", bins=", bins, ", palette=", palette_key, "."))
      if (nzchar(lc_out$note)) f_addinfo("plottingresult", lc_out$note)
    })
  })

  output$downloadMapPack <- downloadHandler(
    filename = function() {
      paste0("MapPack_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip")
    },
    content = function(fname) {
      if (is.null(map_render_state$map_sf) ||
          !inherits(map_render_state$map_sf, "sf") ||
          nrow(map_render_state$map_sf) < 1 ||
          is.null(map_render_state$data_table) ||
          !is.data.frame(map_render_state$data_table) ||
          nrow(map_render_state$data_table) < 1) {
        stop("Render a map before downloading the map pack.")
      }

      out_dir <- f_mapping_runtime_dir()
      map_render_state$export_dir <- normalizePath(out_dir, winslash = "/", mustWork = FALSE)

      map_values_csv <- file.path(out_dir, "Map_values.csv")
      map_class_csv <- file.path(out_dir, "Map_class_breaks.csv")
      map_meta_csv <- file.path(out_dir, "Map_metadata.csv")
      map_log_txt <- file.path(out_dir, "Map_export_log.txt")
      map_png <- file.path(out_dir, "Map_choropleth.png")
      hist_png <- file.path(out_dir, "Map_histogram.png")
      lc_png <- file.path(out_dir, "Map_landcover_summary.png")
      lc_note_txt <- file.path(out_dir, "Map_landcover_summary_note.txt")

      write.csv(map_render_state$data_table, map_values_csv, row.names = FALSE)
      write.csv(map_render_state$class_table, map_class_csv, row.names = FALSE)

      meta_df <- data.frame(
        item = c(
          "created_at", "rendered_at", "variable", "mode", "unit",
          "break_method", "bins", "palette", "opacity", "legend_order",
          "scenario_label", "current_run_is_scenario", "ws_feature_count"
        ),
        value = c(
          format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
          as.character(map_render_state$rendered_at),
          as.character(map_render_state$variable),
          as.character(map_render_state$data_mode_label),
          as.character(map_render_state$unit),
          as.character(map_render_state$break_method),
          as.character(map_render_state$bins),
          as.character(map_render_state$palette),
          as.character(map_render_state$opacity),
          if (is.null(input$mapLegendOrder)) "ascending" else as.character(input$mapLegendOrder),
          ifelse(is.null(resultOutput[["scenario_label"]]), "", as.character(resultOutput[["scenario_label"]])),
          as.character(isTRUE(resultOutput[["run_is_scenario"]])),
          as.character(nrow(map_render_state$map_sf))
        ),
        stringsAsFactors = FALSE
      )
      write.csv(meta_df, map_meta_csv, row.names = FALSE)

      map_sf_export <- map_render_state$map_sf
      class_colors <- map_render_state$palette_colors
      if (is.null(class_colors) || length(class_colors) < 1) class_colors <- c("No data" = "#bdbdbd")
      if (!"No data" %in% names(class_colors)) class_colors <- c(class_colors, "No data" = "#bdbdbd")

      p_map <- ggplot(map_sf_export) +
        geom_sf(
          aes(fill = map_class),
          color = if (isTRUE(input$mapShowBoundaries)) "#666666" else NA,
          size = if (isTRUE(input$mapShowBoundaries)) 0.2 else 0
        ) +
        scale_fill_manual(values = class_colors, breaks = names(rwassi_map_legend_colors(class_colors, input$mapLegendOrder)), drop = FALSE, name = map_render_state$unit) +
        labs(
          title = paste0("Result mapping: ", map_render_state$variable),
          subtitle = map_render_state$data_mode_label
        ) +
        theme_minimal(base_size = 11) +
        theme(
          panel.grid = element_blank(),
          legend.position = "right"
        )
      ggplot2::ggsave(map_png, p_map, width = 11, height = 7, dpi = 220)

      hist_df <- map_render_state$data_table |>
        mutate(map_value = suppressWarnings(as.numeric(map_value))) |>
        filter(is.finite(map_value))
      p_hist <- ggplot(hist_df, aes(x = map_value)) +
        geom_histogram(aes(y = after_stat(density)), bins = 20, colour = "black", fill = "white") +
        geom_density(alpha = 0.2, fill = "#FF6666") +
        labs(
          title = paste0("Mapped value distribution: ", map_render_state$variable),
          x = map_render_state$unit,
          y = "Density"
        ) +
        theme_minimal(base_size = 11)
      ggplot2::ggsave(hist_png, p_hist, width = 8, height = 4.6, dpi = 220)

      lc_df <- map_render_state$lc_df
      if (is.data.frame(lc_df) && nrow(lc_df) > 0) {
        p_lc <- if (identical(map_render_state$lc_plot_kind, "bar")) {
          ggplot(lc_df, aes(x = LC, y = value)) +
            geom_bar(stat = "identity", color = "gray50", fill = "#6baed6") +
            coord_flip() +
            labs(y = "Water supply (million m3/yr)", x = "Land cover", title = "Land-cover summary") +
            theme_minimal(base_size = 11)
        } else {
          ggplot(lc_df, aes(x = LC, y = value, fill = LC)) +
            geom_boxplot(outlier.shape = NA) +
            scale_fill_manual(values = f_landcover_colors(length(unique(lc_df$LC))), name = "Land cover") +
            labs(x = "Land cover", y = map_render_state$unit, title = "Land-cover summary") +
            theme_minimal(base_size = 11) +
            theme(legend.position = "none")
        }
        ggplot2::ggsave(lc_png, p_lc, width = 8.5, height = 5.2, dpi = 220)
      } else {
        note_txt <- ifelse(nzchar(map_render_state$lc_note), map_render_state$lc_note, "Land-cover summary is unavailable for this map selection.")
        writeLines(note_txt, lc_note_txt)
      }

      log_lines <- trimws(unlist(strsplit(as.character(inforprint$plottingresult), "\n", fixed = TRUE)))
      log_lines <- log_lines[nzchar(log_lines)]
      if (length(log_lines) < 1) log_lines <- "No map log lines captured."
      writeLines(log_lines, map_log_txt)

      bundle_files <- list.files(out_dir, full.names = TRUE)
      zip::zipr(zipfile = fname, files = bundle_files, root = out_dir)

      f_addinfo("plottingresult", paste0("Map pack exported to: ", map_render_state$export_dir))
    },
    contentType = "application/zip"
  )
} # END
