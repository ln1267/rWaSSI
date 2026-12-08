#
# User interface definition for the rWaSSI Shiny application.
# R -q -e 'options(shiny.devmode = FALSE, shiny.autoreload = FALSE); shiny::runApp(".", launch.browser = TRUE)'

#

library(shiny)
library(plotly)
library(leaflet)
library(leaflet.extras)
library(bslib)
library(shinythemes)
library(shinyFiles)

has_shinywidgets <- requireNamespace("shinyWidgets", quietly = TRUE)
public_mode <- isTRUE(getOption("rwassi.public", FALSE))

f_picker_input <- function(inputId, label, choices = NULL, selected = NULL, multiple = FALSE, options = list()) {
  if (has_shinywidgets) {
    return(shinyWidgets::pickerInput(
      inputId = inputId,
      label = label,
      choices = choices,
      selected = selected,
      multiple = multiple,
      options = options
    ))
  }
  selectizeInput(inputId = inputId, label = label, choices = choices, selected = selected, multiple = multiple)
}

f_switch_input <- function(inputId, label, value = FALSE) {
  if (has_shinywidgets) {
    # Keep the description outside the narrow ON/OFF switch.
    return(div(
      class = "shiny-input-container",
      tags$label(`for` = inputId, class = "control-label", label),
      shinyWidgets::switchInput(inputId = inputId, label = NULL, value = value)
    ))
  }
  checkboxInput(inputId = inputId, label = label, value = value)
}

f_mode_input <- function(inputId, label, choices, selected) {
  if (has_shinywidgets) {
    return(shinyWidgets::radioGroupButtons(
      inputId = inputId,
      label = label,
      choices = choices,
      selected = selected,
      justified = TRUE,
      checkIcon = list(yes = icon("check"))
    ))
  }
  radioButtons(inputId = inputId, label = label, choices = choices, selected = selected, inline = TRUE)
}

f_upload_controls <- function(control) {
  if (public_mode) control else conditionalPanel("input.rasterSourceMode === 'upload'", control)
}

f_local_controls <- function(condition, ...) {
  if (!public_mode) conditionalPanel(condition, ...)
}

# Show one file-selection method while retaining the existing input IDs.
f_raster_file_input <- function(upload_id, local_id, label, accept = c(".tif", ".tiff")) {
  tagList(
    f_upload_controls(fileInput(upload_id, label, accept = accept)),
    f_local_controls("input.rasterSourceMode === 'local'",
      shinyFilesButton(local_id, paste("Choose", tolower(label)), "Select a raster", multiple = FALSE))
  )
}

navbarPage(
    title = div(
      class = "app-brand",
      tags$img(src = "rwassi_logo_mark.svg?v=2", class = "app-brand-logo", alt = "rWaSSI logo"),
      tags$span(class = "app-brand-title", "rWaSSI"),
      tags$span(class = "app-brand-tag", "Catchment modelling & analysis")
    ),
    theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),
    collapsible = TRUE,
    header = tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Manrope:wght@400;600;700&family=Source+Serif+4:wght@600&display=swap"
      ),
      tags$style(HTML(
        "
        :root {
          --brand-ink: #17324d;
          --brand-accent: #c36a2d;
          --brand-soft: #f5f8fb;
          --panel-border: #d9e3ef;
          --text-muted: #4f6073;
        }

        body {
          background: radial-gradient(circle at top right, #f8fbff 0%, #eef3f8 42%, #e8eef5 100%);
          font-family: 'Manrope', 'Helvetica Neue', Arial, sans-serif;
          color: #1f2d3d;
        }

        .navbar-default {
          background: linear-gradient(90deg, #102f4c 0%, #1c4468 55%, #2a5b80 100%);
          border: none;
          box-shadow: 0 4px 16px rgba(16, 47, 76, 0.2);
        }

        .navbar-default .navbar-nav > li > a,
        .navbar-default .navbar-brand {
          color: #eef6ff !important;
          font-weight: 600;
        }

        .navbar-default .navbar-nav > .active > a,
        .navbar-default .navbar-nav > .active > a:hover,
        .navbar-default .navbar-nav > .active > a:focus {
          background-color: rgba(255, 255, 255, 0.14);
          color: #ffffff !important;
        }

        .app-brand {
          display: inline-flex;
          align-items: center;
          gap: 10px;
          letter-spacing: 0.2px;
        }

        .app-brand-logo {
          height: 28px;
          width: 28px;
        }

        .app-brand-title {
          font-size: 20px;
          font-weight: 700;
          line-height: 1;
          color: #eef6ff;
        }

        .app-brand-tag {
          font-size: 11px;
          text-transform: uppercase;
          opacity: 0.8;
          letter-spacing: 1.3px;
          line-height: 1;
        }

        .well {
          background: #ffffff;
          border: 1px solid var(--panel-border);
          border-radius: 14px;
          box-shadow: 0 10px 24px rgba(23, 50, 77, 0.08);
        }

        h2, h3, h4 {
          font-family: 'Source Serif 4', Georgia, serif;
          color: var(--brand-ink);
        }

        .section-note {
          margin-top: -2px;
          color: var(--text-muted);
          font-size: 13px;
          line-height: 1.5;
        }

        .field-note {
          margin: 0 0 8px;
          color: var(--text-muted);
          font-size: 12px;
        }

        .content-card {
          background: #ffffff;
          border: 1px solid var(--panel-border);
          border-radius: 14px;
          box-shadow: 0 10px 24px rgba(23, 50, 77, 0.08);
          padding: 16px 18px;
          margin-bottom: 16px;
        }

        .shiny-input-container {
          margin-bottom: 12px;
        }

        .btn, .form-control {
          border-radius: 8px;
        }

        .btn-default, .btn-primary {
          border: none;
          font-weight: 600;
        }

        .btn-default {
          background: #dde7f3;
          color: #1e3b58;
        }

        .btn-primary {
          background: linear-gradient(90deg, #1f547d 0%, #2a6e9f 100%);
        }

        .help-list li {
          margin-bottom: 8px;
          line-height: 1.45;
        }

        .hero-banner {
          width: 100%;
          border-radius: 12px;
          border: 1px solid rgba(217, 227, 239, 0.9);
          box-shadow: 0 10px 20px rgba(23, 50, 77, 0.14);
        }

        .kpi-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(160px, 1fr));
          gap: 10px;
          margin-bottom: 12px;
        }

        .kpi-card {
          border: 1px solid var(--panel-border);
          border-radius: 10px;
          background: #f9fbfe;
          padding: 10px 12px;
        }

        .kpi-label {
          color: var(--text-muted);
          font-size: 11px;
          letter-spacing: 0.4px;
          text-transform: uppercase;
          margin-bottom: 4px;
        }

        .kpi-value {
          color: var(--brand-ink);
          font-size: 18px;
          font-weight: 700;
          line-height: 1.2;
        }

        .status-banner {
          border-radius: 10px;
          border: 1px solid transparent;
          padding: 10px 12px;
          margin: 8px 0 12px;
          font-size: 13px;
        }

        .status-ready {
          background: #e9f7ef;
          border-color: #b7e1c4;
          color: #185b35;
        }

        .status-warning {
          background: #fff6e8;
          border-color: #f1d2a3;
          color: #7a4d11;
        }

        .status-blocked {
          background: #fdeeee;
          border-color: #efc0c0;
          color: #7a1f1f;
        }

        .status-chip {
          display: inline-block;
          font-size: 11px;
          font-weight: 700;
          border-radius: 999px;
          padding: 2px 8px;
          margin-right: 8px;
          letter-spacing: 0.3px;
          text-transform: uppercase;
        }

        .status-chip-ready {
          background: #d7f0e0;
          color: #185b35;
        }

        .status-chip-warning {
          background: #ffe8c4;
          color: #8a5a11;
        }

        .status-chip-blocked {
          background: #f7d1d1;
          color: #7a1f1f;
        }

        .table-wrap {
          border: 1px solid var(--panel-border);
          border-radius: 10px;
          background: #fff;
          padding: 8px;
          margin-bottom: 10px;
        }

        .control-block {
          border: 1px solid var(--panel-border);
          border-radius: 10px;
          background: #fbfdff;
          padding: 10px 12px;
          margin-bottom: 10px;
        }

        .muted-note {
          color: var(--text-muted);
          font-size: 12px;
        }

        @media (max-width: 991px) {
          .content-card {
            padding: 12px 14px;
          }

          .well {
            padding: 12px;
          }
        }
        "
      )),
      tags$link(rel = "stylesheet", href = "layout.css?v=20261008-raster-preview"),
      tags$script(HTML(
        "
        Shiny.addCustomMessageHandler('toggle_button_state', function(msg) {
          var el = document.getElementById(msg.id);
          if (!el) return;
          el.disabled = !!msg.disabled;
          if (msg.disabled) {
            el.classList.add('disabled');
          } else {
            el.classList.remove('disabled');
          }
          if (msg.title) {
            el.setAttribute('title', msg.title);
          } else {
            el.removeAttribute('title');
          }
        });
        "
      ))
    ),

    tabPanel(
      "About",
      fluidRow(
        column(
          12,
          div(
            class = "about-layout",
            div(
              class = "content-card about-description",
              tags$h3("About rWaSSI"),
              tags$p(
                class = "section-note",
                "rWaSSI is a reproducible catchment-modelling and analysis platform built on Water Supply Stress Index (WaSSI) model theory.",
                "It integrates spatial input preparation, simulation, evaluation, scenarios and result interpretation in a local research workflow."
              ),
              tags$p(
                tags$strong("Model foundation and rWaSSI development: "),
                "The core process theory comes from WaSSI. The surrounding application and workflows are developed in rWaSSI,",
                "including GEE downloads, quality-controlled input preparation, catchment-targeted scenarios, calibration and sensitivity interfaces,",
                "interactive maps, reusable run bundles and auditable water-services indicators. These build on established methods and open-source libraries;",
                "they are software and workflow contributions, not a claim of new hydrological theory."
              ),
              tags$p(
                tags$strong("Inherited WaSSI theory: "),
                "WaSSI describes monthly water balance and carbon exchange in response to land cover and climate.",
                "Key processes include evapotranspiration, infiltration, soil storage, snow accumulation/melt,",
                "surface runoff, and baseflow."
              ),
              tags$p(
                "When water-use efficiency and respiration coefficients are supplied, carbon outputs include gross ecosystem",
                "productivity (GEP), ecosystem respiration (RECO), and net ecosystem exchange (NEE).",
                "Water and carbon outputs support assessments of ecosystem services."
              ),
              tags$p(
                "WaSSI model-theory references (not documentation of all rWaSSI workflows):",
                tags$a("WaSSI website", href = "https://wassiweb.fs.usda.gov/about/", target = "_blank"),
                "|",
                tags$a("Caldwell et al. (2012)", href = "https://www.srs.fs.fed.us/pubs/ja/2012/ja_2012_caldwell_001.pdf", target = "_blank"),
                "|",
                tags$a("WaSSI user guide report (USFS)", href = "https://research.fs.usda.gov/srs/understory/wassi-ecosystem-services-model-user-guide", target = "_blank")
              ),
              tags$p(tags$strong("License:"), " ", tags$a("GPL (>= 2)", href = "https://www.gnu.org/licenses/old-licenses/gpl-2.0.html", target = "_blank"))
            ),
            div(
              class = "about-sidebar",
              tags$img(src = "rwassi_logo_banner.svg?v=4", class = "hero-banner about-banner", alt = "rWaSSI catchment modelling and analysis platform"),
              div(
                class = "author-card",
                div(
                  tags$p(class = "author-label", "rWaSSI software and workflow development"),
                  tags$h4("Dr. Ning Liu"),
                  tags$p(class = "author-affiliation", "CSIRO Environment, Canberra, Australia")
                ),
                tags$dl(
                  class = "author-links",
                  tags$dt("Profile"),
                  tags$dd(tags$a("View CSIRO profile", href = "https://people.csiro.au/l/n/ning-liu",
                                 target = "_blank", rel = "noopener noreferrer")),
                  tags$dt("Email"),
                  tags$dd(tags$a("ning.liu@csiro.au", href = "mailto:ning.liu@csiro.au"))
                )
              )
            )
          )
        )
      )
    ),

    navbarMenu(
      "Inputs",
    tabPanel(
      "Prepare rasters", value = "Input preparation",
      div(
        class = "raster-preparation-layout",
        div(
          class = "content-card raster-input-panel",
          div(class = "panel-action-header",
            tags$h3("Prepare Raster Inputs"),
            actionButton("processrasters", "Process inputs", class = "btn-primary")
          ),
          uiOutput("prepProcessStatus"),
          tags$p(class = "section-note", "Choose source files, then process them into model input tables. Existing tables are kept unless you select Replace."),
          if (!public_mode) radioButtons("rasterSourceMode", "Select files using",
            choices = c("Upload files" = "upload", "Choose local files" = "local", "GEE job" = "gee"), selected = "upload", inline = TRUE),
          uiOutput("prepSourceReadiness"),
          tags$details(
            class = "settings-section raster-source-group", open = NA,
            tags$summary("1. Catchment boundaries", textOutput("prepBoundaryStatus", inline = TRUE)),
            uiOutput("prepBoundaryFiles"),
            f_upload_controls(
              fileInput("Input_Watershed", "Boundary file", accept = c(".geojson", ".json", ".gpkg", ".gml"))),
            f_local_controls("input.rasterSourceMode === 'local'",
              shinyFilesButton("Input_Watershed1", "Choose boundary file", "Select a watershed vector", multiple = FALSE)),
            tags$p(class = "field-note", if (public_mode) "Upload GeoJSON, GPKG or GML." else
              "GeoJSON, GPKG or GML; local files can also be shapefiles. Keep companion files together. Boundaries already loaded in the app can be reused.")
          ),
          tags$details(
            class = "settings-section raster-source-group",
            tags$summary("2. Climate", textOutput("prepClimateStatus", inline = TRUE)),
            uiOutput("prepClimateFiles"),
            f_raster_file_input("Input_temp_raster", "Input_temp_raster1", "Monthly temperature", c(".tif", ".tiff", ".nc")),
            f_raster_file_input("Input_precp_raster", "Input_precp_raster1", "Monthly precipitation", c(".tif", ".tiff", ".nc")),
            textInput("yearStartClimate", "First year of monthly bands", "2000"),
            uiOutput("prepClimateReplace"),
            tags$p(class = "field-note", "Supply both monthly stacks in chronological order.")
          ),
          tags$details(
            class = "settings-section raster-source-group",
            tags$summary("3. Land cover and LAI", textOutput("prepVegetationStatus", inline = TRUE)),
            uiOutput("prepVegetationFiles"),
            f_raster_file_input("Input_lc_raster", "Input_lc_raster1", "Land-cover classes"),
            uiOutput("prepLcReplace"),
            f_upload_controls(
              fileInput("Input_lai_raster", "Monthly LAI stack", accept = c(".tif", ".tiff", ".nc"))),
            f_local_controls("input.rasterSourceMode === 'local'",
              textInput("Input_lai_fpath", "Path to monthly LAI stack", "")),
            textInput("yearStartLai", "First year of LAI bands", "2000"),
            uiOutput("prepLaiReplace"),
            tags$p(class = "field-note", "LAI must be scaled and quality-masked. Missing retrievals remain missing unless you explicitly enable seasonal filling."),
            f_local_controls("input.rasterSourceMode === 'gee'",
              checkboxInput("Input_lai_gap_fill", "Fill missing LAI using same-class seasonal means", FALSE),
              conditionalPanel("input.Input_lai_gap_fill === true",
                splitLayout(
                  numericInput("Input_lai_donor_first", "First donor year", NA, min = 1, max = 9999, step = 1),
                  numericInput("Input_lai_donor_last", "Last donor year", NA, min = 1, max = 9999, step = 1)),
                tags$p(class = "field-note", "Uses at least two original estimates from the same catchment, class and calendar month. Partial estimates are eligible; low-support donors are flagged. Existing values and raw rasters are unchanged; gaps without enough donors remain missing."))
            ),
            tags$details(
              class = "settings-section",
              tags$summary("LAI support and nonvegetated classes"),
              f_upload_controls(
                fileInput("Input_lai_support", "Accepted-time fractions (optional)", accept = c(".tif", ".tiff"))),
              f_local_controls("input.rasterSourceMode === 'local'",
                textInput("Input_lai_support_fpath", "Path to support stack (optional)", "")),
              tags$p(class = "field-note", "Support fractions must share the LAI native grid and monthly band order."),
              textInput("Input_nonveg_codes", "Land-cover codes with structural LAI zero", ""),
              tags$p(class = "field-note", "Only explicitly nonvegetated codes, separated by commas. Leave empty to retain retrievals for every class.")
            )
          ),
          tags$details(
            class = "settings-section raster-source-group",
            tags$summary("4. Soil and imperviousness", textOutput("prepSurfaceStatus", inline = TRUE)),
            uiOutput("prepSurfaceFiles"),
            f_raster_file_input("Input_soil_raster", "Input_soil_raster1", "Soil parameter stack"),
            uiOutput("prepSoilReplace"),
            f_raster_file_input("Input_imp_raster", "Input_imp_raster1", "Imperviousness"),
            selectInput("Input_imp_units", "Impervious raster units",
              choices = c("Fraction (0–1)" = "fraction", "Percent (0–100)" = "percent")),
            uiOutput("prepImpReplace"),
            tags$p(class = "field-note", "Simulation requires an Impinfo table. Supply this raster or load a prepared table; imperviousness processing also uses land cover.")
          ),
          tags$details(
            class = "settings-section raster-source-group",
            tags$summary("5. Elevation (optional)", textOutput("prepElevationStatus", inline = TRUE)),
            uiOutput("prepElevationFiles"),
            f_raster_file_input("Input_dem_raster", "Input_dem_raster1", "Elevation"),
            tags$p(class = "field-note", "Used when processing catchment properties from land cover.")
          ),
          if (!public_mode) tags$details(
            class = "settings-section",
            tags$summary("Get source data"),
            actionButton("startGeeExtractor", "Start GEE extractor", class = "btn-default"),
            textOutput("geeExtractorStatus"),
            textInput("geeImportJobId", "Completed spatial Job ID", ""),
            actionButton("importGeeJob", "Import GEE job", class = "btn-default"),
            textOutput("geeImportStatus"),
            tags$p(class = "field-note", "Starts the local download services and opens the map. Select an upstream catchment, choose dates and submit a download job. Import GEE job loads its subcatchments and FROM/TO network and selects the outlet; a separate routing upload overrides this network.")
          )
        ),
        div(
          class = "raster-preview-panel",
          div(
            class = "content-card",
            tags$h3("Map preview"),
            tags$p(class = "section-note", "View one source layer at a time. A single band is fastest; preview settings do not change model inputs."),
            selectInput("prepPreviewLayer", "Layer", choices = c("Catchment boundaries" = "boundary")),
            div(class = "raster-preview-controls",
              conditionalPanel("['Temp','Prcp','LAI'].indexOf(input.prepPreviewLayer) >= 0",
                selectInput("prepPreviewSummary", "Time view",
                  choices = c("One monthly band (fast)" = "band", "Mean of available months (slower)" = "mean"))),
              conditionalPanel("input.prepPreviewLayer === 'Soil' || (['Temp','Prcp','LAI'].indexOf(input.prepPreviewLayer) >= 0 && input.prepPreviewSummary !== 'mean')",
                numericInput("prepPreviewBand", "Band number (starts at 1)", value = 1, min = 1, step = 1))),
            div(class = "raster-result-actions",
              actionButton("plotrasterdata", "Update preview", class = "btn-primary"),
              actionButton("prepPreviewReset", "Fit catchments")),
            uiOutput("prepPreviewStatus"),
            leafletOutput("Watershedrastermap", height = "400px")
          ),
          div(
            class = "content-card",
            tags$h3("Processed input tables"),
            uiOutput("inputReadinessBannerPrep"),
            uiOutput("inputSummaryKpisPrep"),
            plotlyOutput("inputCoveragePlotPrep", height = "160px"),
            uiOutput("prepExportActions"),
            if (!public_mode) tags$p(class = "field-note", "Download exports the current tables. Save CSVs locally writes to runtime_outputs/inputs."),
            tags$details(class = "settings-section", open = NA,
              tags$summary("Processing log"), verbatimTextOutput("printprocessinginfo")),
            tags$details(class = "settings-section",
              tags$summary("Detailed table summary"), verbatimTextOutput("prntraster"))
          )
        )
      )
    ),

    tabPanel(
      "Upload tables", value = "Upload input data",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Upload Prepared Tables"),
            actionButton("readdata", "Read all input tables", class = "btn-primary")
          ),
          tags$p(
            class = "section-note",
            "Use this tab when you already have CSV inputs in the required model format."
          ),
          if (public_mode) {
            actionButton("loadExample", "Load six-watershed example")
          } else {
            tagList(
              fileInput("Input_RdsBundle", "Saved input or run bundle (.rds)", multiple = FALSE, accept = ".rds"),
              tags$p(class = "field-note", "An input bundle restores tables, geometry and controls. A run bundle also restores completed results for plotting and mapping without rerunning.")
            )
          },
          downloadButton("downloadInputBundle", "Download input bundle (.rds)"),
          tags$hr(),
          fileInput("Input_cellinfo", "Catchment properties"),
          tags$p(class = "field-note", "Cellinfo: WS_ID, Latitude, Longitude, Elev_m, Area_m2 and land-cover ratios."),
          fileInput("Input_climate", "Monthly climate"),
          tags$p(class = "field-note", "WS_ID, Year, Month, Ppt_mm and Tavg_C."),
          fileInput("Input_LAI", "Monthly LAI"),
          tags$p(class = "field-note", "WS_ID, Year, Month and LAI by land cover."),
          fileInput("Input_soilinfo", "Soil parameters"),
          tags$p(class = "field-note", "WS_ID and SAC-SMA parameters."),
          fileInput("Input_Impinfo", "Impervious cover"),
          tags$p(class = "field-note", "WS_ID and impervious ratio by land cover."),
          tags$h4("Optional: PET input"),
          fileInput("Input_PETinfo", "PET by land cover"),
          tags$p(class = "field-note", "Include WS_ID with PET by land cover."),
          tags$p(class = "section-note", "Outputs represent water yield before water-use withdrawals; water stress is not calculated.")
        ),

        mainPanel(
          class = "results-panel",
          div(
            class = "content-card",
            tags$h3("Input Health"),
            tags$p(class = "section-note", "Application-grade readiness, file inventory, and data quality checks."),
            uiOutput("inputReadinessBanner"),
            uiOutput("inputSummaryKpis"),
            plotlyOutput("inputCoveragePlot", height = "180px"),
            tags$h4("File Inventory"),
            div(class = "table-wrap", DT::DTOutput("inputFileInventoryTable")),
            tags$h4("Data Quality Checks"),
            div(class = "table-wrap", DT::DTOutput("inputQualityTable")),
            downloadButton("downloadInputQaReport", "Export Input QA Report"),
            tags$hr(),
            tags$details(
              tags$summary("View processing/read logs"),
              verbatimTextOutput("printreadinginfo"),
              verbatimTextOutput("printsummary")
            )
          )
        )
      )
    ),

    tabPanel(
      "Inspect inputs", value = "Plot input data",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Input explorer"),
            div(class = "plot-actions",
              actionButton("plotdata", "Update chart", class = "btn-primary"),
              actionButton("plotReset", "Reset filters")
            )
          ),
          tags$p(class = "section-note", "Compare forcing, vegetation and catchment properties."),
          if (!has_shinywidgets) {
            tags$div(class = "status-banner status-warning", "shinyWidgets is not installed. Fallback controls are active.")
          },
          div(
            class = "control-block",
            selectInput("daname2plot", "Dataset", choices = c("Climate", "LAI", "Cellinfo", "Soilinfo", "Impinfo", "PET")),
            conditionalPanel("input.daname2plot == 'Cellinfo'",
              selectInput("plotCellinfoType", "Cell information view",
                choices = c("Land-cover composition" = "pie", "Selected properties" = "properties"), selected = "pie")),
            f_picker_input(
              "plotWsPicker",
              "Watersheds",
              choices = NULL,
              selected = NULL,
              multiple = TRUE,
              options = list(`actions-box` = TRUE, `live-search` = TRUE, size = 10)
            ),
            tags$p(class = "field-note", "Select up to 12 watersheds, or up to 4 for faceted plots."),
            conditionalPanel("input.daname2plot != 'Cellinfo' || input.plotCellinfoType == 'properties'", f_picker_input(
              "plotVarPicker",
              "Variables",
              choices = NULL,
              selected = NULL,
              multiple = TRUE,
              options = list(`actions-box` = TRUE, `live-search` = TRUE, size = 10)
            )),
            selectInput(
              "plotPreset",
              "Plot preset",
              choices = c(
                "Climate quick view" = "climate_quick",
                "LAI by land cover" = "lai_lc",
                "PET trend" = "pet_trend",
                "Custom" = "custom"
              ),
              selected = "custom"
            ),
            f_switch_input("plotCompareToggle", "Compare with scenario preview", FALSE),
            div(
              style = "display:none;",
              textInput("plotWatershedID", "Watershed IDs (example: 1,2,3)", "1"),
              selectInput(
                "plotInputScenarioView",
                "Input scenario view",
                choices = c(
                  "Baseline only" = "baseline",
                  "Scenario only (current sliders)" = "scenario",
                  "Baseline + Scenario" = "compare"
                ),
                selected = "baseline"
              ),
              selectizeInput("plotvar", "LAI/PET variables", choices = NULL, multiple = TRUE)
            )
          ),
          div(
            class = "control-block",
            conditionalPanel(
              condition = "input.daname2plot == 'LAI' || input.daname2plot == 'PET'",
              selectInput("plotGroupBy", "Compare series by", choices = c("Land cover" = "landcover", "Watershed" = "watershed"), selected = "landcover")
            ),
            conditionalPanel("input.daname2plot != 'Cellinfo' || input.plotCellinfoType == 'properties'", selectInput(
              "plotwsidstyle", "Chart layout",
              choices = c("Separate panels" = "facet", "Colour" = "color", "Shape" = "shape", "Colour and shape" = "both"),
              selected = "color"
            )),
            conditionalPanel(
              condition = "input.daname2plot != 'Cellinfo' && input.plotwsidstyle != 'shape' && input.plotwsidstyle != 'both'",
              checkboxInput("plotShowPoints", "Show points", FALSE)
            ),
            conditionalPanel(
              condition = "input.daname2plot == 'Climate' || input.daname2plot == 'LAI' || input.daname2plot == 'PET'",
            sliderInput("plotyrrange", "Year range", 1970, 2020, value = c(2000, 2010)),
            checkboxInput("plotannualinput", "Aggregate to annual", FALSE),
            tags$details(
              class = "settings-section",
              tags$summary("Select months"),
              checkboxGroupInput("plotmonths", "Months", setNames(1:12, month.abb), selected = 1:12, inline = TRUE)
            )
            ),
            tags$details(
              class = "settings-section",
              tags$summary("Land-cover display names"),
              textInput("varnames", "Display names", value = NULL),
              tags$p(class = "field-note", "Optional comma-separated labels in variable order (all land-cover columns for the composition chart). Original class IDs remain in hover details.")
            )
          ),
          tags$p(class = "muted-note", "Scenario preview uses the current settings on the Simulation page.")
        ),

        mainPanel(
          class = "results-panel",
          bslib::navset_card_tab(
            id = "plotWorkspaceTabs",
            bslib::nav_panel(
              "Chart",
              div(
                class = "content-card input-chart-card",
                uiOutput("inputChartTitle"),
                tags$p(class = "chart-note", "Hover for values and class IDs. Click a legend entry to hide a series; double-click to isolate it. Export SVG from the chart toolbar."),
                div(class = "input-chart-scroll", plotlyOutput("Plotinput", height = "auto")),
                tags$details(
                  tags$summary("Debug details"),
                  verbatimTextOutput("printplottinginfo")
                )
              )
            ),
            bslib::nav_panel(
              "Summary",
              div(
                class = "content-card",
                uiOutput("plotInputContextCard"),
                div(class = "table-wrap", DT::DTOutput("plotInputSummaryTable"))
              )
            ),
            bslib::nav_panel(
              "Warnings / Notes",
              div(
                class = "content-card",
                div(class = "table-wrap", DT::DTOutput("plotInputWarningsTable"))
              )
            ),
            bslib::nav_panel(
              "Data Preview",
              div(
                class = "content-card",
                uiOutput("plotInputPreviewCard"),
                div(class = "table-wrap", DT::DTOutput("plotInputPreviewTable")),
                tags$details(
                  tags$summary("Watershed info"),
                  verbatimTextOutput("printWatershedinfo")
                )
              )
            )
          )
        )
      )
    ),

    ),
    tabPanel(
      "Simulation", value = "Run the simulation",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Simulation setup"),
            actionButton("runSimulation", "Run baseline", class = "btn-primary")
          ),
          tags$p(class = "muted-note", "Input readiness and run progress appear in Status."),
          tags$p(class = "section-note", "Choose a run mode, watershed and period."),
          f_mode_input(
            "simActionMode", "Run mode",
            choices = c("Baseline" = "baseline", "Scenario" = "scenario", "Compare" = "compare"),
            selected = "baseline"
          ),
          selectInput("carbonMode", "Outputs", choices = c("Water only" = "water", "Water + carbon" = "carbon"), selected = "water"),
          actionButton("openCarbonParameters", "Review carbon parameters"),
          textInput("StationID", "Outlet watershed ID", "0"),
          tags$p(class = "field-note", "Use 0 to include all watersheds."),
          dateRangeInput("dateSimulation", "Simulation period"),
          div(style = "display:none;", checkboxInput("scenarioEnable", "Enable scenario adjustments", FALSE)),
          conditionalPanel(
            condition = "input.simActionMode !== 'baseline'",
            selectInput(
              "scenarioScope", "Apply scenario to",
              choices = c("All simulated catchments" = "all", "Selected catchments" = "selected"),
              selected = "all"
            ),
            conditionalPanel(
              condition = "input.scenarioScope === 'selected'",
              selectizeInput("scenarioWsIds", "Scenario catchments", choices = NULL, multiple = TRUE,
                             options = list(placeholder = "Search and select catchment IDs"))
            ),
            tags$p(class = "field-note", "Only selected catchments receive scenario changes. The outlet ID still determines which catchments are simulated."),
            tags$details(
              class = "settings-section", open = "open",
              tags$summary("Climate and vegetation"),
              selectInput(
                "simQuickPreset", "Quick preset",
                choices = c("None" = "none", "Drought adaptation" = "drought", "Reforestation & restoration" = "reforest", "Urban expansion" = "urban"),
                selected = "none"
              ),
              selectInput(
                "scenarioPreset", "Scenario preset",
                choices = c("Custom", "Drought adaptation (hotter, drier, greener)",
                            "Reforestation & restoration", "Urban expansion"),
                selected = "Custom"
              ),
              sliderInput("scenarioTempDelta", "Temperature change (°C)", min = -5, max = 5, value = 0, step = 0.1),
              sliderInput("scenarioTempPct", "Temperature scaling (%)", min = -50, max = 50, value = 0, step = 1),
              sliderInput("scenarioPrcpPct", "Precipitation change (%)", min = -50, max = 50, value = 0, step = 1),
              sliderInput("scenarioLaiPct", "LAI change (%)", min = -50, max = 100, value = 0, step = 1),
              sliderInput("scenarioPETPct", "Uploaded PET change (%)", min = -50, max = 100, value = 0, step = 1),
              textInput("scenarioStartYear", "Start year for dynamic changes", value = ""),
              tags$p(class = "field-note", "Inclusive; leave blank to use the full simulation period.")
            ),
            tags$details(
              class = "settings-section",
              tags$summary("Land-cover changes"),
              sliderInput("scenarioImpPct", "Impervious change (%)", min = -80, max = 80, value = 0, step = 1),
              selectizeInput("scenarioFromLC", "Transfer area from", choices = NULL, multiple = FALSE),
              selectizeInput("scenarioToLC", "Transfer area to", choices = NULL, multiple = FALSE),
              sliderInput("scenarioLCShiftPct", "Area to transfer (%)", min = 0, max = 50, value = 0, step = 1),
              tags$p(class = "field-note", "Percentage of total watershed area.")
            ),
            tags$details(
              class = "settings-section",
              tags$summary("Soil parameters"),
              f_switch_input("scenarioSoilEnable", "Scale soil parameters", FALSE),
              tags$p(class = "field-note", "Percentage changes multiply the SAC-SMA soil parameters."),
              numericInput("scenarioSoil_uztwm_pct", "UZTWM change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_uzfwm_pct", "UZFWM change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_uzk_pct", "UZK change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_zperc_pct", "ZPERC change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_rexp_pct", "REXP change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_lztwm_pct", "LZTWM change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_lzfsm_pct", "LZFSM change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_lzfpm_pct", "LZFPM change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_lzsk_pct", "LZSK change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_lzpk_pct", "LZPK change (%)", value = 0, step = 1),
              numericInput("scenarioSoil_pfree_pct", "PFREE change (%)", value = 0, step = 1)
            )
          ),
          tags$details(
            class = "settings-section",
            tags$summary("Model options"),
            checkboxInput("Input_RunStep", "Use daily time steps", FALSE),
            tags$p(class = "field-note", "Converts monthly forcing to daily values during simulation."),
            checkboxInput("Input_RunPET", "Use uploaded PET", FALSE),
            numericInput("Input_pet_adj", "Dec–Feb ET cap multiplier", value = 1, min = 0, step = 0.05),
            f_switch_input("simShowAdvanced", "Routing and model files", FALSE),
            conditionalPanel(
              condition = "input.simShowAdvanced === true",
              fileInput("Input_routpar", "Flow routing file", multiple = FALSE, accept = "csv"),
              tags$p(class = "field-note", "Optional CSV with FROM and TO WS_ID links, one row per FROM. Use TO = 0 for a catchment that drains out of the domain."),
              selectInput("Input_routingmethod", "Routing method", choices = c("Area-weighted")),
              tags$p(class = "field-note", "Area-weighted aggregation has no channel travel-time routing. FROM/TO links select upstream catchments and accumulate mean volumes."),
              fileInput("Input_ETmodel", "ET model file (optional)", multiple = FALSE, accept = "csv")
            )
          )
        ),

        mainPanel(
          class = "results-panel",
          div(
            class = "results-toolbar",
            tags$h3("Simulation results"),
            div(class = "export-actions",
                downloadButton("downloadoutputData", "Export outputs"),
                downloadButton("downloadCurrentRunBundle", "Save run (.rds)"))
          ),
          bslib::navset_card_tab(
            id = "simWorkspaceTabs",
            bslib::nav_panel(
              "Status", value = "Run Status",
              div(
                class = "content-card",
                uiOutput("simReadinessBanner"),
                uiOutput("simRunContextCard"),
                uiOutput("simRunChecklist")
              )
            ),
            bslib::nav_panel(
              "Carbon parameters",
              div(class = "content-card",
                tags$h3("Carbon parameters"),
                tags$p(class = "section-note", "Select a row to review its mapping and carbon coefficients. Classes retain their input column IDs."),
                tags$p("Reference library: WaSSI user guide v1.2 — US land-cover classes."),
                tags$p(class = "field-note", "These are land-cover parameter classes, not IGBP codes. Mixed or unknown vegetation requires a reviewed mapping or custom coefficients."),
                uiOutput("carbonStatus"),
                div(class = "table-wrap", DT::DTOutput("carbonMappingTable")),
                uiOutput("carbonEditor"),
                div(class = "export-actions", downloadButton("downloadCarbonMapping", "Export crosswalk")),
                tags$details(class = "settings-section",
                  tags$summary("Import a coefficient crosswalk"),
                  fileInput("Input_WUEmodel", "Carbon coefficients (.csv)", accept = ".csv"),
                  tags$p(class = "field-note", "Required: LC_ID, WUE, RECO_Intercept, RECO_Slope. Use exact input column IDs, e.g. Lc_1; optional LC_Name, Source and Mapping_note. Imported rows require confirmation.")
                ),
                tags$p(class = "muted-note", "WUE: g C m⁻² per mm AET; respiration intercept: g C m⁻² month⁻¹; slope: dimensionless. NEE = RECO − GEP; negative values indicate net uptake."),
                tags$a("Coefficient source: WaSSI user guide, Table 2", href = "https://research.fs.usda.gov/sites/default/files/2023-02/srs-wassiuserguide_v1_2.pdf#page=53", target = "_blank", rel = "noopener noreferrer")
              )
            ),
            bslib::nav_panel(
              "Plots", value = "Station Plot",
              div(
                class = "content-card",
                div(class = "panel-action-header chart-action-header",
                  tags$h3("Catchment time series"),
                  actionButton("plotsimOut", "Update chart", class = "btn-primary")
                ),
                dateRangeInput("plotSimDaterange", "Plot date range"),
                checkboxGroupInput(
                  "plotvars",
                  "Variables",
                  c(
                    "Precipitation" = "P",
                    "Potential ET" = "PET",
                    "Hamon PET" = "PET_hamon",
                    "Evapotranspiration" = "ET",
                    "Total flow" = "Q_total",
                    "Base flow" = "Q_baseflow",
                    "Interflow" = "Q_interflow",
                    "Surface flow" = "Q_surfaceflow",
                    "Gross ecosystem productivity" = "GEP",
                    "Upper soil storage" = "UPPER_stack",
                    "Lower soil storage" = "LOWER_stack"
                  ),
                  selected = "Q_total",
                  inline = TRUE
                ),
                tags$p(class = "field-note", "Upper storage: UZTWC + UZFWC. Lower storage: LZTWC + LZFPC + LZFSC."),
                selectInput("plotScaleOutput", "Time scale", choices = c("Monthly", "Annual", "Monthly average")),
                tags$p(class = "field-note", "At the annual scale, fluxes are totals and soil storage is a mean. Hover for values; export SVG from the chart toolbar."),
                div(class = "input-chart-scroll", plotlyOutput("SimOutplot", height = "auto")),
                div(class = "table-wrap", DT::DTOutput("simPlotSummaryTable")),
                tags$details(
                  tags$summary("Debug details"),
                  verbatimTextOutput("printsimplotinfo")
                )
              )
            ),
            bslib::nav_panel(
              "Events", value = "Run Events",
              div(
                class = "content-card",
                div(class = "table-wrap", DT::DTOutput("simRunEventsTable")),
                tags$details(
                  tags$summary("Raw simulation log"),
                  verbatimTextOutput("printsimulatinginfo")
                )
              )
            ),
            bslib::nav_panel(
              "Comparison", value = "Scenario Diff",
              div(
                class = "content-card",
                tags$p(class = "section-note", "Use compare mode to overlay scenario and baseline where coverage overlaps."),
                uiOutput("simScenarioDiffCard"),
                div(class = "input-chart-scroll", plotlyOutput("simScenarioDiffPlot", height = "auto"))
              )
            )
          )
        )
      )
    ),

    navbarMenu(
      "Evaluation",
    tabPanel(
      "Validation",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Validation"),
            actionButton("plotvalresult", "Run validation", class = "btn-primary")
          ),
          fileInput("Input_Qobs", "Observation file", multiple = FALSE, accept = "csv"),
          tags$p(class = "field-note", "CSV: Date or Year/Month[/Day]; Q_obs_mm, Q or Q_obs. Q_obs_m3s requires station area."),
          selectInput("unit_obs", "Observation flow unit", choices = c("mm", "m3/s")),
          textInput("Input_StationArea_val", value = NULL, "Station area (m²)"),
          tags$p(class = "field-note", "Required to convert observed flow from m³/s to mm."),
          selectInput("plotValScale", "Validation plot scale", choices = c("Monthly", "Annual"), selected = "Monthly"),
          conditionalPanel(
            condition = "input.plotValScale == 'Annual'",
            selectInput(
              "plotValYearType",
              "Annual year type",
              choices = c("Calendar Year", "Water Year (Jul-Jun)"),
              selected = "Calendar Year"
            )
          ),
          radioButtons("plotValStyle", "Validation plot type", choices = c("Time series", "Scatter"), selected = "Time series", inline = TRUE),
          tags$details(
            tags$summary("Validation log"),
            verbatimTextOutput("printplotvalinfo")
          )
        ),

        mainPanel(
          class = "results-panel",
          bslib::navset_card_tab(
            id = "validationWorkspaceTabs",
            bslib::nav_panel(
              "Validation Plot",
              div(
                class = "content-card",
                plotlyOutput("outvalplot", width = "auto", height = "700px")
              )
            ),
            bslib::nav_panel(
              "Flow + Climate + Soil",
              div(
                class = "content-card",
                uiOutput("outValCompareLink"),
                plotlyOutput("outValComparePlot", width = "auto", height = "860px")
              )
            )
          )
        )
      )
    ),

    tabPanel(
      "Calibration",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Calibration"),
            actionButton("plotCalResult", "Run calibration", class = "btn-primary")
          ),
          tags$p(class = "section-note", "Fits the hydromad Sacramento component. Supply continuous monthly precipitation/PET, including real warm-up months; Q may be missing. Full rWaSSI transfer and held-out validation must be checked separately."),
          radioButtons("calDataSource", "Calibration data source",
                       choices = c("Upload calibration CSV" = "file", "Use latest validation result" = "validation"),
                       selected = "file"),
          conditionalPanel("input.calDataSource === 'file'",
            fileInput("Input_CalObs", "Calibration file", multiple = FALSE, accept = "csv"),
            tags$p(class = "field-note", "CSV: Prcp_mm or Rainfall_mm, PET_mm, and Q_obs_mm or Q_obs_m3s."),
            selectInput("unit_CalObs", "Observed Q unit", choices = c("mm", "m3/s")),
            textInput("Input_StationArea", value = NULL, "Station area (m²)"),
            tags$p(class = "field-note", "Required to convert observed flow from m³/s to mm.")
          ),
          conditionalPanel("input.calDataSource === 'validation'", uiOutput("calValidationSourceStatus")),
          textInput("Input_Stationname", value = "StationName", "Station name"),
          textInput("Input_warmup", value = 12, "Warm-up period (months)"),
          dateRangeInput("plotCalDaterange", "Calibration date range"),
          checkboxInput("Input_validate", "Run validation period", FALSE),
          dateRangeInput("plotValDaterange", "Validation date range"),
          selectInput(
            "calFitMethod",
            "Calibration method",
            choices = c(
              "SCE-UA -> Optim refine" = "sce_optim",
              "fitByOptim" = "fitByOptim",
              "fitBySampling" = "fitBySampling"
            ),
            selected = "sce_optim"
          ),
          selectInput(
            "calObjectiveMetric",
            "Objective metric",
            choices = c("KGE", "NSE", "RMSE", "PBIAS"),
            selected = "KGE"
          ),
          selectInput(
            "calSoilParamGroup",
            "Soil parameter group",
            choices = c("Quick", "Baseflow", "Full"),
            selected = "Full"
          ),
          selectizeInput("Input_CalWSID", "Calibration Soilinfo WS_ID", choices = NULL, multiple = FALSE),
          tags$fieldset(
            disabled = "disabled",
            tags$h5("ET calibration (placeholder only)"),
            checkboxInput("calEtPlaceholderEnable", "Enable ET parameter calibration", FALSE),
            textInput("calEtPlaceholderParams", "ET parameter fields", value = "Intercept,P_coef,PET_coef,LAI_coef")
          ),
          tags$p(class = "field-note", "ET controls are placeholder only and saved to run settings."),
          selectInput("plotCalScale", "Calibration plot scale", choices = c("Monthly", "Annual"), selected = "Monthly"),
          radioButtons("plotCalStyle", "Calibration plot type", choices = c("Time series", "Scatter"), selected = "Time series", inline = TRUE),
          if (public_mode) uiOutput("calibrationDownloadControl"),
          tags$details(
            tags$summary("Calibration log"),
            verbatimTextOutput("printcalplotresultinfo")
          )
        ),

        mainPanel(
          class = "results-panel",
          div(
            class = "content-card",
            tags$h3("Calibration Plot"),
            plotlyOutput("outCalplot", width = "auto", height = "700px")
          ),
          div(
            class = "content-card",
            tags$h3("Calibration Metrics Matrix"),
            div(class = "table-wrap", DT::DTOutput("calMetricsMatrixTable"))
          )
        )
      )
    ),

    tabPanel(
      "Sensitivity",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Sensitivity"),
            actionButton("runSensitivity", "Run sensitivity", class = "btn-primary")
          ),
          selectInput(
            "sensMode",
            "Sensitivity mode",
            choices = c(
              "Global screening (all WS_ID, sim-only)" = "global",
              "Site-specific (single WS_ID + observed flow)" = "site"
            ),
            selected = "global"
          ),
          selectInput("sensMethod", "Method", choices = c("Morris"), selected = "Morris"),
          dateRangeInput("sensDateRange", "Sensitivity date range"),
          numericInput("sensWarmupMonths", "Warm-up period (months)", value = 12, min = 1, step = 1),
          numericInput("sensTrajectories", "Morris trajectories", value = 4, min = 2, step = 1,
            max = if (public_mode) rwassi_public_limits()$max_morris_trajectories else NA),
          numericInput("sensLevels", "Morris levels", value = 4, min = 3, step = 1,
            max = if (public_mode) rwassi_public_limits()$max_morris_levels else NA),
          numericInput("sensSeed", "Random seed", value = 20260304, min = 1, step = 1),
          checkboxInput("sensAdvanced", "Advanced controls", FALSE),
          conditionalPanel(
            condition = "input.sensAdvanced",
            numericInput("sensGridJump", "Morris grid jump", value = 2, min = 1, step = 1)
          ),
          conditionalPanel(
            condition = "input.sensMode === 'site'",
            selectizeInput("Input_SensWSID", "Site WS_ID", choices = NULL, multiple = FALSE),
            fileInput("Input_SensObs", "Observed flow file", multiple = FALSE, accept = "csv"),
            tags$p(class = "field-note", "CSV: Date or Year/Month[/Day], and Q_obs_mm or Q_obs_m3s."),
            selectInput("unit_SensObs", "Observed Q unit", choices = c("mm", "m3/s"), selected = "mm"),
            textInput("Input_SensStationArea", value = NULL, "Station area (m2) for m3/s conversion")
          ),
          if (public_mode) uiOutput("sensitivityDownloadControl"),
          tags$details(
            tags$summary("Sensitivity log"),
            verbatimTextOutput("printsensitivityinfo")
          )
        ),
        mainPanel(
          class = "results-panel",
          div(
            class = "content-card",
            uiOutput("sensitivityStatusCard"),
            plotlyOutput("outSensitivityRanking", width = "auto", height = "420px")
          ),
          div(
            class = "content-card",
            tags$h3("Sensitivity Ranking"),
            div(class = "table-wrap", DT::DTOutput("outSensitivityRankTable"))
          ),
          div(
            class = "content-card",
            tags$h3("Sensitivity Metrics"),
            div(class = "table-wrap", DT::DTOutput("outSensitivityMetricTable"))
          ),
          div(
            class = "content-card",
            tags$h3("Sensitivity Diagnostics"),
            div(class = "table-wrap", DT::DTOutput("outSensitivityDiagTable"))
          )
        )
      )
    ),

    ),
    tabPanel(
      "Maps", value = "Result mapping",
      sidebarLayout(
        sidebarPanel(
          class = "setup-panel",
          div(class = "panel-action-header",
            tags$h3("Map setup"),
            actionButton("plotresultmap", "Update map", class = "btn-primary")
          ),
          tags$p(class = "section-note", "Choose the results and variable to map."),
          fileInput("Input_Watershed2", "Catchment boundaries", multiple = FALSE, accept = c(".geojson", ".json", ".gpkg", ".gml")),
          tags$p(class = "field-note", "Use boundaries already loaded in Inputs, or upload a GeoJSON, GPKG or GML file here."),
          selectInput(
            "mapDataMode",
            "Results to show",
            choices = c("Current run" = "current", "Scenario minus baseline" = "diff"),
            selected = "current"
          ),
          selectInput("mapvars", "Variable", choices = c(
            "Precipitation" = "P", "Temperature" = "T", "Evapotranspiration" = "ET",
            "Water yield" = "Q", "Leaf area index" = "LAI", "Water supply" = "Flow",
            "Accumulated water supply" = "AccFlow", "Gross ecosystem productivity" = "GEP"
          )),
          tags$details(
            class = "settings-section",
            tags$summary("Map settings"),
            selectInput("mapbrkmethod", "Group values by", choices = c(
              "Equal intervals" = "equal", "Quantiles" = "quantile", "Natural breaks (Fisher–Jenks)" = "fisher-jenks",
              "q6" = "q6", "Geometric intervals" = "geom", "Arithmetic intervals" = "arith"
            )),
            numericInput("mapBins", "Number of colour groups", value = 6, min = 3, max = 12, step = 1),
            selectInput(
              "mapPalette", "Colours",
              choices = c("Automatic" = "auto", "Blue–teal" = "blue_teal", "Earth" = "earth", "Viridis" = "viridis", "Spectral" = "spectral"),
              selected = "auto"
            ),
            selectInput("mapLegendOrder", "Legend order",
              choices = c("Low to high" = "ascending", "High to low" = "descending"), selected = "ascending"),
            sliderInput("mapOpacity", "Fill opacity", min = 0.2, max = 1.0, value = 0.8, step = 0.05),
            checkboxInput("mapShowLabels", "Show catchment labels", TRUE),
            checkboxInput("mapShowBoundaries", "Show catchment outlines", TRUE)
          ),
          downloadButton("downloadMapPack", "Export map"),
          tags$details(
            class = "settings-section",
            tags$summary("Map log"),
            verbatimTextOutput("printplotresultinfo")
          )
        ),

        mainPanel(
          class = "results-panel",
          div(
            class = "content-card",
            tags$h3("Catchment map"),
            uiOutput("mapReadinessBanner"),
            uiOutput("mapVariableSummary"),
            leafletOutput("outresultmap", width = "auto", height = "600px"),
            tags$details(
              class = "settings-section",
              tags$summary("Summary charts"),
              plotlyOutput("outresulthist", height = "280px"),
              selectizeInput("lcnames", "Land covers to compare", choices = NULL, selected = NULL, multiple = TRUE),
              plotlyOutput("outresultboxbar", width = "auto", height = "420px")
            )
          ),
          div(
            class = "content-card",
            tags$details(
              class = "settings-section",
              tags$summary("Map data and legend"),
              tags$h4("Legend groups"),
              div(class = "table-wrap", DT::DTOutput("mapClassTable")),
              tags$h4("Catchment values"),
              div(class = "table-wrap", DT::DTOutput("outMapDataTable"))
            )
          )
        )
      )
    ),

    rwassi_services_ui("water_services", allow_reference_upload = !public_mode),

    tabPanel(
      "Help",
      fluidRow(
        column(
          12,
          div(class = "about-layout",
            div(
              class = "content-card",
              tags$h3("How to Use This App"),
              tags$p(class = "section-note",
                "These are rWaSSI's data-preparation, experimentation and analysis workflows around the inherited WaSSI model foundation.",
                "Calibration, sensitivity analysis and spatial processing use established methods and source libraries; the workflow integration is developed in rWaSSI."),
              tags$ol(
                class = "help-list",
                tags$li("Prepare or upload watershed and raster inputs under 'Inputs → Prepare rasters', then process them."),
                tags$li("Alternatively, upload model-ready CSV tables under 'Inputs → Upload tables'."),
                tags$li("Inspect data quality and time ranges in 'Inputs → Inspect inputs'."),
                tags$li("Run simulations in 'Simulation' and export outputs."),
                tags$li("Use 'Validation' for observed-vs-simulated checks and the interactive Flow + Climate + Soil comparison."),
                tags$li("Use 'Calibration' to configure method/metric/soil parameter group and review the calibration metrics matrix."),
                tags$li("Use 'Sensitivity' to run Morris screening in global (all WS_ID) or site-specific mode."),
                tags$li("Use 'Maps' to view simulation outputs or scenario differences. Adjust colours and grouping under 'Map settings'."),
                tags$li("Use 'Ecosystem services' to explore completed-run indicators for a single catchment or upstream domain; these are supporting indicators, not final service accounts."),
                tags$li("Save input and completed-run bundles to retain settings, boundaries, routing and results for reuse.")
              ),
              tags$hr(),
              tags$h4("Evaluation Outputs"),
              tags$ul(
                class = "help-list",
                tags$li("Validation artifacts are saved in run folders under runtime_outputs/validation/<date>/run_<timestamp>."),
                tags$li("Calibration artifacts are saved in run folders under runtime_outputs/calibration/<date>/run_<timestamp>."),
                tags$li("Sensitivity artifacts are saved in run folders under runtime_outputs/sensitivity/<date>/run_<timestamp>.")
              ),
              tags$hr(),
              tags$h4("Input quality checklist"),
              tags$ul(
                class = "help-list",
                tags$li("Use consistent CRS and resolution across raster layers when possible."),
                tags$li("Ensure WS_ID is consistent across all tabular inputs."),
                tags$li("Confirm climate and LAI date ranges fully cover the simulation period."),
                tags$li("For flow in m3/s, provide station area (m2) to enable conversion to depth units.")
              ),
              tags$hr(),
              tags$p(
                "WaSSI model-theory references; consult the rWaSSI README and release notes for the application and added workflows:",
                tags$a("WaSSI website", href = "https://wassiweb.fs.usda.gov/about/", target = "_blank"),
                "|",
                tags$a("WaSSI user guide report (USFS)", href = "https://research.fs.usda.gov/srs/understory/wassi-ecosystem-services-model-user-guide", target = "_blank")
              )
            ),
            div(class = "about-sidebar",
              tags$img(src = "rwassi_logo_banner.svg?v=4", class = "hero-banner about-banner", alt = "rWaSSI catchment modelling and analysis platform")
            )
          )
        )
      )
    )
)
