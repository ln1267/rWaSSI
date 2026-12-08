# Sourced inside the Shiny server: all crosswalk and editor state is session-local.
carbon_mapping <- reactiveVal(rwassi_carbon_template(character()))
carbon_selected <- reactiveVal("")
carbon_mode <- reactiveVal("water")

f_carbon_lc <- reactive({
  input_health_version()
  if (is.data.frame(data_input$LAI)) rwassi_lc_names(data_input) else character()
})

observeEvent(f_carbon_lc(), {
  lc <- f_carbon_lc()
  old <- carbon_mapping()
  if (identical(old$LC_ID, lc)) return()
  fresh <- rwassi_carbon_template(lc)
  common <- intersect(lc, old$LC_ID)
  if (length(common)) fresh[match(common, lc), ] <- old[match(common, old$LC_ID), ]
  fresh$Confirmed <- FALSE
  carbon_mapping(fresh)
  carbon_selected("")
}, ignoreNULL = FALSE)

# Replacing the land-cover time series requires a fresh review even if IDs repeat.
observeEvent(input$Input_LAI, {
  x <- carbon_mapping()
  x$Confirmed <- rep(FALSE, nrow(x))
  carbon_mapping(x)
}, ignoreInit = TRUE)

observeEvent(input$carbonMode, { carbon_mode(input$carbonMode) })
observeEvent(input$openCarbonParameters, {
  bslib::nav_select("simWorkspaceTabs", "Carbon parameters", session = session)
})

observeEvent(input$carbonMappingTable_rows_selected, {
  i <- input$carbonMappingTable_rows_selected
  if (length(i) == 1 && i >= 1 && i <= nrow(carbon_mapping())) carbon_selected(carbon_mapping()$LC_ID[i])
})

output$carbonMappingTable <- DT::renderDT({
  x <- carbon_mapping()
  if (!nrow(x)) return(DT::datatable(data.frame(Status = "Load LAI and other input tables to detect land-cover classes."), rownames = FALSE, options = list(dom = "t")))
  x$Review <- ifelse(x$Confirmed, "Confirmed", ifelse(nzchar(x$Parameter_class), "Review needed", "Unmapped"))
  shown <- x[, c("LC_ID", "LC_Name", "Parameter_class", "WUE", "Review")]
  names(shown) <- c("Input column", "Your class", "Parameter class", "WUE", "Review")
  selected <- match(carbon_selected(), x$LC_ID)
  if (is.na(selected)) selected <- NULL
  DT::datatable(shown, rownames = FALSE, selection = list(mode = "single", selected = selected),
                options = list(dom = "t", paging = FALSE, scrollX = TRUE, ordering = FALSE)) |>
    DT::formatRound(columns = "WUE", digits = 2)
}, server = FALSE)

output$carbonEditor <- renderUI({
  x <- carbon_mapping(); i <- match(carbon_selected(), x$LC_ID)
  if (is.na(i)) return(tags$p(class = "muted-note", "Select a class in the table to review or edit its coefficients."))
  r <- x[i, ]; lib <- rwassi_carbon_library()
  div(class = "carbon-editor",
    tags$h4(paste("Review", r$LC_ID)),
    tags$p(class = "field-note", "Confirm class to apply edits. Unconfirmed changes block water + carbon runs."),
    textInput("carbonClassName", "Your class name", r$LC_Name),
    selectInput("carbonParameterClass", "Parameter class", choices = c("Choose a class" = "", lib$Parameter_class, "Custom"), selected = r$Parameter_class),
    uiOutput("carbonDefaultValues"),
    conditionalPanel("input.carbonParameterClass === 'Custom'",
      div(class = "carbon-coefficients",
        numericInput("carbonWue", "WUE (g C m⁻² per mm AET)", value = r$WUE, min = 0, step = .01),
        numericInput("carbonRecoIntercept", "Respiration intercept (g C m⁻² month⁻¹)", value = r$RECO_Intercept, step = .1),
        numericInput("carbonRecoSlope", "Respiration slope", value = r$RECO_Slope, step = .01)
      ),
      textInput("carbonSource", "Coefficient source", r$Source)
    ),
    textAreaInput("carbonMappingNote", "Mapping note", r$Mapping_note, rows = 2, width = "100%"),
    actionButton("confirmCarbonClass", "Confirm class", class = "btn-primary")
  )
})

output$carbonDefaultValues <- renderUI({
  key <- input$carbonParameterClass
  lib <- rwassi_carbon_library(); i <- match(key, lib$Parameter_class)
  if (length(i) != 1 || is.na(i)) return(NULL)
  r <- lib[i, ]
  tagList(
    div(class = "carbon-coefficients",
      div(tags$strong("WUE"), tags$p(r$WUE)),
      div(tags$strong("Respiration intercept"), tags$p(r$RECO_Intercept)),
      div(tags$strong("Respiration slope"), tags$p(r$RECO_Slope))
    ),
    tags$p(class = "muted-note", r$Source)
  )
})

# Resolve the editor without changing the confirmed table.
f_carbon_draft <- function() {
  m <- carbon_mapping(); i <- match(carbon_selected(), m$LC_ID)
  if (is.na(i) || is.null(input$carbonParameterClass)) return(NULL)
  r <- m[i, ]; key <- input$carbonParameterClass
  if (!nzchar(key)) stop("Choose a carbon parameter class.")
  r$Parameter_class <- key
  r$LC_Name <- trimws(input$carbonClassName)
  r$Mapping_note <- if (is.null(input$carbonMappingNote)) "" else input$carbonMappingNote
  if (!nzchar(r$LC_Name)) stop("Enter a land-cover class name.")
  if (identical(key, "Custom")) {
    vals <- lapply(c("carbonWue", "carbonRecoIntercept", "carbonRecoSlope"), function(id) input[[id]])
    if (any(lengths(vals) != 1)) stop("Enter all three carbon coefficients.")
    r[, c("WUE", "RECO_Intercept", "RECO_Slope")] <- vals
    r$Source <- trimws(if (is.null(input$carbonSource)) "" else input$carbonSource)
  } else {
    lib <- rwassi_carbon_library(); j <- match(key, lib$Parameter_class)
    if (is.na(j)) stop("Unknown carbon parameter class.")
    cols <- c("WUE", "RECO_Intercept", "RECO_Slope", "Source")
    r[, cols] <- lib[j, cols]
  }
  r$Confirmed <- TRUE
  rwassi_carbon_resolve(r, r$LC_ID, require_confirmed = TRUE)
}

f_carbon_issue <- function() {
  if (!identical(carbon_mode(), "carbon")) return(NULL)
  tryCatch({
    if (!length(f_carbon_lc())) stop("Load input tables before setting carbon parameters.")
    if (!all(carbon_mapping()$Confirmed)) stop("Review and confirm every carbon class before running.")
    rwassi_carbon_resolve(carbon_mapping(), f_carbon_lc(), require_confirmed = TRUE)
    draft <- f_carbon_draft()
    if (!is.null(draft)) {
      stored <- carbon_mapping()[match(draft$LC_ID, carbon_mapping()$LC_ID), , drop = FALSE]
      rownames(stored) <- NULL
      if (!isTRUE(all.equal(draft, stored, check.attributes = FALSE))) stop("Confirm the edited carbon class before running.")
    }
    NULL
  }, error = function(e) rwassi_error_text(e))
}

observeEvent(input$confirmCarbonClass, {
  f_safe_event("simulating", "Confirm carbon class", {
    r <- f_carbon_draft()
    if (is.null(r)) stop("Select a carbon class first.")
    m <- carbon_mapping(); m[match(r$LC_ID, m$LC_ID), ] <- r
    carbon_mapping(m)
    showNotification(paste("Confirmed", r$LC_ID), type = "message")
  })
})

output$carbonStatus <- renderUI({
  x <- carbon_mapping()
  message <- if (!nrow(x)) "Load model input tables to detect land-cover classes." else
    paste0(sum(!nzchar(x$Parameter_class)), " unmapped · ", sum(x$Confirmed), "/", nrow(x), " confirmed")
  issue <- f_carbon_issue()
  div(class = paste("status-banner", if (is.null(issue)) "status-ready" else "status-warning"),
      tags$strong(if (identical(carbon_mode(), "carbon")) "Water + carbon" else "Water only"),
      tags$div(message),
      tags$div(if (identical(carbon_mode(), "water")) "Carbon outputs are excluded. Mappings are retained for later use." else if (!is.null(issue)) issue else "Carbon parameters are ready.")
  )
})

observeEvent(input$Input_WUEmodel, {
  f_safe_event("simulating", "Import carbon coefficients", {
    lc <- f_carbon_lc()
    if (!length(lc)) stop("Load the input tables before importing carbon coefficients.")
    x <- read.csv(rwassi_uploaded_path(input$Input_WUEmodel), check.names = FALSE, stringsAsFactors = FALSE)
    carbon_mapping(rwassi_carbon_import(x, lc, input$Input_WUEmodel$name))
    carbon_selected("")
    bslib::nav_select("simWorkspaceTabs", "Carbon parameters", session = session)
    showNotification("Imported coefficients. Review each row, then select Water + carbon to use them.", duration = 10)
  })
})

output$downloadCarbonMapping <- downloadHandler(
  filename = function() "Carbon_crosswalk.csv",
  content = function(file) write.csv(carbon_mapping(), file, row.names = FALSE, na = "")
)
