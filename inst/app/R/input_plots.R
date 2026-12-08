# Build input charts from a filtered copy, without changing loaded model inputs.
rwassi_input_plot_data <- function(df, dataset, variables, annual = FALSE) {
  variables <- intersect(variables, names(df))
  variables <- variables[vapply(df[variables], is.numeric, logical(1))]
  if (!length(variables)) stop("Select at least one numeric variable.")
  temporal <- dataset %in% c("Climate", "LAI", "PET")
  keys <- c("ScenarioType", "WS_ID", if (temporal) c("Year", "Month"))
  d <- tidyr::pivot_longer(df[, c(keys, variables), drop = FALSE],
                           cols = dplyr::all_of(variables), names_to = "Variable", values_to = "Value")
  d$WS_ID <- factor(as.character(d$WS_ID), levels = unique(as.character(d$WS_ID)))
  d$Variable <- factor(d$Variable, levels = variables)
  if (temporal && annual) {
    d <- dplyr::summarise(dplyr::group_by(d, ScenarioType, WS_ID, Variable, Year),
      n_months = dplyr::n_distinct(Month),
      Value = if (dataset == "PET" || as.character(dplyr::first(Variable)) == "Ppt_mm") sum(Value) else mean(Value),
      .groups = "drop")
    d$X <- d$Year
  } else if (temporal) {
    d$X <- as.Date(sprintf("%04d-%02d-01", d$Year, d$Month), format = "%Y-%m-%d")
  } else d$X <- d$WS_ID
  d <- d[order(d$ScenarioType, d$WS_ID, d$Variable, d$X), ]
  d$Series <- interaction(d$WS_ID, d$ScenarioType, d$Variable, drop = TRUE)
  d
}

# Shared screen/export styling for input, simulation and evaluation charts.
rwassi_plot_theme <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Arial") +
    ggplot2::theme(
      text = ggplot2::element_text(colour = "#243746"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E5EBEF", linewidth = .35),
      axis.title = ggplot2::element_text(size = base_size, margin = ggplot2::margin(t = 8, r = 8)),
      axis.text = ggplot2::element_text(colour = "#526575"),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      panel.spacing = grid::unit(1.3, "lines"),
      legend.position = "bottom", legend.title = ggplot2::element_text(face = "bold"),
      plot.title = ggplot2::element_text(face = "bold", hjust = 0),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA))
}

rwassi_landcover_labels <- function(ids, labels = ids) {
  labels <- setNames(labels, ids)
  encoded <- grepl("^(IGBP_[0-9]+_|Source_)", ids) & labels == ids
  labels[encoded] <- gsub("_", " ", sub("^(IGBP_[0-9]+_|Source_)", "", ids[encoded]))
  labels[encoded] <- paste0(toupper(substr(labels[encoded], 1, 1)), substr(labels[encoded], 2, nchar(labels[encoded])))
  repeated <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
  labels[repeated] <- paste0(labels[repeated], " [", ids[repeated], "]")
  labels
}

# Each catchment/source has its own composition; never average catchment fractions.
rwassi_cellinfo_pie <- function(df, variables, labels = variables) {
  if (!length(variables)) stop("Cellinfo has no recognised land-cover fraction columns.")
  fractions <- as.matrix(df[, variables, drop = FALSE])
  if (!is.numeric(fractions) || any(!is.finite(fractions)) || any(fractions < 0) ||
      any(abs(rowSums(fractions) - 1) > 0.01)) {
    stop("Land-cover fractions must be finite, nonnegative and sum to 1 (within 0.01) for each watershed.")
  }
  if (anyDuplicated(df[, c("WS_ID", "ScenarioType")])) stop("Cellinfo needs one row per watershed and source.")
  labels <- rwassi_landcover_labels(variables, labels)
  colours <- grDevices::hcl.colors(length(variables), "Dark 3")
  columns <- min(2L, nrow(df))
  rows <- ceiling(nrow(df) / columns)
  height <- max(430, rows * 320 + 100)
  chart <- plotly::plot_ly(height = height)
  annotations <- list()
  for (i in seq_len(nrow(df))) {
    col <- (i - 1L) %% columns
    row <- (i - 1L) %/% columns
    x <- c(col / columns + .03, (col + 1) / columns - .03)
    y <- c(1 - (row + 1) / rows + .07 / rows, 1 - row / rows - .09 / rows)
    keep <- fractions[i, ] > 0
    caption <- paste0("WS_ID = ", df$WS_ID[i], " · ", df$ScenarioType[i])
    chart <- plotly::add_pie(chart, labels = unname(labels[keep]), values = fractions[i, keep],
      customdata = variables[keep], name = caption, domain = list(x = x, y = y),
      sort = FALSE, direction = "clockwise", textinfo = "percent", textposition = "inside",
      insidetextfont = list(color = "white", size = 12),
      marker = list(colors = colours[keep], line = list(color = "white", width = 1.5)),
      hovertemplate = paste0(caption, "<br>%{label} [%{customdata}]<br>%{percent}<br>Fraction: %{value:.4f}<extra></extra>"))
    annotations[[i]] <- list(x = mean(x), y = 1 - row / rows, text = caption,
      xref = "paper", yref = "paper", showarrow = FALSE, font = list(size = 13))
  }
  chart <- plotly::layout(chart, annotations = annotations, paper_bgcolor = "white",
    font = list(family = "Arial", color = "#243746"),
    margin = list(t = 35, b = 20, l = 15, r = 15),
    legend = list(title = list(text = "Land cover"), x = 1.02, y = 1),
    uniformtext = list(minsize = 10, mode = "hide"))
  plotly::config(chart, displaylogo = FALSE,
    toImageButtonOptions = list(format = "svg", filename = "rwassi_land_cover", height = height, width = 1100))
}

rwassi_input_chart <- function(d, dataset, annual = FALSE, style = "facet", labels = NULL,
                               group_by = "landcover", show_points = FALSE,
                               palette_levels = NULL) {
  temporal <- dataset %in% c("Climate", "LAI", "PET")
  vars <- levels(d$Variable)
  lab <- setNames(vars, vars)
  lab[names(lab) == "Ppt_mm"] <- if (annual) "Precipitation (mm / selected year)" else "Precipitation (mm/month)"
  lab[names(lab) == "Tavg_C"] <- "Temperature (°C)"
  if (dataset == "LAI") lab <- setNames(vars, vars)
  if (dataset == "PET") lab <- setNames(paste0(vars, " — PET (mm)"), vars)
  if (length(labels) == length(vars)) lab <- setNames(labels, vars)
  # Readable labels for self-describing columns; generic Lc IDs stay unchanged.
  if (dataset %in% c("LAI", "PET")) lab <- rwassi_landcover_labels(vars, unname(lab))
  landcover <- dataset %in% c("LAI", "PET") && group_by == "landcover" && style != "facet"
  d$LandCover <- factor(unname(lab[as.character(d$Variable)]), levels = unname(lab))
  # Keep land-cover colours stable. Use contrasting colours for selected watersheds:
  # distributing hues over every loaded watershed makes adjacent IDs nearly identical.
  series_levels <- if (landcover) vars else levels(d$WS_ID)
  palette_levels <- if (landcover) unique(c(palette_levels, series_levels)) else series_levels
  watershed_colours <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9",
                         "#332288", "#882255", "#44AA99", "#999933", "#AA4499", "#666666")
  palette <- setNames(if (landcover) grDevices::hcl.colors(length(palette_levels), "Dark 3") else
    rep(watershed_colours, length.out = length(palette_levels)), palette_levels)
  colours <- unname(palette[series_levels])
  colour_labels <- if (landcover) unname(lab) else series_levels
  compare_sources <- length(unique(d$ScenarioType)) > 1L
  d$hover <- paste0("Watershed: ", d$WS_ID, "<br>Source: ", d$ScenarioType,
                    "<br>", d$LandCover, " [", d$Variable, "]: ", rwassi_number_label(d$Value),
                    if (temporal) paste0("<br>", d$X) else "",
                    if (temporal && annual) paste0("<br>Months included: ", d$n_months) else "")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = X, y = Value, text = hover))
  if (temporal) {
    p <- p + ggplot2::aes(group = Series) +
      (if (landcover) ggplot2::aes(colour = LandCover) else ggplot2::aes(colour = WS_ID)) +
      ggplot2::geom_line(linewidth = .65, na.rm = FALSE) +
      ggplot2::scale_colour_manual(values = setNames(if (style == "shape") rep("#267487", length(colours)) else colours, colour_labels))
    if (compare_sources) p <- p + ggplot2::aes(linetype = ScenarioType) +
      ggplot2::scale_linetype_manual(values = c(Baseline = "solid", Scenario = "dashed"))
    if (show_points || style %in% c("shape", "both")) p <- p + ggplot2::geom_point(size = 1.8, na.rm = FALSE)
    if (style %in% c("shape", "both")) p <- p +
      (if (landcover) ggplot2::aes(shape = LandCover) else ggplot2::aes(shape = WS_ID)) +
      ggplot2::scale_shape_manual(values = setNames(rep(c(16, 17, 15, 18, 3, 4, 8, 0, 1, 2, 5, 6, 7), length.out = length(palette_levels))[match(series_levels, palette_levels)], colour_labels))
    p <- p + if (annual) ggplot2::scale_x_continuous(breaks = function(x) unique(round(pretty(x, n = 6)))) else ggplot2::scale_x_date(date_labels = "%Y-%m", breaks = scales::breaks_pretty(n = 6))
  } else p <- p + ggplot2::geom_col(ggplot2::aes(fill = ScenarioType), position = "dodge", width = .65) +
    ggplot2::scale_fill_manual(values = c(Baseline = "#267487", Scenario = "#D17A38"))
  if (landcover) {
    p <- p + ggplot2::facet_wrap(~WS_ID, ncol = if (nlevels(d$WS_ID) > 1) 2 else 1)
  } else if (temporal && style == "facet") {
    p <- p + ggplot2::facet_grid(Variable ~ WS_ID, scales = if (dataset == "LAI") "fixed" else "free_y", labeller = ggplot2::labeller(Variable = lab))
  } else p <- p + ggplot2::facet_wrap(~Variable, scales = "free_y", ncol = 1, labeller = ggplot2::labeller(Variable = lab))
  p <- p + ggplot2::scale_y_continuous(labels = rwassi_number_label) + rwassi_plot_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 0, hjust = .5)) +
    ggplot2::labs(x = if (temporal) if (annual) "Year" else "Date" else "Watershed",
                  y = if (dataset == "LAI") "Leaf area index (m²/m²)" else if (landcover) if (annual) "PET (mm / selected year)" else "PET (mm/month)" else NULL)
  legend_label <- if (landcover) "Land cover" else "Watershed"
  if (dataset == "LAI") p <- p + ggplot2::expand_limits(y = 0)
  p <- p + if (temporal) ggplot2::labs(colour = legend_label) else ggplot2::labs(fill = "Source")
  if (temporal && compare_sources) p <- p + ggplot2::labs(linetype = "Source")
  if (temporal && style %in% c("shape", "both")) p <- p + ggplot2::labs(shape = legend_label)
  rows <- if (landcover) ceiling(nlevels(d$WS_ID) / 2) else length(vars)
  legend_count <- if (temporal) length(series_levels) * length(unique(d$ScenarioType)) else length(unique(d$ScenarioType))
  side_legend <- legend_count > 6L
  chart <- plotly::ggplotly(p, tooltip = "text", height = max(450, 280 * rows + 120, if (side_legend) 20 * legend_count + 120 else 0))
  chart <- plotly::plotly_build(chart)
  # Plotly combines mapped aesthetics into tuple labels; keep the legend readable.
  for (i in seq_along(chart$x$data)) {
    name <- chart$x$data[[i]]$name
    if (!is.null(name) && grepl("^\\(.*,(Baseline|Scenario)\\)$", name)) {
      chart$x$data[[i]]$name <- sub("^\\((.*),(Baseline|Scenario)\\)$", "\\1 · \\2", name)
    }
  }
  chart <- plotly::layout(chart, font = list(family = "Arial, sans-serif", size = 12, color = "#243746"),
    paper_bgcolor = "white", plot_bgcolor = "white",
    margin = list(t = 35, b = if (side_legend) 65 else 110, l = 75, r = if (side_legend) 220 else 30),
    legend = list(orientation = if (side_legend) "v" else "h", x = if (side_legend) 1.02 else 0, y = if (side_legend) 1 else -.18,
      title = list(text = if (compare_sources) paste(legend_label, "· source") else legend_label)), hovermode = "closest")
  plotly::config(chart, displaylogo = FALSE, toImageButtonOptions = list(format = "svg", filename = paste0("rWaSSI_", dataset)))
}

# Station results use separate panels so carbon, fluxes and storage keep their units.
rwassi_simulation_chart <- function(d, storage, time_scale = "Monthly", difference = FALSE) {
  x_col <- switch(time_scale, Annual = "Year", `Monthly average` = "Month", "Date")
  variables <- unique(c(as.character(d$Variable), as.character(storage$Variable)))
  unit <- ifelse(grepl("storage|stack|^[UL]Z", variables, ignore.case = TRUE), "mm",
    ifelse(variables == "Gross ecosystem productivity", if (time_scale == "Annual") "g C/m²/year" else "g C/m²/month",
      if (time_scale == "Annual") "mm/year" else "mm/month"))
  labels <- setNames(paste0(variables, " (", unit, ")"), variables)
  runs <- unique(c(as.character(d$Run), as.character(storage$Run)))
  run_colours <- setNames(rep(c("#0072B2", "#D55E00"), length.out = length(runs)), runs)
  # Keep baseline first even when rows arrive in a different order.
  if ("Baseline" %in% runs) {
    runs <- c("Baseline", setdiff(runs, "Baseline"))
    run_colours <- setNames(rep(c("#0072B2", "#D55E00"), length.out = length(runs)), runs)
  }
  p <- ggplot2::ggplot(mapping = ggplot2::aes(text = hover))
  if (nrow(storage)) {
    layers <- c("LZFSC", "LZFPC", "LZTWC", "UZFWC", "UZTWC")
    storage$Variable <- factor(storage$Variable, levels = variables)
    storage$Run <- factor(storage$Run, levels = runs)
    storage$hover <- paste0(storage$Run, "<br>", storage$Layer, ": ", rwassi_number_label(storage$ymax - storage$ymin), " mm<br>", storage[[x_col]])
    for (layer in layers) p <- p + ggplot2::geom_ribbon(
      data = storage[storage$Layer == layer, ],
      ggplot2::aes(x = .data[[x_col]], ymin = ymin, ymax = ymax, fill = Layer, group = Run), alpha = .75)
    p <- p + ggplot2::scale_fill_manual(values = setNames(c("#332288", "#0072B2", "#56B4E9", "#009E73", "#E69F00"), layers), name = "Storage component")
  }
  if (nrow(d)) {
    d$Variable <- factor(d$Variable, levels = variables)
    d$Run <- factor(d$Run, levels = runs)
    d$hover <- paste0(d$Run, "<br>", labels[as.character(d$Variable)], ": ", rwassi_number_label(d$Value), "<br>", d[[x_col]])
    p <- p + ggplot2::geom_line(data = d,
      ggplot2::aes(x = .data[[x_col]], y = Value, colour = Run, linetype = Run, group = Run), linewidth = .8)
    if (time_scale != "Monthly") p <- p + ggplot2::geom_point(data = d,
      ggplot2::aes(x = .data[[x_col]], y = Value, colour = Run, shape = Run), size = 2)
    p <- p + ggplot2::scale_colour_manual(values = run_colours, name = "Run") +
      ggplot2::scale_linetype_manual(values = setNames(rep(c("solid", "dashed"), length.out = length(runs)), runs), name = "Run")
    if (time_scale != "Monthly") p <- p + ggplot2::scale_shape_manual(values = setNames(rep(c(16, 17), length.out = length(runs)), runs), name = "Run")
  }
  if (difference) p <- p + ggplot2::geom_hline(yintercept = 0, colour = "#738391", linetype = "dashed", linewidth = .4)
  p <- p + if (nrow(storage) && length(runs) > 1L)
    ggplot2::facet_grid(Variable ~ Run, scales = "free_y", labeller = ggplot2::labeller(Variable = labels)) else
    ggplot2::facet_wrap(~Variable, scales = "free_y", ncol = 1, labeller = ggplot2::labeller(Variable = labels))
  p <- p + ggplot2::scale_y_continuous(labels = rwassi_number_label) + rwassi_plot_theme() + ggplot2::labs(x = if (x_col == "Month") "Month" else x_col, y = NULL)
  p <- p + switch(x_col,
    Year = ggplot2::scale_x_continuous(breaks = function(x) unique(round(pretty(x, n = 6)))),
    Month = ggplot2::scale_x_continuous(breaks = 1:12, labels = month.abb),
    Date = ggplot2::scale_x_date(date_labels = "%Y-%m", breaks = scales::breaks_pretty(n = 6)))
  chart <- plotly::ggplotly(p, tooltip = "text", height = max(450, 240 * length(variables) + 130))
  chart <- plotly::plotly_build(chart)
  seen <- character()
  for (i in seq_along(chart$x$data)) {
    trace <- chart$x$data[[i]]
    parts <- strsplit(gsub("^\\(|\\)$", "", if (is.null(trace$name)) "" else trace$name), ",", fixed = TRUE)[[1]]
    name <- if (length(intersect(parts, c("LZFSC", "LZFPC", "LZTWC", "UZFWC", "UZTWC"))))
      intersect(parts, c("LZFSC", "LZFPC", "LZTWC", "UZFWC", "UZTWC"))[1] else intersect(parts, runs)[1]
    if (!is.na(name) && nzchar(name)) {
      chart$x$data[[i]]$name <- name
      chart$x$data[[i]]$legendgroup <- name
      chart$x$data[[i]]$showlegend <- isTRUE(trace$showlegend) && !name %in% seen &&
        (!name %in% runs || length(runs) > 1L)
      if (isTRUE(chart$x$data[[i]]$showlegend)) seen <- c(seen, name)
    }
  }
  chart <- plotly::layout(chart, font = list(family = "Arial, sans-serif", size = 12, color = "#243746"),
    paper_bgcolor = "white", plot_bgcolor = "white", margin = list(t = 40, b = 100, l = 65, r = 25),
    legend = list(orientation = "h", x = 0, y = -.12), hovermode = "closest")
  plotly::config(chart, displaylogo = FALSE,
    toImageButtonOptions = list(format = "svg", filename = if (difference) "rWaSSI_scenario_difference" else "rWaSSI_simulation"))
}

# Paired validation points share numeric limits and a 1:1 display aspect.
rwassi_validation_chart <- function(d, annual = FALSE, scatter = FALSE, metrics = "", year_title = "Year") {
  unit <- if (annual) "mm/year" else "mm/month"
  d <- d[is.finite(d$Q_obs_mm) & is.finite(d$Q_sim_mm), ]
  stamp <- if (annual) if ("YearLabel" %in% names(d)) d$YearLabel else d$Year else format(d$Date, "%Y-%m")
  if (scatter) {
    limits <- range(c(0, d$Q_obs_mm, d$Q_sim_mm))
    if (diff(limits) == 0) limits[2] <- limits[1] + 1
    d$hover <- paste0(stamp, "<br>Observed: ", rwassi_number_label(d$Q_obs_mm), " ", unit,
      "<br>Simulated: ", rwassi_number_label(d$Q_sim_mm), " ", unit)
    p <- ggplot2::ggplot(d, ggplot2::aes(Q_obs_mm, Q_sim_mm, text = hover)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, colour = "#738391", linetype = "dashed") +
      ggplot2::geom_point(colour = "#0072B2", alpha = .7, size = 2.2) +
      ggplot2::coord_equal(xlim = limits, ylim = limits) +
      ggplot2::scale_x_continuous(labels = rwassi_number_label) +
      ggplot2::labs(x = paste0("Observed flow (", unit, ")"), y = paste0("Simulated flow (", unit, ")"))
  } else {
    d$X <- if (annual) d$Year else d$Date
    d$Stamp <- stamp
    long <- tidyr::pivot_longer(d, c("Q_obs_mm", "Q_sim_mm"), names_to = "Source", values_to = "Flow")
    long$Source <- factor(ifelse(long$Source == "Q_obs_mm", "Observed", "Simulated"), levels = c("Observed", "Simulated"))
    long$hover <- paste0(long$Stamp, "<br>", long$Source, ": ", rwassi_number_label(long$Flow), " ", unit)
    p <- ggplot2::ggplot(long, ggplot2::aes(X, Flow, colour = Source, linetype = Source, group = Source, text = hover)) +
      ggplot2::geom_line(linewidth = .8) +
      ggplot2::scale_colour_manual(values = c(Observed = "#0072B2", Simulated = "#D55E00")) +
      ggplot2::scale_linetype_manual(values = c(Observed = "solid", Simulated = "dashed")) +
      ggplot2::labs(x = if (annual) year_title else "Date", y = paste0("Flow (", unit, ")"))
    if (annual) p <- p + ggplot2::geom_point(ggplot2::aes(shape = Source), size = 2) +
      ggplot2::scale_shape_manual(values = c(Observed = 16, Simulated = 17)) +
      ggplot2::scale_x_continuous(breaks = d$Year, labels = stamp) else
      p <- p + ggplot2::scale_x_date(date_labels = "%Y-%m", breaks = scales::breaks_pretty(n = 6))
  }
  p <- p + ggplot2::scale_y_continuous(labels = rwassi_number_label) + rwassi_plot_theme() + ggplot2::labs(colour = NULL, linetype = NULL, shape = NULL)
  chart <- plotly::ggplotly(p, tooltip = "text", height = if (scatter) 620 else 480)
  chart <- plotly::layout(chart, font = list(family = "Arial, sans-serif", size = 12, color = "#243746"),
    paper_bgcolor = "white", plot_bgcolor = "white", margin = list(t = 85, b = 90, l = 85, r = 30),
    title = list(text = paste0(if (scatter) "Paired discharge" else "Observed and simulated discharge", "<br><sup>", metrics, "</sup>"), x = 0),
    legend = list(orientation = "h", x = 0, y = -.2), hovermode = "closest")
  if (scatter) chart <- plotly::layout(chart, xaxis = list(constrain = "domain"), yaxis = list(scaleanchor = "x", scaleratio = 1, constrain = "domain"))
  plotly::config(chart, displaylogo = FALSE, toImageButtonOptions = list(format = "svg", filename = "rWaSSI_validation"))
}

# Display precision follows magnitude; stored model values retain their precision.
rwassi_number_label <- function(x) {
  vapply(x, function(value) {
    if (!is.finite(value)) return("NA")
    digits <- if (abs(value) >= 10) 0L else if (abs(value) >= 1) 1L else 2L
    label <- formatC(round(value, digits), format = "f", digits = digits, big.mark = ",")
    if (digits > 0) label <- sub("\\.$", "", sub("0+$", "", label))
    if (label == "-0") "0" else label
  }, character(1), USE.NAMES = FALSE)
}

rwassi_map_legend_colors <- function(colors, order = "ascending") {
  classes <- colors[names(colors) != "No data"]
  if (identical(order, "descending")) classes <- rev(classes)
  c(classes, colors[names(colors) == "No data"])
}
