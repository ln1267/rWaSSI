#' Prepare a bounded raster copy for interactive display
#'
#' Crops to the catchments before reading values. A single band is the default;
#' an available-month mean is computed only when explicitly requested.
#' Display aggregation never changes source rasters or model input tables.
#' @param path Raster file path.
#' @param watersheds Catchment polygons as an sf object.
#' @param band One-based band index.
#' @param summary Either "band" or "mean".
#' @param categorical Whether values are land-cover codes.
#' @param max_cells Maximum cells in the display copy.
#' @return A list containing the display raster and its native/display metadata.
rwassi_preview_raster <- function(path, watersheds, band = 1, summary = "band",
                                  categorical = FALSE, max_cells = 120000L) {
  if (!length(path) || !file.exists(path)) stop("Selected raster file is missing. Select the file again.")
  if (is.null(watersheds) || !nrow(watersheds)) stop("Load catchment boundaries before previewing a raster.")
  x <- rwassi_rast_file(path)
  if (!nzchar(terra::crs(x))) stop("Raster CRS is missing. Supply a georeferenced raster.")
  bands <- terra::nlyr(x)
  if (summary == "band") {
    band <- suppressWarnings(as.numeric(band))
    if (length(band) != 1L || !is.finite(band) || band != floor(band) || band < 1 || band > bands) {
      stop("Band must be an integer from 1 to ", bands, ".")
    }
    x <- x[[band]]
  }
  band_name <- names(x)[1]
  native_res <- terra::res(x)
  ws <- terra::vect(sf::st_transform(watersheds, sf::st_crs(terra::crs(x))))
  x <- terra::crop(x, ws, snap = "out")
  x <- terra::mask(x, ws, touches = TRUE)
  if (summary == "mean") x <- terra::app(x, "mean", na.rm = TRUE)
  # Bound the image size without interpolating category codes. Missing cells
  # stay transparent; coarse display cells summarise their available support.
  factor <- max(1L, ceiling(sqrt(terra::ncell(x) / max_cells)))
  while (ceiling(terra::nrow(x) / factor) * ceiling(terra::ncol(x) / factor) > max_cells) factor <- factor + 1L
  if (factor > 1L) {
    x <- terra::aggregate(x, fact = factor, fun = if (categorical) "modal" else "mean", na.rm = TRUE)
    x <- terra::mask(x, ws, touches = TRUE)
  }
  values <- terra::values(x, mat = FALSE)
  finite <- values[is.finite(values)]
  if (!length(finite)) stop("No valid raster values overlap the catchments for this selection. Check the extent, CRS, band and NoData mask.")
  if (categorical && any(finite != floor(finite))) stop("Land-cover values must be integer class codes.")
  list(raster = x, values = finite, bands = bands, band_name = band_name,
       native_res = native_res, display_res = terra::res(x), factor = factor,
       crs_units = if (terra::is.lonlat(x)) "degrees" else "CRS units")
}

#' Build the catchment preview map from a prepared display raster
#' @param boundary Display catchment polygons in WGS84.
#' @param preview Output of rwassi_preview_raster, or NULL for boundaries only.
#' @param title Legend title.
#' @param categorical Whether the preview contains land-cover codes.
#' @return A Leaflet widget, fully constructed so errors can be caught by the action.
rwassi_preview_map <- function(boundary = NULL, preview = NULL, title = "", categorical = FALSE) {
  map <- leaflet::leaflet() |>
    leaflet::addTiles(group = "Streets") |>
    leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
    leaflet.extras::addFullscreenControl()
  if (!is.null(preview)) {
    # Project once and derive the scale from the values actually drawn. GDAL
    # float conversion can otherwise put extrema just outside a native scale.
    projected <- leaflet::projectRasterForLeaflet(preview$raster, "ngb")
    values <- terra::values(projected, mat = FALSE)
    values <- values[is.finite(values)]
    if (!length(values)) stop("Map projection produced no valid display pixels. Check the raster CRS and catchment extent.")
    domain <- if (categorical) sort(unique(values)) else range(c(preview$values, values))
    colors <- if (categorical) leaflet::colorFactor("Set2", domain = domain, na.color = "transparent") else
      leaflet::colorNumeric("viridis", domain = domain, na.color = "transparent")
    map <- map |>
      leaflet::addRasterImage(projected, colors = colors, opacity = 0.8,
        project = FALSE, method = "ngb", group = "Raster") |>
      leaflet::addLegend("bottomleft", pal = colors,
        values = domain, title = title, group = "Raster")
  }
  if (!is.null(boundary) && nrow(boundary)) {
    box <- sf::st_bbox(boundary)
    map <- map |>
      leaflet::addPolygons(data = boundary, weight = 2, color = "#254c6e", fill = FALSE,
        label = paste("Catchment", boundary$WS_ID), group = "Catchments") |>
      leaflet::fitBounds(as.numeric(box["xmin"]), as.numeric(box["ymin"]),
        as.numeric(box["xmax"]), as.numeric(box["ymax"]))
  } else map <- leaflet::setView(map, lng = 0, lat = 0, zoom = 2)
  map <- map |>
    leaflet::hideGroup("Satellite") |>
    leaflet::addLayersControl(baseGroups = c("Streets", "Satellite"),
      overlayGroups = c(if (!is.null(preview)) "Raster", if (!is.null(boundary)) "Catchments"),
      options = leaflet::layersControlOptions(collapsed = TRUE))
  if (!is.null(preview)) {
    control <- htmltools::tags$label("Raster opacity",
      htmltools::tags$input(type = "range", class = "rwassi-preview-opacity",
        `aria-label` = "Raster opacity", min = 0, max = 1, step = 0.1, value = 0.8))
    map <- leaflet::addControl(map, as.character(control), position = "bottomright")
    # Opacity changes are handled in the browser; no raster read or projection.
    map <- htmlwidgets::onRender(map, "function(el, x) {
      var map = this, slider = el.querySelector('.rwassi-preview-opacity');
      if (!slider) return;
      function applyOpacity() {
        var group = map.layerManager.getLayerGroup('Raster');
        if (group) group.eachLayer(function(layer) {
          if (layer.setOpacity) layer.setOpacity(Number(slider.value));
        });
      }
      L.DomEvent.disableClickPropagation(slider.parentNode);
      L.DomEvent.disableScrollPropagation(slider.parentNode);
      slider.addEventListener('input', applyOpacity);
      map.on('overlayadd', applyOpacity);
      applyOpacity();
    }")
  }
  map
}
