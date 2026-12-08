# Keep hosted raster reads on the input formats offered by the app.
rwassi_rast_file <- function(path) {
  if (isTRUE(getOption("rwassi.public", FALSE))) {
    return(terra::rast(path, drivers = c("GTiff", "netCDF")))
  }
  terra::rast(path)
}

# Exact class-area weights on the measurement raster's native grid.
# Requires sf, terra and exactextractr. Never interpolate LAI or categorical codes.
# Some macOS R builds ship PROJ with sf but do not expose its database to terra.
# Respect an explicit PROJ_DATA setting; otherwise use sf's existing database.
if (!nzchar(Sys.getenv("PROJ_DATA"))) {
  rwassi_proj_dir <- sf::sf_proj_info("path")
  if (length(rwassi_proj_dir) == 1L && file.exists(file.path(rwassi_proj_dir, "proj.db"))) {
    Sys.setenv(PROJ_DATA = rwassi_proj_dir)
  }
}
rwassi_raster_class_weights <- function(lc, template, watersheds, field = "WS_ID") {
  ws <- sf::st_as_sf(watersheds)
  if (anyDuplicated(ws[[field]])) stop("Watershed identifiers must be unique.")
  if (terra::nlyr(lc) != 1L) stop("Land cover must have one categorical layer.")
  codes <- sort(unique(terra::values(lc, mat = FALSE)))
  codes <- codes[is.finite(codes)]
  if (!length(codes) || any(codes != as.integer(codes))) stop("Land-cover codes must be integers.")
  names(lc) <- "class_code"
  area <- terra::cellSize(lc, unit = "m"); names(area) <- "area_m2"
  # Co-registered MODIS land cover and LAI need only exact basin/cell overlap:
  # each native cell has one source class. Avoid unnecessary cell intersections.
  if (terra::compareGeom(lc, template[[1]], stopOnError = FALSE)) {
    clipped_ws <- sf::st_transform(ws, sf::st_crs(terra::crs(lc)))
    extracted <- exactextractr::exact_extract(c(lc, area), clipped_ws, include_cell = TRUE, progress = FALSE)
    out <- lapply(seq_along(extracted), function(i) {
      x <- extracted[[i]]; a <- x$area_m2 * x$coverage_fraction
      weights <- matrix(0, terra::ncell(template), length(codes), dimnames = list(NULL, paste0("Lc_", codes)))
      valid <- is.finite(x$class_code)
      weights[cbind(x$cell[valid], match(x$class_code[valid], codes))] <- a[valid]
      total <- sum(a)
      if (total <= 0) stop("No land-cover raster support for watershed ", ws[[field]][i])
      list(id = ws[[field]][i], weights = weights, basin_area_m2 = total, class_area_m2 = colSums(weights))
    })
    active <- Reduce(`+`, lapply(out, function(x) x$class_area_m2)) > 0
    for (i in seq_along(out)) {
      out[[i]]$weights <- out[[i]]$weights[, active, drop = FALSE]
      out[[i]]$class_area_m2 <- out[[i]]$class_area_m2[active]
    }
    return(out)
  }
  grid <- sf::st_as_sf(terra::as.polygons(template[[1]], values = FALSE,
                                      aggregate = FALSE, na.rm = FALSE))
  grid$cell <- seq_len(nrow(grid))
  out <- vector("list", nrow(ws))
  for (i in seq_len(nrow(ws))) {
    # Clip in a local equal-area projection, then densify edges before extraction.
    geo <- sf::st_transform(ws[i, ], 4326)
    centre <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(geo)))[1, ]
    equal_area <- sprintf("+proj=laea +lat_0=%.8f +lon_0=%.8f +datum=WGS84 +units=m +no_defs", centre[2], centre[1])
    clipped <- suppressWarnings(sf::st_intersection(sf::st_transform(grid, equal_area),
                          sf::st_geometry(sf::st_transform(ws[i, ], equal_area))))
    # Adjacent catchments/cells can touch only along an edge or at a point.
    # These have no area weight and cannot be passed as raster polygons.
    clipped <- clipped[sf::st_dimension(clipped) == 2, ]
    weights <- matrix(0, terra::ncell(template), length(codes),
                      dimnames = list(NULL, paste0("Lc_", codes)))
    basin_area <- 0
    if (nrow(clipped)) {
      polygons <- sf::st_transform(sf::st_segmentize(clipped, dfMaxLength = 25),
                                  sf::st_crs(terra::crs(lc)))
      extracted <- exactextractr::exact_extract(c(lc, area), polygons, progress = FALSE)
      for (j in seq_along(extracted)) {
        x <- extracted[[j]]
        a <- x$area_m2 * x$coverage_fraction
        basin_area <- basin_area + sum(a)
        for (k in seq_along(codes)) {
          take <- is.finite(x$class_code) & x$class_code == codes[k]
          weights[clipped$cell[j], k] <- sum(a[take])
        }
      }
    }
    if (basin_area <= 0) stop("No land-cover raster support for watershed ", ws[[field]][i])
    out[[i]] <- list(id = ws[[field]][i], weights = weights, basin_area_m2 = basin_area,
                    class_area_m2 = colSums(weights))
  }
  # Buffered rectangular crops can contain classes outside every catchment.
  # Omit those classes rather than manufacturing LAI for zero-area columns.
  active <- Reduce(`+`, lapply(out, function(x) x$class_area_m2)) > 0
  for (i in seq_along(out)) {
    out[[i]]$weights <- out[[i]]$weights[, active, drop = FALSE]
    out[[i]]$class_area_m2 <- out[[i]]$class_area_m2[active]
  }
  out
}

# Fine-grid class areas, including exact boundary fractions and geodesic cell area.
rwassi_landcover_areas <- function(classname, shp, field = "WS_ID") {
  lc <- rwassi_rast_file(classname)
  ws <- sf::st_transform(sf::st_as_sf(shp), sf::st_crs(terra::crs(lc)))
  lc <- terra::crop(lc, terra::vect(ws), snap = "out")
  codes <- sort(unique(terra::values(lc, mat = FALSE)))
  codes <- codes[is.finite(codes)]
  names(lc) <- "class_code"
  area <- terra::cellSize(lc, unit = "m"); names(area) <- "area_m2"
  extracted <- exactextractr::exact_extract(c(lc, area), ws, progress = FALSE)
  rows <- lapply(seq_along(extracted), function(i) {
    x <- extracted[[i]]; a <- x$area_m2 * x$coverage_fraction
    total <- sum(a)
    if (total <= 0) stop("No land-cover support for watershed ", ws[[field]][i])
    fractions <- vapply(codes, function(code) sum(a[is.finite(x$class_code) & x$class_code == code]) / total, numeric(1))
    row <- data.frame(id = ws[[field]][i]); names(row) <- field
    row[paste0("Lc_", codes)] <- as.list(fractions)
    row
  })
  result <- do.call(rbind, rows)
  classes <- paste0("Lc_", codes)
  active <- vapply(result[classes], function(x) any(x > 0), logical(1))
  result[c(field, classes[active])]
}

# Class-area × accepted-time weighting of already scaled, QC-masked monthly LAI.
rwassi_prepare_lai <- function(lcfname, laifname, Watersheds, byfield, yr.start,
                               scale = "1 month", supportfname = NULL,
                               nonvegetated_codes = integer()) {
  lc <- rwassi_rast_file(lcfname); da <- rwassi_rast_file(laifname)
  ws <- sf::st_as_sf(Watersheds)
  ws_native <- sf::st_transform(ws, sf::st_crs(terra::crs(da)))
  da <- terra::crop(da, terra::vect(ws_native), snap = "out")
  lc <- terra::crop(lc, terra::vect(sf::st_transform(ws, sf::st_crs(terra::crs(lc)))), snap = "out")
  weights <- rwassi_raster_class_weights(lc, da[[1]], ws, byfield)
  values <- terra::values(da, mat = TRUE)
  if (any(is.finite(values) & values < 0)) stop("LAI must be scaled nonnegative values; mask fills before upload.")
  support <- matrix(1, nrow(values), ncol(values))
  if (!is.null(supportfname)) {
    s <- rwassi_rast_file(supportfname)
    s <- terra::crop(s, terra::vect(ws_native), snap = "out")
    if (!terra::compareGeom(s, da, stopOnError = FALSE) || terra::nlyr(s) != terra::nlyr(da)) {
      stop("LAI support must match the native LAI grid and band order exactly.")
    }
    support <- terra::values(s, mat = TRUE)
    if (any(is.finite(support) & (support < 0 | support > 1))) stop("LAI support must be a fraction from 0 to 1.")
  }
  support[!is.finite(values) | !is.finite(support)] <- 0
  values[!is.finite(values)] <- 0 # Only a masked numerator; zero support stays missing.
  dates <- seq(as.Date(paste0(yr.start, "-01-01")), by = scale, length.out = ncol(values))
  rows <- coverage <- list()
  for (i in seq_along(weights)) {
    w <- weights[[i]]
    den <- crossprod(w$weights, support)
    num <- crossprod(w$weights, values * support)
    estimate <- num / den
    estimate[den <= 0] <- NA_real_
    # Shared class columns can be absent from one subcatchment. These zero-area
    # entries are inactive model placeholders, not LAI observations or gap fills;
    # watershed totals weight them by a zero Cellinfo class fraction.
    inactive <- w$class_area_m2 == 0
    estimate[inactive, ] <- 0
    structural <- rownames(estimate) %in% paste0("Lc_", nonvegetated_codes)
    estimate[structural, ] <- 0
    row <- data.frame(id = w$id, Year = as.integer(format(dates, "%Y")), Month = as.integer(format(dates, "%m")))
    names(row)[1] <- byfield
    row <- cbind(row, as.data.frame(t(estimate)))
    rows[[i]] <- row
    for (k in seq_len(nrow(estimate))) {
      fraction <- if (w$class_area_m2[k] > 0) den[k, ] / w$class_area_m2[k] else rep(NA_real_, length(dates))
      coverage[[length(coverage) + 1L]] <- data.frame(WS_ID = w$id, Date = dates,
          class = rownames(estimate)[k], class_area_m2 = unname(w$class_area_m2[k]),
          accepted_area_day_fraction = fraction, structural_zero = unname(structural[k]),
          inactive_class = unname(inactive[k]))
    }
  }
  result <- do.call(rbind, rows)
  attr(result, "coverage") <- do.call(rbind, coverage)
  attr(result, "method") <- if (is.null(supportfname)) "Native-pixel class-area weighting; finite monthly pixels have unit time support" else "Native-pixel class-area times accepted-month fraction; area-day weighting"
  result
}

# Within-class means of explicitly scaled impervious fraction. Nearest neighbour
# retains the source piecewise-constant pixel proxy; exact fine-cell areas weight it.
rwassi_prepare_impervious <- function(impname, classname, shp, byfield = "WS_ID", units = "fraction") {
  lc <- rwassi_rast_file(classname); imp <- rwassi_rast_file(impname)
  if (terra::nlyr(imp) != 1L) stop("Impervious raster must have one layer.")
  if (!units %in% c("fraction", "percent")) stop("Select fraction or percent impervious units.")
  if (units == "percent") imp <- imp / 100
  r <- terra::minmax(imp, compute = TRUE)
  if (any(is.finite(r) & (r < 0 | r > 1))) stop("Impervious values must be 0–1 after the selected unit conversion.")
  ws <- sf::st_transform(sf::st_as_sf(shp), sf::st_crs(terra::crs(lc)))
  lc <- terra::crop(lc, terra::vect(ws), snap = "out")
  imp <- terra::project(imp, lc, method = "near")
  names(lc) <- "class_code"; names(imp) <- "impervious"
  area <- terra::cellSize(lc, unit = "m"); names(area) <- "area_m2"
  codes <- sort(unique(terra::values(lc, mat = FALSE))); codes <- codes[is.finite(codes)]
  extracted <- exactextractr::exact_extract(c(lc, area, imp), ws, progress = FALSE)
  rows <- coverage <- list()
  for (i in seq_along(extracted)) {
    x <- extracted[[i]]; a <- x$area_m2 * x$coverage_fraction
    row <- data.frame(id = ws[[byfield]][i]); names(row) <- byfield
    for (code in codes) {
      take <- is.finite(x$class_code) & x$class_code == code
      valid <- take & is.finite(x$impervious)
      total <- sum(a[take]); covered <- sum(a[valid])
      fraction <- if (total > 0) covered / total else NA_real_
      row[[paste0("Lc_", code)]] <- if (total == 0) 0 else if (fraction < 1 - 1e-6) NA_real_ else sum(a[valid] * x$impervious[valid]) / covered
      coverage[[length(coverage) + 1L]] <- data.frame(WS_ID = ws[[byfield]][i], class = paste0("Lc_", code),
                       class_area_m2 = total, valid_area_fraction = fraction)
    }
    rows[[i]] <- row
  }
  result <- do.call(rbind, rows)
  coverage <- do.call(rbind, coverage)
  classes <- paste0("Lc_", codes)
  classes <- classes[classes %in% coverage$class[coverage$class_area_m2 > 0]]
  result <- result[c(byfield, classes)]
  attr(result, "coverage") <- coverage[coverage$class %in% classes, ]
  result
}
