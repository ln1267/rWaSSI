# Local GEE service launcher. Polling the result keeps the Shiny session responsive.
# Requires jsonlite and curl for reading job status and import responses.
rwassi_gee_spatial_manifest <- function(api_url, job_id) {
  if (!grepl("^[0-9a-f]{32}$", job_id)) stop("Enter a completed spatial Job ID from the extractor.", call. = FALSE)
  endpoint <- paste0(sub("/+$", "", api_url), "/api/jobs/", job_id)
  read_response <- function(suffix = "") {
    response <- tryCatch(
      curl::curl_fetch_memory(paste0(endpoint, suffix), handle = curl::new_handle(timeout = 10)),
      error = function(e) stop("Cannot reach the GEE extractor. Click Start GEE extractor and try again. ",
        conditionMessage(e), call. = FALSE))
    payload <- jsonlite::fromJSON(rawToChar(response$content))
    if (response$status_code >= 400) stop(payload$detail, call. = FALSE)
    payload
  }
  state <- read_response()
  if (identical(state$status, "failed")) {
    stop("The GEE job failed: ", state$message, ". Open the extractor's job log for details.", call. = FALSE)
  }
  if (!identical(state$status, "completed")) {
    stop("Job is not ready to import (", state$status, "): ", state$message,
      ". Wait until the extractor shows completed, then click Import GEE job again. The download is continuing.", call. = FALSE)
  }
  manifest <- read_response("/spatial-manifest")
  # Older spatial jobs published the dissolved download extent as their import
  # boundary. Reuse their saved individual basins without touching the cache.
  if (is.null(manifest$download_boundary) && !is.null(manifest$local_root)) {
    subcatchments <- "../raw/Upstream_HydroBASINS.geojson"
    if (file.exists(file.path(manifest$local_root, subcatchments))) {
      manifest$download_boundary <- manifest$boundary
      manifest$boundary <- subcatchments
      manifest$spatial_unit <- "hydrobasins"
    } else if (!is.null(manifest$selection$upstream_count) && manifest$selection$upstream_count > 1) {
      stop("The job's individual subcatchment boundary is missing; cannot import it as separate catchments.", call. = FALSE)
    }
  }
  manifest
}

# Apply the recorded source legend consistently after spatial extraction.
rwassi_gee_class_names <- function(data, manifest) {
  legend <- manifest$land_cover$classes
  if (is.null(legend)) return(data)
  old <- paste0("Lc_", legend$code)
  if (any(grepl("^Lc_", names(data)) & !names(data) %in% old))
    stop("Prepared land-cover codes are missing from the GEE source legend.", call. = FALSE)
  idx <- match(names(data), old)
  replace <- !is.na(idx)
  names(data)[replace] <- legend$column[idx[replace]]
  for (attribute in c("coverage", "land_cover_coverage")) {
    audit <- attr(data, attribute)
    if (is.data.frame(audit) && "class" %in% names(audit)) {
      idx <- match(audit$class, old)
      audit$class[!is.na(idx)] <- legend$column[idx[!is.na(idx)]]
      attr(data, attribute) <- audit
    }
  }
  data
}

# Validate topology independently of raster preparation, retaining large IDs.
rwassi_routing_links <- function(links, ws_ids = NULL) {
  if (!length(links)) return(data.frame(FROM = numeric(), TO = numeric()))
  if (!is.data.frame(links) || !all(c("FROM", "TO") %in% names(links)))
    stop("Routing needs FROM and TO columns.", call. = FALSE)
  links <- links[c("FROM", "TO")]
  links[] <- lapply(links, function(x) suppressWarnings(as.numeric(as.character(x))))
  # HydroBASINS-style tables mark an outlet with TO = 0 (or a negative ID);
  # such a row only says the catchment drains out of the domain.
  links <- links[!(is.finite(links$TO) & links$TO <= 0), , drop = FALSE]
  rownames(links) <- NULL
  if (any(!is.finite(as.matrix(links))) || any(as.matrix(links) <= 0) ||
      any(as.matrix(links) != floor(as.matrix(links))) || anyDuplicated(links$FROM) ||
      any(links$FROM == links$TO))
    stop("Routing IDs must be positive whole numbers, each FROM listed once, with no self-links. ",
         "Use TO = 0 for a catchment that drains out of the domain.", call. = FALSE)
  if (!is.null(ws_ids) && any(!unlist(links) %in% ws_ids))
    stop("Routing lists WS_ID not in the imported subcatchments: ",
         paste(utils::head(setdiff(unlist(links), ws_ids), 10), collapse = ", "), ".", call. = FALSE)
  for (start in links$FROM) {
    seen <- numeric(); node <- start
    while (node %in% links$FROM) {
      if (node %in% seen) stop("Routing contains a cycle.", call. = FALSE)
      seen <- c(seen, node)
      node <- links$TO[match(node, links$FROM)]
    }
  }
  links
}

# The given catchments and every catchment that drains into them.
rwassi_routing_upstream <- function(ids, links) {
  out <- frontier <- ids
  while (length(frontier)) {
    frontier <- setdiff(links$FROM[links$TO %in% frontier], out)
    out <- c(out, frontier)
  }
  out
}

# Check a network against the catchment table before a run. Missing upstream
# catchments would silently shrink accumulated flow, so they stop the run;
# catchments absent from the network are reported because they reach no outlet.
rwassi_check_routing_domain <- function(links, ws_ids, selected) {
  missing <- setdiff(rwassi_routing_upstream(selected, links), ws_ids)
  if (length(missing))
    stop("The routing table lists WS_ID ", paste(utils::head(sort(missing), 10), collapse = ", "),
         if (length(missing) > 10) " and others", " upstream of the simulated catchments, but the ",
         "catchment table (Cellinfo) has no such WS_ID. Add them to the inputs or correct the routing table.",
         call. = FALSE)
  unrouted <- setdiff(ws_ids, c(links$FROM, links$TO))
  if (!length(unrouted)) return(character())
  paste0("Warning: not in the routing table: WS_ID ", paste(utils::head(sort(unrouted), 10), collapse = ", "),
         if (length(unrouted) > 10) " and others", ". These catchments drain to no other catchment ",
         "and are not included in any downstream accumulated flow.")
}

rwassi_gee_routing <- function(manifest, ws_ids) {
  topology <- manifest$routing
  if (is.null(topology)) return(NULL) # An older API can still import its rasters.
  links <- rwassi_routing_links(topology$links, ws_ids)
  outlet <- as.numeric(topology$outlet_ws_id)
  if (length(outlet) != 1 || !is.finite(outlet) || !outlet %in% ws_ids ||
      nrow(links) != length(ws_ids) - 1L)
    stop("Routing does not cover the imported upstream domain.", call. = FALSE)
  for (id in ws_ids) {
    node <- id
    while (node %in% links$FROM) node <- links$TO[match(node, links$FROM)]
    if (node != outlet) stop("Not every subcatchment reaches the routing outlet.", call. = FALSE)
  }
  list(links = links, outlets = topology$outlets, outlet_ws_id = outlet, kind = "gee",
       source_path = file.path(manifest$local_root, "..", topology$source),
       source_sha256 = topology$source_sha256, method = topology$method)
}

rwassi_start_gee <- function(app_root) {
  root <- Sys.getenv("RWASSI_GEE_ROOT", unset = app_root)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(root, "scripts/start_gee_extractor.py"))) {
    parent <- dirname(root)
    if (identical(root, parent)) stop("GEE launcher not found. Set RWASSI_GEE_ROOT to your rWaSSI repository directory.")
    root <- parent
  }
  python <- Sys.getenv("RWASSI_GEE_PYTHON")
  if (!nzchar(python)) {
    python <- file.path(root, ".venv-gee", if (.Platform$OS.type == "windows") "Scripts/python.exe" else "bin/python")
    if (!file.exists(python)) python <- unname(Sys.which("python3"))
  }
  if (!nzchar(python)) stop("Python is unavailable. Configure .venv-gee or RWASSI_GEE_PYTHON once before starting the extractor.")
  log_dir <- file.path(root, "runtime_outputs", "gee_jobs", "services")
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  result <- tempfile("startup_", tmpdir = log_dir, fileext = ".json")
  log <- paste0(result, ".log")
  system2(python, c(shQuote(file.path(root, "scripts/start_gee_extractor.py")), "--result", shQuote(result)),
          stdout = log, stderr = log, wait = FALSE)
  list(result = result, log = log, started_at = Sys.time())
}
