# Carbon crosswalks retain the exact land-cover column IDs used by model inputs.
# Default source: WaSSI User Guide v1.2 (2019), Appendix A, Table 2 (US classes).
rwassi_carbon_library <- function() {
  data.frame(
    Parameter_class = c("Crop", "Deciduous", "Evergreen", "Mixed forest", "Grassland", "Shrubland", "Wetland (US)", "No terrestrial carbon"),
    WUE = c(3.13, 3.20, 2.46, 2.74, 2.12, 1.35, 2.74, 0),
    RECO_Intercept = c(40.6, 30.8, 9.9, 24.4, 18.9, 9.7, 24.4, 0),
    RECO_Slope = c(.43, .45, .69, .62, .64, .56, .62, 0),
    Source = c(rep("WaSSI User Guide v1.2 (2019), Table 2; https://research.fs.usda.gov/sites/default/files/2023-02/srs-wassiuserguide_v1_2.pdf#page=53", 7),
               "User-selected assumption: no terrestrial carbon flux; excludes aquatic carbon processes"),
    stringsAsFactors = FALSE
  )
}

rwassi_carbon_template <- function(lc) {
  lib <- rwassi_carbon_library()
  # Suggest only recognised names, never infer a class from its numeric position.
  aliases <- c(crop="Crop", cropland="Crop", deciduous="Deciduous", evergreen="Evergreen",
               mixed_forest="Mixed forest", "mixed forest"="Mixed forest",
               grassland="Grassland", pasture="Grassland",
               shrubland="Shrubland", wetland="Wetland (US)", "wetland (us)"="Wetland (US)",
               nonveg="No terrestrial carbon")
  key <- unname(aliases[tolower(lc)])
  key[is.na(key)] <- ""
  ix <- match(key, lib$Parameter_class)
  data.frame(LC_ID = lc, LC_Name = lc, Parameter_class = key,
             WUE = lib$WUE[ix], RECO_Intercept = lib$RECO_Intercept[ix], RECO_Slope = lib$RECO_Slope[ix],
             Source = ifelse(is.na(ix), "", lib$Source[ix]), Mapping_note = rep("", length(lc)),
             Confirmed = rep(FALSE, length(lc)), stringsAsFactors = FALSE)
}

# Also used at the model boundary: direct/scripted calls cannot rely on CSV order.
rwassi_carbon_resolve <- function(mapping, lc, require_confirmed = FALSE) {
  required <- c("LC_ID", "WUE", "RECO_Intercept", "RECO_Slope")
  if (!is.data.frame(mapping) || !all(required %in% names(mapping)))
    stop("Carbon coefficients require LC_ID, WUE, RECO_Intercept and RECO_Slope.")
  ids <- as.character(mapping$LC_ID)
  # Legacy numeric IDs are accepted only for explicit Lc_<ID> input columns.
  legacy <- !ids %in% lc & grepl("^[0-9]+$", ids) & paste0("Lc_", ids) %in% lc
  ids[legacy] <- paste0("Lc_", ids[legacy])
  if (anyNA(ids) || anyDuplicated(ids) || !setequal(ids, lc))
    stop("Carbon LC_ID values must match every land-cover column exactly once: ", paste(lc, collapse = ", "))
  mapping$LC_ID <- ids
  mapping <- mapping[match(lc, ids), , drop = FALSE]
  rownames(mapping) <- NULL
  vals <- mapping[, required[-1], drop = FALSE]
  if (!all(vapply(vals, is.numeric, logical(1))) || any(!is.finite(as.matrix(vals))) || any(mapping$WUE < 0))
    stop("Every carbon class needs finite coefficients and a non-negative WUE.")
  if (require_confirmed) {
    if (!all(c("Confirmed", "Source") %in% names(mapping)) ||
        !is.logical(mapping$Confirmed) || anyNA(mapping$Confirmed) || !all(mapping$Confirmed) ||
        anyNA(mapping$Source) || any(!nzchar(trimws(mapping$Source))))
      stop("Review and confirm every carbon class, including its coefficient source.")
  }
  mapping
}

rwassi_carbon_import <- function(x, lc, filename) {
  x <- rwassi_carbon_resolve(x, lc)
  defaults <- rwassi_carbon_template(lc)
  for (nm in setdiff(names(defaults), names(x))) x[[nm]] <- defaults[[nm]]
  # Imported numbers are custom values, even if a CSV carries a library label.
  x$Parameter_class <- "Custom"
  x$Source[is.na(x$Source) | !nzchar(trimws(x$Source))] <- paste0("Imported file: ", basename(filename))
  x$Confirmed <- FALSE
  x[, names(defaults), drop = FALSE]
}
