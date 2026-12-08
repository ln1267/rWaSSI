# Seasonal LAI filling uses original, same-catchment/class/calendar-month donors.
# Partial estimates qualify, but retrieval support is retained and audited.
rwassi_fill_lai_seasonal <- function(lai, coverage, donor_years, min_donors = 2L) {
  keys <- c("WS_ID", "Year", "Month")
  classes <- setdiff(names(lai), keys)
  stopifnot(length(classes) > 0L, min_donors >= 2L,
            length(donor_years) > 0L, all(is.finite(donor_years)),
            all(donor_years == floor(donor_years)),
            is.null(attr(lai, "seasonal_fills")),
            !anyDuplicated(lai[keys]),
            all(vapply(lai[classes], is.numeric, logical(1))),
            !any(is.infinite(as.matrix(lai[classes]))))
  coverage$Year <- as.integer(format(as.Date(coverage$Date), "%Y"))
  coverage$Month <- as.integer(format(as.Date(coverage$Date), "%m"))
  stopifnot(!anyDuplicated(coverage[c(keys, "class")]))
  gaps <- which(is.na(as.matrix(lai[classes])), arr.ind = TRUE)
  result <- lai
  fills <- donors <- list()
  for (i in seq_len(nrow(gaps))) {
    row <- gaps[i, 1]; cl <- classes[gaps[i, 2]]
    target <- lai[row, keys, drop = FALSE]
    support <- coverage[coverage$WS_ID == target$WS_ID & coverage$class == cl &
                          coverage$Month == target$Month, , drop = FALSE]
    target_support <- support[support$Year == target$Year, , drop = FALSE]
    stopifnot(nrow(target_support) == 1L, target_support$class_area_m2 > 0,
              !target_support$inactive_class, !target_support$structural_zero)
    d <- lai[lai$WS_ID == target$WS_ID & lai$Month == target$Month &
               lai$Year %in% donor_years & is.finite(lai[[cl]]), c(keys, cl), drop = FALSE]
    names(d)[4] <- "LAI"
    d <- merge(d, support[c("Year", "accepted_area_day_fraction", "inactive_class", "structural_zero")],
               by = "Year", sort = TRUE)
    eligible <- with(d, is.finite(accepted_area_day_fraction) & accepted_area_day_fraction > 0 &
                       !inactive_class & !structural_zero & LAI >= 0)
    d <- d[which(eligible), , drop = FALSE]
    filled <- nrow(d) >= min_donors
    estimate <- if (filled) mean(d$LAI) else NA_real_
    if (filled) result[[cl]][row] <- estimate
    fills[[i]] <- data.frame(target, class = cl, original_value = NA_real_,
      original_missing = TRUE, filled = filled, estimate = estimate,
      original_support_fraction = target_support$accepted_area_day_fraction,
      donor_period = paste(range(donor_years), collapse = "-"),
      donor_count = nrow(d), donor_years = paste(d$Year, collapse = ";"),
      donor_support_min = if (nrow(d)) min(d$accepted_area_day_fraction) else NA_real_,
      donor_support_mean = if (nrow(d)) mean(d$accepted_area_day_fraction) else NA_real_,
      low_support_donor = any(d$accepted_area_day_fraction < 0.1),
      all_donors_low_support = nrow(d) > 0L && all(d$accepted_area_day_fraction < 0.1))
    if (nrow(d)) donors[[length(donors) + 1L]] <- data.frame(
      WS_ID = target$WS_ID, target_Year = target$Year, Month = target$Month,
      class = cl, donor_Year = d$Year, donor_LAI = d$LAI,
      accepted_area_day_fraction = d$accepted_area_day_fraction,
      low_support = d$accepted_area_day_fraction < 0.1)
  }
  fills <- if (length(fills)) do.call(rbind, fills) else data.frame()
  donors <- if (length(donors)) do.call(rbind, donors) else data.frame()
  policy <- list(method = "Unweighted same-catchment, same-class, calendar-month mean",
    donor_years = donor_years, minimum_donors = min_donors,
    partial_estimates_eligible = TRUE, positive_retrieval_support_required = TRUE,
    low_support_audit_threshold = 0.1,
    threshold_note = "Audit flag only, not a universal acceptance threshold",
    previous_fills_eligible = FALSE)
  # Coverage remains source retrieval coverage; filling must not raise it.
  attr(result, "seasonal_fills") <- fills
  attr(result, "seasonal_donors") <- donors
  attr(result, "seasonal_policy") <- policy
  list(LAI = result, fills = fills, donors = donors, policy = policy)
}
