testthat::test_that("carbon coefficients follow land-cover IDs, not CSV order", {
  lc <- c("Lc_1", "Lc_2", "Lc_3")
  mapping <- data.frame(LC_ID = rev(lc), WUE = c(3, 2, 1),
                        RECO_Intercept = c(30, 20, 10), RECO_Slope = c(.3, .2, .1))
  resolved <- rwassi_carbon_resolve(mapping, lc)
  testthat::expect_identical(resolved$LC_ID, lc)
  testthat::expect_equal(resolved$WUE, c(1, 2, 3))

  legacy <- mapping
  legacy$LC_ID <- c(3, 2, 1)
  testthat::expect_identical(rwassi_carbon_resolve(legacy, lc)$LC_ID, lc)
  testthat::expect_error(rwassi_carbon_resolve(legacy, c("Forest", "Crop", "Grass")), "match every")
  duplicate <- mapping
  duplicate$LC_ID[1] <- duplicate$LC_ID[2]
  testthat::expect_error(rwassi_carbon_resolve(duplicate, lc), "match every")
  missing <- mapping
  missing$WUE[1] <- NA_real_
  testthat::expect_error(rwassi_carbon_resolve(missing, lc), "finite coefficients")

  imported <- rwassi_carbon_import(mapping, lc, "local_coefficients.csv")
  testthat::expect_identical(imported$LC_ID, lc)
  testthat::expect_true(all(!imported$Confirmed))
  testthat::expect_true(all(imported$Parameter_class == "Custom"))
  testthat::expect_error(rwassi_carbon_resolve(imported, lc, TRUE), "Review and confirm")
  imported$Confirmed <- TRUE
  testthat::expect_identical(rwassi_carbon_resolve(imported, lc, TRUE)$WUE, c(1, 2, 3))
})

testthat::test_that("carbon fluxes use the coefficients for each input column", {
  d <- lapply(c(Cellinfo = "Cellinfo", Climate = "Climate", LAI = "LAI",
                Soilinfo = "Soilinfo", Impinfo = "Impinfo", PET = "PETinfo"),
              function(nm) read.csv(file.path("..", "fixtures", paste0(nm, ".csv"))))
  dates <- seq(as.Date("2000-01-01"), as.Date("2001-12-01"), by = "month")
  sim <- list(Seq_date = dates, Start = as.Date("2001-01-01"), End = max(dates),
              dateDays = lubridate::days_in_month(dates),
              jdate = c(15, 46, 76, 107, 137, 168, 198, 229, 259, 290, 321, 351)[lubridate::month(dates)])
  d$WUE_coefs <- data.frame(LC_ID = c("Lc_3", "Lc_1", "Lc_2"), WUE = c(3, 1, 2),
                            RECO_Intercept = c(30, 10, 20), RECO_Slope = c(.3, .1, .2))
  result <- WaSSI(1, d, sim, DailyStep = FALSE, runPET = TRUE)$lc_output
  for (i in seq_along(rwassi_lc_names(d))) {
    testthat::expect_equal(as.numeric(result$GEP[, i]), as.numeric(result$aetTot[, i]) * i)
    testthat::expect_equal(as.numeric(result$RECO[, i]), i * 10 + as.numeric(result$GEP[, i]) * (i / 10))
  }
})
