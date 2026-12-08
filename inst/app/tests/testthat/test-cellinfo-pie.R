testthat::test_that("composition pies keep watershed fractions and class colours", {
  d <- data.frame(WS_ID = c(1, 2), ScenarioType = "Baseline",
    IGBP_12_Croplands = c(.6, 0), IGBP_4_Deciduous_broadleaf = c(.4, 1))
  variables <- names(d)[3:4]
  p <- plotly::plotly_build(rwassi_cellinfo_pie(d, variables))
  testthat::expect_length(p$x$data, 2)
  testthat::expect_equal(as.numeric(p$x$data[[1]]$values), c(.6, .4))
  testthat::expect_equal(as.numeric(p$x$data[[2]]$values), 1)
  testthat::expect_equal(as.character(p$x$data[[1]]$marker$colors[2]), as.character(p$x$data[[2]]$marker$colors[1]))
  testthat::expect_equal(as.character(p$x$data[[1]]$labels), c("Croplands", "Deciduous broadleaf"))
  d$IGBP_12_Croplands[1] <- NA_real_
  testthat::expect_error(rwassi_cellinfo_pie(d, variables), "finite")
  d$IGBP_12_Croplands[1] <- .2
  testthat::expect_error(rwassi_cellinfo_pie(d, variables), "sum to 1")
})
