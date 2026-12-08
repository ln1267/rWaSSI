testthat::test_that("input charts respect variables and hydrological aggregation", {
  d <- data.frame(WS_ID = 21813, ScenarioType = "Baseline", Year = 2001,
                  Month = 1:12, Ppt_mm = 1:12, Tavg_C = 10, Lc_1 = 1:12)
  x <- rwassi_input_plot_data(d, "Climate", "Ppt_mm", TRUE)
  testthat::expect_equal(x$Value, 78)
  testthat::expect_equal(x$n_months, 12L)
  testthat::expect_identical(levels(x$Variable), "Ppt_mm")
  testthat::expect_equal(rwassi_input_plot_data(d, "Climate", "Tavg_C", TRUE)$Value, 10)
  testthat::expect_equal(rwassi_input_plot_data(d, "PET", "Lc_1", TRUE)$Value, 78)
  testthat::expect_equal(rwassi_input_plot_data(d, "LAI", "Lc_1", TRUE)$Value, 6.5)
  x <- rwassi_input_plot_data(d[1:3, ], "PET", "Lc_1", TRUE)
  testthat::expect_equal(x$Value, 6)
  testthat::expect_equal(x$n_months, 3L)
  for (annual in c(FALSE, TRUE)) for (style in c("facet", "color", "shape", "both")) {
    x <- rwassi_input_plot_data(d, "Climate", c("Ppt_mm", "Tavg_C"), annual)
    chart <- plotly::plotly_build(rwassi_input_chart(x, "Climate", annual, style))
    testthat::expect_true(length(chart$x$data) > 0)
  }
  for (ds in c("Cellinfo", "Soilinfo", "Impinfo")) {
    x <- rwassi_input_plot_data(d[1, ], ds, "Lc_1")
    chart <- plotly::plotly_build(rwassi_input_chart(x, ds))
    testthat::expect_equal(chart$x$data[[1]]$type, "bar")
  }
  testthat::expect_identical(d$Ppt_mm, 1:12)
})

testthat::test_that("nearby watershed IDs stay visually distinct in large input sets", {
  d <- expand.grid(WS_ID = c(21910, 21911), Year = 2000, Month = 1:12, ScenarioType = "Baseline")
  d$Ppt_mm <- 100 + d$Month
  d$Tavg_C <- 10 + d$Month
  x <- rwassi_input_plot_data(d, "Climate", c("Ppt_mm", "Tavg_C"))
  chart <- plotly::plotly_build(rwassi_input_chart(x, "Climate", style = "both",
    palette_levels = paste0("WS_ID = ", 21000:23000)))
  lines <- Filter(function(t) identical(t$type, "scatter") && !is.null(t$line$color), chart$x$data)
  colours <- unique(vapply(lines, function(t) t$line$color, character(1)))
  testthat::expect_length(colours, 2L)
  rgb <- vapply(strsplit(sub("\\)$", "", sub("^rgba?\\(", "", colours)), ","),
    function(v) as.numeric(v[1:3]), numeric(3))
  testthat::expect_gt(sqrt(sum((rgb[, 1] - rgb[, 2])^2)), 150)
  markers <- Filter(function(t) !is.null(t$marker$symbol), chart$x$data)
  testthat::expect_length(unique(vapply(markers, function(t) t$marker$symbol, character(1))), 2L)
})

testthat::test_that("LAI colours and shapes identify land cover and survive filtering", {
  testthat::expect_equal(unname(rwassi_landcover_labels(c('Lc_1', 'Source_Evergreen_forest', 'IGBP_4_Deciduous_broadleaf'))),
    c('Lc_1', 'Evergreen forest', 'Deciduous broadleaf'))
  d <- expand.grid(WS_ID = c(1, 2), Year = 2001, Month = 1:12, ScenarioType = c("Baseline", "Scenario"))
  for (i in 1:13) d[[paste0("Lc_", i)]] <- i / 3 + d$Month / 12
  classes <- paste0("Lc_", 1:13)
  x <- rwassi_input_plot_data(d, "LAI", classes)
  for (style in c("color", "shape", "both")) {
    chart <- plotly::plotly_build(rwassi_input_chart(x, "LAI", style = style, palette_levels = classes))
    testthat::expect_true(length(chart$x$data) >= 26)
    testthat::expect_false(identical(chart$x$layout$yaxis$range, NULL))
    testthat::expect_false(chart$x$config$displaylogo)
    testthat::expect_equal(chart$x$config$toImageButtonOptions$format, "svg")
  }
  full <- plotly::plotly_build(rwassi_input_chart(x, "LAI", style = "color", palette_levels = classes))
  subset <- plotly::plotly_build(rwassi_input_chart(rwassi_input_plot_data(d, "LAI", classes[c(2, 7)]),
    "LAI", style = "color", palette_levels = classes))
  class_colour <- function(chart, id) {
    trace <- Filter(function(t) any(grepl(paste0("[", id, "]"), t$text, fixed = TRUE)), chart$x$data)[[1]]
    trace$line$color
  }
  testthat::expect_equal(class_colour(full, "Lc_7"), class_colour(subset, "Lc_7"))
  # Duplicate display names must not merge scientifically distinct classes.
  labelled <- plotly::plotly_build(rwassi_input_chart(rwassi_input_plot_data(d, "LAI", classes[1:2]),
    "LAI", style = "both", labels = c("Forest", "Forest")))
  testthat::expect_true(length(labelled$x$data) >= 8)
})
