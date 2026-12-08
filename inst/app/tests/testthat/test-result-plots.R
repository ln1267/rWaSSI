testthat::test_that('station panels distinguish runs, units and storage components', {
  d <- expand.grid(Year = 2001:2003, Variable = c('Total flow', 'Gross ecosystem productivity'), Run = c('Baseline', 'Scenario'))
  d$Value <- seq_len(nrow(d))
  st <- expand.grid(Year = 2001:2003, Variable = 'Upper zone storage', Run = c('Baseline','Scenario'), Layer = c('UZFWC','UZTWC'))
  st$ymin <- ifelse(st$Layer == 'UZFWC', 0, 10); st$ymax <- st$ymin + 10
  built <- plotly::plotly_build(rwassi_simulation_chart(d, st, 'Annual'))
  labels <- vapply(built$x$layout$annotations, function(x) x$text, character(1))
  testthat::expect_true(any(grepl('g C/m²/year', labels)))
  testthat::expect_true(any(grepl('Upper zone storage \\(mm\\)', labels)))
  testthat::expect_true(any(vapply(built$x$data, function(x) identical(x$line$dash,'dash'), logical(1))))
})
testthat::test_that('validation styles preserve pairs and equal scatter ranges', {
  d <- data.frame(Date=as.Date(c('2001-01-01','2001-02-01','2001-03-01')), Q_obs_mm=c(1,20,NA), Q_sim_mm=c(3,25,4))
  scatter <- plotly::plotly_build(rwassi_validation_chart(d, scatter=TRUE))
  testthat::expect_equal(scatter$x$layout$xaxis$range, scatter$x$layout$yaxis$range)
  testthat::expect_equal(scatter$x$layout$yaxis$scaleratio,1)
  line <- plotly::plotly_build(rwassi_validation_chart(d))
  testthat::expect_equal(length(unique(vapply(line$x$data, function(x) x$line$color, character(1)))),2)
  testthat::expect_equal(sum(is.finite(line$x$data[[1]]$y)),2)
})
testthat::test_that('display precision follows magnitude and legend order preserves colours', {
  testthat::expect_identical(rwassi_number_label(c(0,.125,1.234,9.12,12.34,1234.5,-.125,-1234.5)),
    c('0','0.12','1.2','9.1','12','1,234','-0.12','-1,234'))
  colors <- c(low='blue',high='red','No data'='grey')
  ordered <- rwassi_map_legend_colors(colors,'descending')
  testthat::expect_identical(names(ordered),c('high','low','No data'))
  testthat::expect_identical(unname(ordered['low']), 'blue')
})
