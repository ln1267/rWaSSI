# Run from the app root: Rscript --vanilla tests/run_tests.R
suppressPackageStartupMessages({
  source("global.R"); library(lubridate); library(hydroTSM); library(zoo)
})
testthat::test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
