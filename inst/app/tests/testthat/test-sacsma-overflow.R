test_that("primary free-water overflow conserves water in a wet month", {
  soil <- c(UZTWM = 29, UZFWM = 57, UZK = 0.23, ZPERC = 106, REXP = 0.2,
            LZTWM = 273, LZFSM = 2, LZFPM = 9, LZSK = 0.17, LZPK = 0.07,
            PFREE = 0.6, pctim = 0)
  rain <- c(0, 200)
  demand <- c(60, 60)
  stores <- c("uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")
  capacities <- soil[c("UZTWM", "UZFWM", "LZTWM", "LZFPM", "LZFSM")]

  # The dry month opens room in lower tension storage before heavy rain.
  for (impervious in c(0, 0.4)) {
    soil[["pctim"]] <- impervious
    out <- sacSma(demand, rain, soil)
    storage_change <- diff(c(sum(capacities), rowSums(out[stores]))) * (1 - impervious)
    residual <- rain - out$aetTot - out$WaYldTot - storage_change
    expect_lt(max(abs(residual)), 1e-9)
    expect_true(all(out$lztwc <= soil[["LZTWM"]]))
    expect_true(all(out$lzfpc <= soil[["LZFPM"]]))
  }
})

test_that("full lower free stores with zero depletion stay finite and conserve water", {
  # Before 1.0.2 the percolation split evaluated 0/0 here and the run failed.
  soil <- c(UZTWM = 49.1, UZFWM = 53.4, UZK = 0.4, ZPERC = 40.7, REXP = 4.9,
            LZTWM = 56.1, LZFSM = 648.4, LZFPM = 654.2, LZSK = 0, LZPK = 0,
            PFREE = 0.4, pctim = 0)
  demand <- c(47, 99, 27, 16, 98, 52, 31, 16, 88, 121, 89, 51,
              140, 51, 21, 41, 122, 64, 85, 131, 71, 106, 54, 15)
  rain <- c(43, 38, 152, 269, 47, 266, 56, 85, 13, 50, 265, 30,
            293, 106, 78, 300, 291, 187, 194, 18, 232, 71, 296, 188)
  stores <- c("uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")
  capacities <- soil[c("UZTWM", "UZFWM", "LZTWM", "LZFPM", "LZFSM")]

  out <- sacSma(demand, rain, soil)
  expect_true(all(is.finite(as.matrix(out))))
  storage_change <- diff(c(sum(capacities), rowSums(out[stores])))
  expect_lt(max(abs(rain - out$aetTot - out$WaYldTot - storage_change)), 1e-9)
})
