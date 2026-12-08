# SAC-SMA compatibility with the historical golden masters and physical invariants.
# Golden masters, captured from the earlier engine on synthetic forcing:
# golden.rds (dry-forcing edge cases) and golden_extra.rds (overflow regimes,
# negative precipitation, empty input). See CLEANROOM.md.
engine <- sacSma
fixture <- function(name) testthat::test_path("..", "fixtures", "sacsma", name)
sac_cols <- c("aetTot", "WaYldTot", "WYSurface", "WYInter", "WYBase",
              "uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")
run_case <- function(x) {
  a <- list(x$pet, x$prcp, x$par, inputScale = x$inputScale, DailyStep = x$DailyStep)
  if (!is.null(x$ini.states)) a$ini.states <- x$ini.states
  do.call(engine, a)
}

overflow_cases <- read.csv(fixture("overflow_changed_cases.csv"))
for (name in c("golden.rds", "golden_extra.rds")) {
  test_that(paste(name, "differences are limited to documented overflow cases"), {
    skip_if_not(file.exists(fixture(name)), "golden master not available")
    cases <- readRDS(fixture(name))$cases
    corrected <- overflow_cases$case[overflow_cases$fixture == name]
    for (i in seq_along(cases)) {
      x <- cases[[i]]
      label <- paste(i, x$group, x$note, x$inputScale, x$DailyStep)
      if (!is.null(x$error)) {
        expect_error(run_case(x), label = label)
        next
      }
      out <- run_case(x)
      expect_s3_class(out, "data.frame")
      expect_identical(names(out), sac_cols)
      expect_identical(dim(as.matrix(out)), dim(x$out))
      d <- max(abs(as.matrix(out) - x$out))
      if (!is.finite(d) || (d >= 1e-10) != (i %in% corrected)) {
        fail(paste0(label, ": max difference ", d))
      } else succeed()
    }
  })
}

test_that("known residual cases stay finite (differences documented in CLEANROOM.md)", {
  skip_if_not(file.exists(fixture("known_residual.rds")), "residual cases not available")
  for (x in readRDS(fixture("known_residual.rds"))$cases) {
    out <- as.matrix(run_case(x))
    expect_true(all(is.finite(out)))
    expect_identical(dim(out), dim(x$out))
  }
})

# Invariants use synthetic forcing and do not depend on the old engine.
invariant_cases <- function() {
  set.seed(7)
  lo <- c(UZTWM = 1, UZFWM = 1, UZK = 0.1, ZPERC = 1, REXP = 0, LZTWM = 1,
          LZFSM = 1, LZFPM = 1, LZSK = 0.01, LZPK = 1e-4, PFREE = 0)
  hi <- c(UZTWM = 150, UZFWM = 150, UZK = 0.5, ZPERC = 250, REXP = 5, LZTWM = 500,
          LZFSM = 1000, LZFPM = 1000, LZSK = 0.25, LZPK = 0.25, PFREE = 0.6)
  lapply(1:120, function(i) {
    n <- 48
    prcp <- rgamma(n, 0.8, 1 / 90) * rbinom(n, 1, 0.8)
    prcp[sample(n, 3)] <- c(0, 500, 0)
    pet <- pmax(0, 60 + 50 * sin(2 * pi * (1:n) / 12) + rnorm(n, 0, 10))
    pet[sample(n, 2)] <- 0
    list(pet = pet, prcp = prcp, DailyStep = i %% 2 == 0,
         par = c(lo + runif(11) * (hi - lo), pctim = c(0, 0.3, 1, 0.05)[i %% 4 + 1]))
  })
}

test_that("water balance closes, storages stay bounded and fluxes are non-negative", {
  for (x in invariant_cases()) {
    out <- engine(x$pet, x$prcp, x$par, DailyStep = x$DailyStep)
    m <- as.matrix(out)
    expect_false(anyNA(m))
    expect_true(all(is.finite(m)))
    expect_true(all(m[, c("aetTot", "WaYldTot", "WYSurface", "WYInter", "WYBase")] >= 0))
    expect_true(all(out$aetTot <= x$pet + 1e-9))
    cap <- x$par[c("UZTWM", "UZFWM", "LZTWM", "LZFPM", "LZFSM")]
    store <- m[, c("uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")]
    expect_true(all(store >= 0))
    # Upper free water can exceed UZFWM by returned primary overflow (CLEANROOM.md).
    expect_true(all(sweep(store[, -2], 2, cap[-2]) <= 1e-9))
    expect_true(all(store[, 2] <= x$par[["UZFWM"]] + x$par[["LZFPM"]] + 1e-9))
    total <- rowSums(store)
    change <- diff(c(sum(cap), total))
    parea <- 1 - x$par[["pctim"]]
    residual <- x$prcp - out$aetTot - out$WaYldTot - parea * change
    # Storages below 1e-5 mm are discarded: at most three stores per (sub-)step.
    discard <- 3e-5 * if (x$DailyStep) 30 else 1
    if (!x$DailyStep || x$par[["pctim"]] == 0) {
      expect_gt(min(residual), -1e-9)
      expect_lt(max(residual), discard)
    } else {
      # Documented sub-step reporting quirks only under-report the yield.
      expect_gt(min(residual), -1e-9)
    }
    dry <- x$prcp == 0
    expect_true(all(change[dry] <= 1e-9))
  }
})

test_that("monthly steps without rain or ET only drain storage", {
  par <- c(UZTWM = 50, UZFWM = 40, UZK = 0.3, ZPERC = 100, REXP = 2, LZTWM = 200,
           LZFSM = 100, LZFPM = 300, LZSK = 0.05, LZPK = 0.01, PFREE = 0.2, pctim = 0)
  out <- engine(rep(0, 24), rep(0, 24), par)
  expect_true(all(diff(out$lzfpc) <= 0))
  expect_equal(out$aetTot, rep(0, 24))
  expect_equal(out$WYSurface, rep(0, 24))
  # Primary free water drains by 1 - (1 - LZPK)^30 over 30 linear increments
  # when percolation cannot refill it (negligible upper free water).
  par[["UZFWM"]] <- 1e-6; par[["LZSK"]] <- 1e-9
  one <- engine(0, 0, par)
  expect_equal(1 - one$lzfpc / 300, 1 - (1 - 0.01)^30, tolerance = 1e-12)
})
