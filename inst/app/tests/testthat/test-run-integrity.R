fixture <- function() {
  files <- c(Cellinfo="Cellinfo", Climate="Climate", LAI="LAI", Soilinfo="Soilinfo", Impinfo="Impinfo", PET="PETinfo")
  lapply(files, function(nm) read.csv(file.path("..", "fixtures", paste0(nm,".csv"))))
}
sim_dates <- function() {
  d <- seq(as.Date("2000-01-01"), as.Date("2001-12-01"), by="month")
  list(Seq_date=d, Start=as.Date("2001-01-01"), End=max(d), dateDays=lubridate::days_in_month(d),
       jdate=c(15,46,76,107,137,168,198,229,259,290,321,351)[lubridate::month(d)])
}

testthat::test_that("model is invariant to forcing row and land-cover column order", {
  d <- fixture(); sd <- sim_dates()
  base <- WaSSI(1,d,sd,DailyStep=FALSE,runPET=TRUE)
  shuffled <- lapply(d, function(x) x[rev(seq_len(nrow(x))), , drop=FALSE])
  for (nm in c("Cellinfo","Impinfo","PET","Soilinfo")) shuffled[[nm]] <- shuffled[[nm]][,rev(names(shuffled[[nm]]))]
  testthat::expect_null(f_checkInput(shuffled))
  testthat::expect_equal(WaSSI(1,shuffled,sd,DailyStep=FALSE,runPET=TRUE),base, tolerance=1e-12)
  daily <- WaSSI(1,d,sd,DailyStep=TRUE)
  testthat::expect_equal(WaSSI(1,shuffled,sd,DailyStep=TRUE), daily, tolerance=1e-12)
})

testthat::test_that("incorrect IDs, duplicates, missing months and forcing are rejected", {
  d <- fixture(); testthat::expect_null(f_checkInput(d))
  wrong <- d; wrong$Soilinfo$WS_ID <- wrong$Soilinfo$WS_ID+100
  testthat::expect_match(f_checkInput(wrong), "WS_ID set differs")
  wrong <- d; wrong$Climate <- wrong$Climate[-2,]
  testthat::expect_match(f_checkInput(wrong), "missing months")
  testthat::expect_error(WaSSI(1,wrong,sim_dates(),FALSE), "Missing forcing month")
  wrong <- d; wrong$LAI <- rbind(wrong$LAI,wrong$LAI[1,])
  testthat::expect_match(f_checkInput(wrong), "duplicate")
  wrong <- d; wrong$Climate$Ppt_mm[1] <- NA_real_
  testthat::expect_match(f_checkInput(wrong), "finite")
  p <- unlist(d$Soilinfo[1,-1]);names(p)<-toupper(names(p));p["pctim"]<-0.1
  testthat::expect_error(sacramento.sim(cbind(P=c(10,NA,5),E=c(2,2,2)),p,return_state=TRUE),"finite")
})

testthat::test_that("serial and parallel dispatch preserve both execution flags", {
  d <- fixture();sd <- sim_dates()
  for (daily in c(FALSE,TRUE)) for (pet in c(FALSE,TRUE)) {
    serial <- rwassi_run(c(2,1),d,sd,daily,pet,cores=1)
    parallel <- rwassi_run(c(2,1),d,sd,daily,pet,cores=2)
    testthat::expect_equal(serial,parallel,tolerance=1e-12)
    testthat::expect_equal(serial[[1]],WaSSI(2,d,sd,daily,pet),tolerance=1e-12)
  }
})

testthat::test_that("annual flux totals and state means report incomplete years", {
  d <- data.frame(Date=seq(as.Date("2001-01-01"),by="month",length.out=14),
                  lztwc=1:14,temp=20,prcp=10,GEP=2,snowpack=1)
  a <- rwassi_annual(d)
  testthat::expect_equal(a$lztwc,c(6.5,13.5))
  testthat::expect_equal(a$prcp,c(120,20))
  testthat::expect_equal(a$GEP,c(24,4))
  testthat::expect_equal(a$snowpack,c(1,1))
  testthat::expect_equal(a$n_months,c(12L,2L))
  testthat::expect_equal(a$complete_year,c(TRUE,FALSE))
})

testthat::test_that("watershed area is ellipsoidal and missing CRS is not invented", {
  poly <- sf::st_sf(WS_ID=1,geometry=sf::st_sfc(sf::st_polygon(list(matrix(c(-83,35,-82.9,35,-82.9,35.1,-83,35.1,-83,35),ncol=2,byrow=TRUE))),crs=4326))
  f <- tempfile(fileext=".gpkg");sf::st_write(poly,f,quiet=TRUE)
  testthat::expect_equal(f_read_Watershed(f)$Area_m2,
    as.numeric(lwgeom::st_geod_area(sf::st_geometry(poly))),tolerance=1e-8)
  unlink(f)
  poly <- sf::st_set_crs(poly, NA)
  f <- tempfile(fileext = ".shp");sf::st_write(poly, f, quiet = TRUE)
  testthat::expect_error(f_read_Watershed(f), "CRS is missing")
})

testthat::test_that("run paths cannot collide within the same second", {
  # Test runtime directories under testthat temp working directory, not shared exports.
  old <- getwd(); td <- tempfile();dir.create(td);setwd(td);on.exit(setwd(old))
  a <- rwassi_runtime_dir("simulation",run_stamp="same")
  b <- rwassi_runtime_dir("simulation",run_stamp="same")
  testthat::expect_false(identical(a,b));testthat::expect_true(dir.exists(a)&&dir.exists(b))
})

testthat::test_that("calibration retains months with missing Q and rejects forcing gaps", {
  d <- data.frame(Date=seq(as.Date("2000-01-01"),by="month",length.out=24),P=10,E=2,Q=1)
  d$Q[15] <- NA_real_
  testthat::expect_true(rwassi_check_calibration(d))
  testthat::expect_error(rwassi_check_calibration(d[-15,]),"continuous")
  d$P[15] <- NA_real_
  testthat::expect_error(rwassi_check_calibration(d),"finite")
})


testthat::test_that("skill metrics use finite pairs and reject undefined denominators", {
  testthat::expect_equal(f_NSE(c(1,2,100),c(1,2,NA)),1)
  testthat::expect_equal(f_RMSE(c(1,2,Inf),c(2,3,1)),1)
  testthat::expect_equal(f_Pbias(c(1,2,100),c(2,4,NA)),100)
  testthat::expect_true(is.na(f_NSE(c(1,1),c(1,2))))
  testthat::expect_true(is.na(f_Pbias(c(0,0),c(1,2))))
  testthat::expect_true(is.na(f_KGE(c(1,1),c(1,2))))
})

testthat::test_that("missing worker results are rejected", {
  original <- WaSSI
  assign("WaSSI", function(...) NULL, envir = .GlobalEnv)
  on.exit(assign("WaSSI", original, envir = .GlobalEnv))
  testthat::expect_error(rwassi_run(1,fixture(),sim_dates(),cores=1),"worker failed")
})

testthat::test_that("code identity names an installed commit only for matching sources", {
  app <- tempfile("app_"); installed <- tempfile("installed_")
  for (d in c(app, installed)) {
    dir.create(file.path(d, "R"), recursive = TRUE)
    writeLines(c("Package: rWaSSI", "Version: 9.9.9"), file.path(d, "DESCRIPTION"))
    writeLines("x <- 1", file.path(d, "global.R"))
    writeLines("y <- 2", file.path(d, "R", "a.R"))
  }
  withr::local_dir(app)
  code <- rwassi_code_files()
  source_line <- function(desc, dir = installed) grep("^Installed from:", rwassi_code_identity(code, desc, dir), value = TRUE)
  github <- list(Version = "9.9.9", RemoteType = "github", RemoteUsername = "owner",
                 RemoteRepo = "rWaSSI", RemoteSha = "abc123")
  local_sources <- "Installed from: local sources that do not match an installed rWaSSI package"
  testthat::expect_identical(source_line(github), "Installed from: github owner/rWaSSI@abc123")
  testthat::expect_identical(source_line(list(Version = "9.9.9")),
                             "Installed from: installed source package (no repository commit recorded)")
  # An older install, a missing install or edited sources are never credited with a commit.
  testthat::expect_identical(source_line(utils::modifyList(github, list(Version = "0.1.2"))), local_sources)
  testthat::expect_identical(source_line(NULL, ""), local_sources)
  writeLines("x <- 2", "global.R")
  testthat::expect_identical(source_line(github), local_sources)
})
