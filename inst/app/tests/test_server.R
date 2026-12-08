# Run from app root: Rscript --vanilla tests/test_server.R [input_tables_directory]
suppressPackageStartupMessages({source('global.R');srv<-source('server.R')$value})
args <- commandArgs(TRUE)
root <- normalizePath(if (length(args)) args[1] else 'tests/fixtures')
runtime_test <- tempfile('rwassi_server_test_'); dir.create(runtime_test)
rwassi_runtime_root <- function() runtime_test
upload <- function(fname) data.frame(name=fname,size=file.info(file.path(root,fname))$size,type='text/csv',datapath=file.path(root,fname))
shiny::testServer(srv, {
 session$setInputs(dateSimulation=as.Date(c('2001-01-01','2001-12-01')),StationID=if (length(args)) as.character(read.csv(file.path(root,'Cellinfo.csv'))$WS_ID[1]) else '0',Input_pet_adj=1,simActionMode='baseline',Input_RunStep=FALSE,Input_RunPET=FALSE,Input_routingmethod='Area-weighted',plotsimOut='WaYldTot',plotvars='Q')
 session$setInputs(Input_climate=upload('Climate.csv'),Input_LAI=upload('LAI.csv'),Input_cellinfo=upload('Cellinfo.csv'),Input_soilinfo=upload('Soilinfo.csv'),Input_Impinfo=upload('Impinfo.csv'),Input_PETinfo=if (file.exists(file.path(root,'PETinfo.csv'))) upload('PETinfo.csv') else NULL)
 session$setInputs(readdata=1)
 # Synthetic boundary geometry exercises completed-run snapshots independently of model areas.
 ws_ids <- as.character(read.csv(file.path(root,'Cellinfo.csv'))$WS_ID)
 polygons <- lapply(seq_along(ws_ids),function(i) {
   x <- 145+i/100
   sf::st_polygon(list(matrix(c(x,-38,x+.005,-38,x+.005,-37.995,x,-37.995,x,-38),ncol=2,byrow=TRUE)))
 })
 boundary <- sf::st_sf(WS_ID=ws_ids,geometry=sf::st_sfc(polygons,crs=4326))
 assign('WatershedShp',boundary,envir=environment(f_validate_sim_request))
 session$setInputs(runSimulation=1)
 resultOutput <- get('resultOutput',envir=environment(f_validate_sim_request))
 cat(inforprint$simulating,'\n')
 stopifnot(isTRUE(resultOutput$run_complete), nrow(resultOutput$Station_output)==12)
 stopifnot(identical(resultOutput$watershed,boundary),identical(f_current_run_bundle()$watershed,boundary))
 first <- resultOutput$run_dir
 a<-read.csv(file.path(first,'Output_outlet_annual_TS.csv'))
 stopifnot(abs(a$lztwc-mean(resultOutput$Station_output$lztwc))<1e-8, a$n_months==12)
 stopifnot(file.exists(file.path(first,'Effective_inputs.rds')))
 snapshot <- readRDS(file.path(first,'Effective_inputs.rds'))
 stopifnot(identical(snapshot$settings$DailyStep,FALSE))
 zipped <- output$downloadoutputData
 content <- utils::unzip(zipped,list=TRUE)$Name
 stopifnot(any(grepl('Effective_inputs.rds',content)),any(grepl('Code_hashes.csv',content)))
 writeLines('sentinel',file.path(first,'SENTINEL.csv'))
 session$setInputs(runSimulation=2)
 resultOutput <- get('resultOutput',envir=environment(f_validate_sim_request))
 second <- resultOutput$run_dir
 stopifnot(isTRUE(resultOutput$run_complete), first!=second,!file.exists(file.path(second,'SENTINEL.csv')))
 zipped2 <- output$downloadoutputData
 stopifnot(!any(grepl('SENTINEL',utils::unzip(zipped2,list=TRUE)$Name)))
 if (file.exists(file.path(root,'routing_FROM_TO.csv'))) {
 # Deliberately different upstream output order must preserve outlet weighting and LC IDs.
 baseline <- resultOutput$Station_output
 baseline_lc <- resultOutput$Output_lc_monthly$WaYldTot
 session$setInputs(StationID='6',Input_routpar=upload('routing_FROM_TO.csv'),runSimulation=3)
 resultOutput <- get('resultOutput',envir=environment(f_validate_sim_request))
 stopifnot(isTRUE(resultOutput$run_complete))
 stopifnot(isTRUE(all.equal(baseline$WaYldTot,resultOutput$Station_output$WaYldTot,tolerance=1e-10)))
 got <- resultOutput$Output_lc_monthly$WaYldTot
 got <- got[order(got$WS_ID,got$Date),];row.names(got)<-NULL
 baseline_lc <- baseline_lc[order(baseline_lc$WS_ID,baseline_lc$Date),];row.names(baseline_lc)<-NULL
 stopifnot(isTRUE(all.equal(got,baseline_lc,tolerance=1e-10)))
 # Service upstream totals use the topology captured by this completed run.
 effective <- get('data_simulation',envir=environment(f_validate_sim_request))
 services_run <- list(results=resultOutput,cellinfo=effective$Cellinfo)
 service_ids <- rwassi_services_upstream(services_run,'6')
 service_months <- rwassi_services_monthly(services_run,service_ids)
 service_area <- sum(effective$Cellinfo$Area_m2[as.character(effective$Cellinfo$WS_ID) %in% service_ids])
 stopifnot(isTRUE(all.equal(resultOutput$routing_network$links,read.csv(file.path(root,'routing_FROM_TO.csv')),check.attributes=FALSE)),
   isTRUE(all.equal(service_months$Water_yield_m3,resultOutput$Station_output$WaYldTot*service_area/1000,tolerance=1e-10)))
 }
 # An older bundle without result-level geometry restores its saved watershed.
 bundle <- f_current_run_bundle()
 bundle$current_run$results$watershed <- NULL
 f_restore_bundle(bundle)
 restored <- get('resultOutput',envir=environment(f_validate_sim_request))
 stopifnot(identical(restored$watershed,boundary))
 cat('SERVER TEST PASSED; two isolated runs, annual states and archive snapshots verified\n')
})
