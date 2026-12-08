# SAC-SMA function
sacramento.sim <-
    function(DATA,SoilPars,
             etmult = 1, dt = 1,
             uztwc_0=0.5,uzfwc_0=0.5,
             lztwc_0=0.5,lzfsc_0=0.5,lzfpc_0=0.5,
             adimc_0=0.5,min_ninc=20,
             return_state = FALSE)
    {
        stopifnot(c("P","E") %in% colnames(DATA))
        if(sum(names(SoilPars) %in% c("UZTWM","UZFWM","UZK", "ZPERC",  "REXP", "LZTWM", "LZFSM", "LZFPM",  "LZSK",  "LZPK", "PFREE"))==11){
            uztwm  <-  SoilPars["UZTWM"]    # Upper zone tension water capacity [mm]
            uzfwm  <-  SoilPars["UZFWM"]    # Upper zone free water capacity [mm]
            lztwm  <-  SoilPars["LZTWM"]    # Lower zone tension water capacity [mm]
            lzfpm  <-  SoilPars["LZFPM"]    # Lower zone primary free water capacity [mm]
            lzfsm  <-  SoilPars["LZFSM"]    # Lower zone supplementary free water capacity [mm]
            uzk    <-  SoilPars["UZK"]    # Upper zone free water lateral depletion rate [1/day]
            lzpk   <-  SoilPars["LZPK"]    # Lower zone primary free water depletion rate [1/day]
            lzsk   <-  SoilPars["LZSK"]    # Lower zone supplementary free water depletion rate [1/day]
            zperc  <-  SoilPars["ZPERC"]    # Percolation demand scale SoilParsameter [-]
            rexp   <-  SoilPars["REXP"]   # Percolation demand shape parameter [-]
            pfree  <-  SoilPars["PFREE"]   # Percolating water split parameter (decimal fraction)
            pctim  <-  SoilPars["pctim"]   # Impervious fraction of the watershed area (decimal fraction)
            adimp  <- 0 #   SoilPars["adimp"]   # Additional impervious areas (decimal fraction)
            riva   <- 0 #   SoilPars[14]   # Riparian vegetation area (decimal fraction)
            side   <- 0 #   SoilPars[15]   # The ratio of deep recharge to channel base flow [-]
            rserv  <- 0 #   SoilPars[16]   # Fraction of lower zone free water not transferrable (decimal fraction)
        }else{
            print("Input soil parameter is missing")
        }

        xpar <-
            c(uztwm, uzfwm, uzk, pctim, adimp, zperc, rexp,
              lztwm, lzfsm, lzfpm, lzsk, lzpk, pfree)

        P <- DATA[,"P"]
        E <- DATA[,"E"]
        # A stateful water balance cannot silently replace missing forcing with zero.
        bad <- !is.finite(P) | !is.finite(E)
        if (any(bad)) stop("SAC-SMA requires finite P and E for every time step.")
        ## NOTE: there is no pure.R.code implementation
        if (return_state) {
            states <- .C("sma_sac_state", PACKAGE = "rWaSSI",
                         as.double(P),
                         as.double(E),
                         as.integer(NROW(DATA)),
                         as.double(xpar),
                         as.double(etmult),
                         as.double(dt),
                         U = double(NROW(DATA)),
                         AET = double(NROW(DATA)),
                         uztwc = double(NROW(DATA)),
                         uzfwc = double(NROW(DATA)),
                         lztwc = double(NROW(DATA)),
                         lzfsc = double(NROW(DATA)),
                         lzfpc = double(NROW(DATA)),
                         adimc = double(NROW(DATA)),
                         sett = double(NROW(DATA)),
                         se1 = double(NROW(DATA)),
                         se3 = double(NROW(DATA)),
                         se4 = double(NROW(DATA)),
                         se5 = double(NROW(DATA)),
                         roimp = double(NROW(DATA)),
                         sdro = double(NROW(DATA)),
                         ssur = double(NROW(DATA)),
                         sif = double(NROW(DATA)),
                         bfp = double(NROW(DATA)),
                         bfs = double(NROW(DATA)),
                         bfcc = double(NROW(DATA)),
                         as.double(uztwc_0),as.double(uzfwc_0),
                         as.double(lztwc_0),as.double(lzfsc_0),as.double(lzfpc_0),
                         as.double(adimc_0),
                         as.integer(min_ninc))
            for(i in c(7:13,22:26)) attributes(states[[i]]) <- attributes(P)
            ans <- do.call(cbind,states[c(7:13,22:26)])|>
                data.frame()|>
                dplyr::rename(WaYldTot=U,aetTot=AET,WYBase=bfcc,WYSurface=ssur,WYInter=sif)
            return(ans)
        } else {
            states <- .C("sma_sac", PACKAGE = "rWaSSI",
                         as.double(P),
                         as.double(E),
                         as.integer(NROW(DATA)),
                         as.double(xpar),
                         as.double(etmult),
                         as.double(dt),
                         U = double(NROW(DATA)),
                         AET = double(NROW(DATA)),
                         as.double(uztwc_0),as.double(uzfwc_0),
                         as.double(lztwc_0),as.double(lzfsc_0),as.double(lzfpc_0),
                         as.double(adimc_0),
                         as.integer(min_ninc))
            ## make it a time series object again
            for(i in 7:8) attributes(states[[i]]) <- attributes(P)
            ans <- do.call(cbind,states[7:8])
            ## re-insert missing values
            ans[bad,] <- NA
            return(ans)
        }
    }

sacramento.ranges <- function()
    list(uztwm = c(1, 150),
         uzfwm = c(1, 150),
         uzk = c(0.1, 0.5),
         pctim = c(0.000001, 0.1),
         adimp = c(0, 0.4),
         zperc = c(1, 250),
         rexp = c(0, 5),
         lztwm = c(1, 500),
         lzfsm = c(1, 1000),
         lzfpm = c(1, 1000),
         lzsk = c(0.01, 0.25),
         lzpk = c(0.0001, 0.25),
         pfree = c(0, 0.6))


# Run all lcs
sacSma_Wastershed <- function(pet,prcp,sim.dates,soil_pars,Imp.lcs=NULL,DailyStep=TRUE) {

    # Set these soil to 0
    soil_pars["adimp"]<-0;soil_pars["pctim"]<-0;
    output_lcs<-list()
    for (i in 1:ncol(pet)){
        pet_lc<-pet[,i]
        da_lc<-data.frame(E=pet_lc,P=prcp)
        HydroTestData <- as.zooreg(zoo(da_lc, order.by = sim.dates$Seq_date))
        #if(DailyStep) HydroTestData<-f_m2d(HydroTestData,sim.dates)
        if(DailyStep) HydroTestData<-f_m2d(HydroTestData)

        if(!is.null(Imp.lcs)) soil_pars["pctim"]<-Imp.lcs[i]

        output_lc<-sacramento.sim(HydroTestData,soil_pars,return_state = T)
        if(DailyStep) output_lc<-f_d2m(output_lc,sim.dates)
        output_lcs<-c(output_lcs,list(output_lc))
    }

    return(output_lcs)
}



#' Run SAC-SMA Model on Monthly Data
#'
#' This function applies the SAC-SMA hydrological model to monthly potential
#' evapotranspiration and precipitation data for different land cover types.
#'
#' @param hru_lc_pet Matrix of potential evapotranspiration for each land cover type.
#' @param prcp Vector of precipitation data.
#' @param par List of parameters for the SAC-SMA model.
#' @param Imp.lcs Optional vector of impervious land cover scores, which adjust the 'pctim' parameter.
#' @return A list of SAC-SMA model outputs for each land cover type.
#' @examples
sacSma_monthly <- function(hru_lc_pet, prcp, par, Imp.lcs = NULL) {
  output_lcs <- list()  # Initialize an empty list to store outputs

  for (lc_id in 1:ncol(hru_lc_pet)) {
    # Ensure the subset is treated as a vector
    hru_vector <- hru_lc_pet[, lc_id, drop = TRUE]

    # Adjust 'pctim' parameter based on Imp.lcs if provided
    if (!is.null(Imp.lcs) && lc_id <= length(Imp.lcs)) {
      par["pctim"] <- Imp.lcs[lc_id]
    }

    # Apply the sacSma model to the vector
    output_lcs[[lc_id]] <- sacSma(hru_vector, prcp, par)
  }

  return(output_lcs)  # Return the list of outputs
}
