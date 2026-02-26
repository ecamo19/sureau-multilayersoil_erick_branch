# TODO: include functionality to write to R object instead of file if no file is to be written

# runSurEau
#' @title Main function to run SurEau-Ecos
#' @description
#' A short description...
#' 
#' @param x an object returned by  [initSurEau()]
#' @return Model data is written according to [create.modeling.options()]. Nothing is returned.
#' @export
#' @details
#' Additional details...
#' 
#' @examples
#' # TODO: add launcher_example.R in here or add as a vignette
runSurEau <- function(x, # x is the object returned by initSurEau()
                      # Test GR
                      deepWater = FALSE) {
  
  if (length(get_missing_args())) stop("missing arguments without defaults: ", paste(get_missing_args(), collapse = ", "))
  
  
  
  # temporary solution until sureau properly works with its data management object
  modeling_options <- x$getOptions()
  soil_parameters <- x$getParSoil()
  vegetation_parameters <- x$getParPlant()
  climate_data <- x$getMeteo()
  
  
  
  timelog <- timeIncrementer()
  timelog$start("sim")
  
  
  if(modeling_options$printProg) {
    doys <- modeling_options$yearStart:modeling_options$yearEnd
    doys <- as.numeric(strftime(as.POSIXct(x = paste0(doys, "-12-31"), format = "%Y-%m-%d"), format = "%j"))
    # limit output interval to 1 second, since very slow values slow down the
    # simulation considerably
    # TODO: technically the progress output should only take a few milliseconds
    #       for a whole year, but for some reasons it takes several seconds. it
    #       is as computationally efficient as R native txtProgressBar() though,
    #       since that also slows down considerably (but why not just as much?)
    
    progbar <- progress(end = sum(doys), update_interval = 1)
    progbar(x = 0, msg = "Starting SurEau", force = TRUE)
  }
  
  
  # only create output file if outputPath is defined
  if (!is.null(modeling_options$outputPath)) {
    timelog$start("write")
    # initialise writer
    WBwriter <- writeWB(fpath = modeling_options$outputPath)
    timelog$end("write")
  }
  
  # get contingencyTable for all resolutions
  # TODO: contingencyTable can also be part of the model data management object
  contingencyTable <- get_contingencyTable(varnames = modeling_options$varnames,
                                           preset = modeling_options$outputType,
                                           resolution = NULL)
  # split contingencyTable by resolution to list
  res <- unique(contingencyTable$resolution)
  names(res) <- res
  contingencyTable <- lapply(X = res, function(x) {
    contingencyTable[contingencyTable$resolution == x,]
  })
  # get resolution specific contingencyTable
  cT_res <- contingencyTable[[modeling_options$outputResolution]]
  
 
  veg_var_list <- initPlant(vegetation_parameters) #  create vegetation from vegetation parameters
  soil_var_list <- initSoil(soil_parameters, vegetation_parameters) #  create soil from input parameters 
  
  
  # this is a temporary workaround until WBveg and WBsoil are properly
  # disassembled from their parameters in all other functions
  veg_var_list$params <- vegetation_parameters
  soil_var_list$params <- soil_parameters 
  
  
  # TODO: can the whole loop be re-done to easier grasp what is done? e.g.
  #       - yearly loop
  #         + initialize yearly variables (function that returns a list of all
  #           year yearly variables?)
  #         + daily loop
  #           ~ initialize daily variables (function that returns a list of all
  #             daily variables?)
  #           ~ hourly loop
  #           ~ results for subdaily resolution
  #         + result aggregation for daily resolution
  #       - result aggregation for yearly resolution
  #       - write results depending on resolution at the end of the yearly loop
  #         instead of writing at each respective part of the inner loops?
  
  # create list for yearly outputs
  output_yearly <- newWB()
  # @run@ ####
  # start loop on year
  for (YEAR in (modeling_options$yearStart:modeling_options$yearEnd)) {
    
    stopDeadPlant <- FALSE # set breaking conditions to allow to run on following years after death
    
    if (soil_parameters$resetSWC == T) {
      soil_var_list <- set_SWCtoFieldCapacity_WBsoil(soil_var_list)
    }
    
    veg_var_list <- yearlyInitialisation_WBveg(veg_var_list)
    
    # create list for daily outputs
    output_daily <- newWB()
    # Loop on days
    for (DAY in climate_data$Doy[climate_data$Year == YEAR]) {
      
      if(modeling_options$printProg) {
        progbar(x = 1, msg = sprintf(fmt = "Running year %d day %d", YEAR, DAY))
      }
      
      # Create WBclim for the day
      climDay <- new_WBclim(climate_data = climate_data, YEAR = YEAR, DOY = DAY)
      # LAI and update
      veg_var_list <- compute_pheno_WBveg(WBveg = veg_var_list, temperature = climDay$Tair_mean, DOY = DAY)
      # update reservoirs, Q and C 
      veg_var_list <- update_WBveg_LAIandStocks(WBveg = veg_var_list, modeling_options = modeling_options)
      # calculate Rn and ETP
      climDay <- compute_RnAndETP_WBclim(WBclim = climDay, WBveg = veg_var_list, RnFormulation = modeling_options$RnFormulation, ETPFormulation = modeling_options$ETPFormulation)
      # vegetation interceptedWaterAmount  and pptSoil with Interpception by the canopy
      veg_var_list <- compute_interception_WBveg(WBveg = veg_var_list, ppt = climDay$PPT)
      # veg_var_list$interceptedWaterAmount = 0 # AD 2024/06/01 remove
      # Infiltration / update soil water stocks / PsiSoil and KSoil
      
      # Test GR: set last soil layer always to FC
      if (deepWater) {
        soil_var_list <- set_SWCtoFieldCapacity_WBsoil(WBsoil = soil_var_list,
                                                       layers = soil_var_list$params$layers)
      }
      
      soil_var_list <- compute_infiltration_WBsoil(WBsoil = soil_var_list, pptSoil = veg_var_list$pptSoil)
      
      #veg_var_list$pptSoil = 0
      
      climHour <- new_WBclimHour(WBclim = climDay, WBveg = veg_var_list, modeling_options = modeling_options, PTcoeff = veg_var_list$params$PTcoeff)
      
      # kplant should be computed after rainfall
      # compute conductance soil+plant
      veg_var_list <- update_kplant_WBveg(veg_var_list, soil_var_list)
      
      
      output_subdaily <- newWB()
      # for the first hour tt is 0, last hour of the day is 23
      for (tt in seq_along(climHour$ETP)) {
        
        # TODO: this part should be simplified with sub-functions
        #       1. create a list with all necessary climate boundary conditions
        #       2. calculate vegetation variables
        #       3. calculate soil variables
        #       4. check if plant is dead
        #       5. process results of the calculation step
        
        
        #__ 1. calculate climate boundary conditions
        
        # set climate
        # 
        # for the first iteration, Clim_current and Clim_next are climate at 0h (no matter the time_step_evap) so the first
        # iteration of the model is from 0h to 0h in order to equilibrate initial values with 0h climate
        # Then any iteration brings model variables to Clim_next (which is printed in the outputs)
        
        # select climate of the h
        Clim_current <- lapply(climHour, function(x) x[max(tt - 1, 1)])
        # select climate of the next time step
        Clim_next <- lapply(climHour, function(x) x[tt])
        # interpolate climate variables
        # note: Clim_mid is not a list of "type" WBclimHour
        Clim_mid <- interp_WBclim(Clim_current, Clim_next, 0.5)
        
        # Split ETP climate in ETP soil and ETP veg AD 2024/06/01
        veg_var_list$ETP <- (1 - exp(-veg_var_list$params$K * veg_var_list$LAI)) * Clim_mid$ETP
        soil_var_list$ETP <- exp(-veg_var_list$params$K * veg_var_list$LAI)  * Clim_mid$ETP  # limitation by ETP depending on radiation reaching the soil
        
        
        #__ 2. calculate vegetation variables
        
        # ...
        
        # compute residual ETP after evaporation of rain intercepted by the canopy
        veg_var_list <- compute_evapoIntercepted_WBveg(veg_var_list)
        if ( veg_var_list$ETPr > 0 ) { # run only if veg_var_list$ETPr = 0 or veg_var_list$ETP ==> if you modified  compute_evapoIntercepted_WBveg, check below AD 2024/06/01
          Clim_current$ETPveg = (1 - exp(-veg_var_list$params$K * veg_var_list$LAI)) * Clim_current$ETP
          Clim_next$ETPveg    = (1 - exp(-veg_var_list$params$K * veg_var_list$LAI)) * Clim_next$ETP
        } else {
          Clim_current$ETPveg = 0
          Clim_next$ETPveg    = 0
        }
        
        timelog$start("solver")
        # Compute plant hydraulic to the next time step
        veg_var_list <- compute_plantNextTimeStep_WBveg(WBveg = veg_var_list, WBsoil = soil_var_list, Nhours = Clim_next$nHours, WBclim_current = Clim_current, WBclim_next = Clim_next, modeling_options = modeling_options) #,WBoutput=model_output)
        timelog$end("solver")
        
        # compute water storage in vegetation
        veg_var_list <- compute_waterStorage_WBveg(veg_var_list, VPD = Clim_next$VPD)
        
        
        #__ 3. calculate soil variables
        
        # update soil water stocks after T and water release and update psi and conductance
        # TODO with assign the values of the small time step could be updated exactly so that these final updates of soil could be removed
        # In theory the updatSoilWater is already consistent between the small time step and the large time step but it is not the case for soil evaporation
        if (soil_parameters$soilEvap) {
          soil_var_list <- compute_evaporationG_WBsoil(WBsoil = soil_var_list, Tair = Clim_mid$Tair_mean, RHair = Clim_mid$RHair, Nhours = Clim_next$nHours) # AD 2024/06/01
        }
        
        # update WBsoil after root water uptake
        # TODO: argument fluxEvap is misleading when root water uptake (or
        #       transpiration) is subtracted and not evaporation?
        #       basically the function just updates soil variables after a sink
        #       term is applied?
        soil_var_list <- update_soilWater_WBsoil(WBsoil = soil_var_list, fluxEvap = veg_var_list$fluxSoilToStem_mm)
        
        
        # Test GR: set last soil layer always to FC
        if (deepWater) {
          soil_var_list <- set_SWCtoFieldCapacity_WBsoil(WBsoil = soil_var_list,
                                                         layers = soil_var_list$params$layers)
        }
        
        
        #__ 4. check if plant is dead
        
        if (veg_var_list$PLC_Leaf >= modeling_options$thresholdMortatliy) {
          stopDeadPlant <- TRUE
          # break # remove AD 2024/06/01 to write the last time step
        }
        
        
        #__ 5. process results of the calculation step
        
        tmp_subdaily <- c(veg_var_list, soil_var_list, Clim_next,
                          list(datetime=as.POSIXct(x = as.character(climDay$Date)) + Clim_next$TIME * 60^2))
        # keep only variables present in contingencyTable
        tmp_subdaily <- tmp_subdaily[unique(contingencyTable[["subdaily"]]$name)]
        # rename variables to respective output name
        names(tmp_subdaily) <- contingencyTable[["subdaily"]]$variable[match(x = names(tmp_subdaily), table = contingencyTable[["subdaily"]]$name)]
        # add variables to WB
        # 
        output_subdaily <- updateWB(WB = output_subdaily, upd = tmp_subdaily, append = TRUE)
        
        if (stopDeadPlant == T) {
          break
        }
      } # end loop on hours
      
      
      # aggregation of subdaily values to daily
      if (modeling_options$outputResolution != "subdaily") {
        timelog$start("aggregate")
        output_subdaily <- aggregateWB(WB = output_subdaily, contingencyTable = contingencyTable[["daily"]])
        timelog$end("aggregate")
      }
      
      output_daily <- c(output_daily, output_subdaily)
      
      
      if (modeling_options$outputResolution == "yearly") {
        dayOfStomatalClosure <- if (output_daily[[length(output_daily)]]$daily_Psi_LApoMin < veg_var_list$params$P88_gs) {
          # as.numeric(strftime(datetime, format = "%j"))
          DAY
        } else {
          NA
        }
        
        dayOfDeath <- if (stopDeadPlant) {
          # as.numeric(strftime(datetime, format = "%j"))
          DAY
        } else {
          NA
        }
        
        output_daily <- updateWB(output_daily, append = FALSE,
                                 upd = list(dayOfStomatalClosure = dayOfStomatalClosure,
                                            dayOfDeath = dayOfDeath))
      }
      
      if (stopDeadPlant == T) {
        if(modeling_options$printProg) {
          progbar(x = 0, force = TRUE,
                  msg = sprintf(fmt = "Running year %d day %d. The plant is dead.\n", YEAR, DAY))
          # set progress bar to next year
          progbar(x = max(climate_data$Doy[climate_data$Year == YEAR]) - DAY,
                  msg = "Starting next year", force = TRUE)
        }
        break
      }
    } # end loop on days
    
    
    if (modeling_options$outputResolution == "yearly") {
      # aggregation of daily values to yearly
      timelog$start("aggregate")
      output_daily <- aggregateWB(WB = output_daily, contingencyTable = contingencyTable[["yearly"]])
      timelog$end("aggregate")
    }
    
    if (!is.null(modeling_options$outputPath)) {
      timelog$start("write")
      #browser()
      output_df <- convertWB2DF(WB = output_daily, vars = NULL)
      output_df$datetime <- format(x = output_df$datetime,
                                   format = eval(formals(fun = "readWB",
                                                         envir = getNamespace("sureau"))$timecol))
      # rounding values in output data frame
      output_df[colnames(output_df)] <- lapply(X = colnames(output_df), FUN = function(x) {
        # replace element count on values from vectors of length>1
        digits <- cT_res$digits[cT_res$variable == gsub(pattern = "_[0-9]+$",
                                                        replacement = "",
                                                        x = x)]
        if (is.na(digits)) {
          output_df[[x]]
        } else {
          round_commercial(x = output_df[[x]],
                           digits = digits)
        }
      })
      WBwriter(output_df)
      timelog$end("write")
    }
    
    # this part is only neccessary, when something is to be returned from the run function
    output_yearly <- c(output_yearly, output_daily)
    
    
    if(modeling_options$printProg) {
      # ensure to print progress at the end of the year
      progbar(x = 0, msg = sprintf(fmt = "Year %d complete", YEAR), force = TRUE)
    }
  } # end loop on years
  
  timelog$endAll()
  timelog$summary()
  invisible(output_yearly)
}
