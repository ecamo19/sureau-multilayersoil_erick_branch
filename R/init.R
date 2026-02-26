# initSurEau
#' @title Initialise SurEau-Ecos
#' @description Initialise the model with regard to dependencies on options,
#' climate forcing, and parameters
#' @param opt model options, see [create.modeling.options()]
#' @param parSoil soil parameters, see [create.soil.parameters()]
#' @param parPlant vegetation parameters, see [create.vegetation.parameters()]
#' @param datMeteo climate data, see [create.climate.data()]
#' @return returns a closure to access SurEau-Ecos objects
#' @export
#' @examples
#' # TODO
initSurEau <- function(opt, parSoil, parPlant, datMeteo) {
  # force-evaluate the specified arguments with the function call to prevent
  # tricky errors with R's lazy evaluation
  for (arg in objects(all.names = TRUE)) {
    eval(expr = parse(text = arg), envir = NULL)
  }
  
  #-- model options
  
  getOptions <- function() {
    opt
  }
  # a setOpt should not be possible, since changing options after init is a bad,
  # idea, right?
  
  
  #-- parameterisation
  #
  #   re-create all provided parameter-lists with create.<par>.parameters to
  #   ensure no manually changed values are used without their dependencies
  parSoil <- parSoil[names(parSoil) %in% names(.paramSoilDefaults())]
  parSoil <- do.call(what = "create.soil.parameters", args = parSoil)
  parPlant <- parPlant[names(parPlant) %in% names(.paramVegetationDefaults())]
  parPlant <- do.call(what = "create.vegetation.parameters", args = parPlant)
  parPlant <- initParPlant(parPlant = parPlant, parSoil = parSoil, opt = opt)
  # parSoil needs to be initialised after parPlant, because of some dependencies
  # on root parameters
  # TODO: find a cleaner solution
  parSoil <- initParSoil(parSoil = parSoil, parPlant = parPlant)
  
  # parMeteo <- ... # not needed?
  
  getParSoil <- function() {
    parSoil
  }
  setParSoil <- function(...) {
    par <- getParSoil()
    # select only the parameters that are needed for parameter-list creation
    par <- par[names(par) %in% names(.paramSoilDefaults())]
    
    # modify the specified parameters in par and then re-run the parameter-list
    # creation with updated parameter list
    newPar <- list(...)
    par[names(newPar)] <- newPar
    par <- do.call(what = "create.soil.parameters", args = par)
    
    # re-init to update dependent parameters as well
    parSoil <<- initParSoil(parSoil = par, parPlant = parPlant)
  }
  
  getParPlant <- function() {
    parPlant
  }
  setParPlant <- function(...) {
    par <- getParPlant()
    # select only the parameters that are needed for parameter-list creation
    par <- par[names(par) %in% names(.paramVegetationDefaults())]
    
    # modify the specified parameters in par and then re-run the parameter-list
    # creation with updated parameter list
    newPar <- list(...)
    par[names(newPar)] <- newPar
    par <- do.call(what = "create.vegetation.parameters", args = par)
    
    # re-init to update dependent parameters as well
    parPlant <<- initParPlant(parPlant = par, parSoil = parSoil, opt = opt)
    
    # parSoil needs to be initialised after parPlant, because of some dependencies
    # on root parameters 
    parSoil <<- initParSoil(parSoil = parSoil, parPlant = parPlant)
  }
  
  getDatMeteo <- function() {
    datMeteo
  }
  
  
  #-- model data (state variables)
  
  soil <- initSoil(soil_parameters = parSoil, vegetation_parameters = parPlant)
  plant <- initPlant(parPlant = parPlant)
  meteo <- initClimate(climate = datMeteo, modeling_options = opt)
  
  getSoil <- function() {
    soil
  }
  setSoil <- function(x) {
    # x should be a soil variables object, i.e. WBsoil
    soil <<- x
  }
  getPlant <- function() {
    plant
  }
  setPlant <- function(x) {
    # x should be a plant variables object, i.e. WBveg
    plant <<- x
  }
  getMeteo <- function() {
    meteo
  }
  # setMeteo is not a useful function, right?
  
  
  #-- diagnostics
  
  printDiagnostics <- function() {
    cat("\n")
    
    #-- meteo diagnostics
    
    cat(paste(nrow(meteo), "days were selected in the input climate file, covering the period:",
                paste(unique(range(meteo$Year)), collapse = " - ")), fill = 1)
    
    
    #-- soil diagnostics
    
    # check offSetPsoil
    if (any(parSoil$offSetPsoil != 0)) {
      cat(paste("There is an offset on Psoil of", paste(parSoil$offSetPsoil, collapse = ", "), "MPa in the respective layers"), fill = 1)
    }
    # check Psoil at field capacity
    cat(paste("Psoil at field capacity is", paste(parSoil$PsoilAtFieldCapacity, collapse = ", "), "MPa in the respective layers"), fill = 1)
    cat(paste("You are using", parSoil$PTF, "pedotransfer formulation"), fill = 1)
    # For diagnositc (RU)
    parSoil$V_soil_storage_capacity_wilt <- sum(parSoil$V_field_capacity) - sum(parSoil$V_wilting_point)
    parSoil$V_soil_storage_capacity_res <- sum(parSoil$V_field_capacity) - sum(parSoil$V_residual_capacity)
    cat(paste("Available water capacity (wilting point):", parSoil$V_soil_storage_capacity_wilt, "mm"), fill = 1)
    cat(paste("Available water capacity (residual):", parSoil$V_soil_storage_capacity_res, "mm"), fill = 1)
    
    
    #-- plant diagnostics
    
    # Compute TAW @TLP @P12 & @P50
    
    TLP <- compute_TLP(PiFT = parPlant$PiFullTurgor_Leaf, Esymp = parPlant$epsilonSym_Leaf)
    
    if(parSoil$PTF == "VG") {
      theta_AtTLP <- compute_thetaAtGivenPSoil(PsiTarget = abs(parPlant$PsiTLP_Leaf),  
                                               thetaRes = parSoil$residual_capacity , 
                                               thetaSat = parSoil$saturation_capacity, 
                                               alpha_vg = parSoil$alpha_vg, 
                                               n_vg = parSoil$n_vg)
      theta_AtP50 <- compute_thetaAtGivenPSoil(PsiTarget = abs(parPlant$P50_VC_Leaf), 
                                               thetaRes = parSoil$residual_capacity , 
                                               thetaSat = parSoil$saturation_capacity,
                                               alpha_vg = parSoil$alpha_vg,
                                               n_vg = parSoil$n_vg)
      
    } else if(parSoil$PTF == "Campbell") {
      theta_AtTLP <- compute_thetaAtGivenPSoil_Camp(PsiTarget = parPlant$PsiTLP_Leaf, 
                                                    thetaSat = parSoil$saturation_capacity, 
                                                    psie = parSoil$psie_camp, 
                                                    b = parSoil$b_camp)
      theta_AtP50 <- compute_thetaAtGivenPSoil_Camp(PsiTarget = parPlant$P50_VC_Leaf, 
                                                    thetaSat = parSoil$saturation_capacity, 
                                                    psie = parSoil$psie_camp, 
                                                    b = parSoil$b_camp)
    }
    
    TAW_AtTLP <- sum(parSoil$V_field_capacity - convert_FtoV(theta_AtTLP, parSoil$RFC, parSoil$layer_thickness))
    TAW_AtP50 <- sum(parSoil$V_field_capacity - convert_FtoV(theta_AtP50, parSoil$RFC, parSoil$layer_thickness))
    
    cat(paste0("Available water capacity @Tlp (", parSoil$PTF, "): ", TAW_AtTLP, ' mm'), fill = 1)
    cat(paste0("Available water capacity @P50 (", parSoil$PTF, "): ", TAW_AtP50, ' mm'), fill = 1)
    
    
    # additional diagnostics nico 2024/09/06
    cat(paste("Your are using  Stomatal regulation of type:",
              opt$transpirationModel),
        fill = 1)
    cat(paste("Your are using  Stomatal regulation of type:", opt$stomatalRegFormulation),
        fill = 1)
    cat(paste("Your plant has the following key parameters:"), fill = 1)
    cat(paste("LAImax is:" , parPlant$LAImax), fill = 1)
    cat(paste("P50 & slope (leaf xylem):",
              paste(parPlant$P50_VC_Leaf, parPlant$slope_VC_Leaf, sep = " & ")),
        fill = 1)
    cat(paste("P50 & slope (stem xylem):",
              paste(parPlant$P50_VC_Stem,parPlant$slope_VC_Stem, sep = " & ")),
        fill = 1)
    
    if(opt$stomatalRegFormulation == "Sigmoid") {
      cat(paste("Start and Full stomatal closure are:" ,
                paste(parPlant$P12_gs,parPlant$P88_gs, sep = " & ")), fill = 1)
    } else if(opt$stomatalRegFormulation == "Turgor") {
      cat(paste("Start of stomatal closure (TLP/2) and Full stomatal closure (TLP) are:",
                 paste(TLP/2 ,TLP, sep = " & ")),
          fill = 1)
    }
    
    cat(paste("gmin at 20°C is:" , parPlant$gmin20), fill = 1)
    cat(paste("Kplant max is:" , parPlant$k_PlantInit), fill = 1)
    #cat(paste("Gsmax is:" , parPlant$), fill = 1)
    
    cat("\n")
  }
  
  
  #-- return all defined functions
  
  .env <- environment()
  ret <- ls(envir = .env)
  names(ret) <- ret
  ret <- lapply(X = ret, FUN = function(x) get(x = x, envir = .env))
  ret <- ret[do.call(what = "c", args = lapply(X = ret, FUN = "is.function"))]
  return(ret)
}
