# Vegetation
#' @title Vegetation
#' @description parameter defaults for substitution, input check, and import conversion
#' @inheritParams create.vegetation.parameters
#' @return Default SurEau-Ecos soil parameters
#' @param stomatalRegFormulation the type of regulation to be used for stomatal response to leaf symplasmic water potential, either 'Sigmoid' (default) or 'PiecewiseLinear'
#' @param defoliation a logical value indicating whether trees should loose leaves when occurs.cavitation occurs of the above part of plant.  Defoliation starts only when PLC_Leaf > 10%.
#' @param thresholdMortatliy a numeric value indicating the PLC value (in % ) above which the plant is considered dead and simulation stops for the current year. Default value is 90 

.paramVegetationDefaults <- function(
    
  #__ Transpiration and microclimate general parameters
  K = as.double(0.5), # [-] / Light extinction coefficient of the vegetation layer
  
  transpirationModel = as.character('Jarvis'), # by default Jarvis stomatal model but can also be 'Granier' (transpiration is driven by LAI and PET),
  transpiGranierArgs = c(a = -0.006, b = 0.134, c = 0), #if Granier is used for the transpiraton, you can set the parameters of the ETR/ETP vs LAI polynom
  gmin20 = as.double(4), # [mmol/m2leaf/s] / Minimum conductance (gmin) at the reference temperature
  TPhase_gmin = as.double(37.5), # [degC] / Temperature for phase transition of minimum conductance
  Q10_1_gmin = as.double(1.2), # [-] / Q10 value for gmin = f(T) <= Tphase_gmin
  Q10_2_gmin = as.double(4.8), # [-] / Q10 value for gmin = f(T) > Tphase_gmin
  canopyStorageParam = as.double(1.5), # [l/m2leaf] / Depth of water that can be retained by leaves and trunks per unit of leaf area index (used to compute the canopy water storage capacity as a function of LAI)
  k_PlantInit = as.double(0.62), # [mmol/MPa/s/m2leaf] / Hydaulic conductance of the plant from soil to leaves
  
  
  
  #__ leaf parameters
  LAImax = as.double(4.5), # [m2/m2] max leaf area index
  P50_VC_Leaf = as.double(-3.4), # [MPa] / Water potential causing 50% Cavitation in the vulnerability curve
  slope_VC_Leaf = as.double(60), # [%/MPa] / Slope of the vulnerability curve
  epsilonSym_Leaf = as.double(10), # [MPa] / Modulus of elasticity in leaves
  PiFullTurgor_Leaf = as.double(-2.1), # [MPa] / Osmotic Potential at full turgor in leaves
  apoFrac_Leaf = as.double(0.4), # [-] / Apoplasmic Fraction in leaves
  symFrac_Leaf = as.double(0.4), # [-] / Symplasmic Fraction in leaves
  LDMC = as.double(570), # [mgMS/g] / Leaf dry matter content (measured for fully watered leaves)
  LMA = as.double(106), # [g/m2leaf] / Leaf mass per area
  C_LApoInit = as.double(1e-5),
  
  #__ Phenology
  Foliage = as.character("Evergreen"), # "Evergreen", "Deciduous", or "Forced"
  nbdayLAI = as.integer(21), # for Foliage == "Deciduous" and Foliage == "Forced"
  # Foliage == "Deciduous"
  Tbase = as.double(3),
  Fcrit = as.double(450),
  dayStart = as.integer(55),
  # Foliage == "Forced"
  dayStartForced = as.integer(40),
  dayEndForced = as.integer(220),
  #Defoliation with increasing leaf embolism 
  defoliation = as.logical(FALSE), #no defoliation as default (in general conifers tend to keep their leaves during drought while angiosperm defoliate)
  
  
  #__ stem parameters
  P50_VC_Stem = as.double(-3.4), # (MPa) P50 of the vulnerability curve to cavitation of the stem :  water potential causing 50% embolism (loss of hydraulic conductance)
  slope_VC_Stem = as.double(60), # (%/MPa)  slope of the vulnerability curve to cavitation of the stem :  slope at the inflexion point of the sigmoidal vulnerablity curve
  gmin_S = as.double(3), # conductance (gmin) of the stem
  PiFullTurgor_Stem = as.double(-2.1),  # Osmotic potential at full turgor of stem
  epsilonSym_Stem = as.double(10),  # Modulus of elasticity of the stem symplas
  
  vol_Stem = as.double(40), # The stem water volume (in mm)
  apoFrac_Stem = as.double(0.4), # The fraction of water in the stem apoplasm
  symFrac_Stem = as.double(0.2), # The fraction of water in the leaf apoplasm
  C_SApoInit = as.double(2e-5), # The stem apoplasm capacitance
  k_SSymInit = as.double(0.26), # the radiatal conductance from the stem symplasm to the stem apoplasm (on a leaf area basis)
  fTRBToLeaf = as.double(0.8), # a ratio that set the transpiring surface of stem and branches relative to the leaf transpiring surface
  
  
  #__ root parameters
  fRootToLeaf = as.double(1), # root to leaf ratio
  rootRadius = as.double(0.0002),
  rootDepthMax = as.double(NULL), # max depth to which roots reach
  rootDistributionModel = as.character("BRP"), # "LDR" for linear dose response or "BRP" for beta root profile
  # rootDistributionModel == "BRP"
  betaRootProfile = as.double(0.97), # parameter for the distribution of roots in the soil
  # rootDistributionModel == "LDR"
  rootZ50 = as.double(NULL), # depth at which root distribution is 50% for LDR model
  rootZ95 = as.double(NULL), # depth at which root distribution is 95% for LDR model
  
  
  #__ modeling options specific
  # The stomatalRegFormulation (Sigmoid as default, PiecewiseLinear and Turgor possible)
  stomatalRegFormulation = as.character("Sigmoid"), #"PiecewiseLinear" for using a linear reponse to water potential between PstartClosing and Pclose and "Turgor" for using the leaf PV curve parameters to compute turgor and regulation
  
  # stomatalRegFormulation == "PiecewiseLinear"
  PsiStartClosing = as.double(-0.5),
  PsiClose = as.double(-2),
  # stomatalRegFormulation == "Sigmoid"
  P12_gs = as.double(-2.07),
  P88_gs = as.double(-2.62),
  # stomatalRegFormulation == "Turgor"
  turgorPressureAtGsMax = as.double(2),
  
  # transpirationModel == "Jarvis"
  gCrown0 = as.double(45),
  gsMax = as.double(200),
  gsNight = as.double(20),
  JarvisPAR = as.double(0.006),
  Tgs_sens = as.double(17),
  Tgs_optim = as.double(25),
  
  # Parameters that were previously in modelling_options but that are more appropriate into vegetation.parameters
  thresholdMortality = as.double(90), #%, treshold embolism in the stem for mortality
  
  # ETPFormulation == "PT"
  PTcoeff = as.double(1.14)) {
  # # nice one-liner, but the version with get() is more flexible
  # lapply(X = formals(), FUN = function(x) eval(x))
  ret <- formals()
  for (ii in names(ret)) ret[[ii]] <- get(ii)
  return(ret)
}


# .paramsVegetationGroup
#' @title .paramsVegetationGroup
#' @description vegetation parameter group depending on parameter specification
#' @inheritParams create.vegetation.parameters
#' @return SurEau-Ecos group of vegetation parameters
.paramsVegetationGroup <- function(Foliage = c("Evergreen", "Deciduous", "Forced"),
                                   rootDistributionModel = c("BRP", "LDR"),
                                   stomatalRegFormulation = c("Turgor", "PiecewiseLinear", "Sigmoid"),
                                   transpirationModel = c("Granier", "Jarvis"),
                                   ETPFormulation = c("PT")) {
  # base parameters that are always required
  parBase <- c("K", "gmin20", "TPhase_gmin", "Q10_1_gmin", "Q10_2_gmin",
               "canopyStorageParam", "fTRBToLeaf", "k_PlantInit", "k_SSymInit",
               "LAImax", "P50_VC_Leaf", "slope_VC_Leaf", "epsilonSym_Leaf",
               "PiFullTurgor_Leaf", "apoFrac_Leaf", "symFrac_Leaf",
               "LDMC", "LMA", "C_LApoInit", "Foliage", "P50_VC_Stem",
               "slope_VC_Stem", "gmin_S", "PiFullTurgor_Stem",
               "epsilonSym_Stem", "apoFrac_Stem", "symFrac_Stem", "vol_Stem",
               "C_SApoInit", "fRootToLeaf", "rootRadius", "rootDepthMax",
               "rootDistributionModel")
  #browser()
  # optional parameters to be added to base parameters
  parOpt <- character()
  
  Foliage <- match.arg(Foliage)
  parOpt <- c(parOpt, if (Foliage == "Deciduous") {
    c("Tbase", "Fcrit", "dayStart", "nbdayLAI")
  } else if (Foliage == "Forced") {
    c("dayStartForced", "dayEndForced", "nbdayLAI")
  } else {
    # Foliage == "Evergreen"
    # add nothing
  })
  
  rootDistributionModel <- match.arg(rootDistributionModel)
  parOpt <- c(parOpt, if (rootDistributionModel == "BRP") {
    "betaRootProfile"
  } else {
    # rootDistributionModel == "LDR"
    c("rootZ50", "rootZ95")
  })
  
  stomatalRegFormulation <- match.arg(stomatalRegFormulation)
  parOpt <- c(parOpt, if (stomatalRegFormulation == "PiecewiseLinear") {
    c("PsiStartClosing", "PsiClose")
  } else if (stomatalRegFormulation == "Sigmoid") {
    c("P12_gs", "P88_gs")
  } else {
    # stomatalRegFormulation == "Turgor"
    "turgorPressureAtGsMax"
  })
  
  transpirationModel <- match.arg(transpirationModel)
  parOpt <- c(parOpt, if (transpirationModel == "Jarvis") {
    c("gCrown0", "gsMax","gsNight","JarvisPAR","Tgs_sens","Tgs_optim")
  } else {
    # transpirationModel == "Granier"
    # add nothing
  })
  
  ETPFormulation <- match.arg(ETPFormulation)
  # no case differentiation yet
  parOpt <- c(parOpt, "PTcoeff")
  
  return(c(parBase, parOpt))
}

# create.vegetation.parameters
#' @title Create vegetation parameters
#' @description Create a list wit the vegetation parameters to run [runSurEau()]
#' @param filePath path to a csv file containing parameter values
#' @param K ...
#' @param gmin20 ...
#' @param TPhase_gmin ...
#' @param Q10_1_gmin ...
#' @param Q10_2_gmin ...
#' @param canopyStorageParam ...
#' @param fTRBToLeaf ...
#' @param k_PlantInit ...
#' @param k_SSymInit ...
#' @param LAImax a numerical value indicating the maximum leaf area index of the stand (m2/m2)
#' @param P50_VC_Leaf ...
#' @param slope_VC_Leaf ...
#' @param epsilonSym_Leaf ...
#' @param PiFullTurgor_Leaf ...
#' @param apoFrac_Leaf ...
#' @param symFrac_Leaf ...
#' @param LDMC ...
#' @param LMA ...
#' @param C_LApoInit ...
#' @param Foliage ...
#' @param nbdayLAI ...
#' @param Tbase ...
#' @param Fcrit ...
#' @param dayStart ...
#' @param nbdayLAI ...
#' @param dayStartForced ...
#' @param dayEndForced ...
#' @param P50_VC_Stem ...
#' @param slope_VC_Stem ...
#' @param gmin_S ...
#' @param PiFullTurgor_Stem ...
#' @param epsilonSym_Stem ...
#' @param apoFrac_Stem ...
#' @param symFrac_Stem ...
#' @param vol_Stem ...
#' @param C_SApoInit ...
#' @param fRootToLeaf ...
#' @param rootRadius ...
#' @param rootDepthMax ...
#' @param rootDistributionModel ...
#' @param betaRootProfile ...
#' @param rootZ50 ...
#' @param rootZ95 ...
#' @param PsiStartClosing ...
#' @param PsiClose ...
#' @param P12_gs ...
#' @param P88_gs ...
#' @param turgorPressureAtGsMax ...
#' @param gCrown0 ...
#' @param gsMax ...
#' @param gsNight ...
#' @param JarvisPAR ...
#' @param Tgs_sens ...
#' @param Tgs_optim ...
#' @param PTcoeff ...
#' @return A list with vegetation parameters to run [runSurEau()] is returned
#' @export
#' @examples
#' # TODO
create.vegetation.parameters <- function(filePath,
                                         
                                         #__ vegetation parameters
                                         # general
                                         K, gmin20, TPhase_gmin,
                                         Q10_1_gmin, Q10_2_gmin,
                                         canopyStorageParam, fTRBToLeaf,
                                         k_PlantInit, k_SSymInit,
                                         
                                         # leaf
                                         LAImax, P50_VC_Leaf, slope_VC_Leaf,
                                         epsilonSym_Leaf, PiFullTurgor_Leaf,
                                         apoFrac_Leaf, symFrac_Leaf,
                                         LDMC, LMA, C_LApoInit, Foliage,
                                         nbdayLAI, Tbase, Fcrit, dayStart,
                                         dayStartForced, dayEndForced,
                                         
                                         # stem
                                         P50_VC_Stem, slope_VC_Stem, gmin_S,
                                         PiFullTurgor_Stem, epsilonSym_Stem,
                                         apoFrac_Stem, symFrac_Stem, vol_Stem,
                                         C_SApoInit,
                                         
                                         # root
                                         fRootToLeaf, rootRadius, rootDepthMax,
                                         rootDistributionModel,
                                         betaRootProfile, rootZ50, rootZ95,
                                         
                                         #__ option specifics
                                         # stomatalRegFormulation
                                         PsiStartClosing, PsiClose,
                                         P12_gs, P88_gs,
                                         turgorPressureAtGsMax,
                                         # transpirationModel
                                         gCrown0, gsMax, gsNight, JarvisPAR,
                                         Tgs_sens, Tgs_optim,
                                         # ETPFormulation
                                         PTcoeff) {
  
  # parameter initialisation ------------------------------------------------
  
  # get default parameters
  defParams <- .paramVegetationDefaults()
  
  if (!missing(filePath)) {
    # import values from file
    params <- read.vegetation.file(filePath = filePath)
    
    
  } else {
    # create params list from specified arguments
    params <- formals()
    # reduce params to elements in defParams
    params <- params[names(params) %in% names(defParams)]
    # assign only non-missing params
    # TODO: maybe set undefined arguments to NULL per default instead of missing
    #       so R does not show notifications for undefined arguments. instead of
    #       get_missing_args() params needs to be checked for NULL instead then.
    params <- params[!(names(params) %in% get_missing_args())]
    for (ii in names(params)) params[[ii]] <- get(ii)
  }
  #browser()
  # check type of set parameters (convert if possible)
  # TRUE is used for a failed check
  checkType <- logical(0)
  for (ii in names(params)) {
    if (typeof(params[[ii]]) == typeof(defParams[[ii]])) {
      checkType[[length(checkType) + 1]] <- FALSE
    } else {
      # try converting value to required type
      parii <- do.call(what = paste0("as.", typeof(defParams[[ii]])),
                       args = list(params[[ii]]))
      
      # if conversion successful, replace in params and set check to FALSE
      if (!any(is.na(parii))) {
        params[[ii]] <- parii
        checkType[[length(checkType) + 1]] <- FALSE
      } else {
        checkType[[length(checkType) + 1]] <- TRUE
      }
    }
  }
  if (any(checkType)) {
    parType <- do.call("c", lapply(X = params[checkType], FUN = function(x) typeof(x)))
    defType <- do.call("c", lapply(X = defParams[names(parType)], FUN = function(x) typeof(x)))
    stop(paste("Invalid parameter types set:",
               paste(names(parType), "is", parType,
                     "and should be", defType, collapse = "\n\t"),
               sep = "\n\t"))
  }
  
  # set missing parameters to defaults
  NAparams <- !(names(defParams) %in% names(params))
  if ("Foliage" %in% names(defParams)[NAparams]) params$Foliage <- defParams$Foliage
  if ("rootDistributionModel" %in% names(defParams)[NAparams]) params$rootDistributionModel <- defParams$rootDistributionModel
  if ("stomatalRegFormulation" %in% names(defParams)[NAparams]) params$stomatalRegFormulation <- defParams$stomatalRegFormulation
  if ("transpirationModel" %in% names(defParams)[NAparams]) params$transpirationModel <- defParams$transpirationModel
  if ("ETPFormulation" %in% names(defParams)[NAparams]) params$ETPFormulation <- defParams$ETPFormulation
  
  paramGroup <- .paramsVegetationGroup(Foliage = params$Foliage,
                                       rootDistributionModel = params$rootDistributionModel,
                                       stomatalRegFormulation = params$stomatalRegFormulation,
                                       transpirationModel = params$transpirationModel,
                                       ETPFormulation = params$ETPFormulation)
  if (any(NAparams)) {
    # some parameters are not defined. check if they are necessary and, if yes,
    # assign with default
    NAparams <- paramGroup[paramGroup %in% names(defParams)[NAparams]]
    if (length(NAparams)) {
      warning(paste("Missing parameter specification, using default values for:",
                    paste(NAparams, collapse = ", ")))
      params <- c(params, defParams[NAparams])
    }
  }
  params <- params[paramGroup]
  
  # # nm 06/08/2024 : moved everything that is not vegetation  (soil, modellingoptions, stand parameters) to new.wbveg to avoid mistake when updating plant paramaters from a vegetation.parameters object already created 
  # some additional plausibility checks?
  # # # - e.g. check for plausible parameter ranges etc.
  # # if (!paramCheckVegetation(params)) stop("Some feedback on why check failed ...")
  # 
  # 
  # # # setting and calculating internal parameters -----------------------------
  # # 05/08/2024 : moved to new.wbveg 
  # # params$LAImax <- stand_parameters$LAImax
  # # 
  # # 
  # # #__ parameters based on stomatalRegFormulation
  # # if (modeling_options$stomatalRegFormulation == 'Sigmoid'){
  # #   params$P50_gs  = (params$P12_gs + params$P88_gs) / 2
  # #   params$slope_gs = 100 / (params$P12_gs - params$P88_gs)
  # # }
  # # 
  # #__ calculate root distribution within each soil layer
  # if (!length(params$rootDepthMax)) {
  #   # set rootDepthMax to last soil layer if unspecified
  #   params$rootDepthMax <- soil_parameters$depth[soil_parameters$layers]
  # } else {
  #   # technically instead of returning an error, rootDistribution could also be
  #   # set to zero for all layers (deactivating root water uptake), which would
  #   # allow for modelling the soil without plant interaction. there is no point
  #   # in using sureau for this though, right? additionally, the model would
  #   # still stop once the plant dies anyway.
  #   if (all(soil_parameters$depth < params$rootDepthMax)) {
  #     warning("Parameter 'rootDepthMax' is bigger than the maximum 'depth' of the soil user provided : the model will .... TODO")
  #   }
  # }
  # params$rootDistribution <- compute_rootProfile(soil_parameters = soil_parameters,
  #                                                veg_parameters = params)
  # params[c("La", "Lv")] <- compute_rootLength(soil_parameters = soil_parameters,
  #                                             veg_parameters = params)[c("La", "Lv")]
  # 
  # #__ calculate the different conductances of the plant from k_PlantInit 
  # conduc <- distributeConductances(k_PlantInit  =params$k_PlantInit,
  #                                  ri = params$rootDistribution,
  #                                  symFrac_Leaf = params$symFrac_Leaf)
  # params$k_SLApoInit <- conduc$k_SLApoInit
  # params$k_RSApoInit <- conduc$k_RSApoInit 
  # params$k_LSymInit <- conduc$k_LSymInit
  # params$k_PlantInit <- conduc$k_PlantInit
  # 
  # 
  # # diagnostics -------------------------------------------------------------
  # 
  # # Compute TAW @TLP @P12 & @P50
  # 
  # TLP <- compute_TLP(PiFT = params$PiFullTurgor_Leaf, Esymp = params$epsilonSym_Leaf)
  # 
  # if(soil_parameters$PTF == "VG") {
  #   theta_AtTLP <- compute_thetaAtGivenPSoil (PsiTarget = abs(TLP),  
  #                                             thetaRes = soil_parameters$residual_capacity , 
  #                                             thetaSat = soil_parameters$saturation_capacity, 
  #                                             alpha_vg = soil_parameters$alpha_vg, 
  #                                             n_vg = soil_parameters$n_vg)
  #   theta_AtP50 <- compute_thetaAtGivenPSoil (PsiTarget = abs(params$P50_VC_Leaf), 
  #                                             thetaRes = soil_parameters$residual_capacity , 
  #                                             thetaSat = soil_parameters$saturation_capacity,
  #                                             alpha_vg = soil_parameters$alpha_vg,
  #                                             n_vg = soil_parameters$n_vg)
  #   
  # } else if(soil_parameters$PTF == "Campbell") {
  #   theta_AtTLP <- compute_thetaAtGivenPSoil_Camp (PsiTarget = TLP, 
  #                                                  thetaSat = soil_parameters$saturation_capacity, 
  #                                                  psie = soil_parameters$psie_camp, 
  #                                                  b = soil_parameters$b_camp)
  #   theta_AtP50 <- compute_thetaAtGivenPSoil_Camp (PsiTarget = params$P50_VC_Leaf, 
  #                                                  thetaSat = soil_parameters$saturation_capacity, 
  #                                                  psie = soil_parameters$psie_camp, 
  #                                                  b = soil_parameters$b_camp)
  # }
  # 
  # params$TAW_AtTLP <- sum(soil_parameters$V_field_capacity - convert_FtoV(theta_AtTLP, soil_parameters$RFC, soil_parameters$layer_thickness))
  # params$TAW_AtP50 <- sum(soil_parameters$V_field_capacity - convert_FtoV(theta_AtP50, soil_parameters$RFC, soil_parameters$layer_thickness))
  # print(paste0("Available water capacity @Tlp (", soil_parameters$PTF, "): ", params$TAW_AtTLP, ' mm'))
  # print(paste0("Available water capacity @P50 (", soil_parameters$PTF, "): ", params$TAW_AtP50, ' mm'))
  # 
  
  return(params)
}

# read.vegetation.file
#' @title title
#' @description A short description...
#' @param filePath description
#' @return a list
#' @examples
#' # TODO
read.vegetation.file <- function(filePath) {
  # import file
  if (!file.exists(filePath)) stop(paste("Could not find input vegetation parameter file:", filePath))
  
  paramImportFile(fpath = filePath, paramDef = .paramVegetationDefaults())
}
