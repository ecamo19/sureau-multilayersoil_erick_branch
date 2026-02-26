# initParSoil
#' @title Initialise soil parameters
#' @description Initialise soil parameters with regard to dependencies on plant
#' parameters
#' @param parSoil soil parameters
#' @param parPlant plant parameters
#' @return returns a list of soil parameters
#' @export
#' @examples
#' # not run
#' # initParSoil(parSoil, parPlant)
initParSoil <- function(parSoil, parPlant) {
  b <- 1 / sqrt(pi * parPlant$Lv)
  parSoil$B_GC <- parPlant$La * 2 * pi / (log(b / parPlant$rootRadius))
  return(parSoil)
}

# initSoil
#' @title New WBsoil list
#' @description Create a list of type WBsoil that contains all variables and parameters
#' @inheritParams runSurEau
#' @return returns a list of type WBsoil
#' @export
#' @examples
#' # not run
#' # initSoil(soil_parameters, vegetation_parameters)
initSoil <- function(soil_parameters, vegetation_parameters) {
# initSoil <- function(soil_params, vegetation_parameters, initialisation = "Full") {
  
  soil <- list()
  
  # TODO: Is intitialisation="Full" meant to be used to preserve soilWaterStock?
  #Answer = YES initialize with water at field capacity
  
  #       - This can not work right now, since soil is not provided to this
  #         function
  #       - Are there any other reasons for initialisation=="Full"?
  # if (initialisation == "Full") {
  #   soil$soilWaterStock <- soil_parameters$V_field_capacity
  # }
  soil$soilWaterStock <- soil_parameters$V_field_capacity
  nsoil <- length(soil$soilWaterStock)
  soil$PsiSoil <- numeric(nsoil)
  soil$kSoil <- numeric(nsoil)
  soil$REW <- numeric(nsoil)
  soil$Evaporation    <- numeric(1) # was originally set to numeric(3)
  # EvaporationSum not necessary when only topsoil evaporation is considered
  # soil$EvaporationSum <- numeric(1)
  soil$Drainage <- numeric(1)
  
  
  #__ 28/08/2023 add new diagnostic outputs at the plant level
  
  soil$RWC <- numeric(1) #(teta - teta_r)/(teta_sat - teta_r)
  soil$REW_tot <- numeric(1) #(teta - teta_r)/(teta_fc - teta_r)
  soil$REW_wp <- numeric(1) #(teta - teta_wp)/(teta_fc - teta_wp)
  
  return(soil)
}

# compute evaporation at soil surface from potential evapotranspiration (ETP)
# and reference soil conductance to water vapor (g_Soil) and subsequently update
# SWS, PsiSoil, and KSoil
# TODO: WBsoil$Evaporation is set equally for all layers in WBsoil, is that correct?
#       - based on min(E_Soil1, E_Soil2), where 1 and 2 don't correspond to layer number
#       - Is min() the right assumption?
#       - Is setting the same evaporation for all layers the right assumption?
#         + especially considering EvaporationSum, which might cause troubles when many layers exist?
#         
# Answers:
# - evaporation should only be set only for the first layer
# - limitation by ETP or VPD should be revised (may be by using medfate functions)
# - computation of ETP_mmols should be revised to use hourly ETP ?
# - Computation of Tsoil and VPD soil should be revised to include EvaGrill empirical functions
# - upward capilary flow from layers could help to have a better evaporation
# 
# compute_evaporationG_WBsoil
#' @title Soil evaporation
#' @description Calculate soil evaporation and subsequently update
#' soil water stock, soil water potential (PsiSoil), and hydraulic conductivity (KSoil)
#' @param WBsoil a list of type WBsoil
#' @param RHair a numeric specifying the airs relative humidity
#' @param Tair a numeric specifying the airs temperature
#' @param Nhours a numeric specifying the number of hours of sun in a day
#' @return returns WBsoil with updated soil water stock, soil water potential,
#' and hydraulic conductivity per layer
#' @export
#' @examples
#' # TODO
compute_evaporationG_WBsoil <- function(WBsoil, RHair, Tair, Nhours) {
  # approximation of Tsoil from Tair
  #TODO: improve this relation (fitted on O3HP)
  Tsoil <- 0.6009 * Tair + 3.59
  
  # calculate soil vapor pressure deficit from RHair and Tsoil
  VPDsoil <- compute_VPDfromRHandT(RHair, Tsoil)
  
  # no evaporation from frozen soil
  if (Tsoil < 0) {
    WBsoil$Evaporation <- 0
  } else {
    #  evaporation due to gSoil0 and VPD
    #  original soil evaporation formula from Cochard et al. (2021)
    #  Esoil = gSoil0 * REW1 * VPDsoil / Patm
    E_VPD <- WBsoil$params$gSoil0 * WBsoil$REW[1] * VPDsoil / 101.3
    
    # evaporation due to ETP
    # TODO: What is the source to this equation?
    #       - Is it some kind of ETP reduced by shading due to leaf coverage?
    # Answer :No it is a conversion of the daily ETP into a flux rate ETP per second
    ETP_mmol_s <- 1e6 * WBsoil$ETP / (3600 * Nhours * 18)
    # simplified: g_Soil divided by gSoil0 results in WBsoil$REW[1]
    E_ETP <- ETP_mmol_s * WBsoil$REW[1]
    
    # set soil evaporation to minimum of either E_VPD or E_ETP
    E_Soil <- min(E_VPD, E_ETP)
    # Conversion from mmol/m2/s to mm
    WBsoil$Evaporation <- convert_flux_optimLeafToStand(x = E_Soil, dt = Nhours)
  }
  
  # EvaporationSum not necessary when only topsoil evaporation is considered
  # WBsoil$EvaporationSum <- sum(WBsoil$Evaporation)
  
  # subtract evaporation from soil water stock
  WBsoil$soilWaterStock[1] <- WBsoil$soilWaterStock[1] - WBsoil$Evaporation[1]
  
  # update of KSoil and PsiSoil per layer
  WBsoil <- compute_soilConductanceAndPsi_WBsoil(WBsoil)
  
  return(WBsoil)
}

# soil infiltration through layers and subsequent update of SWS, PsiSoil, and KSoil
# TODO: - what is cstinfil exactly?
#answer : a parameters that smooth the decay of water between layers to avoid all the water is drained immediately. It is a vestige of the daily version of the water balance model coded by Julien
# May be not usefull anymore now.
# compute_infiltration_WBsoil
#' @title Soil infiltration through layers
#' @description Calculate soil infiltration through all layers and subsequently
#' update soil water stock, soil water potential (PsiSoil), and hydraulic
#' conductivity (KSoil)
#' @param WBsoil a list of type WBsoil
#' @param pptSoil a numeric specifying precipitation reaching the soil
#' @param cstinfil a numeric value decreasing the difference in soil water stock
#' and field capacity by a factor. Default: 0.7
#' @return returns WBsoil with updated soil water stock, soil water potential,
#' and hydraulic conductivity per layer
#' @export
#' @examples
#' # not run
#' # compute_infiltration_WBsoil(WBsoil = soil_var_list, pptSoil = veg_var_list$pptSoil)
compute_infiltration_WBsoil <- function(WBsoil, pptSoil, cstinfil = 0.7) {
  
  #___ initialization of local variables

  V_field_capacity <- WBsoil$params$V_field_capacity
  V_saturation_capacity <- WBsoil$params$V_saturation_capacity
  SWS <- WBsoil$soilWaterStock
  # total number of soil layers
  nsoil <- length(WBsoil$soilWaterStock)
  # percolation per layer before precipitation (default 0)
  percolation <- numeric(nsoil)
  # infiltration surcharge after precipitation (default 0)
  surcharge <- numeric(nsoil)

  #__ update soil water stocks before precipitation
  # - calculate SWS change due to free drainage according to field capacity
  
  for (ii in seq_len(nsoil)) {
    # calculate percolation and SWS changes if SWS > V_field_capacity
    if (SWS[ii] > V_field_capacity[ii]) {
      percolation[ii] <- cstinfil * (SWS[ii] - V_field_capacity[ii])
      SWS[ii] <- SWS[ii] - percolation[ii]
      
      # changes in SWS in neighboring bottom layer due to percolation
      if (ii < nsoil) {
        SWS[ii + 1] <- SWS[ii + 1] + percolation[ii]
      }
    }
  }

  #__ update soil water stocks after precipitation
  # - calculate SWS change due to free drainage according to saturation capacity

  # add precipitation to first layer
  SWS[1] <- SWS[1] + pptSoil
  
  for (ii in seq_len(nsoil)) {
    # fluxes to next layer if V_saturation_capacity is exceeded
    if (SWS[ii] > V_saturation_capacity[ii]) {
      surcharge[ii] <- SWS[ii] - V_saturation_capacity[ii]
      SWS[ii] <- V_saturation_capacity[ii]
      
      # changes in SWS in neighboring bottom layer due to surcharge
      if (ii < nsoil) {
        SWS[ii + 1] <- SWS[ii + 1] + surcharge[ii]
      }
    }
  }
  
  WBsoil$soilWaterStock <- SWS

  # Drainage at bottom layer
  WBsoil$Drainage <- percolation[nsoil] + surcharge[nsoil]

  # update of KSoil and PsiSoil per layer
  WBsoil <- compute_soilConductanceAndPsi_WBsoil(WBsoil)
  return(WBsoil)
}

# compute_WBsoil_VG
#' @title Mualem-van-Genuchten kSoil and PsiSoil
#' @description Calculate soil hydraulic conductivity and soil water potential
#' according to Mualem-van-Genuchten pedotransfer function
#' @param WBsoil a list of type WBsoil
#' @return returns WBsoil with updated kSoil and PsiSoil as well as diagnostics
#' @export
#' @examples
#' # not run
#' # compute_WBsoil_VG(WBsoil)
compute_WBsoil_VG <- function(WBsoil) {
  
  #__ kSoil and PsiSoil calculation
  
  # maximum soil water holding capacity (volumetric capacity in mm)
  maxWater <- (WBsoil$params$V_saturation_capacity - WBsoil$params$V_residual_capacity)
  
  # available water content
  effectiveWater <- (WBsoil$soilWaterStock - WBsoil$params$V_residual_capacity)
  
  # relative extractable water content, i.e. REW = (Theta - Thera_r) / (Theta_s - Thera_r)
  REW <- effectiveWater / maxWater
  REW[REW < 0.0001] <- 0.0001
  
  # TODO: This introduces mass balance errors
  #       - Could the excess water be redistributed to different layers or added to pptSoil to
  #         conserve the water balance?
  # Answer :  this should not happen effectiveWater cannot be above maxWater
  REW[REW > 1] <- 1 #Added NM 12/12/2021 to avoid issues when influx to the soil lead to REW >1
  
  WBsoil$REW <- REW
  
  # kSoil
  KSoil_temp <- REW ^ WBsoil$params$I_vg * (1 - (1 - REW ^ (1 / WBsoil$params$m)) ^ WBsoil$params$m) ^ 2
  WBsoil$kSoil <- 1000 * WBsoil$params$Ksat * WBsoil$params$B_GC * KSoil_temp
  
  # PsiSoil
  # division by 10000 for conversion of cm to MPa 
  # TODO: cm to MPa conversion should be achieved by division of 10197.16 or multiplication of 9.80665*1e-5)
  # TODO: why is this conversion needed in the first place if MvG parameters are given in MPa by the user as input?
  # ANSWER = we should clarify the units in the onput parameters
  WBsoil$PsiSoil <- -(((1 / REW) ^ (1 / WBsoil$params$m) - 1) ^ (1 / WBsoil$params$n)) / WBsoil$params$alpha_vg / 10000 - WBsoil$params$offSetPsoil
  
  
  # 28/08/2023 add new diagnostic outputs at the plant level (all layers are sum)
  
  # relative water content
  WBsoil$RWC <- sum(effectiveWater) / sum(maxWater)  #VG standardized : (teta - teta_r)/(teta_sat - teta_r)
  
  # considerations of field capacity and wilting point
  maxWater_fc <- (WBsoil$params$V_field_capacity - WBsoil$params$V_residual_capacity)
  maxWater_wp <- (WBsoil$params$V_field_capacity - WBsoil$params$V_wilting_point)
  effectiveWater_wp <- (WBsoil$soilWaterStock - WBsoil$params$V_wilting_point)
  # relative extractable water content (considering field capacity and wilting point)
  # TODO: shouldn't these better be called RWC_fc and RWC_wp?
  WBsoil$REW_tot <- sum(effectiveWater) / sum(maxWater_fc) #(teta - teta_r)/(teta_fc - teta_r)
  WBsoil$REW_wp <- sum(effectiveWater_wp) / sum(maxWater_wp)  #(teta - teta_wp)/(teta_fc - teta_wp)
  
  return(WBsoil)
}


# compute_WBsoil_Camp
#' @title Campbell kSoil and PsiSoil
#' @description Calculate soil hydraulic conductivity and soil water potential
#' according to Campbell pedotransfer function
#' @param WBsoil a list of type WBsoil
#' @return returns WBsoil with updated kSoil and PsiSoil as well as diagnostics
#' @export
#' @examples
#' # not run
#' # compute_WBsoil_Camp(WBsoil)
compute_WBsoil_Camp <- function(WBsoil) {
  
  #__ kSoil and PsiSoil calculation
  
  # kSoil
  Ks <- WBsoil$params$Ksat * WBsoil$params$B_GC
  WBsoil$kSoil <- (WBsoil$soilWaterStock / WBsoil$params$V_saturation_capacity) ^ (-WBsoil$params$b_camp * 2 + 2)
  
  # PsiSoil
  WBsoil$PsiSoil <- -WBsoil$params$psie_camp * ((WBsoil$soilWaterStock / WBsoil$params$V_saturation_capacity) ^ (-WBsoil$params$b_camp)) - WBsoil$params$offSetPsoil
  
  
  #__ REW and RWC calculation as well as additional diagnostic outputs
  
  # maximum soil water holding capacity (volumetric)
  maxWater <- WBsoil$params$V_saturation_capacity - WBsoil$params$V_residual_capacity
  
  # available water content
  effectiveWater <- WBsoil$soilWaterStock - WBsoil$params$V_residual_capacity
  
  # relative extractable water content
  REW <- effectiveWater / maxWater  #/ numeric [ncouches
  REW[REW < 0.0001] <- 0.0001
  REW[REW > 1] <- 1 #Added NM 12/12/2021 to avoid issues when influx to the soil lead to REW >1
  WBsoil$REW <- REW
  
  # relative water content
  WBsoil$RWC <- sum(effectiveWater) / sum(maxWater)  #VG standardized : (teta - teta_r)/(teta_sat - teta_r)
  
  # considerations of field capacity and wilting point
  maxWater_fc <- WBsoil$params$V_field_capacity - WBsoil$params$V_residual_capacity
  maxWater_wp <- WBsoil$params$V_field_capacity - WBsoil$params$V_wilting_point
  effectiveWater_wp <- WBsoil$soilWaterStock - WBsoil$params$V_wilting_point
  # relative extractable water content (considering field capacity and wilting point)
  WBsoil$REW_tot <- sum(effectiveWater) / sum(maxWater_fc) #(teta - teta_r)/(teta_fc - teta_r)
  WBsoil$REW_wp <- sum(effectiveWater_wp) / sum(maxWater_wp) #(teta - teta_wp)/(teta_fc - teta_wp)
  
  return(WBsoil)
}

# compute_WBsoil_Camp
#' @title Compute kSoil and PsiSoil
#' @description Calculate soil hydraulic conductivity and soil water potential
#' @param WBsoil a list of type WBsoil
#' @return returns WBsoil with updated kSoil and PsiSoil
#' @export
#' @examples
#' # not run
#' # compute_soilConductanceAndPsi_WBsoil(WBsoil)
compute_soilConductanceAndPsi_WBsoil <- function(WBsoil) {
  if (WBsoil$params$PTF == "VG") {
    # Compute soil hydraulic conductivity with Van Genuchten
    WBsoil <- compute_WBsoil_VG(WBsoil)
  } else if (WBsoil$params$PTF == "Campbell") {
    # Compute soil hydraulic conductivity with Campbell
    WBsoil <- compute_WBsoil_Camp(WBsoil)
  } else {
    stop("Invalid pedotransfer formulation defined")
  }
  return(WBsoil)
}

# Update soil water reservoirs, potential and psi according to water fluxes from the plant

# update_soilWater_WBsoil
#' @title Update soil water stock
#' @description Reduce soil water stock by sink and update soil hydraulic
#' conductivity and soil water potential
#' @param WBsoil a list of type WBsoil
#' @param fluxEvap a numeric specifying a flux in millimeters
#' @return returns WBsoil with updated SWS, kSoil, and PsiSoil
#' @export
#' @examples
#' # not run
#' # update_soilWater_WBsoil(WBsoil, 0)
update_soilWater_WBsoil <- function(WBsoil, fluxEvap) {
  WBsoil$soilWaterStock <- WBsoil$soilWaterStock - fluxEvap
  WBsoil <- compute_soilConductanceAndPsi_WBsoil(WBsoil)
  return(WBsoil)
}

# set soil water content to its field capacity  update soil water potential and Psi

# set_SWCtoFieldCapacity_WBsoil
#' @title Set SWC to field capacity
#' @description Set soil water stock to field capacity and update soil hydraulic
#' conductivity and soil water potential
#' @param WBsoil a list of type WBsoil
#' @return returns WBsoil with updated SWS, kSoil, and PsiSoil
#' @export
#' @examples
#' # not run
#' # update_soilWater_WBsoil(WBsoil, 0)
set_SWCtoFieldCapacity_WBsoil <- function(WBsoil, layers = integer()) {
  if (length(layers)) {
    WBsoil$soilWaterStock[layers] <- WBsoil$params$V_field_capacity[layers]
  } else {
    WBsoil$soilWaterStock <- WBsoil$params$V_field_capacity
  }
  WBsoil <- compute_soilConductanceAndPsi_WBsoil(WBsoil)
  return(WBsoil)
}
