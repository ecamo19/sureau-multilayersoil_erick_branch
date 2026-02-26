# TODO: some function descriptions produce errors that lead to the
# 		function not being properly sourced.
# 		especially some functions using dots like "compute." or "update." can lead
# 		to building errors, since they are mistaken as methods to R native
# 		functions with the same name, e.g. update.formula or update.packages.
# 		these should be renamed to something unique.
# 		ideas:
# 		  - all compute functions start with comp_
# 		  - ... update to update_, convert to conv_, create to create_

# functions helping with conversion of e.g.
# - fluxes of different units (mmol..., mm, ...)
# - reference area (stand, leaf area, sap wood area, ...)
# ...
# 
# TODO:
# - maybe we should make easier names
# - maybe start all conversion functions with conv_... or something similar to
#   find those functions more easily
# - Maybe separate better (in different files) functions that are used for conversion and those use to compute things (e.g. PET)

# .conversionParams
#' @title Conversion parameter definitions
#' @description For unified parameter description across conversion functions.
#' The parameter descriptions are recycled in the actual functions by inheritance.
#' @param molm molar mass of h2o (g mol-1)
#' @param pa density of air (Pa mm-1)
#' @param pw density of water (kg m-3.h2o)
#' @param xfac divisor converting rate (L T-1) to (m s-1).
#' Default is cm/d to m/s: 24 * 60^2 * 100
#' @param dt time step length in hours
#' @param LAI leaf area index (m2.leaf m-2.soil)
#' @param SWI sap wood index() m2.sapwood m-2.soil)
#' @param HV Huber-Value (m2.sapwood m-2.leaf)
#' @param theta_r saturated water content (L3 L-3)
#' @param theta_s residual water content (L3 L-3)
#' @param a numeric parameter related to the inverse of the air-entry pressure (cm-1)
#' @param n numeric parameter related to the pore-size distribution (-)
#' @param RFC rock fragment content of the soil layer (%)
#' @param layer_thickness thickness of the soil layer (in m)
#' @return NULL
.conversionParams <- function(molm = 18.01528, # molar mass of h2o (g/mol)
                              pa = 9.80665, # Pa/mm
                              pw = 998, # kg m-3.h2o
                              # xfac: divisor converting rate (L/T) to (m/s).
                              #       default (cm/d to m/s): 24 * 60^2 * 100
                              xfac = 24 * 60^2 * 100,
                              dt, # hours
                              # area normalisation
                              LAI, # m2.leaf m-2.soil
                              SWI, # m2.sapwood m-2.soil
                              HV, # m2.sapwood m-2.leaf
                              # MvG parameters
                              theta_s, # saturation capacity (L3 L-3)
                              theta_r, # residual capacity (L3 L-3)
                              a, # cm-1
                              n, # pore size index (-)
                              RFC, # RFC rock fragment content of the soil layer (%)
                              layer_thickness) { # thickness of the soil layer (in m)
  NULL
}

# convert_FtoV
#' @export
#' @title Convert soil volumetric water content to water height
#' @description Convert soil volumetric water content  (m3.m-3) to water height
#' (mm) according to thickness and rock fragment content of the given layer
#' @param x the soil value to be converted (in m3.m-3)
#' @inheritParams .conversionParams
#' @return soil water height (mm)
#' @examples
#' # TODO
convert_FtoV <- function(x, RFC = 0, layer_thickness) {
  x * (1 - (RFC / 100)) * layer_thickness * 1000
}

#' convert_kSat_cmday_TO_mmol_sMPa
#'
#' @param ksat_cmDay 
#' @title Convert ksat from cm/day (ESDAC unit) to mmol/s/m/MPa (Sureau unit)
#' @description Convert soil hydraulic conductivity from esdac units to sureau units
#' @return ksat in mmol/s/m/MPa
#' @export
#' @inheritParams .conversionParams
#' @examples
convert_kSat_cmday_TO_mmol_sMPa <- function(ksat_cmDay) {
  
  ksat_mS = ksat_cmDay/24/3600/100
  ksat_kg_s_m3 = ksat_mS/0.0098
  ksat_mmol_s_m_MPa = ksat_kg_s_m3*1000*1000*1000/18
  
  return(ksat_mmol_s_m_MPa)
  
  
}



# TODO: consider temperature-dependency of water pressure? e.g.
#       pa <- getPa(t = 273.15 + 4) # find specific formula
# rate_to_molmsMPa
#' @title rate_to_molmsMPa
#' @description Description ...
#' @param x a rate (L/T)
#' @inheritParams .conversionParams
#' @return mol.h2o m-1.soil s-1 MPa-1
#' @examples
#' # TODO:
rate_to_molmsMPa <- function(x, molm = 18.01528, pa = 9.80665, xfac = 24 * 60^2 * 100) {
  # (x * 1e9) / (molm * pa * xfac)
  x * 1e9 / molm / pa / xfac
}

# TODO: consider temperature-dependency of water pressure? e.g.
#       pa <- getPa(t = 273.15 + 4) # find specific formula
# molmsMPa_to_rate
#' @title molmsMPa_to_rate
#' @description Description ...
#' @param x mol.h2o m-1.soil s-1 MPa-1
#' @inheritParams .conversionParams
#' @return a rate (L/T)
#' @examples
#' # TODO:
molmsMPa_to_rate <- function(x, molm = 18.01528, pa = 9.80665, xfac = 24 * 60^2 * 100) {
  x * molm * pa * xfac * 1e-9
}

# MPa_to_m
#' @title MPa_to_m
#' @description Description ...
#' @param x MPa
#' @inheritParams .conversionParams
#' @return m
#' @examples
#' # TODO:
MPa_to_m <- function(x, pa=9806.65) {
  x * (1e6 / pa)
}

# m_to_MPa
#' @title m_to_MPa
#' @description Description ...
#' @param x m
#' @inheritParams .conversionParams
#' @return MPa
#' @examples
#' # TODO:
m_to_MPa <- function(x, pa=9806.65) {
  x / (1e6 / pa)
}

# pF_to_hPa
#' @title pF_to_hPa
#' @description Description ...
#' @param x pF
#' @return hPa
#' @examples
#' # TODO:
pF_to_hPa <- function(x) {
  10^abs(x)
}

# hPa_to_pF
#' @title hPa_to_pF
#' @description Description ...
#' @param x hPa
#' @return pF
#' @examples
#' # TODO:
hPa_to_pF <- function(x) {
  log10(abs(x))
}

# vg_psi_to_theta
#' @title vg_psi_to_theta
#' @description Description ...
#' @param x hPa
#' @inheritParams .conversionParams
#' @return L3 L-3
#' @examples
#' # TODO:
vg_psi_to_theta <- function(x, theta_s, theta_r, a, n) {
  theta_r + (theta_s - theta_r) / (1 + abs(a*x)^n)^(1 - 1/n)
}

# vg_theta_to_psi
#' @title vg_theta_to_psi
#' @description Description ...
#' @param x L3 L-3
#' @inheritParams .conversionParams
#' @return hPa
#' @examples
#' # TODO:
vg_theta_to_psi <- function(x, theta_s, theta_r, a, n) {
  theta_eff <- (x - theta_r) / (theta_s - theta_r)
  (theta_eff^(-1/(1 - 1/n)) - 1)^(1/n) / a * (-1) # *(-1) for negative psi
}

# vwc_to_rew
#' @title vwc_to_rew
#' @description Description ...
#' @param x volumetric water content (L3 L-3)
#' @inheritParams .conversionParams
#' @return relative extractable water (L3 L-3)
#' @examples
#' # TODO:
vwc_to_rew <- function(x, theta_s, theta_r) {
  (x - theta_r) / (theta_s - theta_r)
}

# rew_to_vwc
#' @title rew_to_vwc
#' @description Description ...
#' @param x relative extractable water (L3 L-3)
#' @inheritParams .conversionParams
#' @return volumetric water content (L3 L-3)
#' @examples
#' # TODO:
rew_to_vwc <- function(x, theta_s, theta_r) {
  x * (theta_s - theta_r) + theta_r
}

# convert_flux_mmol_To_m3
# 
# convert mmol.h2o to m3.h2o 
# m-2.soil = 1 in sureau per definition
# resulting in a rate m.h2o s-1
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_mmol_To_m3
#' @description Description ...
#' @param x mmol.h2o
#' @inheritParams .conversionParams
#' @return m.h2o s-1
#' @examples
#' # TODO:
convert_flux_mmol_To_m3 <- function(x, molm = 18.01528, pw = 998) {
  x * molm / pw / 1e6 # 1e6 = mmol to mol and g to kg
}

# convert_flux_m2Leaf_To_m2Soil
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_m2Leaf_To_m2Soil
#' @description Description ...
#' @param x m2.leaf
#' @inheritParams .conversionParams
#' @return m2.soil
#' @examples
#' # TODO:
convert_flux_m2Leaf_To_m2Soil <- function(x, LAI = 1) {
  x * LAI
}

# convert_flux_m2Soil_To_m2Leaf
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_m2Soil_To_m2Leaf
#' @description Description ...
#' @param x m2.soil
#' @inheritParams .conversionParams
#' @return m2.leaf
#' @examples
#' # TODO:
convert_flux_m2Soil_To_m2Leaf <- function(x, LAI = 1) {
  x / LAI
}

# convert_flux_m2Stem_To_m2Leaf
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_m2Stem_To_m2Leaf
#' @description Description ...
#' @param x m2.stem
#' @inheritParams .conversionParams
#' @return m2.leaf
#' @examples
#' # TODO:
convert_flux_m2Stem_To_m2Leaf <- function(x, HV) {
  x * HV
}

# convert_flux_m2Leaf_To_m2Stem
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_m2Leaf_To_m2Stem
#' @description Description ...
#' @param x m2.leaf
#' @inheritParams .conversionParams
#' @return m2.stem
#' @examples
#' # TODO:
convert_flux_m2Leaf_To_m2Stem <- function(x, HV) {
  x / HV
}

# convert_flux_m2Stem_To_m2Soil
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_m2Stem_To_m2Soil
#' @description Description ...
#' @param x m2.stem
#' @inheritParams .conversionParams
#' @return m2.soil
#' @examples
#' # TODO:
convert_flux_m2Stem_To_m2Soil <- function(x, SWI) {
  x * SWI
}

# convert_flux_m2Soil_To_m2Stem
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_m2Soil_To_m2Stem
#' @description Description ...
#' @param x m2.soil
#' @inheritParams .conversionParams
#' @return m2.stem
#' @examples
#' # TODO:
convert_flux_m2Soil_To_m2Stem <- function(x, SWI) {
  x / SWI
}

# convert_flux_mmol_s_m2Leaf_To_mm_m2Soil
# 
# convert mmol.h2o m-2.leaf s-1
# to mm.h2o m-2.soil h-1 dt-1
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_mmol_s_m2Leaf_To_mm_m2Soil
#' @description Description ...
#' @param x mmol.h2o m-2.leaf s-1
#' @inheritParams .conversionParams
#' @return mm.h2o m-2.soil h-1 dt-1
#' @examples
#' # TODO:
convert_flux_mmol_s_m2Leaf_To_mm_m2Soil <- function(x, LAI, dt) {
  xm2Soil <- convert_flux_m2Leaf_To_m2Soil(x, LAI)
  xm3 <- convert_flux_mmol_To_m3(xm2Soil)
  xm3 * 1e3 * dt * 3600 # 1e3 = m3 to l = mm m-2.soil
}

# convert_flux_mmol_s_m2Leaf_To_mm_m2Stem
# 
# convert mmol.h2o m-2.leaf s-1
# to mm.h2o m-2.stem h-1 dt-1
# convert_flux_mmol_s_m2Leaf_To_mm_m2Stem
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert_flux_mmol_s_m2Leaf_To_mm_m2Stem
#' @description Description ...
#' @param x mmol.h2o m-2.leaf s-1
#' @inheritParams .conversionParams
#' @return mm.h2o m-2.stem h-1 dt-1
#' @examples
#' # TODO:
convert_flux_mmol_s_m2Leaf_To_mm_m2Stem <- function(x, HV, dt) {
  xm2Stem <- convert_flux_m2Leaf_To_m2Stem(x, HV)
  xm3 <- convert_flux_mmol_To_m3(xm2Stem)
  xm3 * 1e3 * dt * 3600 # 1e3 = m3 to l = mm m-2.soil
}

# convert_flux_mm_to_mmolm2s
#' @export
#' @title convert flux from mm/timestep (in hours) to an instantaneous flux in
#' mmol/m-2leaf.s-1 
#' @description convert flux from mm (L.m-2soil/timestep) to an instantaneous
#' flux in mmol/m-2leaf.s-1 over a defined time period and for a given LAI
#' @inheritParams .conversionParams
#' @param x the flux of water in mm (L.m-2soil/timestep)
#' @return water flux mmol/m-2leaf.s-1
#' @examples
#' # TODO
convert_flux_mm_to_mmolm2s <- function(x, dt, LAI) {
  if (LAI > 0) {
    1e6 * x / (LAI * dt * 3600 * 18)
  } else {
    rep(x = 0, times = length(x))
  }
}

# convert_flux_optimLeafToStand
#' @export
#' @title convert an instantaneous flux from mmol/m-2leaf.s-1 to mm/timestep
#' (in hours)
#' @description Convert an instantaneous leaf based flux from mmol.m-2Leaf.s-1
#' to a flux stand level flux (on ground basis) in mm (L.m2soil) for a given
#' Leaf area index over a defined time period
#' @inheritParams .conversionParams
#' @param x The instaneous flux (mmol.m-2leaf.s-1) to be converted.
#' Expressed per m2 of leaf.
#' @return stand level flux for a given LAI in mm (L.m-2 Soil) over the period
#' of time considered
#' @examples
#' # TODO
convert_flux_optimLeafToStand <- function(x, dt, LAI = 1) {
  # originally version
  # x * LAI * dt * 3600 * 18 / 1e6
  # 
  # hard-coded unit conversion for computational speed-up
  # - 3600 * 18 / 1e6 = 0.0648
  # - TODO: more exact and equally fast would be
  #   hours_to_secs * molm / pw / 1e3
  #   3600 * 18.01528 / 998 / 1e3 = 0.06498498
  # a more flexible function is given with convert_flux_mmol_s_m2Leaf_To_mm_m2Soil
  x * LAI * dt * 0.0648 # 0.06498498
}


# check -------------------------------------------------------------------

# Functions of conversion and temporal disagregation of climatic variable as well as PET computation

# compute_VPDfromRHandT
# 
# TODO: check if some of these function should be moved else where (more appropriate ??)
# 
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title compute VPD from T an RH
#' @description compute vapor pressure deficit from air relative humidity and air temperature
#' @param relative_humidity relative humidity of the air (%)
#' @param temperature air temperature (degC)
#' @param air_pressure air pressure (Pa)
#' @return return the vapor pressure deficit in kPa
#' @examples
#' # sureau::compute_VPDfromRHandT(relative_humidity = 80 , temperature = 25)
compute_VPDfromRHandT <- function(relative_humidity, temperature, air_pressure = 101325) {
  ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
  # AUTHORS     :  Julien Ruffault (julien.ruff@gmail.com)
  #                Nicolas Martin-StPaul (nicolas.martin@inrae.fr)
  
  # Constants
  Mas <- 28.966    # molar weight dry air (g/mol)
  Mh2o <- 18       # molar weight H20 H2O(g/mol)
  Rgz <- 8.314472  # pPerfect gaz constant %J/mol/K
  
  Tk <- temperature + 273.15 # conversion of temperature in K
  Dair <- ((air_pressure) / (Rgz * (Tk))) * Mas
  es <- 6.108 * exp(17.27 * temperature / (237.2 + temperature)) * 100
  ea <- relative_humidity * es / 100
  vpd <- (es - ea) / 1000
  vpd[vpd < 0] <- 0
  return(vpd)
}

# compute_SlopeSat
# TODO: document properly
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title slope of the saturation vapour pressure function
#' @description slope of the saturation vapour pressure function (AO 1998)
#' @param Tmoy mean daily temperature (°C)
#' @return slope of the saturation vapour pressure function
#' @examples
#' # sureau::compute_SlopeSat(20)
compute_SlopeSat <- function(Tmoy){
  4098 * 0.6108 * exp((17.27 * Tmoy) / (Tmoy + 237.3)) / ((Tmoy + 237.3)^2)
}


# compute_ETP_PT
# TODO: correct params name (e.g. tmoy ) and check units (G)
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title compute potential evapotranspiration from Priestley Taylor (used in sureau)
#' @description
#' compute daily value of potential evapotranspiration (Priestley Taylor) in mm/day from mean daily temperature and daily net radiation. This is used when sureau transpiration mode is set as "Granier" (see modelling_option). In this case canopy transpiration is modeled thanks to PET computed with this formulation + LAI)
#' @param Tmoy mean daily temperature (°C)
#' @param NetRadiation net radiation (MJ/m2)
#' @param PTcoeff pristley and taylor coefficient
#' @param G energy storage 
#' @return PET (mm) potential evapotranspiration
#' @examples
#' # sureau::compute_ETP_PT(20, 5, PTcoeff = 1.26, G = 0)
compute_ETP_PT <- function(Tmoy, NetRadiation, PTcoeff, G = 0) {
  ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
  # AUTHORS :  Julien Ruffault (julien.ruff@gmail.com)
  #            Nicolas Martin-StPaul (nicolas.martin@inrae.fr)
  # DATE    : 10/06/2020
  # DESCRIPTIOIN :  calcule PET with Pristeley Taylor Formulation
  # INPUTS
  #     - Tmoy          : Mean temperature over the considered time step (degC)
  #     - NetRadiation  : Cumulative Net radiation over the considered  time sep  (MJ.m2)
  # OUTPUTS
  #     - PET = Potential evapotranspiration (mm)
  #   ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ###
  
  SBconstant <- 4.903 * 1e9 # Stefan-Boltzman constant [MJ.K^-4.m^-2.day^-1]
  gamma <- 0.0666 # Psychometer constant
  lambda <- 2.45 # Latent heat of vaporisation
  s <- compute_SlopeSat(Tmoy)
  
  ETP <- PTcoeff * (s / (s + gamma)) * ((NetRadiation - G) / lambda)
  
  return(ETP)
}


# compute_ETP_PM
# TODO: shift params name in english (e.g. tmoy) and check units (G)
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title compute potential evapotranspiration from penman monteith formulation (not used)
#' @description compute potential evapotranspiration from penman monteith formulation (not used in sureau)
#' @param Tmoy mean temperature (deg C)
#' @param vpd  Vapor pressure deficit (kpa)
#' @param NetRadiation net radiation (MJ.)
#' @param u wind speed (m.s-1)
#' @return PET (mm), potential evapotranspiration
#' @examples
#' # sureau::compute_ETP_PM(Tmoy=15, NetRadiation=5, u=2, vpd=1, G=0)
compute_ETP_PM <- function(Tmoy, NetRadiation, u, vpd, G = 0) {
  # TODO: defined but not used?
  # SBconstant <- 4.903 * 1e9 # Stefan-Boltzman constant [MJ.K^-4.m^-2.day^-1]
  # TODO: defined but not used?
  # lambda <- 2.45 # Latent heat of vaporisation
  
  gamma <- 0.0666 # Psychometer constant
  
  #  s: slope of the saturation vapour pressure function(AO 1998)
  delta <- 4098 * 0.6108 * exp((17.27 * Tmoy) / (Tmoy + 237.3)) / ((Tmoy + 237.3)^2)
  
  # TODO: defined but not used?
  # ga <- 0.34*max(u,0.001)
  u2 <- u * (4.87 / log(67.8 * 10 - 5.42))
  N1 <- 0.408 * delta * NetRadiation
  N2 <- gamma * (37 / (Tmoy + 273)) * u2 * vpd
  D <- delta + gamma * (1 + 0.34 * u2)
  E <- (N1 + N2) / D
  
  return(E)
}

# calculate_radiationDiurnalPattern
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title calculate the radiation at a given time in the day
#' @description calculate the infra-diurnal radiation pattern. The function is used in [new_WBclimHour()]. It computes the fraction of radiation at given time of the day (given in seconds) from daily values of of the length of the (daylength, given in seconds).
#' @param timeoftheday a numeric value or vector of value indicating the time of the day (in seconds) where users needs radiation
#' @param daylength a numeric value indicating the duration of the day (in seconds)
#' @return a fraction (-) of radiation at a given time of the day
#' @examples
#' # sureau::calculate_radiationDiurnalPattern(10, 8)
calculate_radiationDiurnalPattern <- function(timeoftheday, daylength) {
  ws <- (daylength / 3600.0) * (pi / 24.0) # sunrise
  w <- ws - (timeoftheday / daylength) * (ws * 2.0)
  prop <- ((pi / 24.0) * (cos(w) - cos(ws))) / (sin(ws) - ws * cos(ws))
  return(prop / 3600.0)
}

# calculate_temperatureDiurnalPattern
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title compute the diurnal pattern of temperature 
#' @description compute the diurnal pattern of temperature from tmin, tmax, timeoftheday and length of the day. The function is used in [new_WBclimHour()] to compute the temperature at a given time (in seconds).
#' ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
#'  Adapted from the code of M de Caceres, package medfate
#' --> (https://github.com/cran/medfate/blob/master/src/biophysicsutils.cpp)
#' Calculated diurnal pattern of temperature assuming a sinusoidal pattern with T = tmin at sunrise
#'  and T = (tmin+tmax)/2 at sunset_ From sunset to sunrise follows a linear trend 
#'  timeofday - time of the day (in seconds from sunrise ?)
#'  daylength - duration of the day (in seconds)
#'
#'  McMurtrie, R. E., D. A. Rook, and F. M. Kelliher. 1990. 
#'  Modelling the yield of Pinus radiata on a site limited by water and nitrogen. 
#'  Forest Ecology and Management 30:381–413.
#' @param timeoftheday (in seconds from sunrise)
#' @param tmin (°C) minimal temperature  of the day
#' @param tmax (°C) maximal temperature  of the day
#' @param tminPrev (°C) minimal temperature of the previous day
#' @param tmaxPrev (°C) maximal temperature  of the previous day
#' @param tminNext (°C)  minimal temperature  of the next day
#' @param daylength duration of the day (in seconds)
#' @return temperature at the given time
#' @examples
#' #TODO 
calculate_temperatureDiurnalPattern <- function(timeoftheday, tmin, tmax, tminPrev, tmaxPrev, tminNext, daylength) {
  if ((timeoftheday < 0.0) | (timeoftheday >= daylength)) {
    tfin <- 86400.0 - daylength
    if (timeoftheday < 0.0) {
      timeoftheday <- timeoftheday + 86400.0 - daylength
      temp <- (0.5 * (tmaxPrev + tminPrev) * (1.0 - (timeoftheday / tfin)) + tmin * (timeoftheday / tfin))
    } else {
      timeoftheday <- timeoftheday - daylength
      temp <- (0.5 * (tmax + tmin) * (1.0 - (timeoftheday / tfin)) + tminNext * (timeoftheday / tfin))
    }
  } else {
    ct <- cos(1.5 * pi * timeoftheday / daylength)
    temp <- 0.5 * (tmin + tmax - (tmax - tmin) * ct)
  }
  return(temp)
}

# calculate_rhDiurnalPattern
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title Calculate diurnal pattern of relative humidity according to temperature pattern
#' @description Calculate diurnal pattern of relative humidity by using the temperature temperature at a given time the minimum and maximum temperature and relative humidity of the day (from sureau.c). The function is used in [new_WBclimHour()] to compute the rh at a given time (in seconds).
#' @param temperature a numeric value providing the target temperature at which we should compute target rh
#' @param rhmin (%) a numeric value indicating the minimum relative humidity of the day
#' @param rhmax (%) a numeric value indicating the maximum relative humidity of the day
#' @param tmin  (°C) a numeric value indicating the minimum daily temperature
#' @param tmax  (°C) a numeric value indicating the maximum daily temperature
#' @return rh (%) relative humidity at temperature
#' @examples
#' # sureau::calculate_rhDiurnalPattern(17, 40, 80, 15, 25)
calculate_rhDiurnalPattern <- function(temperature, rhmin, rhmax, tmin, tmax) {
  rhmax + (temperature - tmin) / (tmax - tmin) * (rhmin - rhmax)
}

# Rg_Watt_To_PPFD_umol
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title converts global radiation from W.m-2 into PPFD (umol/m-2/s-1). (used in sureau in [new_WBclimHour()])
#' @description
#' converts global radiation from W.m-2 into PPFD (umol/m-2/s-1). This function is used in sureau in the routine [new_WBclimHour()] to produce values of photosynthetically active radiation in PPFD (umol/m2/s) that used for regulating stomatal conductance in the Jarvis model (if transpiration mode is set to Jarvis in the [create.modeling.options()]) and to calculate photosynthesis (under progress).
#' @param Rg Global radiation (W/m2)
#' @param J_to_mol Conversion factor 
#' @param frac_PAR Fanction of solar rdiation that is photosynthetically active radiation (PAR) 
#' @return PPFD the Photosynthetic photon flux density (umol.m-2.s-1)
#' @examples
#' # sureau::Rg_Watt_To_PPFD_umol (5, J_to_mol = 4.6, frac_PAR = 0.5)
Rg_Watt_To_PPFD_umol <- function(Rg, J_to_mol = 4.6, frac_PAR = 0.5) {
  Rg * frac_PAR * J_to_mol
}

# Rg_Watt_To_Rg_MJday convert an average daily value
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert radiation from w/m2 to MJ/day
#' @description convert instantaneous radiation in watt to daily cumulative radiation in MJ (MJ.day-1)
#' @param Rg Global radiation (W/m2)
#' @examples
#' # sureau::Rg_Watt_To_Rg_MJday(300)
Rg_Watt_To_Rg_MJday <-  function(Rg) {
  Rg*3600*24/1000000
}

# Rg_MJday_To_Rg_Watt convert an average daily value
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert radiation from MJ/day to w/m2 for a day of 24h
#' @description convert instantaneous radiation in MJ/m2/day to watt/m2 for a day of 24h00
#' @param Rg Global radiation (MJ/day/m2)
#' @examples
#' # sureau::Rg_MJday_To_Rg_Watt(25.92)
Rg_MJday_To_Rg_Watt <-  function(RgMJ) {
  RgMJ/(3600*24/1000000)
}

# Rg_MJ_To_Rg_Watt
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title convert daily values of radiation in MF in to W, knowing the daylength (used in [new_WBclimHour()])
#' @description convert radiation from MJ/day into average energy flux in watt
#' @param Rg MJ/day daily radiation
#' @param Nhours number of hours of sun in the day
#' @return RgWatt
#' @examples
#' # sureau::Rg_MJ_To_Rg_Watt(10, 10)
Rg_MJ_To_Rg_Watt <- function(Rg, Nhours) {
  Rg*(1e6/(Nhours*3600))
}

# Potential_PAR
# TODO: remove export once all functions are contained in R folder. for now
#       export is only done so the unfinished_functions can use it.
#' @export
#' @title determine potential PAR for a given place and date /used to determine cloud cover 
#' @description determine potential PAR for a given place and date /used to determine cloud cover return potential par in W/m2. used in [new_WBclimHour()].
#' @param timeOfDay timeOfDay
#' @param Lat Lat
#' @param DOY DOY
#' @return potential par (in W/m2)
#' @examples
#' #TODO
Potential_PAR <- function(timeOfDay, Lat, DOY) {
  diffuseFraction <- 0.1
  solarConstant <- 2084
  attenuationCoef <- -0.174353387144778
  
  decl <- Declination(DOY);
  pn <- -cos(Lat * 3.1416 / 180)
  pz <- sin(Lat * 3.1416 / 180)
  hRad <- (timeOfDay - 6) * 3.1416/12
  se <- cos(hRad) * cos(decl)
  sn <- -pz * sin(hRad) * cos(decl) - pn * sin(decl)
  sz <- -pn * sin(hRad) * cos(decl) + pz * sin(decl)
  alt <- atan(sz / ((se*se + sn*sn)^0.5))
  azi <- 3.1416 + atan(se / sn)
  azi[sn > 0] <- azi[sn > 0] + 3.1416
  pfd <- solarConstant * exp(attenuationCoef / sin(alt))
  pfd[alt < 0] <- 0
  dpfd <- diffuseFraction * pfd
  dpfd[alt<0] <- 0
  
  return (dpfd + pfd * sin(alt))
}


# not actively used in sureau ---------------------------------------------

# PPFD_umol_To_Rg_Watt
#' @title Calculate global radiation (W/m2) from photosynthetic photon flux density (PPFD umol/m2/s). (not used in sureau)
#' @description convert PPFD (photosynthetic photon flux density in umol/m2/s) to global radiation (in MJ). (reminder that watts are J/s).  It is not used but the complementary function [Rg_Watt_To_PPFD_umol()] is used.
#' @param PPFD a numeric value providing the target temperature at which we should compute target rh
#' @param J_to_mol factor of conversion from joule (J) to mol of photon in global radiation
#' @param frac_PAR fraction of PAR in the global radiation
#' @return Rg in W/m2
PPFD_umol_To_Rg_Watt <- function(PPFD, J_to_mol = 4.6, frac_PAR = 0.5) {
  PPFD/frac_PAR/J_to_mol
}

# calculate declination of sun (radians ? ) for a given julian day (DOY)
#' @title calculate declination of sun (radians ? ) for a given julian day (DOY)
#' @describeIn destination calculate declination of sun (radians ? ) for a given julian day (DOY). not used in sureau
#' @param DOY day of the year
#' @return declination (radians)
Declination <- function(DOY) {
  #Hervé's formula for solar declination
  c1 <- 0.398749068925246 # // =Sin(23.5*pi/180), 23.5 = Earth declination
  c2  <- 2 * 3.1416 / 365
  c3  <- 80 #; // date of spring
  x <- c1 * sin((DOY - c3) * c2)
  return(atan(x / ((1 - x*x)^0.5) ))
}

# Nicos Java import -------------------------------------------------------
#
# 
# public static double m3_to_mmol(double value_m3) {
#   return value_m3 * 1000 * 1000 / 18d * 1000;
# }
# 
# public static double g_to_mmol(double value_g) {
#   return value_g * 1000d / 18d;
# }
# 
# public static double Rg_MJ_To_Rg_Watt(double rg_MJ) {
#   //		return rg_MJ * (1d / 0.0864);
#   return rg_MJ * (1e6 / 3600d); // fc+nm-14.12.2021
# }
# 
# public static double rg_Watt_to_PAR_umol(double rg_Watt) {
#   double J_to_mol = 4.6;
#   double frac_PAR = 0.5;
#   return rg_Watt_to_PAR_umol(rg_Watt, J_to_mol, frac_PAR);
# }
# 
# public static double rg_Watt_to_PAR_umol(double rg_Watt, double J_to_mol, double frac_PAR) {
#   return rg_Watt * frac_PAR * J_to_mol;
# }
# 
# // ---- Tool methods
# // fc+nm+tp-3.2.2023
# // Calculate thetaFieldCapacity with
# // vanGenuchten_n, vanGenuchten_alpha, thetaSaturationCapacity, thetaResidual
# public static double calculate_thetaAtGivenWaterPotential(double waterPotential, double vanGenuchten_n,
#                                                           double vanGenuchten_alpha, double thetaSaturationCapacity, double thetaResidual) {
#   
#   //		  thetaAtGivenPSoil = thetaRes+(thetaSat-thetaRes)/(1+(alpha_vg*PsiTarget*10000)^n_vg)^(1-1/n_vg)
#   
#   double a = Math.pow(1 + (vanGenuchten_alpha * waterPotential * 10000), vanGenuchten_n);
#   double b = Math.pow(a, (1 - 1 / vanGenuchten_n));
#   
#   double theta = thetaResidual + (thetaSaturationCapacity - thetaResidual) / b;
#   
#   System.out.println("PHTools.calculate_thetaAtGivenWaterPotential (), theta: " + theta);
#   
#   return theta;
#   
# }
# 
