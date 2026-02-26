# new_WBclim
#' @export
#' @title Create a list with all necessary daily climate values 
#' @description ...
#' @param climate_data ...
#' @param YEAR ...
#' @param DOY ...
#' @return ...
#' @examples
#' # TODO
new_WBclim <- function(climate_data, YEAR, DOY) {
  WBclim <- list()

  WBclim$DOY <- DOY
  WBclim$YEAR <- YEAR

  index <- which(climate_data$Doy == DOY & climate_data$Year == YEAR)
  
  if(length(index)>1){warning("erroneous climate data format : duplicated lines ? ")}
  
  WBclim$Date <- climate_data$DATE[index]

  WBclim$Tair_mean <- climate_data$Tair_mean[index]
  WBclim$Tair_max <- climate_data$Tair_max[index]
  WBclim$Tair_min <- climate_data$Tair_min[index]

  WBclim$RHair_mean <- climate_data$RHair_mean[index]
  WBclim$RHair_max <- climate_data$RHair_max[index]
  WBclim$RHair_min <- climate_data$RHair_min[index]

  WBclim$PPT <- climate_data$PPT_sum[index]
  WBclim$RG  <- climate_data$RG_sum[index]

  WBclim$net_radiation <- NA
  WBclim$ETP <- NA

  WBclim$WS_mean <- climate_data$WS_mean[index]
  WBclim$VPD <- compute_VPDfromRHandT(
    relative_humidity = WBclim$RHair_mean,
    temperature = WBclim$Tair_mean
  )

    if (index != 1 & index != nrow(climate_data)) { # cas normal
      WBclim$Tair_min_prev <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY) - 1, "Tair_min"]
      WBclim$Tair_max_prev <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY) - 1, "Tair_max"]
      WBclim$Tair_min_next <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY) + 1, "Tair_min"]
    } else if (index == 1) { # si premier jour de le la simu
      WBclim$Tair_min_prev <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY), "Tair_min"]
      WBclim$Tair_max_prev <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY), "Tair_max"]
      WBclim$Tair_min_next <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY) + 1, "Tair_min"]
    } else if (index == nrow(climate_data)) { # si dernier jour de la simu
      WBclim$Tair_min_prev <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY) - 1, "Tair_min"]
      WBclim$Tair_max_prev <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY) - 1, "Tair_max"]
      WBclim$Tair_min_next <- climate_data[which(climate_data$Year == YEAR & climate_data$Doy == DOY), "Tair_min"]
    }
  return(WBclim)
}

# new_WBclimHour
#' @export
#' @title Create a list with interpolated climate data at the required time step
#' @description ...
#' @param WBclim ...
#' @param WBveg ...
#' @param modeling_options ...
#' @param PTcoeff ...
#' @return ...
#' @examples
#' # TODO
new_WBclimHour <- function(WBclim, WBveg, modeling_options, PTcoeff) {

  WBclimHour <- list()
  
  # calculate sunrise, sunset and daylength (in seconds from midnight)
  if (modeling_options$constantClimate) {
    # 6h~18h day
    sunrise_sunset_daylen <- lapply(X = daylength(latitude = 0, JDay = 116),
                                    FUN = function(x) x * 3600)
  } else {
    sunrise_sunset_daylen <- lapply(X = daylength(latitude = modeling_options$lat, JDay = WBclim$DOY),
                                    FUN = function(x) x * 3600)
  }
  
  # TODO: include an option in the daylength() function to set Sunrise and Sunset
  #       as desired instead of doing a case differentiation here?
  if (sunrise_sunset_daylen$Daylength == 24*3600) {
    # no sunset
    sunrise_sunset_daylen = list(Sunrise = 0, Sunset = 24*3600, Daylength = 24*3600)
  } else if (sunrise_sunset_daylen$Daylength == 0) {
    # no sunrise
    sunrise_sunset_daylen = list(Sunrise = 12*3600, Sunset = 12*3600, Daylength = 0)
  }

  # desegregation at the hourly time step
  TIME_HOUR <- seq(0, 23, 1)
  
  # TODO: check this
  #       sunrise_sunset_daylen[1] is sunrise, so it is time relative to sunrise
  #       in seconds not sunset?
  # timeRelativeToSunset <- TIME_HOUR * 3600 - sunrise_sunset_daylen[1] # time relative to sunset (in seconds)
  timeRelativeToSunset <- TIME_HOUR * 3600 - sunrise_sunset_daylen$Sunrise

  # Radiation  --------------------------------------------------------------
  io <- sapply(timeRelativeToSunset, FUN = function(x) calculate_radiationDiurnalPattern(timeoftheday = x, daylength = sunrise_sunset_daylen$Daylength))
  io[timeRelativeToSunset < 0 | TIME_HOUR * 3600 >= sunrise_sunset_daylen$Sunset] <- 0

  WBclimHour$RG <- WBclim$RG * io * 3600
  WBclimHour$Rn <- WBclim$net_radiation * io * 3600
  WBclimHour$PAR = Rg_Watt_To_PPFD_umol(Rg_MJ_To_Rg_Watt(WBclimHour$RG,Nhours=1))
  WBclimHour$Potential_PAR = Potential_PAR(timeOfDay = TIME_HOUR, Lat = modeling_options$lat, DOY = WBclim$DOY) 
  
  #PAR_cumul <- 24 * Rg_Watt_To_PPFD_umol(Rg_MJday.to.RgWatt(WBclim$RG))
  #WBclimHour$PAR <- 10*PAR_cumul * io * 3600 # TODO voir conversion du PAR 

  
  # Air temperature ---------------------------------------------------------
  WBclimHour$Tair_mean <- sapply(timeRelativeToSunset, FUN = function(x) {
    calculate_temperatureDiurnalPattern(
      timeoftheday = x,
      tmin = WBclim$Tair_min,
      tmax = WBclim$Tair_max,
      tminPrev = WBclim$Tair_min_prev,
      tmaxPrev = WBclim$Tair_max_prev,
      tminNext = WBclim$Tair_min_next,
      daylength = sunrise_sunset_daylen$Daylength
    )
  })
  # air relative humidity ---------------------------------------------------
  WBclimHour$RHair_mean <- sapply(WBclimHour$Tair_mean, FUN = function(x) {
    calculate_rhDiurnalPattern(
      temperature = x,
      tmin = WBclim$Tair_min,
      tmax = WBclim$Tair_max+0.0000001, # to prevent crash when tmin = tmax
      rhmin = WBclim$RHair_min,
      rhmax = WBclim$RHair_max+0.000001 # to prevent crash when RHair_min = RHair_max
    )
  })
  
  WBclimHour$RHair_mean[WBclimHour$RHair_mean<0] = 0.5
  # Wind speed -----------------------------------------------------------------
  WBclimHour$WS <- rep(WBclim$WS_mean, each = 24) # no time interpolation for now
  # VPD -----------------------------------------------------------------------
  WBclimHour$VPD <- compute_VPDfromRHandT(relative_humidity = WBclimHour$RHair_mean, temperature = WBclimHour$Tair_mean)
  # ETP -----------------------------------------------------------------------
  if(modeling_options$ETPFormulation=='PT'){
  WBclimHour$ETP <- compute_ETP_PT(Tmoy = WBclimHour$Tair_mean, NetRadiation = WBclimHour$Rn, PTcoeff = PTcoeff)
  } else if (modeling_options$ETPFormulation=='Penman'){
    WBclimHour$ETP <- compute_ETP_PM(Tmoy = WBclimHour$Tair_mean, NetRadiation = WBclimHour$Rn,u =WBclim$WS,vpd=WBclim$VPD)}
  
    

  WBclimHour$TIME <- modeling_options$TIME
  WBclimHour$nHours = c(base::diff(c(WBclimHour$TIME[length(WBclimHour$TIME)],24)),base::diff(as.numeric(WBclimHour$TIME)))
  # nhours for the first time period is equal to midnight minus the last hour of the previous day 

  index= which(TIME_HOUR %in% WBclimHour$TIME )


  if (length(modeling_options$TIME) < 24) {
    WBclimHour$RG <- WBclimHour$RG[index]
    WBclimHour$Rn <- WBclimHour$Rn[index]
    WBclimHour$PAR <- WBclimHour$PAR[index]
    WBclimHour$ETP <- WBclimHour$ETP[index]
    WBclimHour$Tair_mean <- WBclimHour$Tair_mean[index]
    WBclimHour$RHair_mean <-WBclimHour$RHair_mean[index]
    WBclimHour$VPD <- WBclimHour$VPD[index]
    WBclimHour$WS <- WBclimHour$WS[index]
  }
 
  
  # All ptt of the day fall at midgnitht 
  WBclimHour$PPT <-  numeric(length(modeling_options$TIME))
  WBclimHour$PPT[1] <- WBclim$PPT
   #WBclimHour$TIME[which(WBclimHour$TIME == 24)] <- 23.99
  return(WBclimHour)
}

# compute_RnAndETP_WBclim
#' @export
#' @title Compute daily PET and Net radiation
#' @description ...
#' @param WBclim ...
#' @param WBveg ...
#' @param RnFormulation ...
#' @param ETPFormulation ...
#' @return ...
#' @examples
#' # TODO
compute_RnAndETP_WBclim <- function(WBclim, WBveg, RnFormulation = "Linacre", ETPFormulation = "PT") {

  # calculate net radiation
  if (RnFormulation == "Linacre") {
    if (is.null(WBclim$nN)) # si sunshine duration is not provided ,
      {
        nN <- numeric(1)
        if (WBclim$PPT > 0) {
          nN <- 0.25
        } #  N=0.25 is pluie, nN=0.75 si pas de pluie
        else {
          nN <- 0.75
        }
      }

    WBclim$net_radiation <- pmax(0, 1e-6 * ((1 - 0.17) * 1e6 * WBclim$RG - 1927.987 * (1 + 4 * nN) * (100 - WBclim$Tair_mean)))
  }
  else if (RnFormulation == "Linear") {
    WBclim$net_radiation <- WBveg$arad * WBclim$RG + WBveg$brad
  }
  # calculate ETP
  if (ETPFormulation == "PT") {
    WBclim$ETP <- compute_ETP_PT(
      Tmoy = WBclim$Tair_mean,
      NetRadiation = WBclim$net_radiation,
      PTcoeff = WBveg$params$PTcoeff
    )
  } else {
    # ETPFormulation == "PM"
    stop("Pennman formulation for ETP not implemented yet", call. = T)
  }

  return(WBclim)
}

# interp_WBclim
#' @export
#' @title Interpolate climate values between two WBclim objects 
#' @description ...
#' @param clim1 ...
#' @param clim2 ...
#' @param p ...
#' @return ...
#' @examples
#' # TODO
interp_WBclim <- function(clim1, clim2, p=0.5) {
  res =  clim1
  res$Tair_mean  = (1-p)*clim1$Tair_mean  + p*clim2$Tair_mean
  res$RG         = (1-p)*clim1$RG         + p*clim2$RG
  res$WS         = (1-p)*clim1$WS         + p*clim2$WS
  res$VPD        = (1-p)*clim1$VPD        + p*clim2$VPD
  res$RHair_mean = (1-p)*clim1$RHair_mean + p*clim2$RHair_mean
  res$ETP        = (1-p)*clim1$ETP + p*clim2$ETP
  if ( "ETPveg"%in%names(res) ) res$ETPveg  = (1-p)*clim1$ETPveg + p*clim2$ETPveg
  return(res)
}

# daylength
#' @export
#' @title daylength 
#' @description This function computes sunrise time, sunset time and daylength
#' for a particular location and day of the year (Julian day). This is done
#' using equations by Spencer (1971) and Almorox et al. (2005).
#' @param latitude ...
#' @param JDay ...
#' @param notimes.as.na ...
#' @return ...
#' @examples
#' # TODO
daylength <- function(latitude, JDay, notimes.as.na = FALSE) {
 
  # if (missing(latitude)) 
  #   stop("'latitude' not specified")
  # if (missing(JDay)) 
  #   stop("'JDay' not specified")
  if (!all(is.numeric(JDay))) stop("'JDay' contains non-numeric values")
  if (length(latitude) > 1) {
    stop("'latitude' has more than one element")
  } else  if (!is.numeric(latitude)) {
    stop("'latitude' is not numeric")
  } else if (latitude > 90 || latitude < (-90)) {
    warning("'latitude' is usually between -90 and 90")
  }
  Gamma <- 2 * pi/365 * ((JDay) - 1)
  Delta <- 180/pi * (0.006918 - 0.399912 * cos(Gamma) + 0.070257 * 
                       sin(Gamma) - 0.006758 * cos(2 * Gamma) + 0.000907 * sin(2 * 
                                                                                 (Gamma)) - 0.002697 * cos(3 * (Gamma)) + 0.00148 * sin(3 * 
                                                                                                                                          (Gamma)))
  CosWo <- (sin(-0.8333/360 * 2 * pi) - sin(latitude/360 * 
                                              2 * pi) * sin(Delta/360 * 2 * pi))/(cos(latitude/360 * 
                                                                                        2 * pi) * cos(Delta/360 * 2 * pi))
  
  normal_days <- which(CosWo >= -1 & CosWo <= 1)
  
  Sunrise <- rep(-99, length(CosWo))
  Sunrise[normal_days] <- 12 - acos(CosWo[normal_days])/(15/360 * 2 * pi)
  
  Sunset <- rep(-99, length(CosWo))
  Sunset[normal_days] <- 12 + acos(CosWo[normal_days])/(15/360 * 
                                                          2 * pi)
  Daylength <- Sunset - Sunrise
  Daylength[which(CosWo > 1)] <- 0
  Daylength[which(CosWo < (-1))] <- 24
  Sunrise[which(Daylength == 24)] <- 99
  Sunset[which(Daylength == 24)] <- 99
  
  if (any(is.na(JDay))) {
    Sunset[is.na(JDay)] <- 99
    Sunrise[is.na(JDay)] <- 99
    Daylength[is.na(JDay)] <- 99
  }
  
  if (notimes.as.na) {
    Sunrise[which(Sunrise %in% c(-99, 99))] <- NA
    Sunset[which(Sunset %in% c(-99, 99))] <- NA
    Daylength[which(Daylength %in% c(-99, 99))] <- NA
  }
  
  return(list(Sunrise = Sunrise, Sunset = Sunset, Daylength = Daylength))
}
