
# variables,format and unit of the input climate data file (see documentation)
#  - DATE      : 'dd/mm/YY' (if modeling_optionsconstantClimate==F)
#  -Tair_min   : minimum air temperature of the day (degC)
# - Tair_max   : maximum air temperature of the day (degC)
# - Tair_mean  : mean air temperature of the day (degC)
# - RG_sum     : global radiation (MJ/m2)
# - PPT_sum    : precipitation (mm)
# - RHair_min  : minimum relative humidity of the day (%)
# - RHAir_max  : maixmum relative humidity of the day (%)
# - RHair_mean : mean relative humidity of the day (%)
# - WS_mean    : mean wind speed of the day (m/s)

# create.climate.data
#' @title Create climate data
#' @description
#' Create a climate data.frame to run SureauR
#' read input climate data /selec the desired period and put it in the right
#' format to run [runSurEau()] Also check data consistency and input variables
#' according to modeling options (see [create.modeling.options()] and simulation parameters (see [create.simulation.parameters()]
#' @param filePath the path of the input climate file.
#' @param climateData a dataframe 
#' @param modeling_options a list containing the modeling options created with [create.modeling.options()]
#' @return description
#' @export
#' @examples
#' # TODO
create.climate.data <- function(filePath, climateData, modeling_options) {
  
  # Read file if it exists and climateData not provided, error otherwise------------------------------------
  
  if (missing(climateData)) {
    if (file.exists(filePath)) {
      climateData <- utils::read.csv(filePath, dec = ".", sep = ";", header = TRUE, stringsAsFactors = FALSE)
    } else {
      stop(paste("file does not exist, check specified path:", filePath))
    } 
  }
  
  # check climateData variables and format ------------------------------------
  # (note : 'needccol' can be adjusted according to modeling_options)
  needcol <- c("Tair_min", "Tair_max", "Tair_mean", "RG_sum", "PPT_sum", "RHair_min", "RHair_max", "RHair_mean", "WS_mean")
  for (i in needcol) {
    if (any(names(climateData) == i)) {
      if (!is.numeric(climateData[, which(names(climateData) == i)])) {
        stop(paste0("oups, variable : -", i, "- not numeric in input climate file, please check data or input format"))
      }
    }
    else {
      stop(paste0("varaible : -", i, "- not found in input climate file, please check presence/spelling"))
    }
  }
  
  # checks NA's ----------------------------------------------------------------
  if (any(is.na(climateData))) {
    stop("NAs found in climate data, please check the input.")
  }
  
  
  # check the consistency of climate variables --------------------------------
  if (any(climateData$PPT_sum < 0)) {
    stop(paste("Precipitation <0 mm in input climate file, that is a problem !"))
  }
  
  if (any(climateData$RG_sum < 0)) {
    stop(paste("Global radiation <0 mm in input climate file, that is a problem !"))
  }
  
  if (any(climateData$RHair_max > 100)) {
    climateData[climateData$RHair_max > 100, "RHair_max"] <- 100
    warning("several values of RHair_max were >100% in climate input file and were set to 100%.")
  }
  
  if (any(climateData$RHair_mean > 100)) {
    climateData[climateData$RHair_mean > 100, "RHair_mean"] <- 100
    warning("Several values of RHair_mean were >100% in climate input file and were set to 100 %.")
  }
  
  if (any(climateData$RHair_min > 100)) {
    climateData[climateData$RHair_min > 100, "RHair_min"] <- 100
    warning("Several values of RHair_min were >100% in the input climate data and were set to 100 %.")
  }
  
  if (any(climateData$Tair_min > (climateData$Tair_mean - 0.5))) {
    climateData[climateData$Tair_min > (climateData$Tair_mean - 0.5), "Tair_min"] <- climateData[climateData$Tair_min > (climateData$Tair_mean - 0.5), "Tair_mean"] - 0.5
    warning("values of Tair_min were > Tair_mean in the input climate data and set to 'Tair_mean'")
  }
  
  if (any(climateData$Tair_max < (climateData$Tair_mean + 0.5))) {
    climateData[climateData$Tair_max < (climateData$Tair_mean + 0.5), "Tair_max"] <-  climateData[climateData$Tair_max < (climateData$Tair_mean + 0.5), "Tair_mean"] + 0.5
    warning(" values of Tair_max were < Tair_mean in the input climate data and set to 'Tair_mean'")
  }
  
  climateData <- initClimate(climate = climateData, modeling_options)
  
  return(climateData)
}

# initClimate
#' @title Initialise climate
#' @description ...
#' @param climate climate object returned by [create.climate.data()]
#' @param modeling_options modeling options
#' @return returns a climate object
#' @export
#' @examples
#' # not run
#' # initClimate(climate, modeling_options)
initClimate <- function(climate, modeling_options) {
  
  # Select rows of climate according to simulation parameters--------------
  
  if (modeling_options$constantClimate) {
    # modeling_options$constantClimate == TRUE
    
    # select period in input climate data --------------------------------------
    
    dateref <- seq.Date(
      from = as.Date(paste0("01/01/", modeling_options$yearStart), format = "%d/%m/%Y"),
      to = as.Date(paste0("31/12/", modeling_options$yearEnd), format = "%d/%m/%Y"),
      by = "days"
    )
    climate <- as.data.frame(lapply(climate[1, ], rep, length(dateref)))
    climate$DATE <- dateref
    climate$Doy <- as.numeric(strftime(dateref, format = "%j"))
    climate$Day <- as.numeric(strftime(dateref, format = "%d"))
    climate$Month <- as.numeric(strftime(dateref, format = "%m"))
    climate$Year <- as.numeric(strftime(dateref, format = "%Y"))
    
  } else {
    # modeling_options$constantClimate == FALSE
    
    # check and format  DATES
    if (any(names(climate) == "DATE")) {
      if (sum((is.na(as.Date(climate$DATE, "%d/%m/%Y")))) > 1) {
        stop("variable DATE is not in the right format in the input climate file, should be as 'dd/mm/yyyy' : e.g. '01/01/1999'")
      }
      else {
        climate$DATE <- as.Date(climate$DATE, format = "%d/%m/%Y")
        climate$Doy <- as.numeric(strftime(climate$DATE, format = "%j"))
        climate$Day <- as.numeric(strftime(climate$DATE, format = "%d"))
        climate$Month <- as.numeric(strftime(climate$DATE, format = "%m"))
        climate$Year <- as.numeric(strftime(climate$DATE, format = "%Y"))
      }
    } else {
      stop(paste("no variable 'DATE' in the input climate file!"))
    }
    
    io <- climate$Year >= modeling_options$yearStart & climate$Year <= modeling_options$yearEnd
    
    if (sum(io)) {
      climate <- climate[io,]
    } else {
      stop("dates in input climate file and simulation parameters do not match")
    }
  }
  
  return(climate)
}
