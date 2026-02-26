# create.modeling.options
#' @title Create modeling options
#' @description Create a list containing modeling options that can be used as an input in [runSurEau()]
#' @param constantClimate  a logical value indicating whether the climate should be considered constant or not (default = F)
#' @param timeStepForEvapo a numerical value (in hours) indicating the time step for the main evapotranspiration loop. Should be one of the following 1,2,4,6,8 (default = 1). 
#' @param compOptionsForEvapo the option to be used for the loops  (voir avec Francois)
#' @param ETPFormulation  the formulation of ETP to be used, either 'PT' (Priestley-Taylor) or 'P' (Penmman). Default is 'PT'. Note: Penmman formulation is not implemented yet
#' @param RnFormulation the method to be used to calculate net radiation from global radiation, either 'Linacre' (default) or 'Linear' . Note : the linear method is not implemnted yet 
#' @param numericalScheme the method to be used, either "Implicit" or "Semi-Implicit" (Xu)
#' @param lat a numerical value indicating the latitude of the stand
#' @param lon a numerical value indicating the longitude of the stand
#' @param yearStart a numeric indicating the start year for the
#' simulation (must match the dates of the input climate data file)
#' @param yearEnd a numeric indicating the end year for the
#' simulation (must match the dates of the input climate data file)
#' @param outputResolution the resolution of the output for stored variables.
#' Valid choices are "subdaily" (default), "daily", or "yearly".
#' @param outputType the output variables of the model that should be written in the output model file.
#' @param outputPath the path to a CSV output result file. By default `NULL` no
#' file is written
#' @param outputOverwrite a logical value (TRUE or FALSE) indicating whether the output
#' result file can be overwritten if it already exists (default = FALSE)
#' @return description
#' @export
#' @examples
#' # create.modeling.options()
#' # create.modeling.options(timeStepForEvapo = 2)
create.modeling.options <- function(timeStepForEvapo = 1,
                                    compOptionsForEvapo = c("Normal", "Accurate","Fast", "Custom"),
                                    customSmallTimeStepInSec = 600,
                                    Lcav = 1,
                                    Scav = 1,
                                    Eord=1,
                                    numericalScheme = c("Implicit", "Semi-Implicit", "Explicit"),
                                    printProg = TRUE,
                                    
                                    ETPFormulation = c("PT", "Penman"),
                                    RnFormulation = c("Linacre", "Linear"),
                                    constantClimate = FALSE,
                                    
                                    # imported from stand parameters
                                    lat, lon,
                                    
                                    # imported from simulation parameters
                                    yearStart,
                                    yearEnd,
                                    outputResolution = "subdaily",
                                    outputType,
                                    outputPath = NULL,
                                    outputOverwrite = FALSE,
                                    
                                    # maybe move to create.vegetation.parameters
                                    defoliation = FALSE,
                                    thresholdMortality = 90,
                                    transpirationModel = c("Jarvis", "Granier"),
                                    transpiGranierArgs = c(a = -0.006, b = 0.134, c = 0),
                                    stomatalRegFormulation = c("Sigmoid", "PiecewiseLinear", "Turgor")) {
  if (timeStepForEvapo == "Variable") {
    TIME <- c(0, 6, 12, 14, 16, 22)
    print("time step for evapotranspiration is variable and set to 6/12/14/18/24")
  } else if (as.numeric(timeStepForEvapo) %in% c(1, 2, 4, 6)) {
    TIME <- seq(0, 23, as.numeric(timeStepForEvapo))
  } else {
    stop(paste0("`timeStepForEvap` must be equal to 1,2,4,6 or set to 'Variable'"))
  }
  
  if (!is.logical(constantClimate)) {
    stop(" 'constantClimate' must be 'T' or 'F'.")
  }
  
  if (!is.logical(defoliation)) {
    stop(" 'defoliation' must be 'T' or 'F'.")
  }
  
  if (!is.numeric(thresholdMortality)) {
    stop(" 'thresholdMortatlity' must be numeric.")
  }
  
  if (!is.numeric(lat)) {
    stop("'lat' must be numeric.")
  }
  if (!is.numeric(lon)) {
    stop("'lon' must be numeric.")
  }
  
  if (thresholdMortality>100  | thresholdMortality<50) {
    stop(" 'thresholdMortatlity' must be >50 and <100 .")
  }
  
  if ( length(transpiGranierArgs)!=3 || !is.numeric(transpiGranierArgs) || !all(names(transpiGranierArgs)%in%c("a","b","c")) || length(unique(names(transpiGranierArgs)))!=3 ) {
    stop(" 'transpiGranierArgs' must be such as 'c(a = -0.006, b = 0.134, c = 0)' from Tr/ETP vs LAI regression y = a.x^2 + b.x + c ")
  }
  
  
  ETPFormulation <- match.arg(ETPFormulation)
  RnFormulation <- match.arg(RnFormulation)
  RnFormulation <- match.arg(RnFormulation)
  
  compOptionsForEvapo <- match.arg(compOptionsForEvapo)
  stomatalRegFormulation <- match.arg(stomatalRegFormulation)
  transpirationModel <-  match.arg(transpirationModel)
  
  numericalScheme <-  match.arg(numericalScheme)
  
  if (compOptionsForEvapo == "Normal") { # every 10 min, 6 min, 3min, 1min
    compOptions <- list("numericalScheme"=numericalScheme,"nsmalltimesteps" = timeStepForEvapo*c(6, 10, 20, 60), "Lsym" = 1, "Ssym" = 1, "Eord" = Eord, "Lcav" = Lcav, "Scav" = Scav, "CLapo" = 1, "CTapo" = 1)
  }
  if (compOptionsForEvapo == "Accurate") { # every 10 s
    compOptions <- list("numericalScheme"=numericalScheme,"nsmalltimesteps" = timeStepForEvapo*c(600), "Lsym" = 1, "Ssym" = 1, "Eord" = Eord, "Lcav" = Lcav, "Scav" = Scav, "CLapo" = 1, "CTapo" = 1)
  }
  if (compOptionsForEvapo == "Fast") { # every hours, every 10 min
    compOptions <- list("numericalScheme"=numericalScheme,"nsmalltimesteps" = timeStepForEvapo*c(1, 6), "Lsym" = 1, "Ssym" = 1, "Eord" = Eord, "Lcav" = Lcav, "Scav" = Scav, "CLapo" = 1, "CTapo" = 1)
  }
  if (compOptionsForEvapo == "Custom") { # every customSmallTimeStepInSec 
    compOptions <- list("numericalScheme"=numericalScheme,"nsmalltimesteps" = c(timeStepForEvapo*3600/customSmallTimeStepInSec), "Lsym" = 1, "Ssym" = 1, "Eord" = Eord, "Lcav" = Lcav, "Scav" = Scav, "CLapo" = 1, "CTapo" = 1)
  }
  
  
  modeling_options <- list()
  modeling_options$constantClimate <- constantClimate
  modeling_options$ETPFormulation <- ETPFormulation
  modeling_options$RnFormulation <- RnFormulation
  modeling_options$timeStepForEvapo <- timeStepForEvapo
  modeling_options$TIME <- TIME
  modeling_options$compOptions <- compOptions
  modeling_options$stomatalRegFormulation <- stomatalRegFormulation
  modeling_options$defoliation <- defoliation
  modeling_options$thresholdMortatliy <- thresholdMortality
  modeling_options$transpirationModel <- transpirationModel
  modeling_options$printProg <- printProg
  modeling_options$transpiGranierArgs <- list(a=transpiGranierArgs[["a"]], b=transpiGranierArgs[["b"]], c=transpiGranierArgs[["c"]])
  modeling_options$lat <- lat
  modeling_options$lon <- lon
  
  
  #-- imported simulation parameters
  # TODO: properly fit them in with the rest of this function
  
  
  if (!outputResolution %in% c("none","subdaily", "daily", "yearly")) {
    stop('outputResolution should be set "subdaily" (default), "daily", or "yearly"')
  }
  
  modeling_options$outputResolution <- outputResolution
  
  if (missing(outputType) & outputResolution != "none") {
    # modeling_options$outputType <- paste("simple", outputResolution, sep = "_")
    modeling_options$outputType <- "simple"
    print(paste0("'outputType' is not provided and set to default: '", modeling_options$outputType, "'. See how to create cumstom output and other options in help."))
  }
  
  if (!missing(outputType)) {
    if (!is.character(outputType)) {
      stop(paste0("`outputType` must be character not ", typeof(outputType), "."))
    } else {
      modeling_options$outputType <- outputType
    }
  }
  
  if (!is.null(outputPath)) {
    modeling_options$outputPath <- outputPath
    
    if (!is.logical(outputOverwrite)) stop(paste0("'outputOverwrite' must be logical not ", typeof(outputOverwrite), "."))
    
    if (outputOverwrite == F & file.exists(outputPath)) {
      stop("file already exists and 'outputOverwrite' option is set to FALSE, change 'outputPath' or set 'outputOverwrite' to TRUE.")
    }
  } else {
    # TODO: include functionality to write to R object instead of file if no file is to be written
    warning("No model output can be accessed if 'outputPath' is not provided. Consider providing a path, e. g. to a temporary file with tempfile().")
  }
  
  if (!missing(yearStart) & !missing(yearEnd)) {
    if (!is.numeric(yearStart) | !is.numeric(yearEnd)) {
      stop(" 'startYearSimulatin' and 'yearEnd' must be numeric.")
    }
    if (yearStart > yearEnd) {
      stop(" 'yearStart' must be < or = to 'yearEnd'.")
    }
    
    modeling_options$yearStart <- yearStart
    modeling_options$yearEnd <- yearEnd
    
  } else {
    stop("'yearStart' and/or 'yearEnd' are missing.")
  }
  
  return(modeling_options)
}
