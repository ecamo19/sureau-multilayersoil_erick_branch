# TODO: get rid of writing files by default. only write a file if outputPath!=NULL
# 
# create.simulation.parameters
#' @title Create simulation parameters
#' @description Create a list of simulation parameters to run [runSurEau()]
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
#' # create.simulation.parameters(yearStart = 1990, yearEnd = 1990)
create.simulation.parameters <- function(yearStart,
                                         yearEnd,
                                         outputResolution = "subdaily",
                                         outputType,
                                         outputPath = NULL,
                                         outputOverwrite = FALSE) {
  simulation_parameters <- list()
  
  if (!outputResolution %in% c("none","subdaily", "daily", "yearly")) {
    stop('outputResolution should be set "subdaily" (default), "daily", or "yearly"')
  }
  
  simulation_parameters$outputResolution <- outputResolution
  
  if (missing(outputType) & outputResolution != "none") {
    # simulation_parameters$outputType <- paste("simple", outputResolution, sep = "_")
    simulation_parameters$outputType <- "simple"
    print(paste0("'outputType' is not provided and set to default: '", simulation_parameters$outputType, "'. See how to create cumstom output and other options in help."))
  }
  
  if (!missing(outputType)) {
    if (!is.character(outputType)) {
      stop(paste0("`outputType` must be character not ", typeof(outputType), "."))
    } else {
      simulation_parameters$outputType <- outputType
    }
  }
  
  if (!is.null(outputPath)) {
    simulation_parameters$outputPath <- outputPath
    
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
    
    simulation_parameters$yearStart <- yearStart
    simulation_parameters$yearEnd <- yearEnd
    
  } else {
    stop("'yearStart' and/or 'yearEnd' are missing.")
  }
  
  return(simulation_parameters)
}
