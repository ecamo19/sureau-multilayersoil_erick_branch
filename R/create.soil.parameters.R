# .paramSoilDefaults
#' @title .paramSoilDefaults
#' @description parameter defaults for substitution, input check, and import conversion
#' @inheritParams create.soil.parameters
#' @return Default SurEau-Ecos soil parameters
.paramSoilDefaults <- function(depth = as.double(c(0.2, 0.8, 2)),
                               RFC = as.double(75),
                               gSoil0 = as.double(30),
                               offSetPsoil = as.double(0),
                               PsoilAtFieldCapacity = as.double(0.033),
                               resetSWC = as.logical(FALSE),
                               waterSoilTransfer = as.logical(TRUE),
                               soilEvap = as.logical(TRUE),
                               ### pedotransfer formulation parameters
                               PTF = as.character("VG"),
                               Ksat = as.double(1.69),
                               saturation_capacity = as.double(0.5),
                               # MvG
                               residual_capacity = as.double(0.098),
                               alpha_vg = as.double(0.0005),
                               n_vg = as.double(1.55),
                               I_vg = as.double(0.5),
                               # Campbell
                               b_camp = as.double(4),
                               psie_camp = as.double(-0.025)) {
  # # nice one-liner, but the version with get() is more flexible
  # lapply(X = formals(), FUN = function(x) eval(x))
  ret <- formals()
  for (ii in names(ret)) ret[[ii]] <- get(ii)
  return(ret)
}

# .paramsSoilGroup
#' @title .paramsSoilGroup
#' @description soil parameter group depending on parameter specification
#' @inheritParams create.soil.parameters
#' @return SurEau-Ecos group of soil parameters
.paramsSoilGroup <- function(PTF = c("VG", "Campbell")) {
  # base parameters that are always required
  parBase <- c("depth", "RFC", "gSoil0", "offSetPsoil", "PsoilAtFieldCapacity",
               "resetSWC", "waterSoilTransfer", "soilEvap", "PTF", "Ksat",
               "saturation_capacity")
  
  # optional parameters to be added to base parameters
  parOpt <- character()
  
  PTF <- match.arg(PTF)
  parOpt <- c(parOpt, if (PTF == "VG") {
    c("residual_capacity", "alpha_vg", "n_vg", "I_vg")
  } else {
    c("b_camp", "psie_camp")
  })
  
  return(c(parBase, parOpt))
}

# TODO: complete parameter description
# create.soil.parameters
#' @title Create soil parameters
#' @description Create a list with soil parameters to run [runSurEau()]
#' @details
#' \strong{The total number of soil layers for the model is set by the length of
#' argument `depth`.}
#' 
#' Arguments can be provided as single values (homogeneous for all layers) or as
#' a vector with the length of `depth`. Exceptions to layer-specific arguments
#' are: `filePath`, `resetSWC`, `waterSoilTransfer`, `soilEvap`, and `PTF`.
#' 
#' Any unspecified parameters are set to default values and listed in a warning.
#'  
#' Parameters are usually set by specifying the arguments to this function
#' (excluding `filePath`). If `filePath` is specified, then all specified
#' parameters in that file overrule any other arguments to this function. The
#' provided text file must comply to the following structure:
#' 
#' \code{
#' # comments are allowed
#' parameter1;value_1;value_2;...;value_n # comments are allowed
#' parameter2;value_1;value_2;...;value_n
#' }
#'  
#' @param filePath (optional) path to a text file containing parameter values.
#' See details for further information.
#' @param depth numeric vector specifying the depth (m) of the respective layers,
#' i.e. downward-positive vertical depth (horizon) along the soil column. This
#' parameter also sets the total number of soil layers for the model.
#' @param RFC rock fraction content (%)
#' @param gSoil0 soil conductance to vapour (mmol/m2/s)
#' @param offSetPsoil offset in soil water potential (MPa)
#' @param PsoilAtFieldCapacity (MPa) typical range is 6 to 33 kPa (or 0.006 to 0.033 MPa).
#' TODO: provide in hPa instead to prevent too many different units.
#' @param resetSWC a logical value indicating whether soil layers should be refilled at the beginning of each year. Default: FALSE)
#' @param soilEvap a logical value indicating whether soil evaporation should be simulated (TRUE) or set to zero (FALSE). Default: TRUE
#' @param waterSoilTransfer a logical value indicating whether the transfer of water between soil layers is enabled (TRUE, default) or should be avoided (FALSE) by disconnecting the soil layers that get refilled from the soil-plant system. Yet to be implemented.
#' @param PTF pedotransfer formulation. Either 'VG' or 'Campbell'. Default: VG
#' @param Ksat hydraulic conductivity at saturation (mol/m/s/MPa). Attention: parameter values differ depending on the pedotransfer formulation when modelling the same soil hydraulic properties.
#' @param saturation_capacity saturated soil capacity (L3 L-3). Attention: parameter values differ depending on the pedotransfer formulation when modelling the same soil hydraulic properties.
#' @param residual_capacity residual soil capacity (L3 L-3). Not needed for Campbell PTF.
#' @param alpha_vg van Genuchten parameter (cm-1)
#' @param n_vg van Genuchten parameter
#' @param I_vg van Genuchten parameter
#' @param b_camp Campbell shape parameter
#' @param psie_camp air entry potential (MPa)
#' @return A list with soil parameters to run [runSurEau()] is returned
#' @export
#' @examples
#' #create.soil.parameters(depth = c(0.2, 0.5, 1, 2))
create.soil.parameters <- function(filePath,
                                   # General Parameters
                                   depth, RFC, gSoil0, offSetPsoil,
                                   PsoilAtFieldCapacity, resetSWC,
                                   waterSoilTransfer, soilEvap,
                                   ### pedotransfer formulation parameters
                                   PTF, Ksat, saturation_capacity,
                                   # MvG
                                   residual_capacity, alpha_vg, n_vg, I_vg,
                                   # Campbell
                                   b_camp, psie_camp) {
  
  # get default parameters
  defParams <- .paramSoilDefaults()
  
  if (!missing(filePath)) {
    # import values from file
    params <- read.soil.file(filePath = filePath)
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
  if ("PTF" %in% names(defParams)[NAparams]) params$PTF <- defParams$PTF
  paramGroup <- .paramsSoilGroup(PTF = params$PTF)
  if (any(NAparams)) {
    NAparams <- paramGroup[paramGroup %in% names(defParams)[NAparams]]
    if (length(NAparams)) {
      warning(paste("Missing parameter specification, using default values for:",
                    paste(NAparams, collapse = ", ")))
      params <- c(params, defParams[NAparams])
    }
  }
  params <- params[paramGroup]
  
  # # some additional plausibility checks?
  # # - e.g. check for plausible parameter ranges etc.
  # if (!paramCheckSoil(params)) stop("Some feedback on why check failed ...")
  
  # set soil parameters that are independent of the pedotransfer formulation
  params$layer_thickness <- diff(c(0, params$depth))
  
  # recycle parameters to fit number of soil layers
  params <- paramRecycle(params = params, ref = "depth",
                         exclude = c("depth", "resetSWC", "waterSoilTransfer", "soilEvap", "PTF"))
  
  if (params$PTF == "VG") {
    # usually m=1-1/n
    params$m_vg <- (1 - 1 / params$n_vg)
    
    params$wilting_point <- compute_thetaAtGivenPSoil(PsiTarget = 1.5, thetaRes = params$residual_capacity, thetaSat = params$saturation_capacity, alpha_vg = params$alpha_vg, n_vg = params$n_vg)
    params$field_capacity <- compute_thetaAtGivenPSoil(PsiTarget = params$PsoilAtFieldCapacity, thetaRes = params$residual_capacity, thetaSat = params$saturation_capacity, alpha_vg = params$alpha_vg, n_vg = params$n_vg)
    
  } else if (params$PTF == "Campbell") {
    # There is no residual capacity for Campbell model : 0.1 by default
    params$residual_capacity <- compute_thetaAtGivenPSoil_Camp(PsiTarget = -100, thetaSat = params$saturation_capacity, psie = params$psie_camp, b = params$b_camp)
    params$wilting_point <- compute_thetaAtGivenPSoil_Camp(PsiTarget = -1.5, thetaSat=params$saturation_capacity, psie = params$psie_camp, b = params$b_camp)
    #NM 03/01/2022 TODO : check if there is a mistake here : the field capacity is at @ -.033 MPa 
    params$field_capacity <- compute_thetaAtGivenPSoil_Camp(PsiTarget = -params$PsoilAtFieldCapacity, thetaSat = params$saturation_capacity, psie = params$psie_camp, b = params$b_camp)
  }
  
  #__ parameters considering volumetric capacity as height in mm
  for (ii in c("saturation_capacity", "residual_capacity", "field_capacity", "wilting_point")) {
    params[[paste0("V_", ii)]] <- convert_FtoV(x = params[[ii]], RFC = params$RFC, layer_thickness = params$layer_thickness)
  }
  
  # add number of layers for faster access throughout code
  params$layers <- length(params$depth)
  
  return(params)
}

# read.soil.file
#' @title title
#' @description A short description...
#' @param filePath description
#' @return a list
#' @examples
#' # TODO
read.soil.file <- function(filePath) {
  # import file
  if (!file.exists(filePath)) stop(paste("Could not find input soil parameter file:", filePath))
  
  paramImportFile(fpath = filePath, paramDef = .paramSoilDefaults())
}

# paramCheckSoil
#' @title paramCheckSoil
#' @description Description...
#' @param params parameter list
#' @return A logical is returned indicating whether the check passed or not
#' @examples
#' # TODO
paramCheckSoil <- function(params) {
  # ...
}
