# paramImportFile
#' @title paramImportFile
#' @description Description...
#' @param fpath a file path
#' @param sep a field separator
#' @param paramDef a list of parameter defaults
#' @return a list of parameters
#' @examples
#' # TODO
paramImportFile <- function(fpath, sep = ";", paramDef) {
  params <- paramReadFile(fpath = fpath, sep = sep)
  params <- paramTypeConversion(params = params, paramDef = paramDef)
  return(params)
}

# paramReadFile
#' @title paramReadFile
#' @description Description...
#' @inheritParams paramImportFile
#' @return a list of parameters
#' @examples
#' # TODO
paramReadFile <- function(fpath, sep = ";") {
  if (!file.exists(fpath)) stop(paste("File not found:", fpath))
  
  ret <- readLines(con = fpath)
  
  #__ clean lines before parameter extraction
  # remove comments
  ret <- gsub(pattern = "#.*$", replacement = "", x = ret)
  # remove spaces
  ret <- gsub(pattern = "\\s+", replacement = "", x = ret)
  # remove empty lines
  ret <- ret[ret != ""]
  
  #__ create a named list of parameters
  #   - rows are split at defined separation symbol
  #   - first element is the parameter name
  #   - following entries are the parameter value(s)
  ret <- strsplit(x = ret, split = sep)
  names(ret) <- do.call(what = "c", args = lapply(X = ret, function(x) x[1]))
  ret <- lapply(X = ret, function(x) x[-1])
  
  # plausibility check for duplicates
  if (anyDuplicated(names(ret))) stop(paste("Duplicate parameter specification:",
                                            paste(names(ret)[duplicated(names(ret))], collapse = ", ")))
  
  return(ret)
}

# paramTypeConversion
#' @title paramTypeConversion
#' @description Description...
#' @inheritParams paramImportFile
#' @param params a list of parameters
#' @return a list of parameters
#' @examples
#' # TODO
paramTypeConversion <- function(params, paramDef) {
  # convert parameter values to types defined in defaults
  for (param in names(params)) {
    params[[param]] <- do.call(what = paste0("as.", typeof(params[[param]])),
                               args = list(params[[param]]))
  }
  
  # check for NA values
  NAvals <- do.call(what = "c", args = lapply(X = params, FUN = function(x) any(is.na(x))))
  if (any(NAvals)) stop(paste0("Parameter specification contains NA values in: ",
                               paste(names(params)[NAvals], collapse = ", "),
                               ". When input file is used, check field separator and decimal signs."))
  
  return(params)
}

# paramRecycle
#' @title paramRecycle
#' @description Description...
#' @param params a list of parameters
#' @param ref reference name
#' @param exclude exclude from recycling
#' @return a list
#' @examples
#' # TODO
paramRecycle <- function(params, ref = NULL, exclude = NULL) {
  if (!length(ref)) return(params)
  if (length(ref) != 1) stop("Length of argument 'ref' must be one")
  parLen <- length(params[[ref]])
  
  parNames <- names(params)
  # exclude select parameters from recycling
  if (length(exclude)) parNames <- parNames[!(parNames %in% exclude)]
  
  for (param in parNames) {
    if (length(params[[param]]) == 1) {
      params[[param]] <- rep(params[[param]], parLen)
    } else if (length(params[[param]]) != parLen) {
      stop(paste0("Cannot recycle values for parameter ", param, ". Parameter values must be either of length 1 or parameter ", ref))
    }
  }
  return(params)
}
