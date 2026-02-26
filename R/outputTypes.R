# get_output_def
#' Get output definitions
#' @param resolution ...
#' @return A data frame containing output definitions
#' @export
get_output_def <- function(resolution = NULL) {
  df <- sysdata_output_def()
  
  if (!is.null(resolution)) {
    # check resolution against available choices
    resolution <- match.arg(arg = resolution, choices = unique(df$resolution), several.ok = FALSE)
    df <- df[df$resolution == resolution,]
  }
  
  return(df)
}

# get_contingencyTable
#' Get contingency table
#' @param varnames character vector containing variable names used for output. Default: NULL. If NULL a preset of variables is used.
#' @param preset character containing the name of a predefined set of output variables, e. g. "simple", "diagnostic", or "LFMC". Default: "simple". If argument varnames is defined the preset is overruled.
#' @return A data frame containing variable definitions for specified settings
#' @export
get_contingencyTable <- function(varnames = NULL, preset = "simple", resolution = "subdaily") {
  # get output definition (saved in output_def which should only be modified by developers)
  odef <- get_output_def(resolution = resolution)
  
  if (is.null(varnames)) {
    if (is.null(preset)) {
      varnames <- odef$variable
    } else {
      # get all existing presets by their respective names
      presets <- list.files(path = system.file("data-raw", "output", "output_types",
                                               package = "sureau", mustWork = TRUE),
                            full.names = FALSE)
      
      # check preset against available choices
      preset <- match.arg(arg = preset, choices = presets, several.ok = FALSE)
      
      fpath <- system.file("data-raw", "output", "output_types", preset,
                           package = "sureau", mustWork = TRUE)
      # make a vector of variable names, no matter if text is spread across multiple lines
      varnames <- do.call(c, strsplit(x = readLines(con = fpath), split = ";"))
    }
  }
  
  # precautious elimination of duplicates
  varnames <- unique(varnames)
  
  # select elements in odef according to varnames
  odef <- odef[odef$variable %in% varnames,]
  
  if (!nrow(odef)) stop("Invalid output variable names selected")
  
  return(odef)
}
