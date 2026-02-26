# set up an example folder at a specified directory for users to get started
# alternatively, an on-boarding vignette would be a lot better!
gettingStarted <- function(dir_name = "sureau_example", where = tempdir()) {
  dir_example <- file.path(where, dir_name)
  if (dir.exists(dir_example)) {
    if (length(list.files(path = dir_example, all.files = TRUE, include.dirs = TRUE, no.. = TRUE))) {
      stop(sprintf(fmt = "%s %s\n%s",
                   "Cannot create example folder.",
                   "The specified directory already exists and is not empty:",
                   dir_example))
    }
  }
  dir.create(path = dir_example, recursive = TRUE, showWarnings = FALSE)
  
  # structure:
  # main folder
  # - launcher_example.R
  # - input
  #   - climate_example.csv
  #   - soil_example.csv
  #   - vegetation_example.csv
  # - output
  #   - example_output.csv (to be created through simulation)
  
  # copy files into dir_example
  system.file("launcher_example", "launcher_example.R", package = "sureau", mustWork = TRUE)
  system.file("data-raw", "example", "climate_example.csv", package = "sureau", mustWork = TRUE)
  system.file("data-raw", "example", "soil_example.csv", package = "sureau", mustWork = TRUE)
  system.file("data-raw", "example", "vegetation_example.csv", package = "sureau", mustWork = TRUE)
  
  message(sprintf(fmt = "SurEau example folder created at: %s", dir_example))
  invisible(dir_example)
}
