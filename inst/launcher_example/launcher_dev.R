# # for testing the package installation
# devtools::uninstall()
# unlink(c("./man", "./NAMESPACE"), recursive = TRUE)
# devtools::document()
# devtools::install(quick = TRUE, force = TRUE, keep_source = TRUE)


require(sureau)


#--- set paths ----
#
# store output in temporary output file
# for permanent file, set to e. g. file.path(getwd(), "example_output.csv")
# 
# runSurEau function also returns the internal list of variables, which is
# accessible if the output of the function is assigned to an object
output_path <- NULL #tempfile(fileext = ".csv")


#--- paths to example data sets

# soilParameters_path <- example_fpath("soil_example_new.csv")
soilParameters_path <- example_fpath("soil_example.csv")
vegetationParameters_path <- example_fpath("vegetation_example.csv")
climateData_path <- example_fpath("climate_example.csv")

sysdata_source_ext() # artifact to be deleted once fully packaged


#--- set options, parameters, and boundary conditions

# progress printer slows down the simulation, so if performance is crucial
# it is recommended to set printProg=FALSE
sim_opt <- create.modeling.options(printProg = TRUE,
                                   #transpirationModel = "Granier",
                                   lat = 48.73, lon = 6.23,
                                   yearStart = 1990, yearEnd = 1990,
                                   outputResolution = "subdaily",
                                   outputType = "diagnostic",
                                   outputOverwrite = TRUE,
                                   outputPath = output_path)

# par_soil <- create.soil.parameters(filePath = soilParameters_path)
par_soil <- create.soil.parameters() #depth = seq(0.1,2,0.1))

par_veg <- create.vegetation.parameters(filePath = vegetationParameters_path)
# par_veg <- create.vegetation.parameters()

dat_meteo <- create.climate.data(filePath = climateData_path,
                                 modeling_options = sim_opt)


dat_meteo$PPT_sum <- 0
# dat_meteo$PPT_sum[150:nrow(dat_meteo)] <- 5
dat_meteo$PPT_sum[1:150] <- 5

myModel <- initSurEau(opt = sim_opt, parSoil = par_soil, parPlant = par_veg,
                      datMeteo = dat_meteo)
myModel$printDiagnostics()

#--- run model

results <- runSurEau(x = myModel,
                     deepWater = FALSE) # Test GR


# # # hotfix for data processing when not writing to file in run-function
# ct <- get_contingencyTable(preset = sim_par$outputType,
#                            resolution = sim_par$outputResolution)
# exmpl <- convertWB2DF(WB = results)
# exmpl[colnames(exmpl)] <- lapply(X = colnames(exmpl), FUN = function(x) {
#   # replace element count on values from vectors of length>1
#   digits <- ct$digits[ct$variable == gsub(pattern = "_[0-9]+$",
#                                           replacement = "",
#                                           x = x)]
#   if (is.na(digits)) {
#     exmpl[[x]]
#   } else {
#     round_commercial(x = exmpl[[x]], digits = digits)
#   }
# })
# rownames(exmpl) <- NULL
# saveRDS(object = exmpl, file = output_path)
# # readRDS(file = output_path)


#--- import results

if (is.null(output_path)) {
  exmpl <- sureau:::convertWB2DF(results)
} else {
  # load output file
  exmpl <- sureau:::readWB(fpath = output_path)
}
