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
                                   transpirationModel = "Granier",
                                   # transpirationModel = "Jarvis",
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


dat_meteo[,!(colnames(dat_meteo) %in% c("DATE", "Doy", "Day", "Month", "Year"))] <- dat_meteo[which(dat_meteo$RG_sum == max(dat_meteo$RG_sum)),!(colnames(dat_meteo) %in% c("DATE", "Doy", "Day", "Month", "Year"))]
dat_meteo$PPT_sum <- 0
# dat_meteo$PPT_sum[150:nrow(dat_meteo)] <- 5
dat_meteo$PPT_sum <- ((1:nrow(dat_meteo) %/% 10) %% 2) * 50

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

png(filename = "/home/gregor/Pictures/plots_jarvis.png", width = 16, height = 9, units = "cm", res = 300, pointsize = 9)
par(mfrow = c(3,2), mar = c(2,4,0.5,4))
cols <- c("transpiration")#, "fluxSoilToStem")
cols <- colnames(exmpl)[grepl(pattern = paste0("(", paste(cols, collapse = ")|("), ")"), x = colnames(exmpl))]
names(cols) <- cols
plots <- lapply(cols, function(x) exmpl[c("datetime", x)])
graxr::plot_hydrograph(data_lst = plots, data_lst_y2 = list(PPT=exmpl[c("datetime", "PPT")]), legend = T, legend.pos = "topright", grid=T, xlab = NA, ylab = "transpiration", y2lab = "precipitation", plot.multiple = T, transparency = 0.5)

graxr::plot_hydrograph(data_lst = list(Psi_LSym = exmpl[c("datetime", "Psi_LSym")], Psi_LApo = exmpl[c("datetime", "Psi_LApo")]), data_lst_y2 = list(PLC_Leaf=exmpl[c("datetime", "PLC_Leaf")]), grid=T, xlab = NA, ylab = "Psi_Leaf", y2lab = "PLC", plot.multiple = T, transparency = 0.5, legend = T)


graxr::plot_hydrograph(data_lst = list(Ebound=exmpl[c("datetime", "Ebound")]), grid=T, xlab = NA, ylab = "Ebound", plot.multiple = T, legend = T)


graxr::plot_hydrograph(data_lst = list(
  ETPveg=exmpl[c("datetime", "ETPveg")],
  evaporationIntercepted_mm=exmpl[c("datetime", "evaporationIntercepted_mm")]
  # ETPveg=exmpl[c("datetime", "ETPveg")]
),
grid=T, xlab = NA, ylab = "ETP", legend=T, plot.multiple = T, transparency = 0.5)

graxr::plot_hydrograph(data_lst = list(VPD=exmpl[c("datetime", "RH")]), grid=T, xlab = NA, ylab = "VPD", plot.multiple = T, legend = T)

graxr::plot_hydrograph(data_lst = list(leafVPD=exmpl[c("datetime", "regulFact")]), grid=T, xlab = NA, ylab = "regulFact", plot.multiple = T, legend = T)

dev.off()

# 
# for(ii in colnames(exmpl)[-1]) {
#   if (all(is.na(exmpl[[ii]]))) next
#   tmpplot <- list(exmpl[c("datetime", ii)])
#   names(tmpplot) <- ii
#   graxr::plot_hydrograph(data_lst = tmpplot, data_lst_y2 = list(PPT=exmpl[c("datetime", "PPT")]), legend = T, legend.pos = "topright", grid=T, xlab = NA, ylab = NA)
# }
