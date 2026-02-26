require(sureau)


#--- set paths ----
#
# store output in temporary output file
# for permanent file, set to e. g. file.path(getwd(), "example_output.csv")
# 
# runSurEau function also returns the internal list of variables, which is
# accessible if the output of the function is assigned to an object
output_path <- tempfile(fileext = ".csv")


# paths to example data sets
# e.g. example_parameter_path <- "path/to/file.csv"
soilParameters_path <- example_fpath("soil_example.csv")
vegetationParameters_path <- example_fpath("vegetation_example.csv")
climateData_path <- example_fpath("climate_example.csv")

sysdata_source_ext() # artifact to be deleted once fully packaged


#--- set options, parameters, and boundary conditions ----

# progress printer slows down the simulation, so if performance is crucial
# it is recommended to set printProg=FALSE
sim_opt <- create.modeling.options(printProg = TRUE,
                                   lat = 48.73, lon = 6.23,
                                   yearStart = 1990, yearEnd = 1990,
                                   outputResolution = "subdaily",
                                   outputType = "simple",
                                   outputOverwrite = TRUE,
                                   outputPath = output_path)

par_soil <- create.soil.parameters(filePath = soilParameters_path)
par_veg <- create.vegetation.parameters(filePath = vegetationParameters_path)
dat_meteo <- create.climate.data(filePath = climateData_path,
                                 modeling_options = sim_opt)

# PlotTheStandAndPlant(par_veg, par_soil, sim_opt, openWindow = FALSE)


myModel <- initSurEau(opt = sim_opt, parSoil = par_soil, parPlant = par_veg,
                      datMeteo = dat_meteo)
myModel$printDiagnostics()

#--- run model

results <- runSurEau(x = myModel)

#--- import results ----

if (is.null(output_path)) {
  # convert sureau-internal run object to a data frame
  exmpl <- sureau:::convertWB2DF(results)
} else {
  # load output file
  exmpl <- sureau:::readWB(fpath = output_path)
}


#--- plot plant water potentials ----

plot(x = exmpl$datetime, y = exmpl$Psi_LSym, ylim = c(-4, 0),
     xlab = "Time", ylab = "Psi (MPa)",
     type = "l", col = "springgreen2",)
lines(x = exmpl$datetime, y = exmpl$Psi_LApo,
      type = "l", col = "springgreen4")
lines(x = exmpl$datetime, y = exmpl$Psi_SSym, ylim = c(-6, 0),
      type = "l", col = "firebrick1")
lines(x = exmpl$datetime, y = exmpl$Psi_SApo,
      type = "l", col = "firebrick4")
lines(x = exmpl$datetime, y = exmpl$Psi_AllSoil,
      col = "grey20", lwd = 2)
legend("bottomright",
       legend = c("Psi_Leaf_Symplasm", "Psi_Leaf_Apoplasm",
                  "Psi_Stem_Symplasm", "Psi_Stem_Apoplasm", "Psi_Soil"),
       col = c("springgreen2", "springgreen4",
               "firebrick1", "firebrick4", "grey30"),
       lty = 1, lwd = 2, cex = 0.8)


#--- plot meteorological conditions ----

plot(x = exmpl$datetime, y = exmpl$Tair,
     ylab = "Air temperature (degC)", xlab = "Time",
     type = "l", col = "firebrick4")
par(new = T)
barplot(height = exmpl$PPT, ylim = c(0, 60),
        col = "blue", border = "blue",
        axes = F, ylab = NA, xlab = NA)
axis(4, col = "blue", col.ticks = "blue")


#--- plot water fluxes ----

plot(x = exmpl$datetime, y = exmpl$transpiration_mm,
     xlab = "Time", ylab = "water fluxes (mm/timestep)",
     type = "l", col = "blue")
lines(x = exmpl$datetime, y = exmpl$Emin_mm,
      col = "forestgreen")
lines(x = exmpl$datetime, y =  exmpl$Emin_S_mm,
      col = "brown4")
lines(x = exmpl$datetime, y = exmpl$soilEvaporation_mm,
      type = "l", col = "grey30")
legend("topright",
       legend = c("Transpiration", "Emin", "Emin_S", "Soil"),
       col = c("blue", "forestgreen", "brown4", "grey30"),
       lty = 1, lwd = 2, cex = 0.8)
par(new = "T")
plot(x = exmpl$datetime, y = exmpl$LAI, ylim = c(0, 6),
     xlab = NA, ylab = NA, yaxt = "n", xaxt = "n",
     type = "l", col = "springgreen4")
axis(4)


#--- plot cavitation ----

plot(x = exmpl$datetime, y = exmpl$PLC_Leaf, ylim = c(0, 70),
     xlab = "Time", ylab = "PLC",
     type = "l", col = "springgreen4")
lines(x = exmpl$datetime, y = exmpl$PLC_Stem, type = "l",
      col = "brown")
legend("topleft",
       legend = c("PLC_Leaf", "PLC_Stem"),
       col = c("springgreen4", "brown"),
       lty = 1, lwd = 2, cex = 0.8)


#--- plot fuel moisture ----

plot(x = exmpl$datetime, y = exmpl$LFMCSymp, ylim = c(20, 150),
     xlab = "Time", ylab = "Fuel moisture content (% dry weight)",
     type = "l", col = "springgreen4")
lines(x = exmpl$datetime, y = exmpl$LFMCApo,
      type = "l", col = "brown3", lwd = 2)
lines(x = exmpl$datetime, y = exmpl$FMCCanopy,
      col = "grey30")
legend("bottomleft",
       legend = c("LFMC_Symplasm", "LFMC_Apoplasm", "FMC_Canopy"),
       col = c("springgreen4", "brown3", "grey30"),
       lty = 1, lwd = 2, cex = 0.8)
