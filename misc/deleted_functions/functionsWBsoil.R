### compute_evaporation_WBsoil
### deleted since it is not used anywhere, but instead compute_evaporationG_WBsoil
# Soil Evaporation from ETP /  # compute soil evaporation and update Soil water content in each soil layer
compute_evaporation_WBsoil <- function(WBsoil, ETP, K, LAI, Nhours) {
  # date    : 30/03/2020
  # updated : 05/01/2020 by JR (gamma dependence on Nhours) 
  
  gamma <- WBsoil$params$gamma * Nhours / 24
  
  # water deficit first layer
  Wdef <- max(WBsoil$params$V_field_capacity[1] - WBsoil$soilWaterStock[1], 0)
  tfict <- (Wdef / gamma)^2
  enumax <- gamma*((sqrt(tfict + 1)) - (sqrt(tfict)))
  etpnu <- ETP * exp(-K * LAI)
  evsonu <- min(WBsoil$soilWaterStock[1], min(enumax, etpnu))
  evsonuPL <- evsonu * WBsoil$params$Fact_Rich
  
  # Update soil parameters
  for (ii in seq_along(WBsoil$soilWaterStock)) {
    WBsoil$soilWaterStock[ii] <- WBsoil$soilWaterStock[ii] - (evsonuPL[ii])
  }
  
  WBsoil$Evaporation <- evsonuPL
  WBsoil$EvaporationSum <- sum(WBsoil$Evaporation)
  
  
  WBsoil <- compute_soilConductanceAndPsi_WBsoil(WBsoil) # update Conductance and Psi
  
  return(WBsoil)
}
