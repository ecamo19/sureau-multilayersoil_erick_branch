# initParPlant
#' @title Initialise plant parameters
#' @description Initialise plant parameters with regard to dependencies on soil
#' parameters and model options
#' @param parPlant plant parameters
#' @param parSoil soil parameters
#' @param opt modeling options
#' @return returns a list of plant parameters
#' @export
#' @examples
#' # not run
#' # initParSoil(parSoil, parPlant)
initParPlant <- function(parPlant, parSoil, opt) {
  
  parPlant$PsiTLP_Leaf  <-  parPlant$PiFullTurgor_Leaf*parPlant$epsilonSym_Leaf/(parPlant$PiFullTurgor_Leaf+parPlant$epsilonSym_Leaf)
  parPlant$PsiTLP_Stem  <-  parPlant$PiFullTurgor_Stem*parPlant$epsilonSym_Stem/(parPlant$PiFullTurgor_Stem+parPlant$epsilonSym_Stem)
  
  #__ parameters based on stomatalRegFormulation
  if (opt$stomatalRegFormulation == 'Sigmoid'){
    parPlant$P50_gs  = (parPlant$P12_gs + parPlant$P88_gs) / 2
    parPlant$slope_gs = 100 / (parPlant$P12_gs - parPlant$P88_gs)
  }
  
  # setting and calculating internal parameters -----------------------------
  
  # ---
  #__ calculate root distribution within each soil layer
  if (!length(parPlant$rootDepthMax)) {
    # set rootDepthMax to last soil layer if unspecified
    parPlant$rootDepthMax <- parSoil$depth[parSoil$layers]
  } else {
    # technically instead of returning an error, rootDistribution could also be
    # set to zero for all layers (deactivating root water uptake), which would
    # allow for modelling the soil without plant interaction. there is no point
    # in using sureau for this though, right? additionally, the model would
    # still stop once the plant dies anyway.
    if (all(parSoil$depth < parPlant$rootDepthMax)) {
      warning("Parameter 'rootDepthMax' is bigger than the maximum 'depth' of the soil user provided : the model will .... TODO")
    }
  }
  parPlant$rootDistribution <- compute_rootProfile(soil_parameters =  parSoil,
                                                   veg_parameters = parPlant)
  parPlant[c("La", "Lv")] <- compute_rootLength(soil_parameters = parSoil,
                                                veg_parameters = parPlant)[c("La", "Lv")]
  
  #__ calculate the different conductances of the plant from k_PlantInit 
  conduc <- distributeConductances(k_PlantInit = parPlant$k_PlantInit,
                                   ri = parPlant$rootDistribution,
                                   symFrac_Leaf = parPlant$symFrac_Leaf)
  parPlant$k_SLApoInit <- conduc$k_SLApoInit
  parPlant$k_RSApoInit <- conduc$k_RSApoInit 
  parPlant$k_LSymInit <- conduc$k_LSymInit
  parPlant$k_PlantInit <- conduc$k_PlantInit
  
  return(parPlant)
}

# initPlant
#' @export
#' @title Create a new vegetation object from vegetation parameters
#' @description Create a list with vegetation parameters and state variable from
#' the vegetation parameters. This is created at initial stage when calling
#' [runSurEau()]
#' @param veg_params (TODO: sureauPlant) a list containing the input parameters
#' see create.vegetation.parameters()
#' @return a list with all vegetation parameters and all state variable that
#' will be updated during computation when calling [runSurEau()]
#' @examples
#' # TODO
initPlant <- function(parPlant) {
  plant <- list()
  
  # potentials 
  plant$Psi_LApo = 0
  plant$Psi_SApo = 0
  plant$Psi_LSym = 0
  plant$Psi_SSym = 0 
  plant$Psi_LApo_cav = 0 # FP replaced "mem" by "cav" (when cavitation starts)
  plant$Psi_SApo_cav = 0
  plant$Psi_AllSoil = 0
  #----Conductance & capacitance (mmol/m2/s/MPa) Here on leaf area basis but they are to be updated as a function symplasm conductance and leaf area
  # hydraulic conductances
  plant$k_Plant <-  parPlant$k_PlantInit  # constant value during simulation  
  plant$k_LSym  <-  parPlant$k_LSymInit  # constant value during simulation   
  plant$k_SSym  <-  parPlant$k_SSymInit  # constant value during simulation 
  plant$k_RSApo    <-  NA # is updated in compute_kplant_plant
  plant$k_SLApo    <-  NA # is updated in compute_kplant_plant
  plant$k_SoilToStem <- c("NA","NA","NA") # / conductance rhisophere for each soil layer
  
  #Capacitances 
  #Symplasm capacitance updated as a function of water content and Leaf area (mmol/m2leaf/MPa) /updated in update_capacitancesSymAndApo()  (NM : 25/10/2021)
  plant$C_LSym = NA 
  plant$C_SSym = NA
  
  #Symplasm capacitance are initialised per m2sol and are updated acording to LAI for conversion in m2leaf (updated in update_capacitancesSymAndApo())  (NM : 25/10/2021)
  plant$C_LApo = NA 
  plant$C_SApo = NA
  
  # Leaf and canopy conductance
  plant$gmin <- 0 # initialised at 0 to compute Tleaf on first time step considering gs =0 and not NA s
  plant$gmin_S <- parPlant$gmin_S #Gmin for stem and branches
  plant$regulFact <- 0.01 #  TODO voir si y'a besoin d'initialiser 
  
  # TODO voir pour mettre tout en NA si TranspirationMod = 0 
  plant$gs_bound <- NA
  plant$gs_lim   <- 0 # initialised to 0 to compute Tleaf on first time step considering gs = 0 and not NA 
  plant$gcanopy_bound <- NA
  plant$gcanopy_lim <- NA
  plant$gBL <- NA
  plant$gCrown <- NA
  
  # Fluxes
  plant$Eprime = 0
  plant$Emin <- 0
  plant$Emin_S <- 0
  plant$Ebound <- 0
  plant$Elim <- 0
  plant$fluxSoilToStem <- numeric(3)
  plant$transpiration_mm <- 0
  plant$Emin_mm <- 0
  plant$Emin_S_mm <- 0
  
  # LAI and LAI-dependent variables
  plant$LAIpheno <- numeric(1)
  plant$LAI      <- numeric(1)    
  plant$canopyStorageCapacity <- numeric(1)
  
  # rainfall and interception 
  plant$pptSoil  <- 0 # ppt that reach the soil
  plant$interceptedWaterAmount <- 0 # interceptedWater /quantite d'eau dans la canopee
  plant$evaporationIntercepted <- 0
  plant$ETPr <- 0
  
  plant$defoliation <- 0 # defoliation // no defoliation (add an option to set defoliation due to cavitation of the Plant Above)
  plant$LAIdead <- 0
  
  # Cavitation
  plant$PLC_Leaf     <- 0  # percent loss of conductivity [%]/ 
  plant$PLC_Stem       <- 0  # percent loss of conductivity [%] /
  
  # leaf temp
  plant$leafTemperature <- NA
  
  #-- pheno--
  # parameters if deciduous
  if (parPlant$Foliage == "Deciduous") {
    plant$LAIpheno       <- 0
    plant$sumTemperature <- 0 # temmpeerature sum to determine budburst
    plant$budburstDate   <- NA # budburst date
  }
  
  # water storage in canopy
  plant$DFMC     <- NA # Fuel moisture content of the dead compartment (gH20/gMS)
  plant$LFMCApo  <- NA # Live fuel moisture content of the apoplasmic compartment (gH20/gMS)
  plant$LFMCSymp <- NA # Live fuel moisture content of the apoplasmic compartment (gH20/gMS)
  plant$LFMC     <- NA # live fuel moisture content (gH20/gMS)
  
  plant$DMLiveCanopy    <- NA # Live Canopy dry matter [gMS/m2 soil]
  plant$DMDeadCanopy    <- 0 # Dead Canopy dry matter [gMS/m2 soil]
  
  #---------------------# 
  # Q leaf apo (mol/m2leaf)
  plant$Q_LApo_sat_mmol  <- 0
  plant$Q_LApo_sat_L <- 0
  
  # Q stem apo  (mol/m2leaf)
  plant$Q_SApo_sat_mmol <- 0
  plant$Q_SApo_sat_L <- 0
  
  # Q leaf symplasm (mol/m2leaf)
  plant$Q_LSym_sat_mmol   <- 0
  plant$Q_LSym_sat_L      <- 0
  
  # Q Stem symplasm (mol/m2leaf)
  plant$Q_SSym_sat_mmol   <- 0
  plant$Q_SSym_sat_L      <- 0
  
  # Q Stem and Leaf apo and symp in liter/kg TODO 13/08/2021: better in mmol?
  plant$Q_LApo_L      <- 0
  plant$Q_SApo_L      <- 0
  plant$Q_LSym_L      <- 0
  plant$Q_SSym_L      <- 0
  
  plant$Delta_Q_LApo_mmol_diag <- 0
  
  plant$F_L_Cav <- 0
  plant$F_S_Cav <- 0
  
  #---------------------#
  
  plant$PLC_Leaf  = 0 #compute_PLC(psi = plant$Psi_LApo, slope = parPlant$slope_VC_Leaf, P50 = parPlant$P50_VC_Leaf)
  plant$PLC_Stem = 0 #compute_PLC(psi = plant$Psi_SApo, slope = parPlant$slope_VC_Stem, P50 = parPlant$P50_VC_Stem)
  return(plant)
}

# compute_pheno_WBveg
#' @export
#' @title Compute pheno and LAI
#' @description Compute pheno and LAI for a WBveg object
#' @param WBveg ...
#' @param temperature ...
#' @param DOY ...
#' @return ...
#' @examples
#' # TODO
compute_pheno_WBveg <- function(WBveg, temperature, DOY) {
  
  # INPUTS --- --- --- --- --- --- --- --- --- --- --- --- --- --- --- --- ---
  #   - WBveg
  #   - temperature    :  daily tempeature  (degC)
  #   - DOY            :  day of year
  #  -  LAImod=T
  ### ### ### ### ### ### ### ### ###
  # major changed 26/01/2021 JR/ simplified to give just LAIpheno as output (not final LAI that combines both LAI    
  
  # set to initial parameters at the beginning of the year 
  if (DOY==1){
    if (WBveg$params$Foliage == "Evergreen") {
      WBveg$LAIpheno <- WBveg$params$LAImax  # note  : for evergreen this values will remain the same untill the end of the year ! 
    }
    else if (WBveg$params$Foliage == "Deciduous") {
      WBveg$LAIpheno <- 0
      WBveg$sumTemperature <- 0
      WBveg$budburstDate   <- NA
    }
    
    else if (WBveg$params$Foliage == "Forced") {
      WBveg$LAIpheno <- 0
      WBveg$sumTemperature <- 0
      WBveg$budburstDate   <- NA
    }
  }
  
  if (WBveg$params$Foliage == "Deciduous") # si decidus LAI =fonction(pheno)
  {
    if (is.na(WBveg$budburstDate) == T) # si pas de debourrement
    {
      
      
      if (temperature > WBveg$params$Tbase & DOY >= WBveg$params$dayStart) {
        WBveg$sumTemperature <- WBveg$sumTemperature + temperature # update SumTemp si T>tbase
      }
      
      if (WBveg$sumTemperature > WBveg$params$Fcrit) {
        WBveg$budburstDate <- DOY
      } # budburstday
    }
    
    else if (DOY >= 280) #perte des feuilles au jour 270
    {
      WBveg$LAIpheno = max(0, WBveg$LAI - max(0, WBveg$params$LAImax / WBveg$params$nbdayLAI))
    }
    
    else if (is.na(WBveg$budburstDate) == F) {
      if (DOY < WBveg$budburstDate + WBveg$params$nbdayLAI) # si debourrement et que periode de construction des feuilles
      {
        WBveg$LAIpheno <- WBveg$LAIpheno + max(0, WBveg$params$LAImax / WBveg$params$nbdayLAI) #
      }
    }
    
  }
  
  if (WBveg$params$Foliage == "Forced") # si decidus LAI =fonction(pheno)
  {
    if (is.na(WBveg$budburstDate) == T) # si pas de debourrement
    {
      if (DOY >= WBveg$params$dayStartForced) {
        WBveg$budburstDate <- DOY
      }
      
    }
    
    else if (DOY >= WBveg$params$dayEndForced) ## Leaf shedding
    {
      WBveg$LAIpheno = max(0, WBveg$LAI - max(0, WBveg$params$LAImax / WBveg$params$nbdayLAI))
    }
    
    else if (is.na(WBveg$budburstDate) == F) {
      if (DOY < WBveg$budburstDate + WBveg$params$nbdayLAI) # After bud burst and before full LAI
      {
        WBveg$LAIpheno <- WBveg$LAIpheno + max(0, WBveg$params$LAImax / WBveg$params$nbdayLAI) #
      }
    }
    
  }
  
  
  return(WBveg)
}

# update_WBveg_LAIandStocks
#' @export
#' @title Compute pheno and LAI
#' @description Update LAI as a function of LAIpheno and caviation + update LAI
#' dependent parameters
#' @param WBveg ...
#' @param modeling_options ...
#' @return ...
#' @examples
#' # TODO
update_WBveg_LAIandStocks <- function(WBveg, modeling_options) {
  
  if (modeling_options$defoliation == F) # cavitation does not affect LAI
  {WBveg$LAIdead = 0 }
  
  else if (modeling_options$defoliation == T) # cvitation affect LAI 
  {
    #  leaf shedding because of cavitation  // starts only if PLCabove > 10 % 
    if (WBveg$PLC_Leaf > 10){
      WBveg$LAIdead <- max(0, WBveg$LAIpheno * WBveg$PLC_Leaf / 100) # defoliation in LAI unit
    }else {WBveg$LAIdead = 0}
  }
  
  WBveg$LAI     <-  WBveg$LAIpheno - WBveg$LAIdead
  
  
  # update LAI-dependent variables 
  WBveg$FCC <- (1 - exp(-WBveg$params$K * WBveg$LAI))
  WBveg$canopyStorageCapacity  <- WBveg$params$canopyStorageParam * WBveg$LAI 
  
  # update water storing capacities of the dead and living canopy
  WBveg$DMLiveCanopy <- WBveg$LAI * WBveg$params$LMA      # water storing capacities of the living component
  WBveg$DMDeadCanopy <- WBveg$LAIdead * WBveg$params$LMA  # water storing capacities of the dead component
  
  WBveg$Q_LSym_sat_L <- (1 / (WBveg$params$LDMC / 1000) - 1) * WBveg$DMLiveCanopy * (1 - WBveg$params$apoFrac_Leaf) / 1000 # Leaf symplastic water content in l/m2 (i.e. mm)
  WBveg$Q_LSym_sat_mmol <- WBveg$Q_LSym_sat_L*1000000/18
  if(WBveg$LAI==0) {WBveg$Q_LSym_sat_mmol_perLeafArea <- 0} else {WBveg$Q_LSym_sat_mmol_perLeafArea <- WBveg$Q_LSym_sat_mmol / max(1,WBveg$LAI)  } # modified by NM (10/12/2021)
  
  WBveg$Q_SSym_sat_L <- WBveg$params$vol_Stem *WBveg$params$symFrac_Stem
  WBveg$Q_SSym_sat_mmol <- WBveg$Q_SSym_sat_L*1000000/18
  WBveg$Q_SSym_sat_mmol_perLeafArea <- WBveg$Q_SSym_sat_mmol / max(1,WBveg$LAI)  #  used max(1,LAI) to avoid that Q_SSym_sat_mmol_perLeafArea--> inF when LAI --> 0 (limit imposed by computing water fluxes by m2leaf) 
  
  
  WBveg$Q_LApo_sat_L <- (1 / (WBveg$params$LDMC / 1000) - 1) * WBveg$DMLiveCanopy * (WBveg$params$apoFrac_Leaf) / 1000 # Leaf symplastic water content in l/m2 (i.e. mm)
  WBveg$Q_LApo_sat_mmol <- WBveg$Q_LApo_sat_L*1000000/18
  if(WBveg$LAI==0) {WBveg$Q_LApo_sat_mmol_perLeafArea <- 0} else {WBveg$Q_LApo_sat_mmol_perLeafArea <- WBveg$Q_LApo_sat_mmol / max(1,WBveg$LAI)  } # modified by NM (10/12/2021)
  
  
  WBveg$Q_SApo_sat_L <- WBveg$params$vol_Stem*WBveg$params$apoFrac_Stem 
  WBveg$Q_SApo_sat_mmol <- WBveg$Q_SApo_sat_L* 1000000/18
  WBveg$Q_SApo_sat_mmol_perLeafArea = WBveg$Q_SApo_sat_mmol / max(1,WBveg$LAI) #used max(1,LAI) to avoid that Q_SApo_sat_mmol_perLeafArea--> inF when LAI --> 0 (limit imposed by computing water fluxes by m2leaf)  modified by NM (25/10/2021)
  
  
  WBveg <- update_capacitancesApoAndSym_WBveg(WBveg)
  
  return(WBveg)
  
}

# compute_interception_WBveg
#' @export
#' @title Compute pheno and LAI
#' @description Rain interception by canopy/ stock of water in the canopy
#' reservoir (one vegetation layer only)
#' dependent parameters
#' @param WBveg ...
#' @param ppt ...
#' @return ...
#' @examples
#' # TODO
compute_interception_WBveg <- function(WBveg, ppt) {
  
  # inputs : 
  #   - WB.veg         : object WBveg 
  #   -  ppt          :  precipitation (mm)
  
  availableStorage <- WBveg$canopyStorageCapacity - WBveg$interceptedWaterAmount
  # FCC is a factor of how much ppt can potentially be intercepted
  if (ppt * WBveg$FCC <= availableStorage) {
    # accumulation (storage has additional capacity)
    # - add intercepted water to interceptedWaterAmount
    # - transfer non-intercepted to soil
    WBveg$pptSoil <- ppt * (1 - WBveg$FCC)
    WBveg$interceptedWaterAmount  <- WBveg$interceptedWaterAmount + (ppt * WBveg$FCC)
  } else {
    # overflow (storage is full)
    # - set interceptedWaterAmount to max
    # - transfer remaining ppt to soil
    WBveg$pptSoil <- ppt - availableStorage
    WBveg$interceptedWaterAmount  <- WBveg$canopyStorageCapacity 
  }
  
  return(WBveg)
}

# compute_waterStorage_WBveg
#' @export
#' @title Compute water stocks in leaves/wood
#' @description Compute the water content in the different compartement of the
#' plant (the leaf symplasm and apoplasm; and the stem symplasm and apoplasm).
#' It also computes the fuel moisture content (water content on a dry mass
#' basis) in the living and the dead part of the plants, for fire impact
#' studies.
#' @param WBveg a plant vegetation object containg plant parameters and state
#' variables at a given time
#' @param VPD the air vapor pressure deficit (used to to compute the dead fuel
#' moisture content)
#' @return A plant vegetation object `WBveg` updated with the computation of
#' water content in the plant compartement
#' @examples
#' # TODO
compute_waterStorage_WBveg <- function(WBveg, VPD) {
  
  #----Symplasmic canopy water content of the leaves----
  RWC_LSym <- 1 - compute_Rs(PiFT = WBveg$params$PiFullTurgor_Leaf, Esymp = WBveg$params$epsilonSym_Leaf, psi = WBveg$Psi_LSym) # Relative water content (unitless)
  Q_LSym <- max(0,  RWC_LSym) * WBveg$Q_LSym_sat_L
  WBveg$Q_LSym_L <- Q_LSym
  WBveg$LFMCSymp <- 100 * (Q_LSym / (WBveg$DMLiveCanopy * (1 - WBveg$params$apoFrac_Leaf) / 1000))
  
  #---Apoplasmic water content of the leaves-------------------------------------------------
  Q_LApo = (1-WBveg$PLC_Leaf/100) *  WBveg$Q_LApo_sat_L
  WBveg$Q_LApo_L <- Q_LApo
  WBveg$LFMCApo <- 100 * (Q_LApo / (WBveg$DMLiveCanopy * WBveg$params$apoFrac_Leaf / 1000)) #  LFMC of Apo (relative moisture content to dry mass), gH20/gMS
  
  #------LFMC leaf total---- (Apo+Symp) --------------------------------------------
  WBveg$LFMC <- 100 * (Q_LApo + Q_LSym) / (WBveg$DMLiveCanopy / 1000)
  
  #----Symplasmic canopy water content of the stem----
  RWC_SSym <- 1 - compute_Rs(PiFT = WBveg$params$PiFullTurgor_Stem, Esymp = WBveg$params$epsilonSym_Stem, psi = WBveg$Psi_SSym) # Relative water content (unitless)
  Q_SSym <- max(0,  RWC_SSym) * WBveg$Q_SSym_sat_L
  WBveg$Q_SSym_L <- Q_SSym
  
  #----Apoplasmic water content of the stem-----
  Q_SApo = (1-WBveg$PLC_Stem/100) *  WBveg$Q_SApo_sat_L
  WBveg$Q_SApo_L <- Q_SApo
  
  
  #- FMCcanopy
  # Dead FMC [%]
  WBveg$DFMC <- compute_DFMC(VPD)
  # Water quantity of dead foliage (l/m2 sol ou mm)
  Q_LDead <- (WBveg$DFMC / 100) * WBveg$DMDeadCanopy / 1000
  WBveg$FMCCanopy <- 100 * (Q_LApo + Q_LSym + Q_LDead) / (WBveg$DMLiveCanopy / 1000 + WBveg$DMDeadCanopy / 1000)
  
  return(WBveg)
}

# compute_evapoIntercepted_WBveg
#' @export
#' @title Compute evaporation of the water intercepted by the canopy
#' @description Compute evaporation of the water intercepted by the canopy
#' @param WBveg ...
#' @return ...
#' @examples
#' # TODO
compute_evapoIntercepted_WBveg <- function(WBveg) {
  
  #--- New version AD 2024/06/01
  
  # # OLD BEFORE AD CHANGE 24/06/01 - START
  # compute_evapoIntercepted_WBveg <- function(WBveg) { # , ETP
  #   ETP = WBveg$ETP
  #   if (ETP >= 0) {
  #     if (ETP >= WBveg$interceptedWaterAmount) { #  all the water intercepted by the canopy is tranpired
  #       WBveg$ETPr <- ETP - WBveg$interceptedWaterAmount
  #       WBveg$evaporationIntercepted <- WBveg$interceptedWaterAmount
  #     }
  #     WBveg$QR <- 0 # empty the reservoir
  #   } else if (ETP < WBveg$QR) { # Energie pas suffisante pour evaporer l'eau interceptée
  #     WBveg$interceptedWaterAmount  <- WBveg$interceptedWaterAmount  - ETP
  #     WBveg$ETPr <- 0
  #     WBveg$evaporationIntercepted <- WBveg$interceptedWaterAmount  - ETP
  #   }
  #   return(WBveg)
  # }
  # # OLD BEFORE AD CHANGE 24/06/01 - END
  
  
  if (WBveg$ETP >= 0) {
    if (WBveg$ETP >= WBveg$interceptedWaterAmount) { #  all the water intercepted by the canopy is tranpired
      WBveg$evaporationIntercepted <- WBveg$interceptedWaterAmount
      # WBveg$ETPr                   <- WBveg$ETP - WBveg$evaporationIntercepted #ORIGINALY, see if below
      if ( WBveg$evaporationIntercepted>0 ) {
        WBveg$ETPr                   <- 0 # the time step when there is evaporation of intercept water, remove vegetation transpiration! (to avoid use a wrong VPD)
        # BUT --> hypothesis not possible if input precipitation is sub-daily (~ok with daily)
        # If you change, you have to change ETP in Clim_current and Clim_next
      } else {
        WBveg$ETPr                   <- WBveg$ETP # In fact not really used as ETP. Just if == 0 or != 0
      }
      WBveg$interceptedWaterAmount <- 0 # empty the reservoir
    } else if (WBveg$ETP < WBveg$interceptedWaterAmount) { # Energie pas suffisante pour evaporer l'eau interceptée
      WBveg$evaporationIntercepted  <- WBveg$ETP
      WBveg$ETPr                    <- 0
      WBveg$interceptedWaterAmount  <- WBveg$interceptedWaterAmount  - WBveg$evaporationIntercepted 
    }
  } else WBveg$ETPr <-0 # ON FAIT QUOI AVEC ETP<0 ??? ==> = 0 par default ?
  return(WBveg)
}

# update_kplant_WBveg
#' @export
#' @title update_kplant_WBveg
#' @description update_kplant_WBveg
#' @param WBveg ...
#' @param WBsoil ...
#' @return ...
#' @examples
#' # TODO
update_kplant_WBveg <- function(WBveg, WBsoil) {
  # calculate k_RSApo and k_SLApo with cavitation
  WBveg$k_RSApo   = WBveg$params$k_RSApoInit * (1-WBveg$PLC_Stem/100)
  
  WBveg$k_SLApo   = WBveg$params$k_SLApoInit * (1-WBveg$PLC_Leaf/100)
  
  # Root from root length
  WBveg$k_SoilToStem    <- kseriesSum(WBsoil$kSoil, WBveg$k_RSApo) # conductance from soil to collar (two resistances in series Rsoil and Rroot)
  
  # Compute k_plant (from root to leaf) for diagnostic only
  WBveg$k_Plant <-  1/ (1 /sum(WBveg$k_RSApo) + 1/WBveg$k_SLApo + 1/WBveg$k_LSym)
  
  return(WBveg) 
}

# update_capacitancesApoAndSym_WBveg
#' @export
#' @title Update symplasmic plant capacitances for trunk and leaves 
#' @description ...
#' @param WBveg ...
#' @return ...
#' @examples
#' # TODO
update_capacitancesApoAndSym_WBveg <- function(WBveg) {
  dbxmin <- 1e-100 # NM minimal double to avoid-INF
  
  #----Compute the relative water content of the symplasm----
  RWC_LSym <- 1 - compute_Rs(PiFT = WBveg$params$PiFullTurgor_Leaf, Esymp = WBveg$params$epsilonSym_Leaf, psi = WBveg$Psi_LSym - dbxmin) 
  #----Compute the derivative of the relative water content of the symplasm----
  if (WBveg$Psi_LSym > WBveg$params$PsiTLP_Leaf) { # FP derivative of -Pi0- Eps(1-RWC)+Pi0/RWC
    RWC_LSym_prime <- RWC_LSym / (-WBveg$params$PiFullTurgor_Leaf - WBveg$Psi_LSym - WBveg$params$epsilonSym_Leaf + 2 * WBveg$params$epsilonSym_Leaf * RWC_LSym)
  } else {
    RWC_LSym_prime <- -WBveg$params$PiFullTurgor_Leaf / WBveg$Psi_LSym^2 # FP derivative of Pi0/Psi
  }
  # Compute the leaf capacitance (mmol/MPa/m2_sol)
  #WBveg$C_LSym <- WBveg$Q_LSym_sat_mmol * RWC_LSym_prime
  if (WBveg$LAI==0){ WBveg$C_LSym = 0 }else{ WBveg$C_LSym <- WBveg$Q_LSym_sat_mmol_perLeafArea * RWC_LSym_prime} # changed 25/10/2021 by NM 
  
  
  #----Stem symplasmic canopy water content----
  RWC_SSym <- 1 - compute_Rs(PiFT = WBveg$params$PiFullTurgor_Stem, Esymp = WBveg$params$epsilonSym_Stem, psi = WBveg$Psi_SSym - dbxmin) 
  
  #----Compute the derivative of the relative water content of the symplasm----
  if (WBveg$Psi_SSym > WBveg$params$PsiTLP_Stem) {
    RWC_SSym_prime <- RWC_SSym / (-WBveg$params$PiFullTurgor_Stem - WBveg$Psi_SSym - WBveg$params$epsilonSym_Stem + 2 * WBveg$params$epsilonSym_Stem * RWC_SSym)
  }
  else {
    RWC_SSym_prime <- -WBveg$params$PiFullTurgor_Stem / WBveg$Psi_SSym^2
  }
  # Compute the capacitance (mmol/MPa/m2_leaf)
  #WBveg$C_SSym <- WBveg$Q_SSym_sat_mmol * RWC_SSym_prime
  WBveg$C_SSym <- WBveg$Q_SSym_sat_mmol_perLeafArea * RWC_SSym_prime #  changed 25/10/2021 by NM. --> Stem capacitance per leaf area can only decrease with LAI (cannot increase when LAI<1 )
  
  
  WBveg$C_SApo = WBveg$params$C_SApoInit 
  WBveg$C_LApo = WBveg$params$C_LApoInit 
  
  
  return(WBveg)
}


### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ##
# Compute transpiration
# needed values for the rest of the code  : 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ##

# compute_transpiration_WBveg
#' @export
#' @title Compute transpiration
#' @description ...
#' @param WBveg ...
#' @param WBclim ...
#' @param Nhours ...
#' @param modeling_options ...
#' @return ...
#' @examples
#' # TODO
compute_transpiration_WBveg <- function(WBveg, WBclim, Nhours, modeling_options) {
  
  if (modeling_options$transpirationModel == 'Granier') {
    
    
    Einst = WBveg$Elim + WBveg$Emin
    
    TGbl_Leaf <- compute_Tleaf(Tair=WBclim$Tair_mean, 
                               PAR=WBclim$PAR, 
                               POTENTIAL_PAR = WBclim$Potential_PAR,
                               WS = WBclim$WS, 
                               RH = WBclim$RHair_mean,
                               Einst =Einst,
                               PsiLeaf =WBveg$Psi_LSym,  
                               leaf_size=50, 
                               leaf_angle=45, 
                               TurnOffEB=F,
                               transpirationModel = modeling_options$transpirationModel) 
    
    
    WBveg$leafTemperature <- TGbl_Leaf$T_Leaf
    WBveg$gBL = TGbl_Leaf$gBL
    WBveg$leafVPD = TGbl_Leaf$VPD_Leaf
    
    WBveg$Ebound = calculate_Ebound_Granier(ETP = WBclim$ETPveg,LAI = WBveg$LAI,timeStep = Nhours, transpiArgs = modeling_options$transpiGranierArgs)
    
    # Cuticular conductances and transpiration 
    WBveg$gmin  <- compute_gmin(leafTemperature = WBveg$leafTemperature,gmin_20 = WBveg$params$gmin20,TPhase = WBveg$params$TPhase_gmin,Q10_1 = WBveg$params$Q10_1_gmin,Q10_2 = WBveg$params$Q10_2_gmin)
    #TODO : ATTENTION PAS DE CALCUL DE GCROWN ici....:
    WBveg$Emin  <- WBveg$gmin* WBveg$leafVPD /101.3
    
    WBveg$Emin_S <-  WBveg$params$fTRBToLeaf * WBveg$gmin_S * WBveg$leafVPD /101.3
    
    #compute current stomatal regulation
    regul = compute_regulFact(psi = WBveg$Psi_LSym, params= WBveg$params, regulationType = modeling_options$stomatalRegFormulation)
    WBveg$regulFact = regul$regulFact
    WBveg$Elim = WBveg$Ebound * WBveg$regulFact
    dbxmin = 1e-100
    WBveg$Eprime = WBveg$Ebound * regul$regulFactPrime + dbxmin
    
  } 
  else if (modeling_options$transpirationModel=='Jarvis')
  {
    
    # calculate Emin for Stem 
    WBveg$gCrown  = compute_gCrown(gCrown0 = WBveg$params$gCrown0, windSpeed = WBclim$WS)
    WBveg$Emin_S <-  WBveg$params$fTRBToLeaf * compute_Emin(gmin = WBveg$gmin_S, gBL=  2000, gCrown = WBveg$gCrown, VPD = WBclim$VPD) # WBveg$gBL fix at 2000 mmol/m2/s for stem
    
    
    if (WBveg$LAIpheno > 0 ) # OR WBveg$LAI ?
    {
      # FOR LEAF
      ##########
      
      # calculate Tleaf, leafVPD and gBL 
      TGbl_Leaf <- compute_Tleaf(Tair=WBclim$Tair_mean, 
                                 PAR=WBclim$PAR, 
                                 POTENTIAL_PAR = WBclim$Potential_PAR,
                                 WS = WBclim$WS, 
                                 RH = WBclim$RHair_mean,
                                 gs = WBveg$gs_lim, 
                                 g_cuti = WBveg$gmin,
                                 PsiLeaf =WBveg$Psi_LSym,  
                                 leaf_size=50, 
                                 leaf_angle=45, 
                                 TurnOffEB=F,
                                 transpirationModel = modeling_options$transpirationModel) 
      
      WBveg$leafTemperature <- TGbl_Leaf$T_Leaf
      WBveg$gBL = TGbl_Leaf$gBL
      WBveg$leafVPD = TGbl_Leaf$VPD_Leaf
      
      # Cuticular conductances and transpiration 
      WBveg$gmin <- compute_gmin(leafTemperature = WBveg$leafTemperature,gmin_20 = WBveg$params$gmin20,TPhase = WBveg$params$TPhase_gmin,Q10_1 = WBveg$params$Q10_1_gmin,Q10_2 = WBveg$params$Q10_2_gmin)
      WBveg$Emin <- compute_Emin(gmin = WBveg$gmin, gBL=WBveg$gBL, gCrown = WBveg$gCrown, VPD = WBveg$leafVPD)
      # For stem WBveg$Emin_S <-  WBveg$params$fTRBToLeaf * compute_Emin(gmin = WBveg$gmin_S,gBL=WBveg$gBL, gCrown=WBveg$gCrown, VPD= WBclim$VPD)
      
      #compute current stomatal regulation
      regul = compute_regulFact(psi = WBveg$Psi_LSym, params= WBveg$params, regulationType = modeling_options$stomatalRegFormulation)
      WBveg$regulFact = regul$regulFact
      
      # calculate canopy Transpiration with no regulation
      #if (modeling_options$EboundFormulation == 'Jarvis'){
      WBveg <- calculate_WBveg_gsJarvis(WBveg, PAR = WBclim$PAR) # calculate gs_bound
      WBveg$gcanopy_bound  = 1/(1/WBveg$gCrown+ 1/WBveg$gs_bound+ 1/WBveg$gBL)
      WBveg$Ebound   = WBveg$gcanopy_bound * WBveg$leafVPD / 101.3
      #}
      
      # else if (modeling_options$EboundFormulation =='Granier1999'){
      #   WBveg$Ebound = calculate.EboundGranier_WBveg(WBveg = WBveg, ETP=WBclim$ETP ,timeStep=Nhours)
      # }
      # 
      
      # canopy with current regulation 
      WBveg$gs_lim = WBveg$gs_bound * WBveg$regulFact
      WBveg$gcanopy_lim = 1/(1/WBveg$gCrown+1/WBveg$gs_lim + 1/WBveg$gBL) # NB: gcanopy_lim =0 when gs_lim=0 (1/(1+1/0)=0 in R)
      WBveg$Elim = WBveg$gcanopy_lim * WBveg$leafVPD/ 101.3   
      #WBveg$E0 = WBveg$Emin + WBveg$Elim
      gs_lim_prime = WBveg$gs_bound * regul$regulFactPrime
      dbxmin = 1e-100
      WBveg$Eprime = WBveg$Elim * gs_lim_prime /(WBveg$gs_lim*(1+WBveg$gs_lim*(1/WBveg$gCrown+1/WBveg$gBL))+dbxmin)
      
      
      # update Tleaf according to new conductance to avoid large gaps (comestic)
      TGbl_Leaf <- compute_Tleaf(Tair=WBclim$Tair_mean, 
                                 PAR=WBclim$PAR, 
                                 POTENTIAL_PAR = WBclim$Potential_PAR,
                                 WS = WBclim$WS, 
                                 RH = WBclim$RHair_mean,
                                 gs = WBveg$gs_lim, 
                                 g_cuti = WBveg$gmin,
                                 PsiLeaf =WBveg$Psi_LSym,  
                                 leaf_size = 50, 
                                 leaf_angle = 45, 
                                 TurnOffEB = F,
                                 transpirationModel = modeling_options$transpirationModel) 
      
      WBveg$leafTemperature <- TGbl_Leaf$T_Leaf
      WBveg$gBL = TGbl_Leaf$gBL
      WBveg$leafVPD = TGbl_Leaf$VPD_Leaf
      
    } else { # LAI = 0 ==> No leaf
      
      # FOR LEAF
      ##########
      WBveg$leafTemperature <- NA
      WBveg$gBL             <- NA
      WBveg$leafVPD         <- NA
      
      WBveg$gs_bound        <- NA
      WBveg$gcanopy_bound   <- NA
      WBveg$gcanopy_lim     <- NA
      
      WBveg$gmin   <- 0 # at 0 to compute Tleaf on first time step considering gs =0 and not NA s
      WBveg$Emin   <- 0
      WBveg$gs_lim <- 0 # initialised to 0 to compute Tleaf on first time step considering gs = 0 and not NA 
      WBveg$Eprime <- 0
      WBveg$Ebound <- 0
      WBveg$Elim   <- 0
      
      WBveg$regulFact <- 0.01 #  TODO voir si y'a besoin d'initialiser 
      
    }
    
  }
  
  return(WBveg) 
}

# checked FP 11/03/2021
# compute_plantNextTimeStep_WBveg
#' @export
#' @title Compute integration over time
#' @description ...
#' @param WBveg ...
#' @param WBsoil ...
#' @param WBclim_current ...
#' @param WBclim_next ...
#' @param Nhours ...
#' @param modeling_options ...
#' @return WBveg
#' @examples
#' # TODO
compute_plantNextTimeStep_WBveg <- function(WBveg, WBsoil, WBclim_current,
                                            WBclim_next, Nhours, modeling_options) {
  
  opt <- modeling_options$compOptions
  # A. LOOP ON THE IMPLICIT SOLVER IN PSI, trying different time steps until results are OK
  regulationWellComputed <- FALSE
  cavitationWellComputed <- FALSE
  nwhilecomp <- 0
  while ((!regulationWellComputed || !cavitationWellComputed) && nwhilecomp < length(opt$nsmalltimesteps)) { # LOOP TO TRY DIFFERENT TIME STEPS
    WBveg_n <- WBveg # initial value of WBveg
    WBsoil_n <- WBsoil # initial value of WBsoil
    
    regulationWellComputed <- FALSE
    cavitationWellComputed <- FALSE
    nwhilecomp <- nwhilecomp + 1
    deltaRegulMax <- 1e-100
    deltaPLCMax <- 1e-100
    nts <- opt$nsmalltimesteps[nwhilecomp] # number of small time steps
    fluxSoilToStemLargeTimeStep <- 0
    fluxEvaporationSoilLargeTimeStep <- 0
    # soilEvaporationSum <- 0
    for (its in seq_len(nts)) { #INTERNAL LOOP ON SMALL TIME STEPS
      p <- (its - 0.5) / nts
      WBclim <- interp_WBclim(WBclim_current, WBclim_next, p) # climate at nph
      WBsoil_n <- compute_evaporationG_WBsoil(WBsoil = WBsoil_n, Tair = WBclim$Tair_mean, RHair = WBclim$RHair, Nhours = Nhours/nts)
      fluxEvaporationSoilLargeTimeStep <- fluxEvaporationSoilLargeTimeStep + WBsoil_n$E_Soil3/nts
      #WBclim <- lapply(seq_along(WBclim_current), function(i) unlist(0.5*(WBclim_current[i])+unlist(WBclim_next[i])))
      WBveg_tmp <- compute_transpiration_WBveg(WBveg_n, WBclim, Nhours, modeling_options) # transpi with climate at nph
      WBveg_np1 <- implicitTemporalIntegrationAtNP1(WBveg_tmp, WBsoil_n, dt = Nhours * 3600 / nts, opt = opt)
      WBveg_np1 <- update_kplant_WBveg(WBveg_np1, WBsoil_n)
      WBveg_np1 <- update_capacitancesApoAndSym_WBveg(WBveg_np1)
      
      # browser()
      # QUANTITIES TO CHECK IF THE RESOLUTION IS OK
      # 1. delta regulation between n and np1
      regul_np1 <- compute_regulFact(psi = WBveg_np1$Psi_LSym, params = WBveg_np1$params, regulationType = modeling_options$stomatalRegFormulation)
      regul_n <- compute_regulFact(psi = WBveg_n$Psi_LSym, params = WBveg_n$params, regulationType = modeling_options$stomatalRegFormulation)# TODO check why recomputed? should be in WBveg_tmp
      deltaRegulMax <- max(deltaRegulMax, abs(regul_np1$regulFact - regul_n$regulFact))
      # 2. PLC at n and np1
      deltaPLCMax <- max(deltaPLCMax, 
                         WBveg_np1$PLC_Leaf - WBveg_n$PLC_Leaf, 
                         WBveg_np1$PLC_Stem - WBveg_n$PLC_Stem)
      WBveg_n <- WBveg_np1 # Update WBveg_n
      
      # 3. update of soil on small time step (done by FP in version 16)
      fluxSoilToStem <- WBveg$k_SoilToStem*(WBsoil_n$PsiSoil - WBveg_np1$Psi_SApo)
      # NB the time step for fluxSoilToStem is Nhours/nts!
      WBveg_np1$fluxSoilToStem <- convert_flux_optimLeafToStand(x = fluxSoilToStem, LAI = WBveg$LAI, dt = Nhours/nts) # Quantity from each soil layer to the below part
      # soilEvaporationSum <- soilEvaporationSum + WBsoil_n$Evaporation
      WBsoil_n <- update_soilWater_WBsoil(WBsoil = WBsoil_n, fluxEvap = WBveg_np1$fluxSoilToStem)
      fluxSoilToStemLargeTimeStep <- fluxSoilToStemLargeTimeStep + fluxSoilToStem/nts # mean flux over one large time step
      
      # browser()
      # if (opt$numericalScheme == "Explicit" ) {
      # write.WBoutput(Date = NA, WBoutput = WBoutput, WBsoil = WBsoil, WBveg = WBveg_n, WBclim = WBclim_next)
      # }
      
      
    } # end loop small time step
    # WBsoil_n$EvaporationSum = sum(soilEvaporationSum)
    # WBsoil_n$Evaporation = soilEvaporationSum
    
    # TESTS ON RESOLUTION
    WBveg_np1$Diag_deltaRegulMax <- deltaRegulMax
    regulationWellComputed <- deltaRegulMax < 0.05
    WBveg_np1$Diag_deltaPLCMax <- deltaPLCMax
    cavitationWellComputed <- deltaPLCMax < 1 # 1%
    WBveg_np1$Diag_timeStepInHours <- Nhours/nts
    
    # if (nwhilecomp==length(opt$nsmalltimesteps)&deltaRegulMax>0.05) {
    # warning(paste0('regulation inacurate(deltaRegulMax=', signif(deltaRegulMax, digits = 3), '; please reduce the time step, currently=', Nhours/nts))
    # }
    # if (nwhilecomp==length(opt$nsmalltimesteps)&deltaPLCMax>1) {# 1%
    # warning(paste0('water release from cavitation inacurate(deltaPLCMax(%)=', signif(deltaPLCMax, digits = 3), '; please reduce the time step, currently=', Nhours/nts))
    # }
  } # end while
  # B. SAVING SOLUTION AT NEXT TIME STEP IN WBveg
  WBveg <- WBveg_np1
  
  WBveg <- compute_transpiration_WBveg(WBveg, WBclim_next, Nhours, modeling_options = modeling_options) # final update of transpiration at clim_next (useful for consistency in outputs, but not required for the computations)
  
  
  # C. UPDATING FLUX FROM SOIL (WBveg$fluxSoilToStem is used as input in UpdateSoilWater_WBsoil)
  #TODO FP suggests moving the computation of fluxSoilToStem in the main loop, as it is the coupling between the two models...
  
  # mean soil quantities on large time steps
  WBveg$Emin_mm <- convert_flux_optimLeafToStand(x = WBveg$Emin, LAI = WBveg$LAI, dt = Nhours) # Flux from each soil layer to the below part
  WBveg$Emin_S_mm <- convert_flux_optimLeafToStand(x = WBveg$Emin_S, LAI = WBveg$LAI, dt = Nhours) # Flux from each soil layer to the below part
  
  WBveg$SumFluxSoilToStem <- sum(fluxSoilToStemLargeTimeStep) # flux total en mmol/m2/s / used for Tleaf
  WBveg$fluxSoilToStem_mm <- convert_flux_optimLeafToStand(x = fluxSoilToStemLargeTimeStep, LAI = WBveg$LAI, dt = Nhours) # Flux from each soil layer to the below part in mm
  WBveg$transpiration_mm <- convert_flux_optimLeafToStand(x = WBveg$Emin + WBveg$Emin_S + WBveg$Elim,
                                                          LAI = WBveg$LAI, dt = Nhours) # total flux in mm
  
  return(WBveg)
}

# implicitTemporalIntegrationAtNP1
#' @export
#' @title Implicit time integration function on small time step dt
#' @description Implicit time integration function on small time step dt.
#' Notes: np1 means "n+1", nph means "n+1/2" (for n plus half)
#' @param WBveg ...
#' @param WBsoil ...
#' @param dt ...
#' @param opt ...
#' @return WBveg
#' @examples
#' # TODO
implicitTemporalIntegrationAtNP1 <- function(WBveg, WBsoil, dt, opt) {
  # 1. Initializing current time step according to computation options (FP)
  dbxmin <- 1e-100 # FP minimal double to avoid 0/0
  Psi_LApo_n <- WBveg$Psi_LApo
  Psi_SApo_n <- WBveg$Psi_SApo
  Psi_LSym_n <- WBveg$Psi_LSym
  Psi_SSym_n <- WBveg$Psi_SSym
  Psi_LApo_cav <- WBveg$Psi_LApo_cav
  Psi_SApo_cav <- WBveg$Psi_SApo_cav
  
  K_LSym <- WBveg$k_LSym #opt$Lsym * WBveg$k_LSym #
  K_SSym <- WBveg$k_SSym #opt$Ssym * WBveg$k_SSym #
  C_LSym <- opt$Lsym * WBveg$C_LSym #
  C_SSym <- opt$Ssym * WBveg$C_SSym #
  
  C_LApo <- opt$CLapo * WBveg$C_LApo #
  C_SApo <- opt$CTapo * WBveg$C_SApo #
  
  
  K_SL <- WBveg$k_SLApo #
  E_nph <- WBveg$Elim # COMPUTED WITH WBveg$Psi_LSym AND INTERPOLATE CLIMATE
  Eprime_nph <- opt$Eord * WBveg$Eprime
  
  Emin_L_nph <- WBveg$Emin
  Emin_S_nph <- WBveg$Emin_S
  
  
  #Compute K_L_Cav et K_S_Cav
  
  PLC_prime_L <- compute_PLCPrime(WBveg$PLC_Leaf, WBveg$params$slope_VC_Leaf)
  #K_L_Cav <- -opt$Lcav * WBveg$Q_LApo_sat_mmol * PLC_prime_L / dt # avec WBveg$Q_LSym_sat en l/m2 sol
  K_L_Cav <- -opt$Lcav * WBveg$Q_LApo_sat_mmol_perLeafArea * PLC_prime_L / dt # avec WBveg$Q_LSym_sat en l/m2 sol # changed by NM (25/10/2021)
  PLC_prime_S <- compute_PLCPrime(WBveg$PLC_Stem, WBveg$params$slope_VC_Stem)
  #K_S_Cav <- -opt$Scav * WBveg$Q_SApo_sat_mmol * PLC_prime_S / dt #opt$Scav * WBveg$K_S_Cav #FP corrected a bug sign here
  K_S_Cav <- -opt$Scav * WBveg$Q_SApo_sat_mmol_perLeafArea * PLC_prime_S / dt #opt$Scav * WBveg$K_S_Cav #FP corrected a bug sign herehanged by NM (25/10/2021)
  
  
  # 2. While loop in order to decide if cavitation or not :
  # In order to account for the cavitation that occurs only when potentials go below their lowest value "cav" (formerly called "mem" in an earlier version)
  # the following computations are done trying sequentially the resolutions of LApo and TApo eventually activating
  # the appropriate cavitation events when needed (starting assuming no cavit at all...)
  # in case of computational problem, the last case assume no cavitation flux
  LcavitWellComputed <- FALSE #initialized to false
  ScavitWellComputed <- FALSE
  if (opt$Lcav == 0 && opt$Scav == 0) { # no cavitation flux computed
    delta_L_cavs <- c(0)
    delta_S_cavs <- c(0)
  } else if (opt$Lcav == 0 && opt$Scav == 1) {# Scav only
    delta_L_cavs <- c(0, 0, 0)
    delta_S_cavs <- c(0, 1, 0)
  } else if (opt$Lcav == 0 && opt$Scav == 1) {# Lcav only
    delta_L_cavs <- c(0, 1, 0)
    delta_S_cavs <- c(0, 0, 0)
  } else { # Lcav == 1 and Scav == 1 # Mode normal all options are open
    delta_L_cavs <- c(0, 1, 0, 1, 0) # the fifth case is here in case no solution with others...
    delta_S_cavs <- c(0, 0, 1, 1, 0)
  }
  if (opt$numericalScheme == "Explicit") { # in case of explicit we do the computation only once
    delta_L_cavs <- c(opt$Lcav)
    delta_S_cavs <- c(opt$Scav)
  }
  nwhilecomp <- 0 # count the number of step in while loop (if more than 4 no solution and warning)
  while ((!LcavitWellComputed || !ScavitWellComputed) && nwhilecomp < length(delta_L_cavs)) {
    #browser()
    nwhilecomp <- nwhilecomp + 1
    #print(paste0('nwhilecomp=', nwhilecomp)) for debugging
    delta_L_cav <- delta_L_cavs[nwhilecomp]
    delta_S_cav <- delta_S_cavs[nwhilecomp]
    
    if (opt$numericalScheme == "Implicit") {
      # 2.1 Compute intermediates
      
      # compute Psi_L_tilda and K_L_tilda and E_L_tilda
      klsym <- kseriesSum(K_LSym, C_LSym/dt + 0.5 * Eprime_nph) # for Psi_LSym_n
      K_L_td <- C_LApo/dt + klsym + delta_L_cav*K_L_Cav
      Psi_L_td <- (C_LApo/dt*Psi_LApo_n + klsym*Psi_LSym_n + delta_L_cav*K_L_Cav*Psi_LApo_cav)/(K_L_td + dbxmin) # dbxmin to avoid 0/0
      E_L_tilda <- (E_nph + Emin_L_nph)/(1 + (C_LSym/dt + 0.5 * Eprime_nph + dbxmin)/K_LSym)
      
      # compute Psi_S_tilda and K_S_tilda and E_S_tilda
      kssym <- kseriesSum(K_SSym, C_SSym/dt) # for Psi_SSym_n
      K_S_td <- C_SApo/dt + kssym + sum(WBveg$k_SoilToStem) + delta_S_cav*K_S_Cav
      Psi_S_Td <- (C_SApo/dt*Psi_SApo_n + kssym*Psi_SSym_n + sum(WBveg$k_SoilToStem * WBsoil$PsiSoil) + delta_S_cav*K_S_Cav*Psi_SApo_cav) / (K_S_td + dbxmin) # dbxmin to avoid 0/0
      E_S_tilda <- K_SL/(K_SL + K_S_td) * Emin_S_nph/(1 + (C_SSym/dt + dbxmin)/K_SSym) # dbxmin to avoid 0/0
      
      # 2.2 Compute Psi_LApo_np1
      Psi_LApo_np1_Num <- kseriesSum(K_SL, K_S_td + dbxmin)*Psi_S_Td + K_L_td*Psi_L_td - (E_L_tilda + E_S_tilda)
      Psi_LApo_np1_Denom <- kseriesSum(K_SL, K_S_td + dbxmin) + K_L_td + dbxmin # dbxmin to avoid 0/0
      Psi_LApo_np1 <- Psi_LApo_np1_Num/Psi_LApo_np1_Denom
      
      # 2.3 Compute Psi_SApo_np1
      Psi_SApo_np1 <- ((K_L_td + K_SL)*Psi_LApo_np1 - K_L_td*Psi_L_td + E_L_tilda)/(K_SL + dbxmin)
    } else if (opt$numericalScheme == "Semi-Implicit") {
      # 2.1 LApo
      alpha <- exp(-(K_SL + K_LSym + delta_L_cav*K_L_Cav)/C_LApo*dt)
      Psi_td <- (K_SL*Psi_SApo_n + K_LSym*Psi_LSym_n + delta_L_cav*K_L_Cav*Psi_LApo_cav)/(K_SL + K_LSym + delta_L_cav*K_L_Cav + dbxmin) # dbxmin to avoid 0/0
      Psi_LApo_np1 <- alpha * Psi_LApo_n + (1 - alpha) * Psi_td
      
      # 2.2. SApo
      alpha <- exp(-(K_SL + K_SSym + sum(WBveg$k_SoilToStem) + delta_S_cav*K_S_Cav)/C_SApo*dt)
      Psi_td <- (K_SL*Psi_LApo_n + K_SSym*Psi_SSym_n + sum(WBveg$k_SoilToStem * WBsoil$PsiSoil) + delta_S_cav*K_S_Cav*Psi_SApo_cav)/(K_SL + K_SSym + sum(WBveg$k_SoilToStem) + delta_S_cav*K_S_Cav + dbxmin) # dbxmin to avoid 0/0
      Psi_SApo_np1 <- alpha * Psi_SApo_n + (1 - alpha) * Psi_td
      
    } else if (opt$numericalScheme == "Explicit") {
      # NB for cavitation we use the min(cav-current) because here cav is at time n-1
      # psi L_apo
      # if (Psi_LApo_cav > Psi_LApo_n) {
      # print(paste0("Lcav", opt$Lcav))
      # }
      # if (Psi_SApo_cav > Psi_SApo_n) {
      # print(paste0("Scav", opt$Scav))
      # }
      Psi_LApo_np1 <- Psi_LApo_n + (dt/C_LApo) * (K_SL * (Psi_SApo_n - Psi_LApo_n) + K_LSym * (Psi_LSym_n - Psi_LApo_n) + delta_L_cav*K_L_Cav * max(Psi_LApo_cav - Psi_LApo_n, 0))
      # psi T_apo
      Psi_SApo_np1 <- Psi_SApo_n + (dt/C_SApo) * (K_SL * (Psi_LApo_n - Psi_SApo_n) + K_SSym * (Psi_SSym_n - Psi_SApo_n) + delta_S_cav*K_S_Cav * max(Psi_SApo_cav - Psi_SApo_n, 0) + sum(WBveg$k_SoilToStem * (WBsoil$PsiSoil - Psi_SApo_n)))
      
      # determine the cfl for each cell
      cfl_LApo <- C_LApo/(2*max(K_SL, K_LSym, K_L_Cav))
      #cfl_LApo <- C_LApo/(2*max(K_SL, K_LSym))
      cfl_SApo <- C_SApo/(2*max(K_SL, K_SSym, K_S_Cav, max(WBveg$k_SoilToStem)))
    }
    
    # 2.4 check if cavitation is well computed according to delta_cav, np1 and "cav"
    LcavitWellComputed <- (delta_L_cav == (Psi_LApo_np1 < Psi_LApo_cav)) || opt$Lcav == 0
    ScavitWellComputed <- (delta_S_cav == (Psi_SApo_np1 < Psi_SApo_cav)) || opt$Scav == 0
    if (length(delta_L_cavs) && nwhilecomp == length(delta_L_cavs)) { # we tried the normal cases and the computation is still not ok so we have done a last one desactivating cavitation water source (delta_cav=0)
      warning(paste0("water flux due to Cavitation ignored with time step, no solution from the implicit solver=", dt))
    }
  } # end of the while loop with check on cavitation options
  WBveg$Diag_nwhile_cavit <- nwhilecomp # Diagnostic step to track cavit event and eventual errors (corresponding to nwhilecomp == 5)
  
  # 3. Compute Psi_Symp_np1 (L and S)
  if (opt$numericalScheme == "Implicit") {
    klsym <- C_LSym / dt + 0.5 * Eprime_nph # for Psi_LSym_n
    Psi_LSym_np1 <- (K_LSym*Psi_LApo_np1 + klsym*Psi_LSym_n - (E_nph + Emin_L_nph)) / (K_LSym + klsym + dbxmin) # dbxmin to avoid 0/0
    Psi_SSym_np1 <- (K_SSym*Psi_SApo_np1 + C_SSym/dt*Psi_SSym_n - Emin_S_nph) / (K_SSym + C_SSym/dt + dbxmin) # dbxmin to avoid 0/0
  } else if (opt$numericalScheme == "Semi-Implicit") {
    alpha <- exp(-K_LSym/C_LSym*dt)
    Psi_td <- (K_LSym*Psi_LApo_n - (E_nph + Emin_L_nph))/(K_LSym + dbxmin) # dbxmin to avoid 0/0
    Psi_LSym_np1 <- alpha * Psi_LSym_n + (1 - alpha) * Psi_td
    alpha <- exp(-K_SSym/C_SSym*dt)
    Psi_td <- (K_SSym*Psi_SApo_n - Emin_S_nph)/(K_SSym + dbxmin) # dbxmin to avoid 0/0
    Psi_SSym_np1 <- alpha * Psi_SSym_n + (1 - alpha) * Psi_td
  } else if (opt$numericalScheme == "Explicit") {
    # psi L_Sym_np1 and cfl
    
    if (C_LSym == 0) {
      Psi_LSym_np1 <- ((K_LSym * Psi_LApo_n) - E_nph - Emin_L_nph)/(K_LSym ) # cas stationnaire lorsque C_Lsymp=0
      cfl_LSym <- 10
    }else {
      Psi_LSym_np1 <- Psi_LSym_n + (dt/(C_LSym)) * (K_LSym * (Psi_LApo_n - Psi_LSym_n) - E_nph - Emin_L_nph)
      cfl_LSym <- C_LSym/(2*K_LSym)}
    
    # psi T_Sym_np1 and cfls
    if (C_SSym == 0) {
      Psi_SSym_np1 <- ((K_SSym * Psi_SApo_n) - Emin_S_nph)/(K_SSym )# cas stationnaire lorsque C_Lsymp=0
      cfl_SSym <- 10 # cfl non limitante
    } else {
      Psi_SSym_np1 <- Psi_SSym_n + (dt/(C_SSym)) * (K_SSym * (Psi_SApo_n - Psi_SSym_n) - Emin_S_nph)
      cfl_SSym <- C_SSym/(2*K_SSym)}
    
    
    # print(paste0("cfl_LSym <- ", cfl_LSym))
    # print(paste0("cfl_SSym <- ", cfl_SSym))
    # print(paste0("cfl_LApo <- ", cfl_LApo))
    # print(paste0("cfl_SApo <- ", cfl_SApo))
    
    cfl_all <- min(cfl_LSym, cfl_SSym, cfl_LApo, cfl_SApo)
    #print(paste0("cfl_all <- ", cfl_all))
    # if (cfl_all<=dt)
    # {
    # stop('execution stopped because cfl<dt')
    # }
  }
  
  
  #Step 4 : set computed values in WBveg and update Psi_cav, PLC and Psi_AllSoil
  WBveg$Psi_LApo <- min(-0.00001, Psi_LApo_np1)
  WBveg$Psi_SApo <- min(-0.00001, Psi_SApo_np1)
  WBveg$Psi_LSym <- min(-0.00001, Psi_LSym_np1)
  WBveg$Psi_SSym <- min(-0.00001, Psi_SSym_np1)
  
  # Cavitation
  if (opt$numericalScheme == "Explicit") {
    psiref <- min(-0.00001, Psi_LApo_n) # the reference is at previous time step
  } else {
    psiref <- WBveg$Psi_LApo # the reference is at current time step for other modes
  }
  if (psiref < Psi_LApo_cav) {
    WBveg$Psi_LApo_cav <- psiref
    WBveg$PLC_Leaf <- compute_PLC(psi = psiref, slope = WBveg$params$slope_VC_Leaf, P50 = WBveg$params$P50_VC_Leaf)
  }
  if (opt$numericalScheme == "Explicit") {
    psiref <- min(-0.00001, Psi_SApo_n) # the reference is at previous time step
  } else {
    psiref <- WBveg$Psi_SApo # the reference is at current time step for other modes
  }
  if (psiref < Psi_SApo_cav) {
    WBveg$Psi_SApo_cav <- psiref
    WBveg$PLC_Stem <- compute_PLC(psi = psiref, slope = WBveg$params$slope_VC_Stem, P50 = WBveg$params$P50_VC_Stem)
  }
  
  # browser()
  WBveg$Psi_AllSoil <- sum(WBveg$k_SoilToStem * WBsoil$PsiSoil) / sum(WBveg$k_SoilToStem)
  return(WBveg)
}




# compute_regulFact
#' @export
#' @title Compute stomatal regulation
#' @description Compute regulation i.e. stomatal closure parameters (including
#' derivative from current psi)
#' @details
#' `stomatalclosure` is 0, 1 or 2 depending on the value of `psi` in
#' "PiecewieLinear". `regulFact` is regul proportion between 0 and 1.
#' `regulFactPrime` is the first order derivative of regul function in `psi`
#' @param psi ...
#' @param params ...
#' @param regulationType ...
#' @return ...
#' @examples
#' # TODO
compute_regulFact <- function(psi, params, regulationType) {
  if (regulationType == "PiecewiseLinear") {
    if (psi > params$PsiStartClosing) {
      stomatalClosure <- 0
      regulFact <- 1
      regulFactPrime <- 0
    } else if (psi > params$PsiClose) {
      stomatalClosure <- 1
      regulFact <- (psi - params$PsiClose) / (params$PsiStartClosing - params$PsiClose)
      regulFactPrime <- 1 / (params$PsiStartClosing - params$PsiClose)
    } else {
      stomatalClosure <- 2
      regulFact <- 0
      regulFactPrime <- 0
    }
  } else if (regulationType == "Sigmoid") {
    stomatalClosure <- NA # stomatalClosure not relevant ofr sigmoid
    PL_gs <- 1 / (1 + exp(params$slope_gs / 25 * (psi - params$P50_gs)))
    regulFact <- 1 - PL_gs
    al <- params$slope_gs / 25
    regulFactPrime <- al * PL_gs * regulFact
    # regulFactPrime = al*exp(-al*(psi-P50_gs)) / ((1+exp(-al*(psi-P50_gs)))^2) # formulation in psi (same but slower to compute)
  } else if (regulationType == "Turgor") {
    stomatalClosure <- NA # stomatalClosure not relevant for Turgor
    rs <- compute_Rs(PiFT = params$PiFullTurgor_Leaf, Esymp = params$epsilonSym_Leaf, psi = psi)
    turgor <- compute_turgor(PiFT = params$PiFullTurgor_Leaf, Esymp = params$epsilonSym_Leaf, Rs = rs)
    regulFact <- max(0, min(1, turgor / params$turgorPressureAtGsMax))
    #regulFact <- max(0, min(1, turgor / params$minTurgorAtGsMax))
    
    if (regulFact == 1 | regulFact == 0) {
      regulFactPrime <- 0
    } else {
      regulFactPrime <- 0 # TODO insert the derivative to compute regulFactPrime
    }
  }
  return(list("regulFact" = regulFact, "stomatalClosure" = stomatalClosure, "regulFactPrime" = regulFactPrime))
}


# yearlyInitialisation_WBveg
#' @export
#' @title yearlyInitialisation_WBveg
#' @description ...
#' @param WBveg ...
#' @return ...
#' @examples
#' # TODO
yearlyInitialisation_WBveg <- function(WBveg){
  init <- initPlant(WBveg$params)
  # is this necessary in case some variables that are not initialised are to be
  # kept passing the years?
  WBveg[names(init)] <- init
  return(WBveg)
}

# calculate_WBveg_gsJarvis
#' @export
#' @title Stomatal conductance (Jarvis)
#' @description Stomatal conductance calculation with Jarvis type formulations
#' @param WBveg ...
#' @param PAR ...
#' @param Ca ...
#' @param option ...
#' @return ...
#' @examples
#' # TODO
calculate_WBveg_gsJarvis <- function(WBveg, PAR, Ca=400, option =1){
  
  if (option == 1) # temperature effect on gs 
  {
    gsMax2    = max(0,WBveg$params$gsMax/(1+((WBveg$leafTemperature-WBveg$params$Tgs_optim)/WBveg$params$Tgs_sens)^2))
    gsNight2  = max(0,WBveg$params$gsNight/(1+((WBveg$leafTemperature-WBveg$params$Tgs_optim)/WBveg$params$Tgs_sens)^2))
    
  }
  
  #if (option==7){
  # gsMax2 = (gsMax*(1 + gs_CO2_sens/100*(Ca-300)/100))/(1+pow((leafTemperature-Tgs_optim)/Tgs_sens,2))  # 
  # gsNight2 = (gs_night* (1 + gs_CO2_sens/100*(Ca-300)/100))/(1+pow((T_Leaf-Tgs_optim)/Tgs_sens,2));
  #}
  
  WBveg$gs_bound <- gsNight2 + (gsMax2-gsNight2)*(1-exp(-WBveg$params$JarvisPAR*PAR))
  return(WBveg)
}
