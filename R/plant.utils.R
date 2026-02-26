# Several plant functions used for SurEau-Ecos

# .plantParams
#' @title plant parameter definitions
#' @description For unified parameter description for plant level functions
#' The parameter descriptions are recycled in the actual functions by inheritance.
#' @param PiFT (Osmotic potential at full turgor, MPa)
#' @param Esymp (modulus of eslasticity of the symplasm, MPa)
#' @param psi (water potential, MPa). either symplasmic or apoplasmic according to the organ where it is computed.
#' @param Rs relative water deficit of the symplasm (-). `Rs = 1-RWCs` (Relative water content of the symplasm).
#' @param P50 (MPa) water potential causing % loss of hydraulic conductance (50% of conduits embolized) : parameter of the vulnerability curve to cavitation
#' @param slope (%/MPa) slope at the inflection point of the sigmoidal vulnerability curve to cavitation/embolism : parameter of the vulnerability curve to cavitation
#' @param PLC (%) the percent loss hydraulic conductance
#' @param gsmax (mmol/m2/s) maximum stomatal conductance
#' @param gs (mmol/m2/s) instantaneous stomatal conductance
#' @param transpiModel model used for transpiration, options: "Granier" or "Jarvis", later "Medlyn" #TODO
#' @param stomatalRegFormulation type of regulation : "Sigmoid" or "PiecewiseLinear" or "Turgor"
#' @param slope_gs for \code{stomatalRegFormulation=="Sigmoid"} : (%/MPa) slope at the inflexion point of the sigmoidal stomatal regulatio curve : the stomatal conductance vs water potential. 
#' @param P50_gs  for \code{stomatalRegFormulation=="Sigmoid"} : (MPa) water potential causing 50% stomatal closure
#' @param PsiStartClosing for \code{stomatalRegFormulation=="PiecewiseLinear"} : water potential causing incipient stomatal closure
#' @param PsiClose  for \code{stomatalRegFormulation=="PiecewiseLinear"} : water potential causing incipient stomatal closure
#' @param turgorPressureAtGsMax for `stomatalRegFormulation == Turgor` : here the turgor is used to regulate stomatal to drought. The regulation is done by scaling turgor between turgorPressureAtGsMax and 0.
#' @param gmin (mmol/m2/s) minimum (or cuticular) leaf conductance
#' @param gmin_20 (mmol/m2/s)  leaf cuticular (or minimal) conductance at 20 degC
#' @param leafTemperature  (degC) Temperature of the leaf
#' @param TPhase  (degC) Temperature for phase transition of gmin(T)
#' @param Q10_1 Q10 values for gmin= f(T) below Tphase
#' @param Q10_2 Q10 values for gcuti = f(T) above Tphase
#' @param gminTempOff T/F do you want gmin dependence to temperature ? if not gmin20 is kept
#' @param gBL (mmol/m2/s)  boundary layer conductance of the leaves computed by [compute_Tleaf()]
#' @param gCrown (mmol/m2/s) crown (canopy) conductance to water vapour depends on wind speed and is computed by [compute_gCrown()]
#' @param FM0 minimum fuel moisture content of dead fuel (% dry weight) (De Dios et al 2015 AFM)
#' @param FM1 maximum fuel moisture content of dead fuel (% dry weight) (De Dios et al 2015 AFM)
#' @param m rate of decay of fuelmoituire constent with VPD  (De Dios et alm 2015 AFM)
#' @param k_PlantInit (mmol/m2Leaf/Mpa/s) total initial conductance of the plant from root to leaf 
#' @param ri (-) a vector of fine root length fraction per the soil layers
#' @param fractLeafSym proportion of k_PlantInit assigned to the leaf (apoplasm to symplasm pathway). 0.4 = Wolfe et al 2023 PCE leaves as bottleneck
#' @param gCrown0 (mmol/m2/s) reference canopy conductance to water vapour (default around ~100 for a big leaf model)
#' @param LAI (m2leaf /m2soil) leaf area index (one sided)
#' @param Einst (mmol/2/s) leaf level transpiration
#' @param leaf_size (mm)
#' @param leaf_angle (rad ?)
#' @param TurnOffEB (T/F) if T set Tleaf= Tair and VPD_leaf=VPDair
#' @param transpirationModel Granier
#' @param PET (mm) potential evapotranpiration
#' @param windSpeed (m/s)
#' @param VPD (Kpa) vapour pressure deficit of the air or leaves
#' @param airPressure (Pa) atmospheric pressure
#' @return NULL
.plantParams <- function(PiFT, Esymp, psi) {
  # TODO: include all the params under brackets below
  NULL
}


# compute_Rs
#' @export
#' @title Compute Rs, the relative symplasmic water deficit
#' @description Compute the symplasmic relative water deficit (Rs=1-RWCs, with
#' RWCs the relative water content of the symplasm) from water potentail (psi)
#' using the presssure-volumecurve parameters Resolution presented in
#' Martin-StPaul et al 2017 Ecol. Let. Appendix 3
#' @inheritParams .plantParams
#' @return Rs (-), a numeric value or a vector of the relative symplasmic
#' water deficit
#' @examples
#' compute_Rs(PiFT = -2, Esymp= 10, psi = -1.5 )
compute_Rs <- function(PiFT, Esymp, psi) {
  max((-1 * (psi + PiFT - Esymp) - sqrt((psi + PiFT - Esymp)^2 + 4 * (psi * Esymp))) / (2 * Esymp), 1 - PiFT / psi)
}

# Turgor pressure
# compute_turgor
#' @export
#' @title compute turgor presssure of the symplasm
#' @description Compute turgor presssure of the symplasm based on based on `Rs`,
#' the relative water deficit (see [compute_Rs()]) and using organ specific PV
#' curve parameters.
#' #' Resolution presented in Martin-StPaul et al 2017 Ecol. Let. Appendix 3
#' @inheritParams .plantParams
#' @return Tp (MPa), a numeric value or a vector of the turgor pressure of the
#' symplasm
#' @examples
#' # TODO
compute_turgor <- function(PiFT, Esymp, Rs) {
  -PiFT - Esymp * Rs
}

# Turgor Loss Point
# compute_TLP
#' @export
#' @title Compute the turgor loss point TLP
#' @description Compute the turgor loss point
#' @inheritParams .plantParams
#' @return TLP (MPa)
#' @examples
#' # TODO
compute_TLP <- function(PiFT, Esymp) {
  PiFT * Esymp / (PiFT + Esymp)
}

#---------------here
# compute_turgorFromPsi
#' @export
#' @title compute turgor presssure of the symplasm
#' @description This function computes turgor pressure from PV curves parameters
#' and the total symplasmic water potential (psi)
#' @inheritParams .plantParams
#' @return Tp (MPa), a numeric value or a vector of the turgor pressure of the
#' symplasm
#' @examples
#' compute_turgorFromPsi(-2,10,-1.5)
compute_turgorFromPsi <- function(PiFT, Esymp, psi) {
  
  
  #Compute symplasm relative water deficit (Rs)
  Rs = rep(NA, length(psi))
  Rs1 = (-1 * (psi + PiFT - Esymp) - sqrt((psi + PiFT - Esymp)^2 + 4 * (psi * Esymp))) / (2 * Esymp)
  Rs2 =  (1 - PiFT / psi)
  
  Rs[Rs1>Rs2] = Rs1[Rs1>Rs2]
  Rs[Rs1<Rs2] = Rs2[Rs1<Rs2]
  
  #Compute Turgor 
  Turgor <- -PiFT - Esymp * Rs
  Turgor[Turgor<0] <- 0
  #TODO: read Tyree paper about negative turgor pressure the old and the recent one
  
  return(Turgor)
}


# Osmotic potential
# compute_osmo
#' @export
#' @title compute osmotic potential from Pressure-Volume curve parameters 
#' @description This Function computes osmotic potential (MPa) from PiFT and the
#' relative water deficit of the symplasm (Rs)
#' @inheritParams .plantParams
#' @return Pi (MPa), a numeric value or a vector of the osmotic potential of the
#' symplasm
#' @examples
#' compute_osmo(-2, 0.2)
compute_osmo <- function(PiFT, Rs) {
  PiFT / (1 - Rs)
}

# compute_psiTotalSymp
#' @export
#' @title compute the total water potential of the symplasm from the PV curve
#' parameters
#' @description compute the total water potential of the symplasm as the sum of
#' the turgor pressure [compute_turgor()] and the osmotic potential
#' [compute_osmo()] from from the pressure volume curve parameters (`PiFT` and
#' `Esymp`) and the relative water deficit `Rs`.
#' @inheritParams .plantParams
#' @return Pi (MPa), a numeric value or a vector of the osmotic potential of the symplasm
#' @examples
#' compute_psiTotalSymp(-2,10,0.2)
compute_psiTotalSymp <- function(PiFT, Esymp, Rs) {
  compute_turgor(PiFT = PiFT, Esymp = Esymp, Rs = Rs) + compute_osmo(PiFT = PiFT, Rs = Rs)
}

# Total Conductance = Soil Conductance & Plant Conductance
# 
# compute_PLC
#' @export
#' @title compute the percent loss of hydraulic conductance due to xylem embolism
#' @description The PLC (percent loss of conductance) comes from embolism (%) in
#' the xylem (and apoplasm compartment considered). It is used to alter the
#' hydraulic conductance of the hydraulic segment considered. In the leaves this
#' hydraulic segment represent the stem apoplasm to leaf apoplasm. In the stem
#' the hydraulic segment include to root to stem apoplasm. The PLC is also used
#' to release some water from the apoplasmic reservoir and feed the stream flow.
#' used mostly in [implicitTemporalIntegrationAtNP1()] to alter xylem
#' hydaulic conductance
#' @param psi ...
#' @param slope ...
#' @param P50 ...
#' @return PLC (%)
#' @examples
#' compute_PLC(-2, 40, -3)
compute_PLC <- function(psi, slope, P50) {
  100 / (1 + exp(slope / 25 * (psi - P50)))
}

# This function computes PLCPrime from PLC current value
# 
# compute_PLCPrime
#' @export
#' @title computes PLCPrime from PLC current value
#' @description computes PLCPrime, the derivative of the PLC at the current PLC
#' value, used to estimate the water release from cavitation/embolism into the
#' stream flow `K_cav` used in [implicitTemporalIntegrationAtNP1()]
#' @param PLC ...
#' @param slope ...
#' @return PLCPrime (%^2/Mpa) TODO: check the units
#' @examples
#' compute_PLCPrime(50, 50)
compute_PLCPrime <- function(PLC, slope) {
  # -slope/25 * PLC/100 * (1 - PLC/100)
  # below solution should be a little more efficient
  -slope * PLC * (100 - PLC) / 250000
}


#VCCURVE Same function as above for plotting some diagnostic
#
#
# VCCurve
#' @export
#' @title ...
#' @description ...
#' @inheritParams .plantParams
#' @param x ...
#' @return ...
#' @examples
#' # TODO
VCCurve <- function(x, slope , P50) {
  100 / (1 + exp(slope / 25 * (x - P50)))
}

# Gs regulation curve
# GsCurve
#' @export
#' @title compute the stomatal regulation curves to water potential
#' @description Compute the stomatal regulation curves to water potetnial for
#' plotting only used in [PlotTheStandAndPlant()].
#' 
#' The function needs the type of transpiration model (Granier/Jarvis) as well
#' as the stomatalRegFormulation (Sigmoid, PiecewizeLinear, Turgor) and the
#' related parameters:
#' * for `stomatalRegFormulation == "Sigmoid"` the function needs `slope_gs` and `P50_gs`
#' * for `stomatalRegFormulation == "PiecewiseLinear"` the function needs `PsiStartClosing` and `PsiClose`
#' * for `stomatalRegFormulation == "Turgor"` the function needs the pressure-volume curve parameters `PiFT` and `Esymp`
#' @seealso [compute_regulFact()] for the same function used in the code to compute transpiration [compute_transpiration_WBveg()] and [compute_plantNextTimeStep_WBveg()] 
#' @inheritParams .plantParams
#' @return NULL
#' @examples
#' NULL
GsCurve <- function(psi, slope_gs, P50_gs, PsiStartClosing, PsiClose, PiFT,
                    Esymp, turgorPressureAtGsMax, gsmax, transpiModel = NULL,
                    stomatalRegFormulation = NULL) {
  #To obtain plots of the gs regulation curve 
  
  if(transpiModel == "Granier") gsmax <- 1
  
  if(stomatalRegFormulation == "Sigmoid") {
    PL_gs <- 1 / (1 + exp(slope_gs / 25 * (psi - P50_gs)))
    regulFact <- 1 - PL_gs
    
  } else if(stomatalRegFormulation == "PiecewiseLinear") {
    regulFact <- (psi - PsiClose) / (PsiStartClosing - PsiClose)
    regulFact[regulFact<0] <- 0
    regulFact[regulFact>1] <- 1
    
  } else {
    # stomatalRegFormulation=="Turgor"
    
    #Only Rs1 is needed above TLP.
    rs1 <- (-1 * (psi + PiFT - Esymp) - sqrt((psi + PiFT - Esymp)^2 + 4 * (psi * Esymp))) / (2 * Esymp)
    tlp <- compute_TLP(PiFT = PiFT, Esymp = Esymp)
    # rs2 <- 1 - PiFT / x
    # rs1[rs1<rs2] = rs2
    # turgor <- -PiFT - Esymp * rs1
    # rs <- compute_Rs(PiFT, Esymp , psi =x)
    # 
    turgor <- compute_turgor(PiFT = PiFT, Esymp = Esymp, Rs = rs1)
    regulFact <- turgor/turgorPressureAtGsMax
    regulFact[regulFact<0] <- 0
    regulFact[regulFact>1] <- 1
  }
  
  # Gs
  return(regulFact*gsmax)
}

# compute_gmin
#' @export
#' @title Cuticular conductance as a function of temperature
#' @description Calculate the leaf cuticular (or minimum) conductance
#' (gmin, momol/m2/s) following Cochard et al. (2019) using a two phases Q10
#' @inheritParams .plantParams
#' @return gmin (mmol/m2/s)
#' @examples
#' compute_gmin(40, 3, 38, 2, 10)
compute_gmin <- function(leafTemperature, gmin_20, TPhase, Q10_1, Q10_2,
                         gminTempOff = FALSE) {
  if (!gminTempOff) {
    if (leafTemperature <= TPhase) {
      gmin <- gmin_20 * Q10_1^((leafTemperature - 20) / 10)
    } else if (leafTemperature > TPhase) {
      gmin <- gmin_20 * Q10_1^((TPhase - 20) / 10) * Q10_2^((leafTemperature - TPhase) / 10)
    }
  } else if (gminTempOff) {
    gmin <- gmin_20
  }
  return(gmin)
}


# compute_Emin
#' @export
#' @title compute minimal leaf transpiration
#' @description Compute minimal leaf transpiration from cuticular conductance,
#' boundary layer conductance, leaf canopy conductance vapour pressure deficit
#' and atmospheric pressure
#' @inheritParams .plantParams
#' @return Emin (mmol/m2/s)
#' @examples
#' compute_Emin(3, 4000, 100, 3)
compute_Emin <- function(gmin, gBL, gCrown, VPD, airPressure = 101.3) {
  # gmintot = 1/(1/gmin+ 1/gBL + 1/gCrown)
  # return(gmintot * VPD /airPressure)
  # below solution should be computationally a little more efficient
  VPD / airPressure / (1/gmin + 1/gBL + 1/gCrown)
}

# compute_DFMC
#' @export
#' @title comute dead fuel moisture content
#' @description Compute dead fuel moisture content from VPD using the
#' semi-empirical model of De Dios et al. (2015)
#' <https://doi.org/10.1016/j.agrformet.2015.01.002>#'
#' @param VPD Vapor pressure deficit (kPA) 
#' @param FM0 minimum fuel moisture content (% dry weight)
#' @param FM1 maximum fuel moisture content (% dry weight)
#' @param m rate of decay 
#' @return DFMC (% of drymass)
#' fuel moisture content (% dry weight)
#' @examples compute_DFMC(VPD = 2, FM0 = 5.43, FM1 = 52.91, m = 0.64)
compute_DFMC <- function(VPD, FM0 = 5.43, FM1 = 52.91, m = 0.64) {
  FM0 + FM1 * exp(-m * VPD)
}

#' @export
#' @title distribute the total maximal (initial) plant hydraulic conductance among the different plant parts
#' @description
#' calcultate hydraulic conductances (i.e. liquid phase) in the different portions of the plant 
#' (trunk, leaf apoplasm and symplasm and root) according to predetermined rules 
#' @inheritParams .plantParams
#' @return hydraulic conductance (mmol/m2/ of leaf/ MPa/s) for each compartment
#' @examples
#' # TODO
distributeConductances <- function(k_PlantInit, ri, symFrac_Leaf = 0.4) {
  fracRT <- 2 / 3 * (1 - symFrac_Leaf)
  fractTL <- 1 / 3 * (1 - symFrac_Leaf)
  
  k_RSApoInit <- ri / fracRT * k_PlantInit
  k_SLApoInit <- 1 / fractTL * k_PlantInit
  k_LSymInit <- 1 / symFrac_Leaf * k_PlantInit
  
  #TODO: AJOUTE UN CALCUL DES CONDUCTANCE ICI POUR CHECK DU CALCUL? e.g.:
  #k_PlantInit <-  1/ (1 /sum(k_RSApoInit) + 1/k_SLApoInit + 1/k_LSymInit)
  return(list( k_SLApoInit =  k_SLApoInit, k_LSymInit = k_LSymInit,
               k_RSApoInit = k_RSApoInit, k_PlantInit = k_PlantInit))
}

# compute_gCrown
#' @export
#' @title compute canopy (crown) conductance
#' @description
#' Compute the canopy conductance (gazeous phase) from leaf surface to the
#' atmosphere as a function of wind. Because the transpiration model is a
#' "big leaf, this conductance -- which represents areodynamic coupling --,
#' needs to be there to adjust the fluxes to empirical values (see Jones (2014)
#' Plants and microclimate).
#' @inheritParams .plantParams
#' @return gCrown (mmol/m2/s)
#' @examples compute_gCrown(150, 3)
compute_gCrown <- function(gCrown0, windSpeed){
  # max() to avoid very high conductance values 
  gCrown0 * max(0.1, windSpeed) ^ 0.6
}

# calculate_Ebound_Granier
#' @export
#' @title compute maximal transpiration from LAI and PET in mmol/m2_leaf/s
#' according to Granier et al 1998
#' @description compute maximal stand transpiration from LAI and PET using the
#' empirical formulation from the Biljou model (Granier et al 1998)
#' [calculate_Ebound_mm_Granier()] and convert the flux from mm to  mmol/m2/s
#' [convert_flux_mm_to_mmolm2s()]. By "maximal stand transpiration" we mean
#' energy (PET) limited : before stomatal regulation due to drought act.
#' @inheritParams .plantParams
#' @param timeStep in hour
#' @return Ebound_mmol (mmol/m2/s) the canopy level transpiration
#' @examples 
#' # TODO calculate_Ebound_Granier(5, 3, 1)
calculate_Ebound_Granier <- function(ETP, LAI, timeStep, transpiArgs){
  ebound_mm <- calculate_Ebound_mm_Granier(ETP = ETP, LAI = LAI, transpiArgs = transpiArgs)
  Ebound <- convert_flux_mm_to_mmolm2s(x = ebound_mm, dt = timeStep, LAI = LAI)
  return(Ebound)
}

# calculate_Ebound_mm_Granier
#' @export
#' @title compute maximal transpiration from LAI and PET
#' @description Compute stand transpiration in mm from LAI and PET using the
#' empirical formulation from the Biljou model (Granier et al 1998)
#' @param a parameters of the biljou model (Granier et al 1998) hard coded
#' @param b parameters of the biljou model (Granier et al 1998) hard coded
#' @param c parameters of the biljou model (Granier et al 1998) hard coded
#' @return Ebound_mm (mm) the canopy level transpiration
#' @examples
#' # TODO calculate_Ebound_mm_Granier(5,3)
calculate_Ebound_mm_Granier <- function(ETP, LAI, transpiArgs ) { #a = -0.006, b = 0.134, c = 0) {
  pmax(0, ETP * (transpiArgs$a * LAI^2 + transpiArgs$b * LAI + transpiArgs$c))
}

# kseriesSum
#' @export
#' @title sum 2 hydraulic conductances in series
#' @description ...
#' @param k1 (mmol/m2/s/MPa) first hydraulic conductance
#' @param k2 (mmol/m2/s/MPa) second hydraulic conductance
#' @return k1k2 (mmol/m2/s/MPa) the hydraulic conductance rom k1 to k2
#' @examples
#' kseriesSum(1, 2)
kseriesSum <- function(k1, k2) {
  # 1/(1/k1+1/k2)
  # below solution should be computationally a little more efficient
  k1 * k2 / (k1 + k2)
}

# TODO: a lot of hard coded things to clean-up in this function
# compute_Tleaf
#' @export
#' @title compute leaf energy balance
#' @description compute leaf energy balance parameters (including Tleaf,
#' VPD_leaf, gBl) according to leaf properties and micro-meterology
#' @inheritParams .plantParams
#TODO: @inheritParams .climaticParams
#' @param Tair (degC)
#' @param PAR (umolphoto/m2/s)
#' @param POTENTIAL_PAR (umolphoto/m2/s)
#' @param WS (m/s)
#' @param RH (%)
#' @return  a vector including T_Leaf (°C), gBL (mmol/m2/S), VPD_Leaf (KPa),
#' VPD_Air (KPa), Delta_T (°C)
#' @examples
#' # TODO
compute_Tleaf <- function(Tair, PAR, POTENTIAL_PAR, WS, RH, gs, g_cuti, Einst,
                          PsiLeaf,  leaf_size = 50, leaf_angle = 45,
                          TurnOffEB = FALSE, transpirationModel = "Jarvis") {
  #Compute Tleaf and VPDLeaf
  # SWR  // short-wave radiation    (W/m2)
  # WS   // windspeed    (m/s)
  # Tair // air temperature (degC)
  # leaf_angle // # leaf angle (depuis le plan horizontal : 0-90 deg)
  # leaf_size  // characteristic dimension from vegetation params in mm (1 - 3000 : pine needle - banana leaf)
  
  #if(PsiLeaf==0) {PsiLeaf = -0.01}
  
  WS <- max(WS, 0.1)  # Force minimum wind speed to avoid excessive heating
  SWR <- PAR * 0.5495 # from µmol/m²/s to Watts/m²
  
  aSWR <- 0.5 #  //  absorptance to SWR %
  
  gflat <- 0.00662
  gcyl <- 0.00403 # //  coefficient in rbl equation    m
  jflat <- 0.5 #
  jcyl <- 0.6 # //  coefficient in rbl equation  none
  
  em_leaf <- 0.97  #    // emissivity    none
  SB <- 5.6704e-8  #    //  Stefan-Boltzman constant    W m-2 K-4
  p <- 1.292      #   // density of dry air    kg/m3
  Cp <- 1010       #  // heat capacity of dry air    J kg-1 K-1
  y <- 0.066      # // psychrometric constant    kPa K-1
  
  a <- 0.61121    # // coefficient in esat equation    kPa
  b <- 17.502     # // coefficient in esat equation    none
  z <- 240.97     # // coefficient in esat equation    °C
  
  # VARAIBLE CALCULEES
  # rst  #   // stomatal resistance s m-1 (not needed)
  # esat # //// saturation vapor pressure    kPa
  # ea   #//water vapor pressure of the air    kPa
  # em_air #//air emissivity
  # s   #// slope of esat/T curve    kPa oC-1
  # SWRabs#  // absorbed short-wave radiation    W m-2
  # LWRin  #// incoming long-wave radiation    W m-2
  # LWRouti #  // isothermal outgoing long-wave radiation    W m-2
  # Rni # //  isothermal net radiation    W m-2
  # rr # // radiative resistance    s m-1
  # rblr #  // boundary-layer + radiative resistance    s m-1
  # ym #//  modified psychrometric constant    kPa K-1
  # rbl # // leaf boundary-layer resistance    s m-1
  # Delta_T  #// leaf-to-air temperature difference    degC
  # Tleaf, Tleaf_NonLinear#  //leaf temperature    degC
  if(POTENTIAL_PAR > 0) {
    cloud_cover <- PAR / POTENTIAL_PAR
  } else {
      cloud_cover <- 0
  }
  if (cloud_cover>1) cloud_cover <- 1
  
  esat <- a * exp(b * Tair / (Tair + z)) # ; #kPa
  ea <- esat * (RH / 100) # ;
  s <- esat * b * z / ((Tair + z)^2) # ;
  em_air <- ((1 - 0.84 * cloud_cover) * 1.31 * ((10 * ea / (Tair + 273.15))^0.14285714) + 0.84 * cloud_cover) # ;
  VPDx <- esat - ea #Update VPD with esat and ea (why?)
  
  # Bilan radiatif
  SWRabs <- aSWR * cos(leaf_angle * 3.1416 / 180) * SWR # Radiation absorbed by leaves
  LWRin <- em_air * SB * (Tair + 273.15)^4 # Incoming long-wave radiation (W m-2) for clear and cloudy sky
  LWRouti <- em_leaf * SB * (Tair + 273.15)^4 # Outcoming long-wave radiation (W m-2) for clear and cloudy sky
  Rni <- SWRabs + LWRin - LWRouti # isothermal net radiation
  rr <- p * Cp / (4 * em_leaf * SB * (Tair + 273.15)^3) # Radiative resistance
  
  # Boundary layer resistance
  if (leaf_size > 3) {
    rbl <- 1 / (1.5 * gflat * ((WS^jflat) / ((leaf_size / 1000)^(1 - jflat))))
  } else {
    rbl <- 1 / (1.5 * gcyl * ((WS^jcyl) / ((leaf_size / 1000)^(1 - jcyl)))) # A flat leaf if > 3mm
  } # a needle, formula for a cylinder
  
  g_bl <- 1 / rbl * 1000 * 40 # leaf boundary layer conductance in mmol/s/m2
  rblr <- 1 / (1 / rbl + 1 / rr)
  
  #Include the gs term into the energy balance
  if (transpirationModel == "Jarvis"){
    if (gs + g_cuti > 0) {
      rst <- 1 / (gs + g_cuti) * 1000 * 40
      
    } else {
      rst <- 9999.99
    }
    
  } else {
    # transpirationModel == "Granier"
    g <- Einst / VPDx * 101.3
    if (g > 0) {
      rst <- 1 / g * 1000 * 40
      
    } else {
      rst <- 9999.99
    }
  }
  
  ym <- y * (rst / rblr) #
  
  # compute Tleaf with linear approximation
  Delta_T <- (ym * Rni * rblr / (p * Cp) - VPDx) / (s + ym) #
  Tleaf <- Tair + Delta_T #
  T_Leaf <- Tleaf
  
  # saturation vapour water pressure at Tair in Pa from Buck's equation
  e_sat_air <- 611.21 * exp((18.678 - Tair / 234.5) * Tair / (257.14 + Tair))
  # vapour water pressure at Tair and RHair
  e_air <- e_sat_air * RH / 100
  VPD_Air <- (e_sat_air - e_air) / 1000
  
  # saturation vapour water pressure at Tleaf in Pa from Buck's equation
  e_sat <- 611.21 * exp((18.678 - Tleaf / 234.5) * Tleaf / (257.14 + Tleaf))
  # effect of leaf water potential on e
  e <- e_sat * exp(PsiLeaf * 2.16947115 / (Tleaf + 273.15))
  # vpd between leaf and air in kPa
  VPD_Leaf <- max(0, (e - e_air) / 1000)
  
  if (TurnOffEB) {
    # turn off energy balance Tleaf = Tair
    return(list(Tair = Tair, gBL = g_bl, VPD_Leaf = VPD_Leaf, VPD_Air = VPD_Air))
    
  } else {
    return(list(T_Leaf = T_Leaf, gBL = g_bl, VPD_Leaf = VPD_Leaf, VPD_Air = VPD_Air, Delta_T = Delta_T))
  }
}

# compute_rootProfile
#' @export
#' @title Compute root profile
#' @description Compute root profile
#' @inheritParams .plantParams
#' @return ...
#' @examples
#' # TODO
compute_rootProfile <- function(soil_parameters, veg_parameters) {
  if (veg_parameters$rootDistributionModel == "LDR") {
    rd <- compute_rootProfileLDR(z = soil_parameters$depth, z50 = veg_parameters$rootZ50, z95 = veg_parameters$rootZ95)
  } else {
    # veg_parameters$rootDistributionModel == "BRP"
    rd <- compute_rootProfileBRP(z = soil_parameters$depth, brp = veg_parameters$betaRootProfile)
  }
  
  # assure roots are fully distributed, i.e. sum(rd)==1, within the specified layers
  compute_rootProfileMax(rd = rd, z = soil_parameters$depth, zmax = veg_parameters$rootDepthMax)
}

# compute_rootProfileBRP
#' @export
#' @title Compute beta root profile distribution
#' @description Compute beta root profile distribution
#' @param z depth (m)
#' @param brp shape parameter
#' @return ...
#' @examples
#' # TODO
compute_rootProfileBRP <- function(z, brp) {
  n <- length(z)
  rd <- 1 - brp^(z*100)
  return(rd - c(0, rd[-n]))
}

# compute_rootProfileLDR
#' @export
#' @title Compute linear dose response model root profile distribution
#' @description Compute linear dose response model root profile distribution
#' @seealso
#' * Schenk & Jackson (2002) https://doi.org/10.1046/j.1365-2745.2002.00682.x
#' * Collins & Bras (2007)  https://doi.org/10.1029/2006WR005541
#' @param z depth (m)
#' @param z50 ...
#' @param z95 ...
#' @return ...
#' @examples
#' # TODO
compute_rootProfileLDR <- function(z, z50, z95) {
  n <- length(z)
  # 2.94 (2.9444 would be more accurate) is a shape parameter that sets
  # yz=0.95 at z=z95
  pc <- 2.94 / log(z50/z95)
  yz <- 1 / (1 + (z/z50)^pc)
  return(yz - c(0, yz[-n]))
}

# compute_rootProfileMax
#' @export
#' @title Compute max of root profile distribution
#' @description Compute max of root profile distribution. Assure roots are fully
#' distributed within the specified layers.
#' @details
#' Assure roots are fully distributed within the specified layers
#' * assure sum(rd)==1 by assigning the remaining root proportion to the maximum
#' depth that is defined to have roots still
#' * exceeding layers are set to zero
#' 
#' @param rd root distribution provided by root profile functions
#' @param z depth (m)
#' @param zmax maximum depth (m)
#' @return root distribution 
#' @examples
#' # TODO
compute_rootProfileMax <- function(rd, z, zmax) {
  idx <- which(z <= zmax)
  idxmax <- idx[length(idx)]
  rd[idxmax] <- rd[idxmax] + 1 - sum(rd[idx])
  rd[-idx] <- 0
  return(rd)
}


# compute_rootLength
#' @export
#' @title Compute root length (La Gardner Cowen)
#' @description ...
#' @inheritParams .plantParams
#' @return ...
#' @examples
#' # TODO
compute_rootLength <- function(soil_parameters, veg_parameters) {
  RAI <- veg_parameters$LAImax * veg_parameters$fRootToLeaf
  La <- RAI * veg_parameters$rootDistribution / (2 * pi * veg_parameters$rootRadius)
  Lv <- La / (soil_parameters$layer_thickness * (1 - soil_parameters$RFC / 100))
  return(list(La = La, Lv = Lv))
}
