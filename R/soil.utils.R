
# Several Soil functions
#TODO : implement these functions in functionsWBSoil where most of these soil functions are "hard-coded"
#TODO compare with list of parameters in functionsWBsoil and create.soil.parameters to provide a full consistent list of soil parameters


# compute_b
#' @export
#' @title Compute half the mean distance between neighbouring roots from fine
#' root density
#' @description Compute b (half the mean distance between neighbouring roots)
#' from fine root density. `b` is used for B [compute_B_GC()] and thus computing
#' computing kSoil based "single root" approach which uses on soil properties
#' (KSat) and fine root density  as proposed by Gardner-Cowan (Gardner 1964;
#' Cowan 1965). B is based on the implicit assumption of a uniform root
#' distribution in a given soil layer, B is also called the ‘single root’
#' approach (Tardieu et al. 1992)
#' @param Lv (m/m3) length of fine root per unit volume
#' @return b (m)
#' @examples
#' # TODO
compute_b <- function(Lv){
  1 / sqrt(pi * Lv)
}


# TODO: check this function
# compute_La
#' @export
#' @title Compute La, the fine root length per unit soil area
#' @description La is used for computing the scaling factor for root conductance
#' B_GC  [compute_B_GC()]; Gardner-Cowan (Gardner 1964; Cowan 1965).
#' 
#' B_GC is used for computing computing kSoil based on the "single root"
#' approach where soil properties (KSat) and fine root density.This is based on
#' the implicit assumption of a uniform root distribution in a given soil layer,
#' B_GC is also called the ‘single root’ approach (Tardieu et al. 1992).
#' @param Lv (m/m3) length of fine root per unit volume
#' @param soilVolume [m]
#' @param plantFootPrint (m2)
#' @return La (m/m2)
#' @examples
#' # TODO
compute_La <- function(Lv, soilVolume, plantFootPrint) {
  # fineRootLength = Lv * soilVolume
  Lv * soilVolume / plantFootPrint
}

# TODO: this function is not used anywhere in the model?
# compute_B_GC
#' @export
#' @title compute B_GC, the root density conductance factor
#' @description Compute B_GC, the root density conductance factor accounting for
#' the length and geometry of the root system. 
#' 
#' Variations of soil and rhizophere conductance (Ksoil), and mean soil water
#' potential in the root zone are calculated with van Genuchten–Mualem equations
#' (Mualem 1976; van Genuchten 1980), from the unsaturated hydraulic
#' conductivity of the soil (ksoil), scaled to the rhizophere according to the
#' Gardner–Cowan formulation (Gardner 1964; Cowan 1965).
#' 
#' B_GC is used for computing computing kSoil based on the "single root"
#' approach where soil properties (KSat) and fine root density. This is based on
#' the implicit assumption of a uniform root distribution in a given soil layer, 
#' B_GC is also called the ‘single root’ approach (Tardieu et al. 1992).
#' @param La (m/m2) root length per unit area
#' @param b (m) half the mean distance between neighbouring roots from fine root density [compute_b()]
#' @param rootRadius (m) fine root radius
#' @return B_GC (-) the scaling factor for root conductance
#' @examples
#' # TODO
compute_B_GC <- function(La, b, rootRadius) {
  #calculate B Gardner Cowan the scaling factor for soil conductance
  La * 2 * pi / (log(b/rootRadius))
}


# TODO: this function is not used anywhere in the model?
# TODO: check units here
# compute_KSoil
#' @export
#' @title compute KSoil, the soil hydraulic conductance of a given layer
#' @description Compute KSoil, the soil hydraulic conductance of a given soil
#' layer at a given soil moisture level 'REW' and for a given fine root density
#' given by B_GC (see [compute_B_GC()]).
#' @param REW (-) Relative water content ((theta-theta_res)/(theta_sat-theta_res))
#' @param I_vg Van Genuchten parameter
#' @param n_vg Van Genuchten parameter
#' @param Ksat (mmol/m/s/MPa) saturated hydraulic conductivity (Van Genuchten parameter)
#' @param B_GC scaling factors for fine root density  [compute_B_GC()]
#' @return ksoil (mmol/m/s/MPa)
#' @examples
#' # TODO
compute_KSoil <- function(REW, I_vg, n_vg, Ksat, B_GC) {
  m <- (1 - 1 / n_vg)
  KSoil <- Ksat * REW^I_vg * (1 - (1 - REW^(1 / m))^m)^2
  kSoil_GC <- 1000 * B_GC * KSoil
  return(c(KSoil, kSoil_GC))
}


# compute_thetaAtGivenPSoil
#' @export
#' @title compute_thetaAtGivenPSoil
#' @description ...
#' @param PsiTarget ...
#' @param thetaRes ...
#' @param thetaSat ...
#' @param alpha_vg ...
#' @param n_vg ...
#' @return ...
#' @examples
#' # TODO
compute_thetaAtGivenPSoil <- function(PsiTarget, thetaRes, thetaSat, alpha_vg, n_vg) {
  thetaRes + (thetaSat - thetaRes) / (1 + (alpha_vg * PsiTarget * 10000)^n_vg)^(1 - 1/n_vg)
}

# compute_PSoil
#' @export
#' @title compute_PSoil
#' @description ...
#' @param REW ...
#' @param alpha_vg ...
#' @param n_vg ...
#' @return ...
#' @examples
#' # TODO
compute_PSoil <- function(REW, alpha_vg, n_vg) {
  m <- (1 - 1 / n_vg)
  # division by 10000 for conversion cm to MPa
  return(-1 * ((((1 / REW)^(1 / m)) - 1)^(1 / n_vg)) / alpha_vg / 10000)
}  

# Campbell ----------------------------------------------------------------

# compute_PSoil_Camp
#' @export
#' @title compute_PSoil_Camp
#' @description ...
#' @param SWS ...
#' @param tsc ...
#' @param b ...
#' @param psie ...
#' @return ...
#' @examples
#' # TODO
compute_PSoil_Camp <- function(SWS, tsc, b, psie) {
  #TODO : correct this
  # psie : psi air entry (MPA) should be given negative and thus remove the multiplication *-1
  # b is positive (unitless)
  -1 * (psie * ((SWS / tsc)^-b))
}


# compute_KSoil_Camp
#' @export
#' @title compute_KSoil_Camp
#' @description ...
#' @param SWS ...
#' @param tsc ...
#' @param b ...
#' @param Ksat ...
#' @return ...
#' @examples
#' compute_KSoil_Camp(0.1, 0.5, -4, 1.69)
compute_KSoil_Camp <- function(SWS, tsc, b, Ksat) {
  Ksat * (SWS / tsc)^(-b * 2 + 2)
}

# compute_thetaAtGivenPSoil_Camp
#' @export
#' @title compute_thetaAtGivenPSoil_Camp
#' @description ...
#' @param thetaSat ...
#' @param PsiTarget ...
#' @param psie ...
#' @param b ...
#' @return ...
#' @examples
#' # TODO
compute_thetaAtGivenPSoil_Camp <- function(thetaSat, PsiTarget, psie, b) {
  # TODO: correct this
  # psie: psi air entry (MPA) should be given negative and thus remove the multiplication *-1
  # b is positive (unitless)
  thetaSat * (-PsiTarget / -psie)^(-1/b)
}
