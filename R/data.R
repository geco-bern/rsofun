#' rsofun P-model driver data
#'
#' Small dataset representing the driver to run the P-model at the FR-Pue site.
#' Legacy data set. See details in the documentation of its replacement
#' \code{\link{pmodel_drivers}}
"p_model_oldformat_drivers"

#' rsofun P-model GPP validation data
#'
#' Small example dataset of target observations (daily GPP flux data) to optimize
#' model parameters with the function \code{\link{calib_sofun_legacy}}.
#' Legacy data set. See details in the documentation of its replacement
#' \code{\link{pmodel_validation}}
"p_model_oldformat_validation"

#' rsofun P-model driver data
#'
#' Small dataset representing the driver to run the P-model at the six Fluxnet
#' sites and 5 sites with trait observations.
#' It can be used together with daily GPP or ET flux time series data and
#' trait data to optimize model parameters (see \code{\link{pmodel_validation}}).
#'
#' @format A tibble of driver data:
#' \describe{
#'   \item{sitename}{A character string containing the site name.}
#'   \item{forcing}{A tibble of a time series of forcing climate data. Required
#'   parameters differ for daily simulations or for onestep acclimation.
#'   For daily simulations these include daily values of:
#'     \describe{
#'       \item{date}{Date of the observation in YYYY-MM-DD format.}
#'       \item{temp}{Daytime average air temperature in \eqn{^\circ}C.}
#'       \item{vpd}{Daytime average vapour pressure deficit in Pa.}
#'       \item{ppfd}{Photosynthetic photon flux density (PPFD) in
#'       mol m\eqn{^{-2}} s\eqn{^{-1}}. If all values are NA, it indicates that
#'       PPFD should be calculated by the SPLASH model and column ccov.}
#'       \item{netrad}{Net radiation in W m\eqn{^{-2}}. WARNING: This is currently
#'       ignored as a model forcing.}
#'       \item{patm}{Atmospheric pressure in Pa.}
#'       \item{snow}{Snow in water equivalents mm s\eqn{^{-1}}.}
#'       \item{rain}{Rain as precipitation in liquid form in mm s\eqn{^{-1}}.}
#'       \item{tmin}{Daily minimum air temperature in \eqn{^\circ}C.}
#'       \item{tmax}{Daily maximum air temperature in \eqn{^\circ}C.}
#'       \item{wind}{Wind velocity (m s-1)}
#'       \item{fapar}{Fraction of photosynthetic active radiation (fAPAR), taking
#'      values between 0 and 1.}
#'       \item{co2}{Atmospheric CO\eqn{_2} concentration in ppm.}
#'       \item{ccov}{Cloud coverage in \%. This is only used when either PPFD or
#'       net radiation are not prescribed.}
#'       }
#'   For onestep acclimation these include growing season averages (i.e. single
#'   values) of:
#'     \describe{
#'       \item{temp}{Daytime average air temperature in \eqn{^\circ}C.}
#'       \item{vpd}{Daytime average vapour pressure deficit in Pa.}
#'       \item{ppfd}{Photosynthetic photon flux density (PPFD) in
#'       mol m\eqn{^{-2}} s\eqn{^{-1}}.}
#'       \item{patm}{Atmospheric pressure in Pa.}
#'       \item{co2}{Atmospheric CO\eqn{_2} concentration in ppm.}
#'     }
#'   }
#'   \item{params_siml}{A tibble of simulation parameters. Required parameters
#'   differ for daily simulations or for onestep acclimation.
#'   For daily simulations these include:
#'     \describe{
#'       \item{spinup}{A logical value indicating whether this simulation does spin-up.}
#'       \item{spinupyears}{Number of spin-up years.}
#'       \item{recycle}{Number of first N years of forcing data.frame that are recycled for spin-up.}
#'       \item{outdt}{An integer indicating the output periodicity.}
#'       \item{ltre}{A logical value, \code{TRUE} if evergreen tree.}
#'       \item{ltne}{A logical value, \code{TRUE} if evergreen tree and N-fixing.}
#'       \item{ltrd}{A logical value, \code{TRUE} if deciduous tree.}
#'       \item{ltnd}{A logical value, \code{TRUE} if deciduous tree and N-fixing.}
#'       \item{lgr3}{A logical value, \code{TRUE} if grass with C3 photosynthetic pathway.}
#'       \item{lgn3}{A logical value, \code{TRUE} if grass with C3 photosynthetic
#'       pathway and N-fixing.}
#'       \item{lgr4}{A logical value, \code{TRUE} if grass with C4 photosynthetic pathway.}
#'       \item{onestep}{A logical value, \code{FALSE} to request daily simulations.
#'       Defaults to \code{FALSE} if missing.}
#'     }
#'   For onestep acclimation these include:
#'     \describe{
#'       \item{lc4}{A logical value indicating whether to use C4 photosynthetic pathway.}
#'       \item{onestep}{A logical value, \code{TRUE} to request onestep acclimation.
#'       Defaults to \code{FALSE} if missing.}
#'     }
#'   }
#'   \item{site_info}{A tibble containing site meta information.
#' This data structure can be freely used for documenting the dataset, but must include at least the following data:
#'     \describe{
#'       \item{lon}{Longitude of the site location in degrees east.}
#'       \item{lat}{Latitude of the site location in degrees north.}
#'       \item{elv}{Elevation of the site location, in meters above sea level.}
#'       \item{whc}{A numeric value for the rooting zone water holding capacity
#'       (in mm). (Not needed if \code{onestep == "TRUE"}.)}
#'     }
#'   }
#' }
#'
#' @source Pastorello, G., Trotta, C., Canfora, E. et al.
#' The FLUXNET2015 dataset and the ONEFlux processing pipeline for eddy covariance data.
#' Sci Data 7, 225 (2020). https://doi.org/10.1038/s41597-020-0534-3
#'
#' University of East Anglia Climatic Research Unit; Harris, I.C.; Jones, P.D.; Osborn, T. (2021):
#' CRU TS4.05: Climatic Research Unit (CRU) Time-Series (TS) version 4.05 of high-resolution
#' gridded data of month-by-month variation in climate (Jan. 1901- Dec. 2020).
#' NERC EDS Centre for Environmental Data Analysis, date of citation.
#' https://catalogue.ceda.ac.uk/uuid/c26a65020a5e4b80b20018f148556681
#'
#' Weedon, G. P., G. Balsamo, N. Bellouin,S. Gomes, M. J. Best, and P. Viterbo(2014),
#' The WFDEI meteorologicalforcing data set: WATCH Forcing Datamethodology applied
#' to ERA-Interimreanalysis data,
#' Water Resour. Res.,50,7505–7514, doi:10.1002/2014WR015638.
#'
#' Fick, S.E. and R.J. Hijmans, 2017. WorldClim 2: new 1km spatial resolution climate
#' surfaces for global land areas. International Journal of Climatology 37 (12): 4302-4315.
"pmodel_drivers"

#' rsofun P-model GPP and leaf D13C validation data
#'
#' Small example dataset of target observations (daily GPP flux data as well as
#' leaf D13C data) to optimize
#' model parameters with the function \code{\link{calib_sofun}}
#'
#' @format A tibble of validation data:
#' \describe{
#'   \item{sitename}{A character string containing the site name (e.g. 'FR-Pue').}
#'   \item{source}{A character string containing the name of the data source.
#'   It can be used for specifying which data sets to use for calibration.}
#'   \item{data}{A single tibble or a list of tibbles with target observations.
#'   For daily simulations this single tibble can contain daily values for:
#'     \describe{
#'       \item{date}{Date vector with format YYYY-MM-DD.}
#'       \item{gpp}{The observed Gross Primary Productivity (GPP) for each time stamp
#'       (in gC m\eqn{^{-2}} d\eqn{^{-1}}).}
#'       \item{gpp_qc}{A quality check indicator.}
#'       \item{le}{Latent heat of exchange ...}
#'       \item{...}{... etc.}
#'     }
#'   For onestep acclimation this can fore example include:
#'     \describe{
#'       \item{bigD13C}{A tibble containing observations of leaf D13C values.}
#'       \item{Vcmax}{A tibble containing observations of Vcmax values.}
#'       \item{Jmax}{A tibble containing observations of Jmax values.}
#'     }
#'   }
#' }
#' @examples require(ggplot2)
#' require(tidyr)
#' p_model_oldformat_validation %>% tidyr::unnest(data)
#' pmodel_validation |> dplyr::filter(grepl("^[A-Z]", sitename)) |> unnest(data)
#' pmodel_validation |> dplyr::filter(grepl("lon", sitename)) |> unnest(data)
#'
#' @source Pastorello, G., Trotta, C., Canfora, E. et al.
#' The FLUXNET2015 dataset and the ONEFlux processing pipeline for eddy covariance data.
#' Sci Data 7, 225 (2020). https://doi.org/10.1038/s41597-020-0534-3
#'
#' Cornwell, W. (2025). traitecoevo/leaf13C: V0.2.2 (Version v0.2.2)
#' [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.15239220
#'
#' Cornwell, William K., et al. “Climate and soils together regulate
#' photosynthetic carbon isotope discrimination within C3 plants worldwide.”
#' Global Ecology and Biogeography 27.9 (2018): 1056-1067.
"pmodel_validation"

#' rsofun P-model output data
#'
#' Example output dataset from a p-model run using \code{\link{pmodel_drivers}}.
#' Results are stored as nested \code{tibble} in the column \code{data}.
#' See \code{\link{run_pmodel_f_bysite}}
#' and \code{\link{run_pmodel_onestep_f_bysite}} for a detailed
#' description of the outputs.
"pmodel_output"

#' rsofun BiomeE driver data (Leuning photosynthesis model)
#'
#' Example driver to run the BiomeE-model at the CH-LAE site
#' using the Leuning photosynthesis specification (and half-hourly time step)
#' It can also be used together with leaf trait data from CH-LAE (\code{\link{biomee_validation}})
#' to optimize model parameters.
#'
#' @format A tibble of driver data.
#' \describe{
#'   \item{sitename}{Site name}
#'   \item{params_siml}{Simulation parameters as a data.frame, including
#'   the following data:
#'     \describe{
#'       \item{spinup}{Flag indicating whether this simulation does spin-up (deprecated).}
#'       \item{spinupyears}{Number of spin-up years. Set to 0 for no spinup.}
#'       \item{recycle}{Number of first N years of forcing data.frame that are recycled for spin-up.}
#'       \item{firstyeartrend}{Year of first transient year (AD) (optional). Is only used to set years in output data frames. Defaults to 0 if not provided.}
#'       \item{nyeartrend}{Number of transient years (optional). Determines the length of simulation output after spin-up. Defaults to number of years contained in the forcing data. (If longer than forcing data, last year of forcing is repeated until the end (spin-down).)}
#'       \item{steps_per_day}{Time resolution of the forcing (day-1).}
#'       \item{do_U_shaped_mortality}{Flag indicating whether U-shaped mortality is used.}
#'       \item{do_closedN_run}{Flag indicating whether doing N closed runs to recover N balance enforcing 0.2 kg N m-2 in the inorganic N pool.}
#'       \item{method_photosynth}{String specifying the method of photosynthesis used in the model, either "pmodel" or "gs_leuning".document()}
#'       \item{method_mortality}{String indicating the type of mortality in the
#'         model. One of the following: "dbh" is size-dependent mortality, "const_selfthin"
#'         is constant self thinning (in development), "cstarvation" is carbon starvation, and
#'         "growthrate" is growth rate dependent mortality.}
#'       \item{starvation_nsc_fraction}{Minimum nonstructural carbon as a fraction of maximum leaf biomass before a cohort is removed (optional). Defaults to 0.01 if not provided. Set to -1 to disable this starvation removal.}
#'       \item{min_cohort_density_tree_ha}{Minimum cohort density in trees per hectare. Cohorts at or below this density are removed when at least one other cohort exceeds it (optional). Defaults to 0.25. Set to -1 to disable this cleanup.}
#'       \item{species_recovery_years}{Interval of the species recovery, in years (optional). Every \code{species_recovery_years} simulation years, the cohorts of \code{init_cohort} (rows without restart state) whose species has no cohort left in the tile and can establish in the climate of the gridcell (bioclimatic limits of \code{params_species}) are seeded again as at a cold start (a species whose cohorts all have a density at or below \code{min_cohort_density_tree_ha} counts as died out; these cohorts are removed first), with C and N taken from the slow soil pool (at most 99\% of it; the rest enters from outside). As \code{do_RecoverSP} and \code{FreqY0} of BiomeESS. Defaults to -1, which disables it.}
#'       \item{do_daily_diagnostics}{Whether to output daily diagnostics ('output_daily_tile'). Default: True.}
#'     }}
#'   \item{site_info}{Site meta info in a data.frame.
#' This data structure can be freely used for documenting the dataset, but must include at least the following data:
#'     \describe{
#'       \item{lon}{Longitude of the site location in degrees east.}
#'       \item{lat}{Latitude of the site location in degrees north.}
#'       \item{elv}{Elevation of the site location, in meters above sea level.}
#'     }}
#'   \item{forcing}{Forcing data.frame used as input
#'     \describe{
#'       \item{ppfd}{Photosynthetic photon flux density (mol m-2 s-1)}
#'       \item{tair}{Air temperature (deg C)}
#'       \item{vpd}{Vapor pressure deficit (Pa)}
#'       \item{rain}{Precipitation (kgH2O m-2 s-1 == mm s-1)}
#'       \item{wind}{Wind velocity (m s-1)}
#'       \item{pair}{Atmospheric pressure (Pa)}
#'       \item{co2}{Atmospheric CO\eqn{_2} concentration in ppm.}
#'     }}
#'   \item{params_tile}{Tile-level model parameters, into a single row data.frame, including the following data:
#'     \describe{
#'       \item{soiltype}{Integer indicating the type of soil: Sand = 1, LoamySand = 2, SandyLoam = 3, SiltLoam = 4, FrittedClay = 5, Loam = 6, Clay = 7.}
#'       \item{FLDCAP}{Field capacity (vol/vol). Water remaining in a soil after it has been thoroughly saturated 
#'         and allowed to drain freely. The soil of 2 m (layers of 0.05, 0.45 and 1.5 m) holds (FLDCAP - WILTPT) * 2000 mm 
#'         of plant-available water, which caps soilm_thetastar of the water limitation of the P-model (see params_species). 
#'         FLDCAP also sets the soil surface resistance to evaporation.}
#'       \item{WILTPT}{Wilting point (vol/vol). Water content of a soil at which plants wilt and fail to recover. 
#'         Plant-available water is the water above WILTPT.}
#'       \item{K1}{Fast soil C decomposition rate (yr\eqn{^{-1}}).}
#'       \item{K2}{Slow soil C decomposition rate (yr\eqn{^{-1}}).}
#'       \item{K_nitrogen}{Mineral Nitrogen turnover rate (yr\eqn{^{-1}}).}
#'       \item{MLmixRatio}{Ratio of C and N returned to litters from microbes.}
#'       \item{etaN}{N loss rate through runoff (organic and mineral) (yr\eqn{^{-1}}).}
#'       \item{LMAmin}{Minimum LMA, leaf mass per unit area, LMAmin/LMA describes fraction of leaf that become fine litter (metabolic parts), kg C m\eqn{^{-2}}. Has to be smaller than LMA. Difference to LMA is structural parts (becoming coarse litter).}
#'       \item{fsc_fine}{Fraction of fast turnover carbon in fine biomass.}
#'       \item{fsc_wood}{Fraction of fast turnover carbon in wood biomass.}
#'       \item{l_fract}{Fraction of the carbon retained after leaf drop.}
#'       \item{retransN}{Retranslocation coefficient of nitrogen.}
#'       \item{f_initialBSW}{Coefficient for setting up initial sapwood.}
#'       \item{f_N_add}{Re-fill of N for sapwood.}
#'       \item{tf_base}{Calibratable scalar for respiration, used to increase LUE levels.}
#'   \item{params_species}{A data.frame containing species-specific model parameters, with one species per row, including the following data:
#'     \describe{
#'     \item{The following columns pertaining to the \bold{plant type}:}{\describe{
#'       \item{lifeform}{Integer set to 0 for grasses and 1 for trees.}
#'       \item{pt}{Integer indicating the type of plant according to photosynthesis: 0 for C3; 1 for C4 (with other values of \code{kphio} and \code{beta}, see there)}
#'     }}\item{The following columns pertaining to the \bold{root parameters}:}{\describe{
#'       \item{alpha_FR}{Fine root turnover rate (yr\eqn{^{-1}}).}
#'       \item{rho_FR}{Material density of fine roots (kg C m\eqn{^{-3}}).}
#'       \item{root_r}{Radius of the fine roots, in m.}
#'       \item{root_zeta}{e-folding parameter of root vertical distribution, in m. With the water limitation of the P-model 
#'         (soilm_thetastar, soilm_betao), it sets the weights of the soil layers in the root zone and the uptake by layer.}
#'       \item{Kw_root}{Fine root water conductivity (mol m\eqn{^{-2}} s\eqn{^{-1}} MPa\eqn{^{-1}}). Used by 
#'         method_photosynth = "gs_leuning" only.}
#'     }}\item{The following columns pertaining to the \bold{photosynthesis parameters}:}{\describe{
#'       \item{wet_leaf_dreg}{Wet leaf photosynthesis down-regulation.}
#'       \item{m_cond}{Factor of stomatal conductance.}
#'       \item{alpha_phot}{Photosynthesis efficiency.}
#'       \item{gamma_LN}{Leaf respiration coefficient per unit N, in molC kgN\eqn{^{-1}} yr\eqn{^{-1}}.}
#'       \item{gamma_SW}{Sapwood respiration rate, in kg C m\eqn{^{-2}} yr\eqn{^{-1}}.}
#'       \item{gamma_FR}{Fine root respiration rate, kg C kg C\eqn{^{-1}} yr\eqn{^{-1}}.}
#'       \item{tk_crit}{Critical temperature triggering offset of leaf phenology (unused with evergreen), in Kelvin.}
#'       \item{tk_crit_on}{Critical temperature triggering onset of leaf phenology (unused with evergreen), in Kelvin.}
#'       \item{gdd_crit}{Critical value of GDD5 for turning ON leaf phenology (unused with evergreen).}
#'       \item{kphio}{Quantum yield efficiency \eqn{\varphi_0} at optimal temperature, in mol mol\eqn{^{-1}}. (optional, defaults to 0.05, for C3)
#'         For C3 photosynthesis (\code{pt} 0) temperature dependency is given by \code{kphio_par_a} and \code{kphio_par_b}.
#'         For C4 photosynthesis (\code{pt} 1) temperature dependency is hardcoded: \code{kphio * 8 * (-0.008 + 0.00375 T - 0.000058 T^2)} with temperature T in degC.
#'       }
#'       \item{beta}{Unit cost ratio of carboxylation to transpiration, unitless. (optional, defaults to 146.0). For C4 photosynthesis (\code{pt} 1) \code{beta} is lower, e.g. 146/9. }
#'       \item{rd_to_vcmax}{Ratio of Rdark to Vcmax25, unitless. (optional, defaults to 0.014)}
#'       \item{kc_jmax}{Jmax cost ratio, unitless. (optional, defaults to 0.41)}
#'       \item{kphio_par_a}{Shape parameter of temperature-dependency of quantum yield efficiency, in degC\eqn{^{-2}}. Only used for C3 photosynthesis (\code{pt} 0). (optional, defaults to 0.0)}
#'       \item{kphio_par_b}{Optimal temperature of quantum yield efficiency, in degC. Only used for C3 photosynthesis (\code{pt} 0). (optional, defaults to 25.0)}
#'     }}\item{The following columns pertaining to the \bold{allometry parameters}:}{\describe{
#'       \item{alphaHT}{Coefficient for allometry (height = alphaHT * DBH_m ** thetaHT), in m m\eqn{^{-thetaHT}}.}
#'       \item{thetaHT}{Coefficient for allometry (height = alphaHT * DBH_m ** thetaHT), unitless.}
#'       \item{thetaBM}{Coefficient for allometry (biomass = alphaBM * DBH ** thetaBM), unitless. Since alphaBM is derived from alphaHT, it makes sense to also ensure thetaBM = thetaHT + 2.}
#'       \item{alphaCA}{Coefficient for allometry (projected crown area = alphaCA * DBH_m ** thetaCA), in m\eqn{^{2}} \eqn{^{-/thetaCA}}.}
#'       \item{thetaCA}{Coefficient for allometry (projected crown area = alphaCA * DBH_m ** thetaCA), unitless. Dybzinski (eq. G1) showed that thetaCA = thetaBM - 1. Moreover, Weng et al. (2015, eq A2) uses thetaBM = thetaHT + 2.}
#'       \item{rho_wood}{Wood density (kg C m\eqn{^{-3}}). (Only used to derive alphaBM.)}
#'       \item{taperfactor}{Multiplicative factor to correct the cylindric volume/mass calculated with DBH, unitless. E.g. for a cone taperfactor is 1/3 (V = 1/3 Pi * r^2 * HT).  (Only used to derive alphaBM.)}
#'       \item{phiCSA}{Ratio of sapwood area to leaf area.}
#'       \item{phiRL}{Ratio of fine root to leaf area.}
#'       \item{extinct}{TODO: same as kappa below) light extinction coefficient in the canopy (Beer's law), unitless. (optional, defaults to 0.75)}
#'       \item{kappa}{light extinction coefficient in the canopy (Beer's law), unitless. (optional, defaults to 0.5)}
#'     }}\item{The following columns pertaining to the \bold{reproduction parameters}:}{\describe{
#'       \item{seedlingsize}{Initial size of seedlings, in kg C per individual.}
#'       \item{maturalage}{Age at which trees can reproduce (years).}
#'       \item{v_seed}{Fraction of G_SF to G_F.}
#'     }}\item{The following columns pertaining to the \bold{mortality parameters}:}{\describe{
#'       \item{mortrate_d_c}{Canopy tree mortality rate (yr\eqn{^{-1}}).
#'          (Differently used depending on method_mortality and do_U_shaped_mortality:
#'          CAI_max (m\eqn{^{2}} m\eqn{^{-2}}) if "const_selfthin",
#'          multiplicative factor (-) if "cstarvation" (),
#'          multiplicative factor (yr\eqn{^{-1}}m\eqn{^{-1.5}}) (deathrate = par_mort * dbh ** 1.5) if "dbh" and "do_U_shaped_mortality"
#'              )}
#'     }}
#'       \item{mortrate_d_u}{Understory tree mortality rate (yr\eqn{^{-1}}).}
#'       \item{A_mort}{A coefficient in understory mortality rate correction, (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH))), in year\eqn{^{-1}}. (optional, defaults to 9.0)}
#'       \item{B_mort}{B coefficient in understory mortality rate correction, (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH))), in m\eqn{^{-1}}. (optional, defaults to -60.0)}
#'     }}\item{The following columns pertaining to the \bold{leaf parameters}:}{\describe{
#'       \item{LMA}{Leaf mass per unit area (kg C m\eqn{^{-2}}).}
#'       \item{LNbase}{Basal leaf N per unit leaf area, in kg N m\eqn{^{-2}}. NOTE: it is used to represent the N content in metabolic parts of the leaf. (TODO: correct?)}
#'       \item{CNleafsupport}{C/N ratio of the structural parts of the leaf (non-metabolic parts).}
#'       \item{tauNSC}{Residence time of C in NSC (to define storage capacity), in years.}
#'       \item{f_LFR_max}{Max fraction of total C growth that is allocated to leaves and fine root (remaining C growth used for seeds and DBH growth), unitless. (optional, defaults to 0.85)}#'       \item{fNSmax}{Multiplier for NSNmax as sum of potential bl and br.}
#'       \item{internal_gap_frac}{Fraction of internal gaps in the canopy}
#'     }}\item{The following columns pertaining to the \bold{C/N ratios for plant pools}:}{\describe{
#'       \item{CNsw0}{C/N ratio of sapwood, in kg C kg N\eqn{^{-1}}.}
#'       \item{CNwood0}{C/N ratio of heartwood, in kg C kg N\eqn{^{-1}}.}
#'       \item{CNroot0}{C/N ratio of roots, in kg C kg N\eqn{^{-1}}.}
#'       \item{CNseed0}{C/N ratio of seeds, in kg C kg N\eqn{^{-1}}.}
#'       \item{Nfixrate0}{Reference N fixation rate (kg N kg C\eqn{^{-1}} root).}
#'       \item{NfixCost0}{Carbon cost of N fixation (kg C kg N\eqn{^{-1}}).}
#'     }}\item{The following columns pertaining to the \bold{calibratable parameters}:}{\describe{
#'       \item{LAI_light}{Maximum LAI limited by light.}
#'     }}\item{The following columns pertaining to the \bold{water limitation} of the P-model (method_photosynth = "pmodel"; 
#'          optional, default NA: no water limitation and no transpiration, as before). GPP is multiplied by the soil moisture 
#'          stress function of the P-model (Stocker et al., 2020), a quadratic function of the plant-available water 
#'          in the root zone in mm (the relative water of the soil layers, 0 at WILTPT and 1 at FLDCAP, weighted by the root fractions from root_zeta, 
#'          times the plant-available capacity (FLDCAP - WILTPT) * 2000 mm). 
#'          Transpiration follows from the stomatal conductance of the P-model at that GPP (1.6 GPP VPD / (ca - ci)) and is at most the water 
#'          supply of the cohort. [[Currently outcommented: Where this limits it, GPP is reduced in proportion. ]] The supply is that of BiomeE's own water uptake 
#'          (method_photosynth = "gs_leuning") without its root conductance limit (Kw_root is not used): at most a quarter of the 
#'          plant-available water of a soil layer per time step, shared by fine root area among the cohorts with leaves and water limitation. 
#'          Leaf respiration is not reduced. Both species parameters must be given (not NA) for both to take effect, and root_zeta is then required:}{\describe{
#'       \item{soilm_thetastar}{Plant-available water of the root zone below which GPP is reduced (mm), as in the P-model without BiomeE 
#'          (e.g. 0.6 * 240 mm). Capped at the plant-available capacity (FLDCAP - WILTPT) * 2000 mm, so that the reduction starts at a 
#'          smaller fraction of the capacity in soils with a larger capacity.}
#'       \item{soilm_betao}{GPP reduction factor at zero plant-available water (unitless, 0-1); 0: no GPP at WILTPT.}
#'     }}\item{The following columns pertaining to the \bold{bioclimatic limits} (LPJ, Sitch et al., 2003, Table 2), compared with 20-year running means of the climate of the gridcell, which start with the mean of the first 20 simulation years (optional, default NA: no limit):}{\describe{
#'       \item{tkmin_surv}{Minimum mean temperature of the coldest month for survival, in K. Every year, before natural mortality, all cohorts of species below it die.}
#'       \item{tkmin_est}{Minimum mean temperature of the coldest month for establishment, in K.}
#'       \item{tkmax_est}{Maximum mean temperature of the coldest month for establishment, in K.}
#'       \item{gdd5min_est}{Minimum growing degree days above 5 deg C for establishment, in K d. Species outside the limits of establishment (or of survival) are not seeded at a cold start (cohorts of init_cohort without restart state), and their seeds go to the soil instead of becoming seedlings.}
#'     }}\item{The following column pertaining to the \bold{phenology of deciduous species} (optional, default 0 or NA: no minimum dormancy):}{\describe{
#'       \item{days_dormant_min}{Minimum dormancy, in days, as Days_thld of BiomeESS (60 days): after leaf-off, leaf-on is possible, and the growing degree days for leaf-on (gdd_crit) count, only after this many days. With 0 (or NA), the growing degree days count from leaf-off, so that warm weeks after leaf-off can turn the leaves on again in autumn (they then stay on until gdd_crit + 600 growing degree days after the last leaf-off).}
#'     }}
#'   }}
#'   \item{init_cohort}{A data.frame of initial cohort specifications, including
#'   the following data:
#'     \describe{
#'       \item{init_cohort_species}{Index of a species described in param_species.}
#'       \item{init_cohort_age}{Initial tree/cohort age, in yr. (optional)
#'        Default: 0.}
#'       \item{init_cohort_nindivs}{Initial individual density, in individuals per m\eqn{^{2}}.}
#'       \item{init_cohort_bl}{Initial biomass of leaf, in kg C per individual.}
#'       \item{init_cohort_br}{Initial biomass of fine root, in kg C per individual.}
#'       \item{init_cohort_bsw}{Initial biomass of sapwood, in kg C per individual.}
#'       \item{init_cohort_bHW}{Initial biomass of heartwood, in kg C per individual.}
#'       \item{init_cohort_seedC}{Initial biomass of seed, in kg C per individual.}
#'       \item{init_cohort_nsc}{Initial non-structural biomass, in kg C per individual. (optional, defaults to value derived from br_max and bl_max)}
#'       \item{init_cohort_bl_n14}{Initial nitrogen in leaf, in kg N per individual.        (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_cohort_br_n14}{Initial nitrogen in fine root, in kg N per individual.   (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_cohort_bsw_n14}{Initial nitrogen in sapwood, in kg N per individual.    (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_cohort_bHW_n14}{Initial nitrogen in heartwood, in kg N per individual.  (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_cohort_seedC_n14}{Initial nitrogen in seed, in kg N per individual.     (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_cohort_nsc_n14}{Initial non-structural biomass, in kg N per individual. (optional, defaults to value derived from br_max and bl_max)}
#'       \item{lu_index}{Land use type this cohorts belongs to (given as index in init_lu aray). (optional)
#'        Default: 0 (attach to all LU types except thoses which do not accept vegetation -- cf  init_lu.vegetated).}
#'       \item{restart_status}{Restart phenology status for the cohort (`0` = leaf-off, `1` = leaf-on). Optional; when omitted, a cold-start default is used.}
#'       \item{restart_layer}{Restart canopy layer for the cohort. Optional; when omitted, cohorts are relayered as in a cold start.}
#'       \item{restart_firstlayer}{Restart flag indicating whether the cohort has previously occupied the top layer. Optional.}
#'       \item{restart_gdd}{Restart growing degree days stored on the cohort. Optional.}
#'       \item{restart_leaf_age}{Restart leaf age, in years. Optional.}
#'       \item{restart_topyear}{Restart count of years spent in the top canopy layer. Optional.}
#'       \item{restart_bl_max}{Restart target leaf biomass (`bl_max`), in kg C per individual. Optional.}
#'       \item{restart_br_max}{Restart target fine-root biomass (`br_max`), in kg C per individual. Optional.}
#'       \item{restart_ndm}{Restart number of days since leaf-off (dormant days, for `days_dormant_min`). Optional.}
#'     }}
#'   \item{init_soil}{A data.frame of initial soil pools, including
#'   the following data:
#'     \describe{
#'       \item{init_fast_soil_C}{Initial fast soil carbon, in kg C m\eqn{^{-2}}.}
#'       \item{init_slow_soil_C}{Initial slow soil carbon, in kg C m\eqn{^{-2}}.}
#'       \item{init_Nmineral}{Mineral nitrogen pool, in kg N m\eqn{^{-2}}.}
#'       \item{N_input}{Annual nitrogen input to soil N pool, in kg N m\eqn{^{-2}} yr\eqn{^{-1}}.}
#'       \item{init_fast_soil_N}{Initial fast soil nitrogen, in kg N m\eqn{^{-2}}.                     (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_slow_soil_N}{Initial slow soil nitrogen, in kg N m\eqn{^{-2}}.                     (optional, defaults to C biomass * CN-ratio)}
#'       \item{init_pmicr_C}{Initial carbon in soil microbial biomass, in kg C m\eqn{^{-2}}.           (optional, defaults to 0.0)}
#'       \item{init_pmicr_d13C}{Initial d13C signature in soil microbial biomass, in permil.           (optional, defaults to -9999)}
#'       \item{init_pmicr_N}{Initial nitrogen in soil microbial biomass, in kg N m\eqn{^{-2}}.         (optional, defaults to 0.0)}
#'       \item{init_wcl1}{Initial volumetric water content of soil layer 1, in m\eqn{^{3}}m\eqn{^{-3}}. (optional, defaults to field capacity)}
#'       \item{init_wcl2}{Initial volumetric water content of soil layer 2, in m\eqn{^{3}}m\eqn{^{-3}}. (optional, defaults to field capacity)}
#'       \item{init_wcl3}{Initial volumetric water content of soil layer 3, in m\eqn{^{3}}m\eqn{^{-3}}. (optional, defaults to field capacity)}
#'       \item{init_N0_ecosystem}{Initial total amount of nitrogen in ecosystem (only used for nitrogen workaround), in kg N m\eqn{^{-2}}. (optional, defaults to sum of soil and plant pools.) Might not be needed.}
#'       \item{restart_tk_pheno}{Restart smoothed phenology temperature, in Kelvin. Optional.}
#'       ### \item{restart_vegn_gdd}{Restart tile-level growing degree days. Optional.}
#'     }}
#'   \item{init_lu}{A data.frame of initial land unit (LU) specifications, including
#'     the following data:
#'     \describe{
#'       \item{fraction}{Initial grid cell fraction occupied by this LU, dimensionless (0 to 1) or m\eqn{^{-2}} LU area per m\eqn{^{-2}} grid cell area.
#'         The sum of all fractions is typically equal to 1, but may be less in which case the difference is the fraction of the grid cell occupied by ice/water.}
#'       \item{preset}{Predefined land use type (optional). One of: 'unmanaged', 'urban', 'cropland', 'pasture'. See below for meaning of these presets. Leave empty to not use any preset.}
#'       \item{vegetated}{Whether this LU accepts vegetation. Default for preset 'urban': False, default for other presets: True.}
#'       \item{extra_N_input}{Additional inorg N supply (to account for N fertiliser application), in kg m-2 yr-1. Default for preset 'cropland': 0.01, default other presets: 0.}
#'       \item{extra_turnover_rate}{Additional soil turnover rate (to account for soil management such as tillage), dimensionless. Default for preset 'cropland': 0.2, default for other presets: 0.}
#'       \item{oxidized_litter_fraction}{Fraction of above-ground turnover that is directly oxidized (crop and grass harvest), dimensionless.
#'         Default for preset 'cropland': 0.9, default for preset 'pasture': 0.4, default for other presets: 0.}
#'     }}
#'   \item{luc_forcing}{Array of land use change (LUC) used during transient phase.
#'      During spinup, the initial land unit fractions are used (i.e. no transition).
#'      If there are more transient years than provided LUC data, the last state is maintained until the end of the transient phase (i.e. no transition).
#'      The array is a nxn square matrix, where n is the number of LU (i.e. dimension of init_lu).
#'      Each entry f(i, j) expresses the grid cell fraction of LU i (row) being transfered to LU j (column).
#'      I.e. same units as \code{init_lu$fraction}.
#'      Self transitions are allowed, meaning that a part of the land unit is clear cut, but the area remains in the same land use.}
#' }
"biomee_gs_leuning_drivers"

#' rsofun BiomeE driver data (P-model photosynthesis model)
#'
#' Example driver data to run the BiomeE-model at the CH-LAE site
#' using the P-model photosynthesis specification (and daily time step).
#' It can also be used together with leaf trait data from CH-LAE (\code{\link{biomee_validation}})
#' to optimize model parameters.
#'
#' @format See \code{\link{biomee_gs_leuning_drivers}}
#'
#' @inherit biomee_gs_leuning_drivers source
"biomee_p_model_drivers"

#' rsofun BiomeE driver data (P-model photosynthesis model) with LULUC
#'
#' Example driver data to run the BiomeE-model at the CH-LAE site
#' using the P-model photosynthesis specification (and daily time step).
#' It provides an example of land use change (LUC).
#'
#' @format See \code{\link{biomee_gs_leuning_drivers}}
#'
#' @inherit biomee_gs_leuning_drivers source
"biomee_p_model_luluc_drivers"

#' rsofun BiomeE validation data
#'
#' Small example dataset of target observations (leaf trait data) at the CH-LAE site
#' to optimize model parameters with the function \code{\link{calib_sofun_legacy}}
#'
#' @format A tibble of validation data:
#' \describe{
#'   \item{sitename}{site name}
#'   \item{data}{validation data}
#' }
#'
#' @source Lukas Hörtnagl,  Werner Eugster,  Nina Buchmann,  Eugenie Paul-Limoges,  Sophia Etzold,  Matthias Haeni,  Peter Pluess,  Thomas Baur  (2004-2014)
#' FLUXNET2015 CH-Lae Laegern,
#' Dataset. https://doi.org/10.18140/FLX/1440134
"biomee_validation"

#' rsofun BiomeE (gs_leuning) output data
#'
#' Example output dataset from a BiomeE-model run using divers \code{\link{biomee_gs_leuning_drivers}}
#' See \code{\link{runread_biomee_f}} and \code{\link{run_biomee_f_bysite}} for a detailed description of the outputs.
"biomee_gs_leuning_output"

#' rsofun BiomeE (P-model) output data
#'
#' Example output dataset from a BiomeE-model run using divers \code{\link{biomee_p_model_drivers}}
#' See \code{\link{runread_biomee_f}} and \code{\link{run_biomee_f_bysite}} for a detailed description of the outputs.
"biomee_p_model_output"

#' rsofun BiomeE (P-model) output data
#'
#' Example output dataset from a BiomeE-model run using divers \code{\link{biomee_p_model_luluc_drivers}}
#' See \code{\link{runread_biomee_f}} and \code{\link{run_biomee_f_bysite}} for a detailed description of the outputs.
"biomee_p_model_luluc_output"
