#' Run BiomeE (R wrapper)
#'
#' Run BiomeE Fortran model on single site.
#'
#' @param sitename Site name.
#' @param params_siml Simulation parameters.
#' @param site_info Site meta info in a data.frame.
#' @param forcing A data.frame of forcing climate data, used as input.
#' @param params_tile Tile-level model parameters, into a single row data.frame.
#' @param params_species A data.frame containing species-specific model parameters,
#'   with one species per row. See examples \code{\link{biomee_gs_leuning_drivers}} or \code{\link{biomee_p_model_drivers}}
#' @param init_cohort A data.frame of initial cohort specifications.
#' @param init_soil A data.frame of initial soil pools.
#' @param makecheck A logical specifying whether checks are performed to verify forcings and model parameters. \code{TRUE} by default.
#' @param init_lu A data.frame of initial land unit (LU) specifications.
#' @param luc_forcing An array of land use change (LUC) used during transient phase.
#'
#' For further specifications of above inputs and examples see \code{\link{biomee_gs_leuning_drivers}}, \code{\link{biomee_p_model_drivers}}, or \code{\link{biomee_p_model_luluc_drivers}}.

#' @import lubridate
#'
#' @returns A data.frame with columns containing model output for each land unit (LU).
#' See examples \code{\link{biomee_gs_leuning_output}}, \code{\link{biomee_p_model_output}}, or \code{\link{biomee_p_model_luluc_output}}.
#' If only one land unit (LU) is simulated, the column is named 'data'.
#' If multiple land units (LU) are simulated, the columns are named according to the LU names.
#' If multiple land units (LU) are simulated, an additional column 'aggregated' contains output aggregating all tiles as
#' well as product pools.
#' Model output for each land unit (LU) is provided as a list. 
#' Each list has elements: \code{output_daily_tile}, \code{output_annual_tile}, \code{output_annual_cohorts},
#' \code{restart_init_cohort}, and \code{restart_init_soil} (and with several LUs \code{output_luc_pretransition}).
#' Model output for the aggregated land units (LU) is provided as a list containing \code{output_daily_cell}.
#' \describe{
#'   \item{\code{output_daily_tile}}{A data.frame with daily outputs at tile level.
#'     \describe{
#'       \item{year}{Year of the simulation.}
#'       \item{doy}{Day of the year.}
#'       \item{Tk}{Air temperature (Kelvin).}
#'       \item{Tksoil}{Dampened soil temperature (Kelvin).}
#'       \item{Prcp}{Precipitation (mm m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{SoilWater}{Soil water content in root zone (kg m\eqn{^{-2}}).}
#'       \item{Transp}{Transpiration (mm m\eqn{^{2-}} day\eqn{^{-1}}).}
#'       \item{Evap}{Evaporation (mm m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{Runoff}{Water runoff (mm m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{ws1}{Soil water content for layer 1 (mm = kg H2O m\eqn{^{-2}}).}
#'       \item{ws2}{Soil water content for layer 2 (mm = kg H2O m\eqn{^{-2}}).}
#'       \item{ws3}{Soil water content for layer 3 (mm = kg H2O m\eqn{^{-2}}).}
#'       \item{LAI}{Leaf area index (m\eqn{^2}/m\eqn{^2}).}
#'       \item{NPP}{Net primary productivity (kg C m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{GPP}{Gross primary production (kg C m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{Rauto}{Plant autotrophic respiration (kg C m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{Rh}{Heterotrophic respiration (kg C m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{NSC}{Non-structural carbon (kg C m\eqn{^{-2}}).}
#'       \item{seedC}{Biomass of seeds (kg C m\eqn{^{-2}}).}
#'       \item{leafC}{Biomass of leaves (kg C m\eqn{^{-2}}).}
#'       \item{rootC}{Biomass of fine roots (kg C m\eqn{^{-2}}).}
#'       \item{sapwoodC}{Biomass of sapwood (kg C m\eqn{^{-2}}).}
#'       \item{heartwoodC}{Biomass of heartwood (kg C m\eqn{^{-2}}).}
#'       \item{NSN}{Non-structural N pool (kg N m\eqn{^{-2}}).}
#'       \item{seedN}{Nitrogen of seeds (kg N m\eqn{^{-2}}).}
#'       \item{leafN}{Nitrogen of leaves (kg N m\eqn{^{-2}}).}
#'       \item{rootN}{Nitrogen of roots (kg N m\eqn{^{-2}}).}
#'       \item{sapwoodN}{Nitrogen of sapwood (kg N m\eqn{^{-2}}).}
#'       \item{heartwoodN}{Nitrogen of heartwood (kg N m\eqn{^{-2}}).}
#'       \item{mcrbC}{Microbial carbon (kg C m\eqn{^{-2}}).}
#'       \item{fastSOM}{Fast soil carbon pool (kg C m\eqn{^{-2}}).}
#'       \item{slowSOM}{Slow soil carbon pool (kg C m\eqn{^{-2}}).}
#'       \item{mcrbN}{Microbial nitrogen (kg N m\eqn{^{-2}}).}
#'       \item{fastSoilN}{Fast soil nitrogen pool (kg N m\eqn{^{-2}}).}
#'       \item{slowSoilN}{Slow soil nitrogen pool (kg N m\eqn{^{-2}}).}
#'       \item{mineralN}{Mineral nitrogen pool (kg N m\eqn{^{-2}}).}
#'       \item{N_uptk}{Nitrogen uptake (kg N m\eqn{^{-2}} day\eqn{^{-1}}).}
#'       \item{fAPAR}{Fraction of incoming photosynthetically active radiation absorbed by the tile canopy (unitless).}
#'     }}
#'   \item{\code{output_annual_tile}}{A data.frame with annual outputs at tile level.
#'   \describe{
#'     \item{year}{Year of the simulation.}
#'     \item{CAI}{Crown area index (m\eqn{^2}/m\eqn{^2}).}
#'     \item{LAI}{Leaf area index (m\eqn{^2}/m\eqn{^2}).}
#'     \item{Density}{Number of trees per area (trees ha\eqn{^{-1}}).}
#'     \item{DBH}{Diameter at tile level (cm).}
#'     \item{Density12}{Tree density for trees with DBH > 12 cm (individuals ha\eqn{^{-1}}).}
#'     \item{DBH12}{Diameter at tile level considering trees with DBH > 12 cm(cm).}
#'     \item{QMD12}{Quadratic mean diameter at tile level considering trees withDBH > 12 cm (cm).}
#'     \item{NPP}{Net primary productivity (kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{GPP}{Gross primary productivity (kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{Rauto}{Plant autotrophic respiration (kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{Rh}{Heterotrophic respiration (kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{Prcp}{Annual precipitation (mm m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{SoilWater}{Soil water content in root zone (kg m\eqn{^{-2}}).}
#'     \item{Transp}{Transpiration (mm m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{Evap}{Evaporation (mm m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{Runoff}{Water runoff (mm m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{plantC}{Plant biomass (kg C m\eqn{^{-2}}).}
#'     \item{soilC}{Soil carbon (kg C m\eqn{^{-2}}).}
#'     \item{totC}{Total carbon in plant and soil (kg C m\eqn{^{-2}}).}
#'     \item{plantN}{Plant nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{soilN}{Soil nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{totN}{Total nitrogen in plant and soil (kg N m\eqn{^{-2}}).}
#'     \item{NSC}{Nonstructural carbohydrates (kg C m\eqn{^{-2}}).}
#'     \item{seedC}{Seed biomass (kg C m\eqn{^{-2}}).}
#'     \item{leafC}{Leaf biomass (kg C m\eqn{^{-2}}).}
#'     \item{rootC}{Fine root biomass (kg C m\eqn{^{-2}}).}
#'     \item{sapwoodC}{Sapwood biomass (kg C m\eqn{^{-2}}).}
#'     \item{heartwoodC}{Heartwood biomass (kg C m\eqn{^{-2}}).}
#'     \item{NSN}{Nonstructural nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{seedN}{Seed nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{leafN}{Leaf nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{rootN}{Fine root nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{sapwoodN}{Sapwood nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{heartwoodN}{Heartwood nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{mcrbC}{Microbial carbon (kg C m\eqn{^{-2}}).}
#'     \item{fastSOM}{Fast soil carbon pool (kg C m\eqn{^{-2}}).}
#'     \item{slowSOM}{Slow soil carbon pool (kg C m\eqn{^{-2}}).}
#'     \item{mcrbN}{Microbial nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{fastSoilN}{Fast soil nitrogen pool (kg N m\eqn{^{-2}}).}
#'     \item{slowsoilN}{Slow soil nitrogen pool (kg N m\eqn{^{-2}}).}
#'     \item{mineralN}{Mineral nitrogen pool (kg N m\eqn{^{-2}}).}
#'     \item{N_fxed}{Nitrogen fixation (kg N m\eqn{^{-2}}).}
#'     \item{N_uptk}{Nitrogen uptake (kg N m\eqn{^{-2}}).}
#'     \item{N_yrMin}{Annual available nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{N_P2S}{Annual nitrogen from plants to soil (kg N m\eqn{^{-2}}).}
#'     \item{N_loss}{Annual nitrogen loss (kg N m\eqn{^{-2}}).}
#'     \item{totseedC}{Total seed carbon (kg C m\eqn{^{-2}}).}
#'     \item{totseedN}{Total seed nitrogen (kg N m\eqn{^{-2}}).}
#'     \item{Seedling_C}{Total carbon from all compartments but seeds (kg C m\eqn{^{-2}}).}
#'     \item{Seedling_N}{Total nitrogen from all compartments but seeds(kg N m\eqn{^{-2}}).}
#'     \item{MaxAge}{Age of the oldest tree in the tile (years).}
#'     \item{MaxVolume}{Maximum volume of a tree in the tile (m\eqn{^3}).}
#'     \item{MaxDBH}{Maximum DBH of a tree in the tile (m).}
#'     \item{NPPL}{Growth of a tree, including carbon allocated to leaves(kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{NPPW}{Growth of a tree, including carbon allocated to sapwood(kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{n_deadtrees}{Number of trees that died (trees m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{c_deadtrees}{Carbon biomass of trees that died (kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{m_turnover}{Continuous biomass turnover (kg C m\eqn{^{-2}} yr\eqn{^{-1}}).}
#'     \item{c_turnover_time}{Carbon turnover rate, calculated as the ratio between plant biomass and NPP (yr\eqn{^{-1}}).}
#'     \item{lu_fraction}{Fraction of BiomeE grid cell that is occupied by this land unit (LU tile) tile (unitless, or m\eqn{^{-2}} LU area per m\eqn{^{-2}} grid cell area).}
#'   }}
#'   \item{\code{output_annual_cohorts}}{A data.frame of annual outputs at the cohort level. At most
#'   \code{NCohortMax} cohorts per year are reported (a constant of the Fortran code, currently 300);
#'   further cohorts are missing from the output, with a warning.
#'   \describe{
#'     \item{year}{Year of the simulation.}
#'     \item{cID}{An integer indicating the cohort identity.}
#'     \item{PFT}{An integer indicating the Plant Functional Type.}
#'     \item{layer}{An integer indicating the crown layer, numbered from top to bottom.}
#'     \item{density}{Number of trees per area (trees ha\eqn{^{-1}}).}
#'     \item{flayer}{Fraction of layer area occupied by this cohort.}
#'     \item{DBH}{Tree diameter (cm).}
#'     \item{dDBH}{Diameter growth of a tree in this cohort (cm yr\eqn{^{-1}}).}
#'     \item{height}{Tree height (m).}
#'     \item{age}{Age of the cohort (years).}
#'     \item{BA}{Basal area a tree in this cohort (m\eqn{^2} tree\eqn{^{-1}}).}
#'     \item{dBA}{Basal area increment of a tree in this cohort (m\eqn{^2} tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{Acrown}{Crown area of a tree in this cohort (m\eqn{^2} tree\eqn{^{-1}}).}
#'     \item{Aleaf}{Total area of leaves (m\eqn{^2} tree\eqn{^{-1}}).}
#'     \item{Aleaf_max}{Maximum of \code{Aleaf} during the year, i.e. of the daily states and the end-of-year state (m\eqn{^2} tree\eqn{^{-1}}).}
#'     \item{wood}{Sum of sapwood and heartwood biomass of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{NSC}{Non-structural carbon of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{seedC}{Biomass of seeds of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{leafC}{Biomass of leaves of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{leafC_max}{Maximum of \code{leafC} during the year, i.e. of the daily states and the end-of-year state (kg C tree\eqn{^{-1}}).}
#'     \item{rootC}{Biomass of fine roots of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{sapwoodC}{Biomass of sapwood of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{heartwoodC}{Biomass of heartwood of a tree in this cohort (kg C tree\eqn{^{-1}}).}
#'     \item{seedN}{Nitrogen content in seeds of a tree in this cohort (kg N tree\eqn{^{-1}}).}
#'     \item{leafN}{Nitrogen content in leaves of a tree in this cohort (kg N tree\eqn{^{-1}}).}
#'     \item{rootN}{Nitrogen content in fine roots of a tree in this cohort (kg N tree\eqn{^{-1}}).}
#'     \item{sapwoodN}{Nitrogen content in sapwood of a tree in this cohort (kg N tree\eqn{^{-1}}).}
#'     \item{heartwoodN}{Nitrogen content in heartwood of a tree in this cohort (kg N tree\eqn{^{-1}}).}
#'     \item{NSN}{Non-structural nitrogen of a tree in this cohort (kg N tree\eqn{^{-1}}).}
#'     \item{treeG}{Total growth of a tree, including carbon allocated to seeds, leaves, fine roots, and sapwood (kg C tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{fseed}{Fraction of carbon allocated to seeds to total growth.}
#'     \item{fleaf}{Fraction of carbon allocated to leaves to total growth.}
#'     \item{froot}{Fraction of carbon allocated to fine roots to total growth.}
#'     \item{fwood}{Fraction of carbon allocated to sapwood to total growth.}
#'     \item{NPP}{Net primary productivity of a tree (kg C tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{GPP}{Gross primary productivity of a tree (kg C tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{Rauto}{Plant autotrophic respiration (kg C tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{N_uptk}{Nitrogen uptake (kg N tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{N_fxed}{Nitrogen fixation (kg N tree\eqn{^{-1}} yr\eqn{^{-1}}).}
#'     \item{deathrate}{Mortality rate of this cohort, including natural mortality, starvation and any other processes causing a loss of individuals in general (yr\eqn{^{-1}}).}
#'     \item{n_deadtrees}{Plant to soil N flux due to mortality, including natural mortality, starvation and any other processes causing a loss of individuals in general  (kg N yr\eqn{^{-1}} m\eqn{^{-2}}).}
#'     \item{c_deadtrees}{Plant to soil C flux due to mortality, including natural mortality, starvation and any other processes causing a loss of individuals in general  (kg C yr\eqn{^{-1}} m\eqn{^{-2}}).}
#'   }}
#'   \item{\code{restart_init_cohort}}{A data.frame that can be passed back as \code{init_cohort} for a restart run.
#'     It contains the initialized pools together with restart-only cohort state such as phenology status, canopy layer,
#'     GDD, leaf age, and the stored \code{bl_max}/\code{br_max} targets.}
#'   \item{\code{restart_init_soil}}{A one-row data.frame that can be passed back as \code{init_soil} for a restart run.
#'     It contains the soil pools together with the tile-level phenology restart state currently used during initialization.}
#'   \item{\code{output_luc_pretransition}}{Only with several land units: the trees of the LU immediately before the LU
#'     transitions of each transient year, as a list of two matrices [year, DBH class] for the 20 DBH classes of D-BEN
#'     (lower bounds 0, 1, 5, 10, 15, 20, 30, ..., 100, 115, 130, 150, 175, 200, 225 cm): \code{wood}, the wood C
#'     (sapwood + heartwood, kg C m\eqn{^{-2}} of the LU), and \code{stems}, the number of trees (ha\eqn{^{-1}} of the LU).
#'     Times the fraction of a transition in \code{luc_forcing}, they give the trees removed by it.}
#' }
#' If there are multiple land units (LU) there will also be a column named `aggregated` containing a data.frame in the column
#' `output_annual_cell` with annual outputs aggregating all tiles present in the simulation cell. Note that quantities per m2 refer to
#' m2 of grid cell area, i.e. the full area of the BiomeE simulation. 'lu_fraction' refers to the sum of all the tiles,
#' which must remain constant and which represents the fraction of the cell area that is not water/ice.
#' In most cases, it would be close to 1. It contains columns:
#' \describe{
#'   \item{\code{output_annual_cell}}{A data.frame with annual outputs aggregating all tiles present in the simulation cell. Note that quantities per m\eqn{^{2}} refer to m\eqn{^{2}} of grid cell
#'                                    area, i.e. the full area of the BiomeE simulation. 'lu_fraction' refers to the sum of all the tiles, which must remain constant and which represents the
#'                                    fraction of the cell area that is not water/ice. In most cases, it would be close to 1.
#'     \describe{
#'     \item{all columns from 'output_yearly_tile'}{See above for output_yearly_tile, but now expressed per unit area of the BiomeE grid cell.}
#'     \item{lu_fraction}{Fraction of BiomeE grid cell that is occupied by this land unit (LU tile) tile (unitless, or m\eqn{^{2}} LU area per m\eqn{^{2}} grid cell area).}
#'     \item{prod_pool_1_C}{Carbon in product pool 1 (kg C m\eqn{^{-2}} grid cell).}
#'     \item{prod_pool_1_N}{Nitrogen in product pool 1 (kg N m\eqn{^{-2}} grid cell).}
#'     \item{prod_pool_2_C}{Carbon in product pool 2 (kg C m\eqn{^{-2}} grid cell).}
#'     \item{prod_pool_2_N}{Nitrogen in product pool 2 (kg N m\eqn{^{-2}} grid cell).}
#'     \item{Rprod_0_C}{Carbon loss rate directly from land use change (LUC) (kg C m\eqn{^{-2}} grid cell yr\eqn{^{-1}}).}
#'     \item{Rprod_0_N}{Nitrogen loss rate directly from land use change (LUC) (kg C m\eqn{^{-2}} grid cell yr\eqn{^{-1}}).}
#'     \item{Rprod_1_C}{Carbon loss rate from product pool 1 (kg C m\eqn{^{-2}} grid cell yr\eqn{^{-1}}).}
#'     \item{Rprod_1_N}{Nitrogen loss rate from product pool 1 (kg N m\eqn{^{-2}} grid cell yr\eqn{^{-1}}).}
#'     \item{Rprod_2_C}{Carbon loss rate from product pool 2 (kg C m\eqn{^{-2}} grid cell yr\eqn{^{-1}}).}
#'     \item{Rprod_2_N}{Nitrogen loss rate from product pool 2 (kg N m\eqn{^{-2}} grid cell yr\eqn{^{-1}}).}
#'   }}
#' }
#'
#' @export
#' @useDynLib rsofun
#'
#' @examples
#' \donttest{
#' # do not run long-running simulations
#' # Example BiomeE model run
#'
#' # Use example drivers data
#' drivers <- biomee_p_model_drivers
#'
#' # Run BiomeE for the first site
#' mod_output <- run_biomee_f_bysite(
#'   sitename = drivers$sitename[1],
#'   params_siml = drivers$params_siml[[1]],
#'   site_info = drivers$site_info[[1]],
#'   forcing = drivers$forcing[[1]],
#'   params_tile = drivers$params_tile[[1]],
#'   params_species = drivers$params_species[[1]],
#'   init_cohort = drivers$init_cohort[[1]],
#'   init_soil = drivers$init_soil[[1]]
#' )
#' }
run_biomee_f_bysite <- function(
    sitename,
    params_siml,
    site_info,
    forcing,
    params_tile,
    params_species,
    init_cohort,
    init_soil,
    init_lu = NULL,
    luc_forcing = NULL,
    makecheck = TRUE
    ) {
  ndayyear <- 365

  # Add default value for tc_home
  site_info <- build_site_info(site_info, forcing)
  
  # record number of years in forcing data
  # frame to use as default values (unless provided othrwise as params_siml$nyeartrend)
  forcing_years <- nrow(forcing) / (ndayyear * params_siml$steps_per_day)

  # Add default parameters (backward compatibility layer)
  params_siml <- build_params_siml(params_siml, forcing_years, makecheck)
  params_tile <- build_params_tile(params_tile)
  params_species <- build_params_species(params_species, params_tile)
  init_cohort    <- build_init_cohort(init_cohort, params_species)
  init_soil <- build_init_soil(init_soil, init_cohort, params_tile)
  forcing <- build_forcing(forcing)
  
  # Build LULUC parameters
  init_lu     <- build_init_lu(init_lu)
  luc_forcing <- build_luc_forcing(luc_forcing, nrow(init_lu))

  if (length(luc_forcing[1, 1, ]) > params_siml$nyeartrend)
    warning(paste("Warning: 'luc_forcing' contains more data points than nyeartrend (", length(luc_forcing[1, 1, ]), " vs ", params_siml$nyeartrend, "). Extra data points will be ignored."))

  # Set up variables used by C wrapper to build output arrays
  n_daily  <- ifelse(params_siml$do_daily_diagnostics, params_siml$nyeartrend * ndayyear, 0)
  n_annual <- ifelse(
    params_siml$spinup,
    (params_siml$spinupyears + params_siml$nyeartrend),
    params_siml$nyeartrend
  )
  n_annual_trans <- params_siml$nyeartrend

  ## C wrapper call (using prepped data)
  biomeeout <- .Call(
    "biomee_f_C",
    params_siml      = as.matrix(prepare_params_siml(params_siml)),
    site_info        = as.matrix(prepare_site_info(site_info)),
    params_tile      = as.matrix(prepare_params_tile(params_tile)),
    params_species   = as.matrix(prepare_params_species(params_species)),
    init_cohort      = as.matrix(prepare_init_cohort(init_cohort)),
    init_soil        = as.matrix(prepare_init_soil(init_soil)),
    forcing          = as.matrix(prepare_forcing(forcing)),
    init_lu          = as.matrix(prepare_init_lu(init_lu)),
    luc_forcing      = as.array(prepare_luc_forcing(luc_forcing)),
    n_daily          = as.integer(n_daily),
    n_annual         = as.integer(n_annual),
    n_annual_trans   = as.integer(n_annual_trans)
  )

  out <- build_out_biomee(biomeeout, init_lu$name, sitename, params_siml$do_daily_diagnostics)

  return(out)
}

# Build R output
build_out_biomee <- function(biomeeout, lu_names, sitename, do_daily_diagnostics) {
  if (do_daily_diagnostics) {
    # If simulation is very long, output gets massive.
    # E.g., In a 3000 years-simulation 'biomeeout' is 11.5 GB.
    # In such cases (here, more than 5 GB), drop daily outputs
    size_of_object_gb <- as.numeric(
      gsub(
        pattern = " Gb",
        replacement = "",
        format(
          utils::object.size(biomeeout),
          units = "GB"
        )
      )
    )

    trimmed_object <- size_of_object_gb >= 5

    if (trimmed_object) {
      warning(
        sprintf("Warning: Excessive size of output object (%s) for %s.
                Daily outputs are not returned.",
          format(
            utils::object.size(biomeeout),
            units = "GB"
          ),
          sitename))
    }
  } else {
    trimmed_object <- TRUE
  }

  n_lu <- length(lu_names)

  if (n_lu == 1) {
    out <- list("data" = build_lu_out(biomeeout, 1, trimmed_object))
  } else {
    # first column for aggregated across all LU
    out <- list("aggregated" = list(
      output_annual_cell = annual_tile_output(biomeeout[[4]], aggregated_LU = TRUE)
      # output_daily_tile = NA,
      # output_daily_tile = NA,
      # output_annual_cohorts = NA
    ))
    # following columns for each LU
    for (lu in 1:n_lu) {
      res <- build_lu_out(biomeeout, lu, trimmed_object)
      out <- append(out, list(res))
    }
    names(out) <- c("aggregated", lu_names)
  }

  return(out)
}

build_lu_out <- function(biomeeout, lu, trimmed_object) {
  # Note: drop=FALSE is important to prevent R from dropping dimensions when length is 1.

  # daily_tile
  if (!trimmed_object) {
    output_daily_tile <- daily_tile_output(biomeeout[[1]][, , lu, drop = FALSE])
  } else {
    output_daily_tile <- NA
  }

  # annual tile
  output_annual_tile <- annual_tile_output(biomeeout[[2]][, , lu, drop = FALSE])

  # annual cohorts
  output_annual_cohorts <- annual_cohort_output(biomeeout[[3]][,,,lu,drop=FALSE])
  # biomeeout[[3]] === output_annual_cohorts has dimension(NCohortMax, nt_annual_trans, nvars_annual_cohorts, n_lu)
  warn_missing_cohorts(output_annual_cohorts, output_annual_tile, n_cohort_max = dim(biomeeout[[3]])[1])

  # restart state
  restart_init_cohort <- restart_cohort_output(biomeeout[[5]][,,lu,drop=FALSE])
  restart_init_soil <- restart_soil_output(biomeeout[[6]][,lu,drop=FALSE])

  # format the output in a structured list
  out_lu <- list(
    output_daily_tile = output_daily_tile,
    output_annual_tile = output_annual_tile,
    output_annual_cohorts = output_annual_cohorts,
    restart_init_cohort = restart_init_cohort,
    restart_init_soil = restart_init_soil
  )

  # several LUs: trees of the LU immediately before the LU transitions of each transient year, in the 20 DBH
  # classes of D-BEN global: wood C (sapwood + heartwood, kg C m-2 of the LU) and stems (ha-1 of the LU), matrices [year, class]
  if (dim(biomeeout[[7]])[3] > 1) {
    pretransition <- matrix(biomeeout[[7]][, , lu], ncol = 40)
    out_lu$output_luc_pretransition <- list(wood = pretransition[, 1:20, drop = FALSE],
                                            stems = pretransition[, 21:40, drop = FALSE])
  }

  return(out_lu)
}

###### Build and prepare inputs #######
# build_xxx functions check the parameters/data and add default parameters
# prepare_xxx functions prepare the data in a form that is expected by Fortran (i.e. arrays of numbers).
# The use of 'select()' ensure that the data are sent in the right order (and that no column is missing).
# In particular, we remove columns containing characters (to not encounter issues within Fortran).

`%nin%` <- Negate(`%in%`)

# Check names before adding defaults, so misspelled inputs cannot be ignored.
check_biomee_input_names <- function(driver_element, input, required = character(), allowed = NULL) {
  input_names <- names(driver_element)
  if (is.null(input_names) || anyNA(input_names) || any(input_names == "")) {
    stop(sprintf("'%s' must have nonempty column names.", input), call. = FALSE)
  }
  duplicates <- unique(input_names[duplicated(input_names)])
  if (length(duplicates)) {
    stop(sprintf("Duplicate column name(s) in '%s': %s.", input,
                 paste(sprintf("'%s'", duplicates), collapse = ", ")), call. = FALSE)
  }
  if (!is.null(allowed)) {
    unknown <- setdiff(input_names, allowed)
    if (length(unknown)) {
      format_unknown <- function(name) {
        distances <- utils::adist(name, allowed)
        closest <- which.min(distances)
        suggestion <- if (length(closest) && distances[closest] <= 3L) {
          sprintf(" (did you mean '%s'?)", allowed[closest])
        } else {""}
        paste0("'", name, "'", suggestion)
      }
      stop(sprintf("Unknown column name(s) in '%s': %s.", input,
                   paste(vapply(unknown, format_unknown, character(1)),
                         collapse = ", ")), call. = FALSE)
    }
  }
  missing <- setdiff(required, input_names)
  if (length(missing)) {
    stop(sprintf("Missing required column name(s) in '%s': %s.", input,
                 paste(sprintf("'%s'", missing), collapse = ", ")), call. = FALSE)
  }
  invisible(NULL)
}

# These names mirror the fields selected by prepare_*(), plus accepted metadata
# and deprecated columns that are still handled by the build/prepare layer.
biomee_allowed_input_names <- list(
  params_siml = c(
    "spinup", "spinupyears", "recycle", "firstyeartrend", "nyeartrend",
    "steps_per_day", "do_U_shaped_mortality", "do_closedN_run", 
    "code_method_photosynth", "code_method_mortality",
    "do_daily_diagnostics", 
    "starvation_nsc_fraction", "min_cohort_density_tree_ha", 
    "species_recovery_years",
    "method_photosynth", "method_mortality"
  ),
  params_tile = c(
    "soiltype", "FLDCAP", "WILTPT", "K1", "K2",
    "K_nitrogen", "MLmixRatio", "etaN", "LMAmin", "fsc_fine",
    "fsc_wood", "GR_factor", "l_fract", "retransN", "f_initialBSW",
    "f_N_add", "tf_base", "tau_acclim", "CN0metabolicL", "CN0structuralL", "canopy_storage"
  ),
  params_species = c(
    "lifeform", "phenotype", "pt", "alpha_FR", "rho_FR",
    "root_r", "root_zeta", "Kw_root", "leaf_size", "Vmax",
    "Vannual", "wet_leaf_dreg", "m_cond", "alpha_phot", "gamma_L",
    "gamma_LN", "gamma_SW", "gamma_FR", "tk_crit", "tk_crit_on",
    "gdd_crit", "betaON", "betaOFF", "alphaHT", "thetaHT",
    "alphaCA", "thetaCA", "alphaBM", "thetaBM", "seedlingsize",
    "maturalage", "v_seed", "mortrate_d_c", "mortrate_d_u", "LMA",
    "leafLS", "LNbase", "CNleafsupport", "rho_wood", "taperfactor",
    "lAImax", "tauNSC", "fNSNmax", "phiCSA", "CNleaf0",
    "CNsw0", "CNwood0", "CNroot0", "CNseed0", "Nfixrate0",
    "NfixCost0", "internal_gap_frac", "kphio", "phiRL", "LAI_light",
    "beta", "rd_to_vcmax", "kc_jmax", "kphio_par_a", "kphio_par_b",
    "extinct", "kappa", "A_mort", "B_mort", "f_LFR_max",
    "soilm_thetastar", "soilm_betao",
    "tkmin_surv", "tkmin_est", "tkmax_est", "gdd5min_est",
    "days_dormant_min",
    "species"
  ),
  init_cohort = c(
    "init_cohort_species", "init_cohort_nindivs", "init_cohort_age", 
    "init_cohort_bl", "init_cohort_br", "init_cohort_bsw", "init_cohort_bHW", 
    "init_cohort_seedC", "init_cohort_nsc", 
    "init_cohort_bl_n14", "init_cohort_br_n14", "init_cohort_bsw_n14", "init_cohort_bHW_n14", 
    "init_cohort_seedC_n14", "init_cohort_nsc_n14",
    "lu_index", "restart_status", "restart_layer", "restart_firstlayer", "restart_gdd",
    "restart_leaf_age", "restart_topyear", "restart_bl_max", "restart_br_max", "restart_ndm", "init_n_cohorts"
  ),
  init_soil = c(
    "init_fast_soil_C", "init_slow_soil_C", "init_Nmineral", "N_input", "init_fast_soil_N",
    "init_slow_soil_N", "init_pmicr_C", "init_pmicr_d13C", "init_pmicr_N", "init_wcl1",
    "init_wcl2", "init_wcl3", "init_N0_ecosystem", "restart_tk_pheno"
  )
)

build_site_info <- function(site_info, forcing){
  check_biomee_input_names(site_info, "site_info", required = c("lon", "lat", "elv"))
  
  # Add tc_home to site_info 
  if ("tc_home" %in% names(site_info)) {
    stop("Unexpectedly received site_info$tc_home; it should be calculated internally.")
  }
  # Compute tc_home
  conditionally_add_tmax <- function(df){
    need_to_add_tmax <- !("tmax" %in% colnames(df))
    if (need_to_add_tmax) {
      df %>% dplyr::group_by(.data$date) %>%
        dplyr::summarise(daily_tmax = max(.data$temp, na.rm = TRUE)) %>%
        dplyr::ungroup()
    } else {
      df %>% dplyr::rename(daily_tmax = "tmax")
    }
  }
  tc_home <- forcing %>%
    # conditionally add daily max temp (if needed, e.g. when running "gs_leuning" with hourly forcing)
    conditionally_add_tmax() %>%
    # add grouping variables:
    dplyr::mutate(month = lubridate::month(.data$date), year = lubridate::year(.data$date)) %>%
    # monthly means of daily maximum:
    dplyr::group_by(.data$year, .data$month) %>%
    dplyr::summarise(monthly_avg_daily_tmax = mean(.data$daily_tmax, na.rm = TRUE), .groups = "drop") %>%
    # warmest month of each year:
    dplyr::group_by(year) %>%
    dplyr::summarise(t_warmest_month = max(.data$monthly_avg_daily_tmax)) %>%
    # mean of yearly warmest months:
    dplyr::ungroup() %>%
    dplyr::summarise(tc_home = mean(.data$t_warmest_month, na.rm = TRUE)) %>%
    # extract scalar value
    dplyr::pull(.data$tc_home)
  
  # Add to site_info
  site_info$tc_home <- tc_home # TODO: alternatively this could be stored in params_tile instead of site_info.
  
  # Validate calculation
  if (is.na(site_info$tc_home) || length(site_info$tc_home) == 0) {
    warning("Calculated tc_home is NA or missing; defaulting to 25C.")
    site_info$tc_home <- 25
  }
  
  return(site_info)
}

build_params_siml <- function(params_siml, forcing_years, makecheck){
  check_biomee_input_names(params_siml, "params_siml", allowed = biomee_allowed_input_names$params_siml)
  if ("spinup" %nin% names(params_siml))
    params_siml$spinup <- params_siml$spinupyears > 0
  else if (params_siml$spinup != (params_siml$spinupyears > 0)) {
    warning("Warning: spinup flag is deprecated. Please set spinupyears to 0 to disable spinup.")
    params_siml$spinup <- (params_siml$spinupyears > 0)
  }

  # Default value for nyeartrend
  if ("nyeartrend" %nin% names(params_siml)) {
    params_siml$nyeartrend <- forcing_years
  }
  # Default value for firstyeartrend
  # If not provided, we anchor to 0, meaning that spinup years are negative and transient years are positive.
  if ("firstyeartrend" %nin% names(params_siml)) {
    params_siml$firstyeartrend <- 0
  }
  # Default value for starvation_nsc_fraction and min_cohort_density_tree_ha
  if ("starvation_nsc_fraction" %nin% names(params_siml)) {
    params_siml$starvation_nsc_fraction <- 0.01
  }
  if ("min_cohort_density_tree_ha" %nin% names(params_siml)) {
    params_siml$min_cohort_density_tree_ha <- 0.25
  }
  # and check values of starvation_nsc_fraction, min_cohort_density_tree_ha
  for (name in c("starvation_nsc_fraction", "min_cohort_density_tree_ha")) {
    value <- params_siml[[name]]
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || (value < 0 && value != -1)) {
      stop(sprintf("'params_siml$%s' must be nonnegative or -1 to disable it.", name))
    }
  }
  # Default value for species_recovery_years (-1: no species recovery), and check of its value
  if ("species_recovery_years" %nin% names(params_siml)) {
    params_siml$species_recovery_years <- -1
  }
  value <- params_siml$species_recovery_years
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || (value < 1 && value != -1) ||
      value != round(value)) {
    stop("'params_siml$species_recovery_years' must be a whole number of years >= 1, or -1 to disable it.")
  }

  # Types of photosynthesis model
  if (params_siml$method_photosynth == "gs_leuning") {
    params_siml$code_method_photosynth <- 1
    if (is.null(params_siml$steps_per_day))
      stop(
        "Parameter 'steps_per_day' is required."
      )
  } else if (params_siml$method_photosynth == "pmodel") {
    params_siml$code_method_photosynth <- 2
    if (is.null(params_siml$steps_per_day))
      params_siml$steps_per_day <- 1
    else if (params_siml$steps_per_day > 1) {
      stop(
        "run_biomee_f_bysite: time step must be daily
         for P-model photosynthesis setup."
      )
    }
  } else {
    stop(
      paste("run_biomee_f_bysite:
            params_siml$method_photosynth not recognised:",
        params_siml$method_photosynth))
  }

  # Types of mortality formulations
  params_siml$code_method_mortality <- switch(params_siml$method_mortality,
    "cstarvation"    = 1,
    "growthrate"     = 2,
    "dbh"            = 3,
    "const_selfthin" = 4,
    "bal"            = 5
  )
  if (is.null(params_siml$code_method_mortality)) {
    stop(
      paste("run_biomee_f_bysite: params_siml$method_mortality not recognised:",
        params_siml$method_mortality))
  }
  if (makecheck) {

    if (params_siml$nyeartrend < forcing_years) {
      warning(sprintf(
        "Info: provided value of nyeartrend is less than the number of years of forcing data (%i). Only the first %i will be used.",
        forcing_years, params_siml$nyeartrend))
    }
    if (params_siml$nyeartrend > forcing_years) {
      warning(sprintf(
        "Info: provided value of nyeartrend is greater than the number of years of forcing data (%i). The final year will be repeated as much as needed.",
        forcing_years))
    }
  }

  if ("do_daily_diagnostics" %nin% names(params_siml)) {
    params_siml$do_daily_diagnostics <- TRUE
  }

  return(params_siml)
}

build_params_tile <- function(params_tile){
  check_biomee_input_names(params_tile, "params_tile", allowed = biomee_allowed_input_names$params_tile)
  # a) Ensure certain unused legacy parameters (if provided) are NA.
  # If any other value is received an error is emitted.
  # If not provided set them to NA.
  must_be_NA_or_missing <- c("GR_factor")
  params_that_should_be_NA <- lapply(seq_len(nrow(params_tile)), function(it){
      params_tile[it,] |> dplyr::select(any_of(must_be_NA_or_missing))}) %>% bind_rows()
  
  if (any(!is.na(params_that_should_be_NA))){
    offending <- which(!is.na(params_that_should_be_NA), arr.ind=TRUE, useNames = TRUE)
    
    colnam <- colnames(params_that_should_be_NA)
    offending_species    <- paste0(unique(sort(offending[,'row'])), collapse = ", ") # species
    offending_parameters <- paste0(unique(colnam[offending[,'col']]), collapse = ", ") # parameter
    stop(sprintf("Legacy parameters are unused and must be set to NA in 'params_tile'.\nThis concerns parameters: (%s) and species (%s)",
                    offending_parameters, offending_species))
  }
  
  # If parameters are missing add them as NA
  params_tile[, must_be_NA_or_missing] <- NA

  # Default values (of formerly hard-coded)
  if ("tau_acclim" %nin% names(params_tile)) {
    params_tile$tau_acclim <- 30.0  # days, acclimation time scale of p-model (vcmax, jmax)
  }
  if ("CN0metabolicL" %nin% names(params_tile)) { # !===== Soil SOM reference C/N ratios
    params_tile$CN0metabolicL <- 15.0 # Soil SOM reference C/N ratios (fast, i.e. metabolic part of litter)
  }
  if ("CN0structuralL" %nin% names(params_tile)) { # !===== Soil SOM reference C/N ratios
    params_tile$CN0structuralL <- 40.0 # Soil SOM reference C/N ratios (fast, i.e. structural part of litter)
  }
  if ("canopy_storage" %nin% names(params_tile)) {
    params_tile$canopy_storage <- NA_real_ # mm per unit LAI; NA: no interception of rain by the canopy (as before)
  }
  return(params_tile)
}
build_params_species <- function(params_species, params_tile_arg = NULL){
  check_biomee_input_names(params_species, "params_species", allowed = biomee_allowed_input_names$params_species)
  # a) Ensure params_species$LMA >= params_tileLMAmin
  if (!is.null(params_tile_arg)){ # only check if provided
    if (!all(params_species$LMA >= params_tile_arg$LMAmin)){stop("LMA of all species must be >= LMAmin")}
  }

  # b) Ensure certain unused legacy parameters (if provided) are NA.
  # If any other value is received an error is emitted.
  # If not provided set them to NA.
  must_be_NA_or_missing <- c("Vmax",'alphaBM','leafLS','lAImax','CNleaf0','gamma_L','Vannual','betaOFF','betaON','leaf_size')
  params_that_should_be_NA <- lapply((nrow(params_species)), function(it){
      params_species[it,] |> dplyr::select(any_of(must_be_NA_or_missing))}) %>% bind_rows()
  
  if (any(!is.na(params_that_should_be_NA))){
    offending <- which(!is.na(params_that_should_be_NA), arr.ind=TRUE, useNames = TRUE)
    
    colnam <- colnames(params_that_should_be_NA)
    offending_species    <- paste0(unique(sort(offending[,'row'])), collapse = ", ") # species
    offending_parameters <- paste0(unique(colnam[offending[,'col']]), collapse = ", ") # parameter
    stop(sprintf("Legacy parameters are unused and must be set to NA in 'params_species'.\nThis concerns parameters: (%s) and species (%s)",
                    offending_parameters, offending_species))
  }
  
  # If parameters are missing add them as NA
  params_species[, must_be_NA_or_missing] <- NA

  # Default values (of formerly hard-coded)
  # TODO: add these to parameters documentation
  if ("kphio" %nin% names(params_species)) {
    params_species$kphio <- 0.05  # ! quantum yield efficiency at optimal temperature, phi_0 (Stocker et al., 2020 GMD Eq. 10)
  }
  if ("beta" %nin% names(params_species)) {
    params_species$beta <- 146.0 # unit cost of carboxylation
  }
  if ("rd_to_vcmax" %nin% names(params_species)) {
    params_species$rd_to_vcmax <- 0.014 # Ratio of Rdark to Vcmax25, number from Atkin et al., 2015 for C3 herbaceous
  }
  if ("kc_jmax" %nin% names(params_species)) {
    params_species$kc_jmax <- 0.41  # Jmax cost ratio
  }
  if ("kphio_par_a" %nin% names(params_species)) {
    params_species$kphio_par_a <- 0.0   # shape parameter of temperature-dependency of quantum yield efficiency
  }
  if ("kphio_par_b" %nin% names(params_species)) {
    params_species$kphio_par_b <- 25.0  # optimal temperature of quantum yield efficiency
  }
  if ("extinct" %nin% names(params_species)) { # !===== Photosynthesis
    params_species$extinct <- 0.75 # (TODO: same as kappa below) light extinction coefficient in the canopy for photosynthesis (Beer's law)
  }
  if ("kappa" %nin% names(params_species)) { # !===== Photosynthesis
    params_species$kappa <- 0.5  # light extinction coefficient in the canopy for photosynthesis (Beer's law)
  }
  if ("A_mort" %nin% names(params_species)) {
    params_species$A_mort <- 9.0 # A coefficient in understory mortality rate correction, year-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH)))
  }
  if ("B_mort" %nin% names(params_species)) {
    params_species$B_mort <- -60.0 # B coefficient in understory mortality rate correction, m-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH)))
  }
  if ("f_LFR_max" %nin% names(params_species)) { # !===== Ensheng's growth parameters
    params_species$f_LFR_max <- 0.85 # Max fraction of total C growth that is allocated to leaves and fine root (remaining C growth used for seeds and DBH growth)
  }
  # Water limitation of the P-model: NA means no limitation (and no transpiration)
  if ("soilm_thetastar" %nin% names(params_species)) {
    params_species$soilm_thetastar <- NA_real_
  }
  if ("soilm_betao" %nin% names(params_species)) {
    params_species$soilm_betao <- NA_real_
  }
  with_water_limitation <- !is.na(params_species$soilm_thetastar) & !is.na(params_species$soilm_betao)
  if (any(with_water_limitation & is.na(params_species$root_zeta))) {
    stop("'params_species': species with water limitation (soilm_thetastar, soilm_betao) need root_zeta.")
  }
  # Bioclimatic limits (LPJ, Sitch et al., 2003): NA means no limit
  for (nm in c("tkmin_surv", "tkmin_est", "tkmax_est", "gdd5min_est")) {
    if (nm %nin% names(params_species)) {
      params_species[[nm]] <- NA_real_
    } else {
      params_species[[nm]] <- as.numeric(params_species[[nm]])
    }
  }
  # Minimum dormancy of deciduous species (days; Days_thld of BiomeESS): 0 means none (also NA, e.g. for evergreens)
  if ("days_dormant_min" %nin% names(params_species)) {
    params_species$days_dormant_min <- 0
  } else {
    params_species$days_dormant_min <- as.numeric(params_species$days_dormant_min)
    params_species$days_dormant_min[is.na(params_species$days_dormant_min)] <- 0
  }
  if (any(params_species$days_dormant_min < 0)) {
    stop("'params_species': days_dormant_min must be >= 0 (0: no minimum dormancy).")
  }
  return(params_species)
}

build_init_cohort <- function(init_cohort, params_species){
  check_biomee_input_names(init_cohort, "init_cohort", allowed = biomee_allowed_input_names$init_cohort)
  if ("init_cohort_species" %nin% names(init_cohort)) {
    stop("'init_cohort' must contain 'init_cohort_species'.")
  }
  if (nrow(params_species) < 1L) {
    stop("'params_species' must contain at least one species.")
  }

  # get idx of params_species for each cohort
  if (any(init_cohort$init_cohort_species < 1L) || any(init_cohort$init_cohort_species > nrow(params_species))) {
    stop(sprintf(
      "'init_cohort_species' must contain integer row indices referring to rows of 'params_species' (valid range: 1 to %d).",
      nrow(params_species)))
  }

  # repeat params for each cohorts: cohort_params has one row per cohort, with species parameters
  init_cohort$init_cohort_species <- as.integer(init_cohort$init_cohort_species)
  cohort_params <- params_species[init_cohort$init_cohort_species, , drop = FALSE]

  if ("init_cohort_age" %nin% names(init_cohort)) {
    init_cohort$init_cohort_age <- 0.0  # former default: initialize at 0 years old
  }
  
  # This function is needed for defaults of initial NSC or NSN values (if not provided):
  init_bl_max_br_max <- function(init_cohort, arg_cohort_params){
    # This is now copied to R layer to recover previous default
    btot <- with(init_cohort, init_cohort_bHW + init_cohort_bsw)
    
    # get species params for calculation
    alphaBM <- with(arg_cohort_params,
                    rho_wood * taperfactor * pi/4. * alphaHT)
    thetaBM <- arg_cohort_params$thetaBM
    alphaCA <- arg_cohort_params$alphaCA
    thetaCA <- arg_cohort_params$thetaCA
    LMA     <- arg_cohort_params$LMA
    LAImax  <- pmax(0.5, arg_cohort_params$LAI_light)
    phiRL   <- arg_cohort_params$phiRL
    SRA     <- with(arg_cohort_params,
                    2.0/(root_r * rho_FR))
    
    # calculate bl_max and br_max to derive previous default NSC or NSN:
    DBH <- (btot / alphaBM)^( 1.0/thetaBM )
    crownarea <- alphaCA * DBH^thetaCA
    layer <- 1 # here we assume all cohorts are layer 1, ideally we would have to compute layers
    
    bl_max <- LMA   * LAImax     * crownarea / layer
    br_max <- phiRL * LAImax/SRA * crownarea / layer
    
    return(list(bl_max = bl_max, br_max = br_max))
  }
  
  # set default initial C values of vegetation pools
  res <- init_bl_max_br_max(init_cohort, cohort_params)
  if ("init_cohort_nsc" %nin% names(init_cohort)) {
    
    init_cohort$init_cohort_nsc <- 2.0 * (res$bl_max + res$br_max) # former default: initialize to value based on bl_max and br_max
  }

  # set default initial N values of vegetation pools
  curr_CNroot0 <- cohort_params$CNroot0
  curr_CNsw0   <- cohort_params$CNsw0
  curr_CNwood0 <- cohort_params$CNwood0
  curr_CNseed0 <- cohort_params$CNseed0
  curr_CNleaf0 <- with(cohort_params,
                       # This is now copied to R layer to recover previous default
                       {LNA = LNbase + LMA/CNleafsupport
                       CNleaf0 = LMA/LNA
                       CNleaf0})
  
  if ("init_cohort_nsc_n14" %nin% names(init_cohort)) { # init_cohort_nsn
    init_cohort$init_cohort_nsc_n14 <- 5.0 * (res$bl_max/curr_CNleaf0 + res$br_max/curr_CNroot0) # former default: initialize to value based on bl_max and br_max
  }
  if ("restart_status" %nin% names(init_cohort)) {
    init_cohort$restart_status <- -9999.0
  }
  if ("restart_layer" %nin% names(init_cohort)) {
    init_cohort$restart_layer <- -9999.0
  }
  if ("restart_firstlayer" %nin% names(init_cohort)) {
    init_cohort$restart_firstlayer <- -9999.0
  }
  if ("restart_gdd" %nin% names(init_cohort)) {
    init_cohort$restart_gdd <- NA_real_
  }
  if ("restart_leaf_age" %nin% names(init_cohort)) {
    init_cohort$restart_leaf_age <- NA_real_
  }
  if ("restart_topyear" %nin% names(init_cohort)) {
    init_cohort$restart_topyear <- NA_real_
  }
  if ("restart_bl_max" %nin% names(init_cohort)) {
    init_cohort$restart_bl_max <- NA_real_
  }
  if ("restart_br_max" %nin% names(init_cohort)) {
    init_cohort$restart_br_max <- NA_real_
  }
  if ("restart_ndm" %nin% names(init_cohort)) {
    init_cohort$restart_ndm <- NA_real_
  }
  if ("init_cohort_bl_n14" %nin% names(init_cohort)) { # TODO: rename to clearer: init_cohort_pleaf_n14
    init_cohort$init_cohort_bl_n14 = init_cohort$init_cohort_bl / curr_CNleaf0       # former default
  }
  if ("init_cohort_br_n14" %nin% names(init_cohort)) { # TODO: rename to clearer: init_cohort_proot_n14
    init_cohort$init_cohort_br_n14 = init_cohort$init_cohort_br / curr_CNroot0       # former default
  }
  if ("init_cohort_bsw_n14" %nin% names(init_cohort)) { #TODO: rename to clearer:  init_cohort_psapw_n14
    init_cohort$init_cohort_bsw_n14 = init_cohort$init_cohort_bsw / curr_CNsw0       # former default
  }
  if ("init_cohort_bHW_n14" %nin% names(init_cohort)) { # TODO: rename to clearer: init_cohort_pwood_n14
    init_cohort$init_cohort_bHW_n14 = init_cohort$init_cohort_bHW / curr_CNwood0     # former default
  }
  if ("init_cohort_seedC_n14" %nin% names(init_cohort)) { # TODO: rename to clearer: init_cohort_pseed_n14
    init_cohort$init_cohort_seedC_n14 = init_cohort$init_cohort_seedC / curr_CNseed0 # former default
  }
  
  return(init_cohort)
}

build_init_soil <- function(init_soil, init_cohort, params_tile){
  check_biomee_input_names(init_soil, "init_soil", allowed = biomee_allowed_input_names$init_soil)
  if ("init_fast_soil_N" %nin% names(init_soil)) {
    init_soil$init_fast_soil_N = init_soil$init_fast_soil_C / params_tile$CN0metabolicL # former default
  }
  if ("init_slow_soil_N" %nin% names(init_soil)) {
    init_soil$init_slow_soil_N = init_soil$init_slow_soil_C / params_tile$CN0structuralL # former default
  }
  if ("init_pmicr_C" %nin% names(init_soil)) {
    init_soil$init_pmicr_C = 0.0 # former default
  }
  if ("init_pmicr_d13C" %nin% names(init_soil)) {
    init_soil$init_pmicr_d13C = -9999.0 # former default
  }
  if ("init_pmicr_N" %nin% names(init_soil)) {
    init_soil$init_pmicr_N = 0.0 # former default
  }
  if ("init_wcl1" %nin% names(init_soil)) {
    init_soil$init_wcl1 = params_tile$FLDCAP # former default
  }
  if ("init_wcl2" %nin% names(init_soil)) {
    init_soil$init_wcl2 = params_tile$FLDCAP # former default
  }
  if ("init_wcl3" %nin% names(init_soil)) {
    init_soil$init_wcl3 = params_tile$FLDCAP # former default
  }
  if ("init_N0_ecosystem" %nin% names(init_soil)) { # this is used for nitrogen workaround
    Ntot_soil <- init_soil$init_pmicr_N + init_soil$init_fast_soil_N + init_soil$init_slow_soil_N + init_soil$init_Nmineral # kgN/m2
    N_in_each_cohort <- with(init_cohort,
         init_cohort_nindivs * # tree/m2
           (init_cohort_nsc_n14 + init_cohort_bl_n14 + init_cohort_br_n14 +     # kgN per tree
            init_cohort_bsw_n14 + init_cohort_bHW_n14 + init_cohort_seedC_n14))
    Ntot_plant <- sum(N_in_each_cohort)
    Ntot <- Ntot_soil + Ntot_plant
    init_soil$init_N0_ecosystem = Ntot # former default: sum of the initialized soil and plant pools
  }
  if ("restart_tk_pheno" %nin% names(init_soil)) {
    init_soil$restart_tk_pheno <- NA_real_
  }
  # if ("restart_vegn_gdd" %nin% names(init_soil)) {
  #   init_soil$restart_vegn_gdd <- NA_real_
  # }
  return(init_soil)
}

build_forcing <- function(forcing){
  check_biomee_input_names(forcing, "forcing",
                           required = c("date", "ppfd", "temp", "vpd",
                                        "rain", "wind", "patm", "co2"))
  if (!(inherits(forcing$date, "Date") || inherits(forcing$date, "POSIXt")) ||
      any(!is.finite(as.numeric(forcing$date)))) {
    stop("'forcing$date' must contain finite Date or POSIXt values without missing dates.",
         call. = FALSE)
  }
  # Repeated dates are valid for subdaily forcing; backwards dates are not.
  if (is.unsorted(forcing$date)) {
    stop("'forcing$date' must be in chronological order.", call. = FALSE)
  }

  # Broad terrestrial bounds also catch unit mistakes (kPa instead of Pa,
  # Kelvin instead of deg C) and -9999 sentinels. Never fill or clip here:
  # repairs belong in the data preparation pipeline, not in the model runner.
  limits <- list(
    ppfd = c(0, Inf), 
    temp = c(-100, 100), 
    vpd = c(0, Inf),
    rain = c(0, Inf), 
    wind = c(0, Inf), 
    patm = c(10000, 120000),
    co2 = c(1, Inf)
  )
  units <- c(
    ppfd = "mol m-2 s-1", 
    temp = "deg C", 
    vpd = "Pa",
    rain = "mm s-1", 
    wind = "m s-1", 
    patm = "Pa", 
    co2 = "ppm")
  problems <- character()
  for (variable in names(limits)) {
    values <- forcing[[variable]]
    bounds <- limits[[variable]]
    if (!is.numeric(values) || !is.null(dim(values))) {
      problems <- c(
        problems, 
        sprintf("'%s' must be a numeric vector (%s).", variable, units[[variable]]))
      next
    }
    invalid <- !is.finite(values) | values < bounds[1] | values > bounds[2]
    rows <- which(invalid)
    if (length(rows)) {
      examples <- head(rows, 5L)
      locations <- sprintf("row %d (%s): %s", 
                           examples,
                           as.character(forcing$date[examples]),
                           format(values[examples], 
                           trim = TRUE))
      rule <- sprintf("finite and in [%s, %s]", bounds[1], bounds[2])
      problems <- c(
        problems, 
        sprintf(
          "'%s' must be %s %s; %d invalid value(s): %s%s.",
          variable, rule, units[[variable]], length(rows), paste(locations, collapse = "; "), 
          if (length(rows) > 5L) "; ..." else ""))
    }
  }
  if (length(problems)) {
    stop(paste(c("Invalid BiomeE forcing:", problems), collapse = "\n"), call. = FALSE)
  }
  return(forcing)
}

prepare_params_siml <- function(params_siml){
  params_siml <- params_siml %>% dplyr::select(
    "spinup", # Dummy argument
    "spinupyears",
    "recycle",
    "firstyeartrend",
    "nyeartrend",
    "steps_per_day",
    "do_U_shaped_mortality",
    "do_closedN_run",
    "code_method_photosynth",
    "code_method_mortality",
    "do_daily_diagnostics",
    "starvation_nsc_fraction",
    "min_cohort_density_tree_ha",
    "species_recovery_years"
  )

  return(params_siml)
}

build_init_lu <- function(init_lu) {
  # If init_lu is null, we create a dummy LU initial state containing only one state (with a fraction of 1)
  if (is.null(init_lu))
    init_lu <- data.frame(name = c("primary"), fraction = c(1.0))

  return(init_lu)
}

prepare_init_lu <- function(init_lu){
  if (!"preset" %in% names(init_lu)) {
    init_lu <- init_lu %>% dplyr::mutate(preset = 'unmanaged')
  }
  if (!"extra_N_input" %in% names(init_lu)) {
    init_lu <- init_lu %>% dplyr::mutate("extra_N_input" = dplyr::recode_values(
      "preset",
      "cropland" ~ 0.01,
      default = 0.0
    ))
  }
  if (!"extra_turnover_rate" %in% names(init_lu)) {
    init_lu <- init_lu %>% dplyr::mutate("extra_turnover_rate" = dplyr::recode_values(
      "preset",
      "cropland" ~ 0.2,
      default = 0.0
    ))
  }
  if (!"oxidized_litter_fraction" %in% names(init_lu)) {
    init_lu <- init_lu %>% dplyr::mutate("oxidized_litter_fraction" = dplyr::recode_values(
      "preset",
      "cropland" ~ 0.9,
      "pasture" ~ 0.4,
      default = 0.0
    ))
  }
  init_lu <- init_lu %>% dplyr::mutate(
    "vegetated" = dplyr::recode_values(
      "preset",
      "urban" ~ FALSE,
      default = TRUE
    )
  )
  init_lu <- init_lu %>% dplyr::select(
    "fraction",
    "vegetated",
    "extra_N_input",
    "extra_turnover_rate",
    "oxidized_litter_fraction"
  )

  return(init_lu)
}

build_luc_forcing <- function(luc_forcing, n_lu) {
  # If luc is null, we create  dummy LU transition matrix containing one all-zero transition
  if (is.null(luc_forcing))
    luc_forcing <- array(rep(0, n_lu^2), c(n_lu, n_lu, 1))
  else if (length(luc_forcing[, 1, 1]) != n_lu | length(luc_forcing[1, , 1]) != n_lu)
    stop(
      paste("run_biomee_f_bysite: the first two dimensions of 'luc_forcing' must be equal to the dimension of 'init_lu'. Got ",
        length(luc_forcing[, 1, 1]), " x ", length(luc_forcing[1, , 1]), " instead of ", n_lu, " x ", n_lu, ".")
    )

  return(luc_forcing)
}

prepare_luc_forcing <- function(luc_forcing) {
  return(luc_forcing)
}

prepare_forcing <- function(forcing) {
  forcing <- forcing %>%
    dplyr::mutate(d13c_atm = -8.4) %>% # xxx demo: hold constant. should be provided by user
    select(
      "ppfd",
      "temp",
      "vpd",
      "rain",
      "wind",
      "patm",
      "co2",
      "d13c_atm"
    )
  return(forcing)
}

prepare_site_info <- function(site_info){
  site_info <- site_info %>% dplyr::select(
    "lon",
    "lat",
    "elv",
    "tc_home"
  )
  return(site_info)
}

prepare_init_cohort <- function(init_cohort){
  if ("init_n_cohorts" %in% names(init_cohort)) {
    warning("Warning: Ignoring column 'init_n_cohorts' under 'init_cohort' in drivers. It has been phased out and should be removed from drivers.")
  }

  if (!"lu_index" %in% names(init_cohort)) {
    init_cohort <- init_cohort %>% dplyr::mutate("lu_index" = 0)
  }

  init_cohort <- init_cohort %>% dplyr::select(
    "init_cohort_species",
    "init_cohort_nindivs",
    "init_cohort_age",
    # initial carbon pools in vegetation:
    "init_cohort_bl",
    "init_cohort_br",
    "init_cohort_bsw",
    "init_cohort_bHW",
    "init_cohort_seedC",
    "init_cohort_nsc",
    # initial nitrogen pools in vegetation:
    "init_cohort_bl_n14",
    "init_cohort_br_n14",
    "init_cohort_bsw_n14",
    "init_cohort_bHW_n14",
    "init_cohort_seedC_n14",
    "init_cohort_nsc_n14",
    # land use:
    "lu_index",
    # optional restart state:
    "restart_status",
    "restart_layer",
    "restart_firstlayer",
    "restart_gdd",
    "restart_leaf_age",
    "restart_topyear",
    "restart_bl_max",
    "restart_br_max",
    "restart_ndm"
  )

  return(init_cohort)
}

prepare_params_tile <- function(params_tile){
  params_tile <- params_tile %>% dplyr::select(
    "soiltype",
    "FLDCAP",
    "WILTPT",
    "K1",
    "K2",
    "K_nitrogen",
    "MLmixRatio",
    "etaN",
    "LMAmin",
    "fsc_fine",
    "fsc_wood",
    "GR_factor", # NOTE: dummy parameter, must be NA
    "l_fract",
    "retransN",
    "f_initialBSW",
    "f_N_add",
    "tf_base",
    "tau_acclim",
    "CN0metabolicL",
    "CN0structuralL",
    "canopy_storage"
  )
  return(params_tile)
}

prepare_params_species <- function(params_species){
  params_species <- params_species %>% dplyr::select(
    "lifeform",
    "phenotype",
    "pt",
    "alpha_FR",
    "rho_FR",
    "root_r",
    "root_zeta",
    "Kw_root",
    "leaf_size", # NOTE: dummy parameter, must be NA
    "Vmax",  # NOTE: dummy parameter, must be NA
    "Vannual",  # NOTE: dummy parameter, must be NA
    "wet_leaf_dreg",
    "m_cond",
    "alpha_phot",
    "gamma_L",  # NOTE: dummy parameter, must be NA
    "gamma_LN",
    "gamma_SW",
    "gamma_FR",
    "tk_crit",
    "tk_crit_on",
    "gdd_crit",
    "betaON",  # NOTE: dummy parameter, must be NA
    "betaOFF",  # NOTE: dummy parameter, must be NA
    "alphaHT",
    "thetaHT",
    "alphaCA",
    "thetaCA",
    "alphaBM",  # NOTE: dummy parameter, must be NA
    "thetaBM",
    "seedlingsize",
    "maturalage",
    "v_seed",
    "mortrate_d_c",
    "mortrate_d_u",
    "LMA",
    "leafLS",  # NOTE: dummy parameter, must be NA
    "LNbase",
    "CNleafsupport",
    "rho_wood",
    "taperfactor",
    "lAImax",  # NOTE: dummy parameter, must be NA
    "tauNSC",
    "fNSNmax",
    "phiCSA",
    "CNleaf0",  # NOTE: dummy parameter, must be NA
    "CNsw0",
    "CNwood0",
    "CNroot0",
    "CNseed0",
    "Nfixrate0",
    "NfixCost0",
    "internal_gap_frac",
    "kphio",
    "phiRL",
    "LAI_light",
    "beta",
    "rd_to_vcmax",
    "kc_jmax",
    "kphio_par_a",
    "kphio_par_b",
    "extinct",
    "kappa", # TODO: extinct and kappa are actually the same parameter but used in different models with different default values
    "A_mort",
    "B_mort",
    "f_LFR_max",
    "soilm_thetastar", # NA: no water limitation
    "soilm_betao",     # NA: no water limitation
    "tkmin_surv",  # NA: no limit
    "tkmin_est",   # NA: no limit
    "tkmax_est",   # NA: no limit
    "gdd5min_est", # NA: no limit
    "days_dormant_min" # 0: no minimum dormancy
  )
  return(params_species)
}

prepare_init_soil <- function(init_soil){
  init_soil <- init_soil %>% dplyr::select(
    "init_fast_soil_C",
    "init_slow_soil_C",
    "init_Nmineral",
    "N_input", 
    "init_fast_soil_N", 
    "init_slow_soil_N", 
    "init_pmicr_C", 
    "init_pmicr_d13C", 
    "init_pmicr_N", 
    "init_wcl1", 
    "init_wcl2", 
    "init_wcl3",
    "init_N0_ecosystem",
    "restart_tk_pheno"
  )
}

daily_tile_output <- function(raw_data) {
  df <- as.data.frame(raw_data)
  colnames(df) <- c(
    "year",
    "doy",
    "Tk",
    "Tksoil",
    "Prcp",
    "SoilWater",
    "Transp",
    "Evap",
    "Runoff",
    "ws1",
    "ws2",
    "ws3",
    "LAI",
    "NPP",
    "GPP",
    "Rauto",
    "Rh",
    "NSC",
    "seedC",
    "leafC",
    "rootC",
    "sapwoodC",
    "heartwoodC",
    "NSN",
    "seedN",
    "leafN",
    "rootN",
    "sapwoodN",
    "heartwoodN",
    "mcrbC",
    "fastSOM",
    "slowSOM",
    "mcrbN",
    "fastSoilN",
    "slowSoilN",
    "mineralN",
    "N_uptk",
    "fAPAR"
  )
  return(df)
}

annual_tile_output <- function(raw_data, aggregated_LU = FALSE) {
  df <- as.data.frame(raw_data)
  col_names <- c(
    "year",
    "CAI",
    "LAI",
    "Density",
    "DBH",
    "Density12",
    "DBH12",
    "QMD12",
    "NPP",
    "GPP",
    "Rauto",
    "Rh",
    "Prcp",
    "SoilWater",
    "Transp",
    "Evap",
    "Runoff",
    "plantC",
    "soilC",
    "totC",
    "plantN",
    "soilN",
    "totN",
    "NSC",
    "seedC",
    "leafC",
    "rootC",
    "sapwoodC",
    "heartwoodC",
    "NSN",
    "seedN",
    "leafN",
    "rootN",
    "sapwoodN",
    "heartwoodN",
    "mcrbC",
    "fastSOM",
    "slowSOM",
    "mcrbN",
    "fastSoilN",
    "slowSoilN",
    "mineralN",
    "N_fxed",
    "N_uptk",
    "N_yrMin",
    "N_P2S",
    "N_loss",
    "totseedC",
    "totseedN",
    "Seedling_C",
    "Seedling_N",
    "MaxAge",
    "MaxVolume",
    "MaxDBH",
    "NPPL",
    "NPPW",
    "n_deadtrees",
    "c_deadtrees",
    "m_turnover",
    "c_turnover_time",
    "lu_fraction"
  )
  if (aggregated_LU) {
    col_names <- c(col_names,
      "prod_pool_1_C",
      "prod_pool_1_N",
      "prod_pool_2_C",
      "prod_pool_2_N",
      "Rprod_0_C",
      "Rprod_0_N",
      "Rprod_1_C",
      "Rprod_1_N",
      "Rprod_2_C",
      "Rprod_2_N")
  }
  colnames(df) <- col_names
  return(df)
}

restart_cohort_output <- function(raw_data){
  df <- as.data.frame(raw_data[, , 1, drop = TRUE])
  colnames(df) <- c(
    "init_cohort_species",
    "init_cohort_nindivs",
    "init_cohort_age",
    "init_cohort_bl",
    "init_cohort_br",
    "init_cohort_bsw",
    "init_cohort_bHW",
    "init_cohort_seedC",
    "init_cohort_nsc",
    "init_cohort_bl_n14",
    "init_cohort_br_n14",
    "init_cohort_bsw_n14",
    "init_cohort_bHW_n14",
    "init_cohort_seedC_n14",
    "init_cohort_nsc_n14",
    "lu_index",
    "restart_status",
    "restart_layer",
    "restart_firstlayer",
    "restart_gdd",
    "restart_leaf_age",
    "restart_topyear",
    "restart_bl_max",
    "restart_br_max",
    "restart_ndm"
  )

  df <- df[!is.na(df$init_cohort_species), , drop = FALSE]

  if (nrow(df) > 0) {
    df$init_cohort_species <- as.integer(df$init_cohort_species)
    df$lu_index <- as.integer(df$lu_index)
    df$restart_status <- as.integer(df$restart_status)
    df$restart_layer <- as.integer(df$restart_layer)
    df$restart_firstlayer <- as.integer(df$restart_firstlayer)
  }

  df
}

restart_soil_output <- function(raw_data){
  values <- as.numeric(raw_data[, 1])
  df <- as.data.frame(as.list(values))
  colnames(df) <- c(
    "init_fast_soil_C",
    "init_slow_soil_C",
    "init_Nmineral",
    "N_input",
    "init_fast_soil_N",
    "init_slow_soil_N",
    "init_pmicr_C",
    "init_pmicr_d13C",
    "init_pmicr_N",
    "init_wcl1",
    "init_wcl2",
    "init_wcl3",
    "init_N0_ecosystem",
    "restart_tk_pheno"
    #"restart_vegn_gdd"
  )
  
  df
}

# Warn if output_annual_cohorts misses cohorts: at most NCohortMax cohorts per year are reported. A year misses
# cohorts if it has NCohortMax cohorts and their stems do not add up to the stems of the tile.
warn_missing_cohorts <- function(output_annual_cohorts, output_annual_tile, n_cohort_max, tol = 1e-4){
  if (NROW(output_annual_cohorts) == 0) return(invisible(NULL))
  n_cohorts <- table(output_annual_cohorts$year)
  years_full <- as.numeric(names(n_cohorts)[n_cohorts >= n_cohort_max])
  if (length(years_full) == 0) return(invisible(NULL))
  stems_cohorts <- tapply(output_annual_cohorts$density, output_annual_cohorts$year, sum)[as.character(years_full)]
  stems_tile <- output_annual_tile$Density[match(years_full, output_annual_tile$year)]
  missing <- 1 - stems_cohorts / stems_tile
  years_missing <- years_full[!is.na(missing) & missing > tol]
  if (length(years_missing) > 0) {
    warning(sprintf(paste(
      "output_annual_cohorts misses cohorts in %i of %i years: there were more than NCohortMax = %i cohorts,",
      "up to %.1f%% of the stems are missing (years %s)"),
      length(years_missing), length(n_cohorts), n_cohort_max, 100 * max(missing, na.rm = TRUE),
      paste(c(utils::head(years_missing, 5), if (length(years_missing) > 5) "..."), collapse = ", ")),
      call. = FALSE)
  }
  invisible(years_missing)
}

annual_cohort_output <- function(raw_data){
  vars_annual_cohorts <- c(
    "cohort",      # ANNUAL_COHORTS_ID             =  1
    "year",        # ANNUAL_COHORTS_YEAR           =  2
    "cID",         # ANNUAL_COHORTS_CID            =  3
    "PFT",         # ANNUAL_COHORTS_PFT            =  4
    "layer",       # ANNUAL_COHORTS_LAYER          =  5
    "density",     # ANNUAL_COHORTS_DENSITY        =  6
    "flayer",      # ANNUAL_COHORTS_FLAYER         =  7
    "DBH",         # ANNUAL_COHORTS_DBH            =  8
    "dDBH",        # ANNUAL_COHORTS_DDBH           =  9
    "height",      # ANNUAL_COHORTS_HEIGHT         = 10
    "age",         # ANNUAL_COHORTS_AGE            = 11
    "BA",          # ANNUAL_COHORTS_BA             = 12
    "dBA",         # ANNUAL_COHORTS_DBA            = 13
    "Acrown",      # ANNUAL_COHORTS_ACROWN         = 14
    "Aleaf",       # ANNUAL_COHORTS_ALEAF          = 15
    "NSC",         # ANNUAL_COHORTS_NSC            = 16
    "NSN",         # ANNUAL_COHORTS_NSN            = 17
    "seedC",       # ANNUAL_COHORTS_SEED_C         = 18
    "leafC",       # ANNUAL_COHORTS_LEAF_C         = 19
    "rootC",       # ANNUAL_COHORTS_ROOT_C         = 20
    "sapwoodC",    # ANNUAL_COHORTS_SW_C           = 21
    "heartwoodC",  # ANNUAL_COHORTS_HW_C           = 22
    "treeG",       # ANNUAL_COHORTS_TREEG          = 23
    "fseed",       # ANNUAL_COHORTS_FSEED          = 24
    "fleaf",       # ANNUAL_COHORTS_FLEAF          = 25
    "froot",       # ANNUAL_COHORTS_FROOT          = 26
    "fwood",       # ANNUAL_COHORTS_FWOOD          = 27
    "NPP",         # ANNUAL_COHORTS_NPP            = 28
    "GPP",         # ANNUAL_COHORTS_GPP            = 29
    "Rauto",       # ANNUAL_COHORTS_RESP           = 30
    "N_uptk",      # ANNUAL_COHORTS_N_UPTK         = 31
    "N_fxed",      # ANNUAL_COHORTS_N_FIX          = 32
    "deathrate",   # ANNUAL_COHORTS_DEATHRATE      = 33
    "n_deadtrees", # ANNUAL_COHORTS_N_LOSS         = 34
    "c_deadtrees", # ANNUAL_COHORTS_C_LOSS         = 35
    "seedN",       # ANNUAL_COHORTS_SEED_N         = 36
    "leafN",       # ANNUAL_COHORTS_LEAF_N         = 37
    "rootN",       # ANNUAL_COHORTS_ROOT_N         = 38
    "sapwoodN",    # ANNUAL_COHORTS_SW_N           = 39
    "heartwoodN",  # ANNUAL_COHORTS_HW_N           = 40
    "leafC_max",   # ANNUAL_COHORTS_LEAF_C_MAX     = 41
    "Aleaf_max"    # ANNUAL_COHORTS_ALEAF_MAX      = 42
  )

  # biomeeout[[3]] === output_annual_cohorts      has dimension(NCohortMax, nt_annual_trans, nvars_annual_cohorts, n_lu)
  # raw_data === biomeeout[[3]][,,,lu,drop=FALSE] has dimension(NCohortMax, nt_annual_trans, nvars_annual_cohorts)
  
  # Flatten 3D array 'raw_data' to a 2D data.frame
  # - columns correspond to dimension[3] (nvars_annual_cohorts)
  # - rows correspond to dimension[1] * dimension[2] (NCohortMax * nt_annual_trans)
  # - n_lu (in 4D array) is 
  dimensions <- dim(raw_data)
  dim(raw_data) <- c(prod(dimensions[1:2]), dimensions[3]) # reshape
  df <- as.data.frame(raw_data)
  colnames(df) <- vars_annual_cohorts

  ## drop rows (cohorts) with no values
  df$year[df$year <= 0] <- NA
  df <- df[!is.na(df$year), ]


  # remove confusing cohort column: 
  # #' \item{cohort}{An index of the cohorts (unused, since this changes from year to year.)}
  df <- df[, "cohort" != colnames(df)]

  return(df)
}

.onUnload <- function(libpath) {
  library.dynam.unload("rsofun", libpath)
}
