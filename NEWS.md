# rsofun (development version)

## BiomeEP: New features
* C4 photosynthesis with `method_photosynth = "pmodel"`, for species with `pt` 1 (before, only the `gs_leuning` option
  used `pt`, and all species were C3 with the P-model; see also the breaking changes):
  - The quantum yield has the temperature response of C4 of the P-model (`kphio_par_a` and `kphio_par_b` are not used):
    `kphio * 8 * (-0.008 + 0.00375 T - 0.000058 T^2)`, at most 0.42 `kphio`. Use `kphio` 0.125 for the calibrated yield.
  - No photorespiration and no CO2 limitation of GPP.
  - `ci/ca`, for the transpiration, follows from the same optimality as for C3, with a lower `beta` (e.g. 146/9), as
    now also in the P-model without BiomeE (see its breaking changes).
  - The 13C discrimination is still that of C3 plants, i.e. too high for C4.
* Optional minimum dormancy of deciduous species, by the new `params_species` column `days_dormant_min` (days;
  default `0`: none, as before; `NA` counts as `0`), as `Days_thld` of BiomeESS (Weng; 60 days there): after leaf-off,
  leaf-on is possible, and the growing degree days for leaf-on (`gdd_crit`) count, only after this many days. With 0,
  the growing degree days count from leaf-off, so that a few warm weeks after leaf-off turn the leaves on again in autumn,
  and these leaves then stay on through the winter (until `gdd_crit + 600` growing degree days after the last
  leaf-off). The days since leaf-off are kept in restarts (`init_cohort` / `restart_init_cohort` column `restart_ndm`).
* Optional interception of rain by the canopy, by the new `params_tile` column `canopy_storage` (mm per unit LAI and
  time step; default `NA`: no interception, as before): the canopy holds up to `canopy_storage * LAI` of the rain of a
  time step, which evaporates in the same time step, at most at the Priestley-Taylor rate of the shortwave radiation
  absorbed by the canopy. It does not reach the soil, and is reported with the soil evaporation (output `Evap`).
* Runs with several LUs (`init_lu`, `luc_forcing`) also return, for each LU, the trees immediately before the
  LU transitions of each transient year (`output_luc_pretransition`): their wood C (sapwood + heartwood, 
  kg C m-2 of the LU) and stems (ha-1 of the LU) in the 20 DBH classes of D-BEN, as matrices [year, class]. 
  Times the fraction of a transition (`luc_forcing`), they give the trees it removes, e.g. to report the 
  mortality from harvest and land clearing by size class. All other outputs are unchanged.
* Optional species recovery, by the new `params_siml` column `species_recovery_years` (default `-1`: off, 
  as before), as `do_RecoverSP` and `FreqY0` of BiomeESS (`vegn_species_recovery()`, Weng 2018): every 
  `species_recovery_years` simulation years, at the end of the year, the cohorts of `init_cohort` (rows 
  without restart state) whose species has no cohort left in the tile and can establish in the climate of 
  the gridcell (bioclimatic limits) are seeded again as at a cold start. A species whose cohorts all have a 
  density at or below `min_cohort_density_tree_ha` counts as died out, and these cohorts are removed first 
  (the low-density cleanup keeps them while no other cohort exceeds it). Their C and N are taken from the slow
  soil pool, at most 99% of it; the rest enters from outside the tile. Without it, a species that died out 
  (e.g. in a drought year) never came back, as seedlings come only from the seeds of the tile.
* Optional water limitation of BiomeE with P-model photosynthesis, by the new `params_species` columns
  `soilm_thetastar` and `soilm_betao` (default `NA`: no water limitation and no transpiration, as before):
  - `soilm_thetastar` is in mm of plant-available water, as in the P-model without BiomeE, capped at the
    plant-available capacity `(FLDCAP - WILTPT) * 2000` mm (as in the phydro branch of rsofun).
  - GPP is multiplied by the soil moisture stress function of the P-model (`calc_soilmstress()`, Stocker et al., 2020) 
    of the plant-available water of the root zone in mm: the relative water of BiomeE's soil layers (0 at `WILTPT`,
    1 at `FLDCAP`), weighted by the root fractions from `root_zeta` (then required), times that capacity.
  - Leaf respiration is not reduced. 
  - Cohorts transpire `1.6 GPP VPD / (ca - ci)` (stomatal conductance of the P-model at that GPP), at most their
    water supply. The supply comes from the same `water_supply_layer()` as for `method_photosynth = "gs_leuning"`, 
    but without its root conductance limit (`Kw_root` is not used): at most 25% of the plant-available water of 
    a layer per time step, shared by fine root area among the cohorts with leaves and water limitation.
    [[ Currently outcommented: Where the supply limits transpiration, GPP is reduced in proportion. ]]
  - With daily time steps the daily mean VPD is used, so transpiration is likely underestimated.
* Cohorts are now less aggressively merged. Cohort merging is needed for 
  lowering memory footprint of a simulation. Criteria for merging eligibility 
  of two cohorts now use modified limits for DBH differences:
  - for trees below 5 cm: criteria _remain as before_: i.e. either <= 0.001 m or <= 20%, and
  - for trees above 5 cm: criteria were changed to absolute DBH difference of < 0.01 m. 
    (NOTE: actually for numerical reasons used thresholds are <= 0.009 m and <= 18%)
* Added `output_daily_tile$Tksoil` and `output_daily_tile$fAPAR`, i.e. daily output of soil temperature and fAPAR on tile level.
* Added `output_annual_cohorts$leafC_max` and `output_annual_cohorts$Aleaf_max`: the maximum leaf C and leaf area
  per tree during the year (of the daily states and the end-of-year state), e.g. for the annual maximum LAI of
  deciduous trees, which have no leaves at the end of the year. Available without daily output.
* `output_annual_cohorts` (and the restart state) report up to 300 instead of 50 cohorts per year
  (`NCohortMax`). Further cohorts are still missing from the output, now with a warning.
* Added parameters allowing restarting a previous simulation where it has ended:
  * Added missing state variables to `output_annual_cohorts`:
    `seedN`,`leafN`,`rootN`,`sapwoodN`,`heartwoodN` (note d13C currently still not output)
  * Added optional parameter `init_cohort$init_cohort_age` to specify a corresponding 
    initial age distribution in years (default = 0). Default ensures backwards compatibility.
    Age affects reproduction through `params_species$matural_age`
  * Added optional parameter to `init_cohort`, to enable specification of initial plant
    nitrogen pools. Namely: `init_cohort_bl_n14`, `init_cohort_br_n14`,
    `init_cohort_bsw_n14`,`init_cohort_bHW_n14`,`init_cohort_seedC_n14`,
    `init_cohort_nsc_n14`. If not provided, default values ensure backwards compatibility.
  * Added optional parameter to `init_soil`, to enable specification of initial soil
    nitrogen pools. Namely: `init_fast_soil_N`, `init_slow_soil_N`, `init_pmicr_C`, 
    `init_pmicr_d13C`, `init_pmicr_N`, `init_wcl1`, `init_wcl2`, `init_wcl3`, `init_N0_ecosystem`. 
    If not provided, default values ensure backwards compatibility.
* Added following optional parameters to `params_species`. Previously they were hardcoded. 
  If not provided, default values ensure backwards compatibility. The parameters are (default):
  `kphio`       (default = 0.05)  quantum yield efficiency at optimal temperature, mol mol-1.
  `beta`        (default = 146.0) unit cost ratio of carboxylation to transpiration, unitless.
  `rd_to_vcmax` (default = 0.014) Ratio of Rdark to Vcmax25, unitless.
  `kc_jmax`     (default = 0.41)  Jmax cost ratio, unitless . 
  `kphio_par_a` (default = 0.0)   shape parameter of temperature-dependency of quantum yield efficiency, degC-2.
  `kphio_par_b` (default = 25.0)  optimal temperature of quantum yield efficiency, degC.
  `extinct`     (default = 0.75)  (TODO: is it same as kappa below) light extinction coefficient in the canopy (Beer's law), unitless .
  `kappa`       (default = 0.5)   light extinction coefficient in the canopy (Beer's law), unitless .
  `A_mort`      (default = 9.0)   A coefficient in understory mortality rate correction, year-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH))).
  `B_mort`      (default = -60.0) B coefficient in understory mortality rate correction, m-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH))).
  `f_LFR_max`   (default = 0.85)  Max fraction of total C growth that is allocated to leaves and fine root (remaining C growth used for seeds and DBH growth), unitless.
* Added following optional parameters to `params_siml`. Previously they were hardcoded. 
  If not provided, default values ensure backwards compatibility. The parameters are (default):
  `starvation_nsc_fraction`    (default = 0.01)          threshold for (background) carbon 
  starvation whenever NSC as a fraction of bl_max is below that. Note that this process is 
  separate from the additional process defined by `method_mortality = "cstarvation"`.
  `min_cohort_density_tree_ha` (default = 0.25 trees/ha) lower threshold for low-density cohort cleanup
  
  Set either threshold to `-1` to disable its process. Existing drivers retain the previous default
  thresholds.
## BiomeEP: (Potentially) Breaking changes
* Species with `pt` 1 are now C4 also with `method_photosynth = "pmodel"`, e.g. the grass (species 1) of the example
  drivers. They need other values of `kphio` and `beta` than C3 species, e.g. 0.125 and 146/9: with those of
  C3 (0.05 and 146, also the defaults) they hardly grow. Set `pt` to 0 to keep them as C3.
* Bugfix: annual fluxes of grasses (GPP, NPP, respiration, transpiration, N uptake, and the annual maximum leaf C). 
  They are summed per plant and multiplied by the density at the end of the year, but at leaf-on the density of grasses
  is reset to plants of seedling size. The sums of the year before that day are now converted to the new density. 
  Before, the annual fluxes could be several times the sum of the daily fluxes (which were correct).
* Removed `kill_old_grass()`: it killed all grass cohorts older than 3 years as soon as the tile had any other cohort,
  e.g. a single tree seedling, so that grasses disappeared where trees could hardly grow (e.g. in tundra). 
  Grasses now die only by the same processes as trees, e.g. the background mortality (`mortrate_d_c`, `mortrate_d_u`).
  This changes the results of simulations with grasses, which can also have more cohorts and take longer.
* Grass cohorts of the same species are now merged at the end of the year if their DBH differs by less than about 20% 
  (as for small trees), if they are older than 0.5 years and all have leaves on or all are dormant. Before, they had to
  be older than 2 years and have the same DBH, so that grasslands could have many cohorts of almost the same size.
  This slightly changes the results of simulations with grasses, and makes those with much grass faster.
* Bugfix: crowns that grow beyond the ground area now share the light. The crowns are arranged into layers only
  at the end of the year and at leaf-on, and the crown area of a layer can exceed the ground area in between, mostly 
  that of grasses. Such a layer absorbed more than 100% of the light (`fAPAR` above 1). This also changes the results of
  trees, slightly.
* Bugfix: deciduous species (`phenotype` 0) no longer respire, every day of their dormancy, the growth respiration
  of the last day of the growing season. The growth respiration (`resg`) was to be reset when the leaves are off, 
  but only if `C_growth > 0`, which is reset at the end of every day and so was always 0 then. 
  The respiration in dormancy is now the maintenance respiration only (temperature-dependent). 
  Evergreen species are unchanged.
* Leaves of deciduous species (`phenotype` 0) that have stayed on longer than 
  the leaf life span (`c_LLS * LMA`, as for evergreens) now turn over as those 
  of evergreens, until new leaves bring their mean age below it again.
  Before, deciduous leaves never turned over while on, so tropical deciduous 
  trees, which the temperature-driven phenology never turns off, kept their 
  leaves for free. Growing seasons shorter than the leaf life span are unchanged.
* `run_biomee_f_bysite()` now reports unknown parameter column names in
  `params_siml`, `params_tile`, `params_species`, `init_cohort`, and `init_soil`
  instead of silently ignoring them. Missing required columns in `site_info`
  and `forcing`, and duplicate names in all seven inputs, are reported early.
  Extra site and forcing metadata remain supported. `forcing` is now checked 
  and errors on invalid numeric inputs (e.g. negative pressure).
* Removed dummy parameters in `params_species` for `run_biomee_f_bysite()`: 
  `Vmax`,`alphaBM`,`leafLS`,`lAImax`,`CNleaf0`,`gamma_L`,`Vannual`,
  `betaON`,`betaOFF`, `leaf_size` and in `params_tile`: `GR_factor`.
  If still provided, they must be NA, otherwise an error occurs.
* Removed parameter in `params_tile`  for `run_biomee_f_bysite()`: `par_mort_under` 
  and `par_mort`. Their effects can be fully specified by 
  `params_species%mortrate_d_u` and `params_species%mortrate_d_c` (for trees and for grasses)    

## BiomeEP: Non-Breaking changes
* Bugfixes: 
  * Bugfix: `init_soil$restart_tk_pheno` was not passed to Fortran (13 instead of 14 values), which read the 
    memory after the end of `init_soil` instead: the initial temperature for phenology (`tk_pheno`) of a cold 
    start was whatever value was there (unless NaN), and that of a restart was lost. Results (from year 1 on) 
    could depend on the previous use of memory by R, e.g. differ between sequential runs and `parallel::mclapply()`.
  * Bugfix: NaN in all pools when the P-model has no solution (NaN `chi` and `vcmax25`, e.g. at a damped 
    temperature of -43 deg C, under leaves of deciduous species that stay on in winter): GPP, leaf respiration, and transpiration of the cohort are now 0 in that time step.
  * Bugfix: NaN pools of a grass cohort without C or N left (e.g. starved in the understory) when its density 
    was reset to 0 at the start of the growing season (division by the density): its labile pool is now 0.
  * Bugfix: `phenotype` is now correctly taking into account, decoupling it from `LMA` (#329)
  * Bugfix: annual, cohort-level output had mixed up column names for variables:
    `NSN`,`seedC`,`leafC`,`rootC`,`sapwoodC`,`heartwoodC`
  * Bugfix: `init_cohort$init_cohort_nsc` is now correctly taken into account. To 
    remain backward-compatible, it was made optional. To recover previous behavior 
    do not provide this column.
  * Bugfix: `init_cohort$lu_index` is now correctly taken into account.
  * Bugfix: the water supply of `method_photosynth = "gs_leuning"` (`water_supply_layer()`) used an undefined
    scaling factor in soil layers without root water uptake potential (no effect on the package examples).
* Internals:
  * Added check (in the C wrapper) that the inputs have the number of columns that the Fortran code reads
  * Added check that all `species$LMA` >= `params_tile$LMAmin`
  * Added check that all `init_cohort$species` have a corresponding entry in `params_species`

## P-model: New features
* Rewritten `calib_sofun()` that can handle more diverse prior 
  distributions of the parameters to estimate (see internal function 
  `createMixedPrior()`) and that can parallelize multiple the MCMC chains.
  The old version is still available as `calib_sofun_legacy()`.
* Rewritten `cost_likelihood_pmodel()` now handling multiple 
  target variables that require to run either `run_pmodel_f_bysite()` or 
  `run_pmodel_onestep_f_bysite()`. Thus also requires a new data format for the
  `drivers` and `obs` arguments. See below under (non-)breaking changes for the new
  format. The old likelihood function is still available as `cost_likelihood_pmodel_legacy()`.
* Rewritten `cost_rmse_pmodel()` similarly as `cost_likelihood_pmodel()` (see above).
* `runread_pmodel()` can now run onestep and daily model thanks to the new 
  `drivers` format. If the old format is used it is implicitly assuming daily 
  runs were requested. Output of `runread_pmodel()` can be split based on columns 
  present in the `data` column: 
  `df |> rowwise() |> filter("vcmax_mod_molm2s" %in% names(data)) |> ungroup()` or
  `df |> rowwise() |> filter("date" %in% names(data)) |> ungroup()`
* `pmodel_drivers` and `pmodel_validation` contain now additional sites and a 
  mix of `daily` as well as `onestep` model runs. Note that the data of 
  site `FR-Pue` were updated in FDK, so that the forcing data has slightly 
  changed and also `whc` of `FR-Pue` was modified from 432 to 260 mm.
* The old `p_model_drivers_vcmax25` and `p_model_validation_vcmax25` were 
  removed. The old `p_model_drivers` and `p_model_validation` were renamed to 
  `p_model_oldformat_drivers` and `p_model_oldformat_validation`.  See 
  below how to transform between new and old formats.
* Output of `run_pmodel_f_bysite()` (and consequently that of `runread_pmodel()`) 
  has been transformed into `tibble` for consistency

## P-model: (Potentially) Breaking changes
* C4 photosynthesis (`lgr4` of daily and `lc4` of onestep runs) now has an optimal `ci/ca`, from the same optimality as
  for C3 (`calc_optimal_chi_c4()` replaces `calc_chi_c4()`, which set it to 1). C3 runs, and GPP, Vcmax, and 
  dark respiration of C4 runs are unchanged. These outputs of C4 runs change:
  - `chi`: e.g. 0.45 at 20 deg C and 1000 Pa VPD (before: always 1). It depends on `beta_unitcostratio`, which must 
    now be that of C4 plants, e.g. 146/9: with the 146 of C3, `chi` is that of C3 plants.
  - `iwue` (from `chi`) and `gs_accl`: computed as for C3 (before: an undefined value, and the placeholder 9999).
  - `jmax` and `jmax25`: without CO2 limitation, consistent with Vcmax (before: from an undefined `ci`).
  - 13C: the discrimination (`bigdelta` of onestep runs) is lower with the lower `chi`, and `cleafd13c` of daily runs 
    less negative. The discrimination is still too high, as the equation is that of C3 plants.
* `calib_sofun()` has been renamed to `calib_sofun_legacy()`, and a new 
  `calib_sofun()` has been written (see new features above). For P-model calibration 
  it is fully backwards compatible. For BiomeE calibration this still needs to be tested.
* `cost_likelihood_pmodel()` has been renamed to `cost_likelihood_pmodel_legacy()`. Both
  `cost_likelihood_pmodel()` and `cost_rmse_pmodel()` have been rewritten for the updated
  data.frame format, now simulating daily- or onestep-model.
  
## P-model: Non-Breaking changes
* New driver data.frame format for P-model: now containing the information which
  model to run (`daily` or `onestep`) as additional column `onestep` = `TRUE`/`FALSE`
  in the `params_siml` column. Moreover, in the 
  `forcing` column the nested data.frame has now additional columns for `wind` 
  (resulting in columns `ccov`,`co2`,`date`,`fapar`,`netrad`,`patm`,`ppfd`,
  `rain`,`snow`,`temp`,`tmax`,`tmin`,`vpd`,`wind`) for `daily` model runs. For 
  `onestep` model runs the required columns are (`co2`,`patm`,`ppfd`,`temp`,`vpd`).
  Each row in `pmodel_drivers` corresponds to a model run (either daily 
  or onestep depending on `params_siml$onestep` logical) 
  and (for calibration) should have a corresponding row in `pmodel_validation`.
  The example data set for `FR-Pue` now contains non-zero `ccov`, previously this was set to `0`.
* New validation (i.e. observation) data.frame format for P-model: 
  A new column `source` is required and determines in combination with the 
  `targets` argument of `calib_sofun()` which variables are fitted .
  variable(s) is/are the target of the corresponding line.
  
  Each row in `pmodel_validation` corresponds to a model run
  and should have a corresponding row in `pmodel_drivers`.
  Whether a row is a `onestep`-row or a `daily`-row is determined by the 
  corresponding row in the driver data.frame `pmodel_drivers`.
  
  For each row, the column `data` contains a single 
  `data.frame()` with a column `id` (`onestep`-row) or `date` (`daily`-row) 
  and additional columns for each target (e.g. `bigD13C_obs_permil` or `vj_obs__` 
  for a `onestep`-row or `gpp_obs` or `nee_obs` or `le_obs` for a `daily`-row). 
  The first part of these column names must correspond with names provided by 
  argument `targets` as a named vector. The target variables can contain NA if a 
  given variable is not available, they are then simply unused for the cost 
  function.
  
* Note for future: ideally, validation data and drivers could be a single data.frame.
  This would be ideal for calibration, since each row in the validation data.frame() must have a
  corresponding row in the drivers data.frame(). Having a single data.frame() 
  enforces this naturally. However, for just running the model only the drivers 
  are needed.
* Find below some code snippets to transform between new and old drivers data.frame format:

  ```
  # A) Compare with previous example data set:
  rsofun::pmodel_drivers |> dplyr::filter(sitename == "FR-Pue")
  rsofun::p_model_oldformat_drivers
  
  # bring new to old format:
  rsofun::pmodel_drivers |> dplyr::filter(sitename == "FR-Pue") |> 
    # remove new column 'onestep' from nested 'param_siml'
    dplyr::mutate(params_siml = purrr::map(params_siml, ~dplyr::select(.x, -'onestep'))) |>
    # 'site_info' remains same
    # 'forcing' has additional info `wind` that needs removing
    tidyr::unnest(forcing) |>
    dplyr::filter(date >= "2007-01-01" & date < "2013-01-01") |>
    dplyr::select(-wind) |> 
    dplyr::mutate(ccov = 0) |> # note that fapar and co2 are also different
    tidyr::nest(forcing = c(date, temp, vpd, ppfd, netrad, patm, 
                            snow, rain, tmin, tmax, fapar, co2, ccov))

  # bring old to new format:
  rsofun::p_model_oldformat_drivers |> 
    # 'forcing' add new column `wind`
    tidyr::unnest(forcing) |> 
    dplyr::mutate(wind = 2.64, ccov = 0.485) |>
    tidyr::nest(forcing = c(date, temp, vpd, ppfd, netrad, patm, 
                            snow, rain, tmin, tmax, wind, fapar, co2, ccov)) |>
    # add new column 'onestep' in nested 'param_siml'
    dplyr::mutate(params_siml = purrr::map(params_siml, ~dplyr::mutate(.x, onestep = FALSE)))
  ```
* Below some code snippets to transform between new and old validation (i.e. observation) data.frame format:

  ```
  # B) Compare with previous example data set:
  rsofun::pmodel_validation |> dplyr::filter(sitename == "FR-Pue")
  rsofun::p_model_oldformat_validation
  
  # bring new to old format:
  rsofun::pmodel_validation |> dplyr::filter(sitename == "FR-Pue") |> 
    # remove new column 'source'
    dplyr::select(-source) |>
    # remove new columns inside of 'data':
    tidyr::unnest(data) |>
    dplyr::select(-c(gpp_qc, nee, nee_qc, le, le_qc)) |>
    dplyr::mutate(gpp_unc = 0.01) |>
    tidyr::nest(data = c('date', 'gpp','gpp_unc')) |>
    # order columns
    dplyr::select(sitename, data)
  
  # bring old to new format:
  rsofun::p_model_oldformat_validation |> 
    # add new column 'source'
    dplyr::mutate(source = "fluxnet") |>
    # add new columns inside of 'data':
    tidyr::unnest(data) |>
    dplyr::select(-gpp_unc) |>
    dplyr::mutate(gpp_qc = 1, nee = NA, nee_qc = NA, le = NA, le_qc = NA) |>
    tidyr::nest(data = c('date', 'gpp','gpp_qc','nee','nee_qc','le','le_qc')) |>
    # order columns
    dplyr::select(sitename, source, data)
  ```

* Note that driver and validation data format for biomee has not changed. But 
could in the future be adapted accordingly.

# rsofun 5.1.0

## New features

* P-model:
  * New `run_pmodel_onestep_f_bysite()` adds single-step leaf-level simulations 
  of the P-model
  * Changed temperature dependencies of Vcmax and Jmax (see breaking changes below)
  * Added support for carbon isotope tracking
    * `run_pmodel_onestep_f_bysite()` returns `bigdelta`, i.e. the carbon 
      fractionation of fresh assimilate `cleafd13c` relative to `d13c_atm`, 
      thereby avoiding any assumptions for `d13c_atm`.
    * `run_pmodel_f_bysite()` and `runread_pmodel()` newly return `cleaf` and `cleafd13c`,
      assuming a constant atmospheric signature `d13c_atm = -8.4 permil`. In a future 
      version daily values of d13c_atm could/should be included in the input forcing.
  
* BiomeE:
  * Added support for LULUC (land use, land-use change) in BiomeE. See vignette 
  `biome_luluc` for details.
  * New BiomeE behavior to recycle last year of forcing if requested simulation 
  time span (`nyeartrend`) is longer than available forcing data.
  * Prepared support for carbon isotope tracking
    * `run_biomee_f_bysite()` and `runread_biomee()` do track carbon isotopes internally, 
      currently without output. Note that when `method_photosynth == "gs_leuning"`, then
      `bigdelta = 20`, whereas when `method_photosynth == "pmodel"` then `bigdelta` is
      computed based on the `pmodel`-derived `chi`.

* `calib_sofun()` now passes parameters as a _named_ vector to cost-functions for 
  easier processing within cost-functions. Default cost-functions were updated,
  but currently ignore the names. This is fully backward compatible, but allows
  to use the names in user-created cost functions.


## Breaking changes

* P-model now computes temperature dependencies of jmax and vcmax
  with Kumarathunge et al. (2019) instead of Kattge & Knorr (2007), effectively 
  using a dampened signal for tc_growth and long-term averages for tc_home. This 
  alters the simulation results. Formatting of inputs remains unchanged.

* Breaking changes in BiomeE drivers:
  * `init_cohort$init_n_cohorts` column has been phased out and must not be present in  
drivers to protect against data corruption.
  * `update_annualLAImax` flag was removed and the behavior is now slightly altered 
  since `LAImax` and `underLAImax` are set and kept constant at the start of the simulation:
    * `LAImax` takes value `max(LAI_light, 0.5)`
    * `underLAImax` takes value `min(LAImax, 1.2)`
  * `do_closedN_run` flag now uses initial inorganic N setting rather than arbitrary value 
  and is false by default.
  * Modified drivers to use more sensibles values
    * Species 1 is now a C4 crop
    * `N_input` is set to 0.01 to limit N starvation.

* Breaking changes in BiomeE output
  * renamed the following column names in `output_daily_tile`:
    * `totWs`=>`SoilWater`
    * `Trsp`=>`Transp`
    * `SW_C`=>`sapwoodC` and `SW_N`=>`sapwoodN`
    * `HW_C`=>`heartwoodC` and `HW_N`=>`heartwoodN`
    * `McrbC`=>`mcrbC` and `McrbN`=>`mcrbN`
    * added `NPP`
  * renamed the following column names in `output_annual_tile` and `output_annual_cell`:
    * `rain`=>`Prcp`
    * `SeedC`=>`seedC` (and for `N`)
    * `SapwoodC`=>`sapwoodC` (and for `N`)
    * `WoodC`=>`heartwoodC` (and for `N`)
    * `SlowSOM`=>`slowSOM`
    * `McrbC`=>`mcrbC` and `McrbN`=>`mcrbN`
    * added `totC`
  * renamed the following column names in `output_annual_cohorts`:
    * `nsc`=>`NSC` and `nsn`=>`NSN` 
    * `sapwC`=>`sapwoodC`
    * `woodC`=>`heartwoodC`
    * `Nupt`=>`N_uptk`
    * `Nfix`=>`N_fxed`
    * switched column positions of `NPP` and `GPP`


# rsofun v5.0.1

* This model version behaves exactly as the version before.
* Update was necessary to include description of scripts and data used for the 
model documentation paper into archive on Zenodo


# rsofun v5.0.0

* new BiomeE forcing data matching that of P-model
  * `prec` is now called `rain`
  * `rh` is now provided as `vpd`
  * See `biomee_gs_leuning_drivers` for an example
* fix Fortran modules leading to segmentation faults using BiomeE model
* improved documentation

# rsofun v4.4.1

* bugfix Fortran modules and derived types
* compilation flags for different platforms

# rsofun v4.4

* bugfix on input data type P-model
* LM3-PPA to BiomeE renaming
* cost function rewrite
* update output format (consistency)
* add water balance variables to P-model output
* new p-model calibratable parameters
* rewrite of temperature and soil moisture stress functions
* update simulation parameters to take netrad, ppfd and ccov as input forcing
* documentation parameter sensitivity analysis
* documentation on the data format
* document calibration diagnostic and model uncertainty calculation
* more transparent licensing and copyright statements in COPYING file

# rsofun v4.3

* Consistent variable names p-model / biomee
* optimization stability BayesianTools
* documentation
* Bugfixes

# rsofun v4.2

* Canopy transfer solved for BiomeE with P-model
* Bugfixes

# rsofun v4.1

* Catching aborting in FORTRAN part to avoid R session crashes

# rsofun v4.0

* Public release after refactored code
