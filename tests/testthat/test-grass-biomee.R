set.seed(10)

# Grasses in BiomeE with P-model photosynthesis. At leaf-on their C is redistributed to plants of seedling size: the
# density is reset, within the year, and the plants grow from seedling size to their full crown within weeks.
# The photosynthetic pathway is set by `pt` (0: C3, 1: C4).

# P-model example drivers with the grass (species 1) instead of the evergreen tree, as C3 (pt = 0), for `years` years
# without spinup. With these phenology parameters the grass has several leaf-ons in a year.
drivers_grass <- function(years = 20, ...) {
  d <- rsofun::biomee_p_model_drivers
  d$params_siml[[1]]$spinupyears <- 0
  d$params_siml[[1]]$nyeartrend  <- years
  f <- d$forcing[[1]]
  d$forcing[[1]] <- dplyr::bind_rows(lapply(seq_len(years) - 1, function(y) {
    f$date <- f$date + lubridate::years(y)
    f
  }))
  d$init_cohort[[1]]$init_cohort_species <- 1
  pars <- utils::modifyList(
    list(pt = 0, seedlingsize = 0.01, gdd_crit = 80, tk_crit = 285.15, tk_crit_on = 283.15),
    list(...))
  for (p in names(pars)) d$params_species[[1]][[p]][1] <- pars[[p]]
  d
}
run_grass <- function(...) runread_biomee_f(drivers_grass(...))$data[[1]]
# days on which the grass starts again from seedling size (leaf area lost within a day)
n_resets <- function(daily) {
  lost <- c(FALSE, diff(daily$LAI) < -0.5 * head(daily$LAI, -1))
  tapply(lost, daily$year, sum)
}

test_that("BiomeEP grass: annual fluxes are the sums of the daily fluxes", {
  skip_on_cran()
  out    <- run_grass(soilm_thetastar = 120, soilm_betao = 0)   # with water limitation, for the transpiration
  daily  <- out$output_daily_tile
  annual <- out$output_annual_tile
  expect_gt(max(n_resets(daily)), 1)          # the case to test: more than one reset of the density in a year

  for (flux in c("GPP", "NPP", "Rauto", "Transp")) {
    sum_daily <- as.vector(tapply(daily[[flux]], daily$year, sum))
    expect_gt(max(abs(sum_daily)), 0)
    expect_equal(annual[[flux]], sum_daily, tolerance = 1e-3, label = paste("annual", flux))
  }
})

test_that("BiomeEP grass: annual maximum leaf area is that of the days", {
  skip_on_cran()
  out    <- run_grass()
  daily  <- out$output_daily_tile
  cohort <- out$output_annual_cohorts
  # Aleaf_max: m2 per plant; density: plants per ha
  lai_max_annual <- tapply(cohort$Aleaf_max * cohort$density / 1e4, cohort$year, sum)
  lai_max_daily  <- tapply(daily$LAI, daily$year, max)
  yrs <- intersect(names(lai_max_annual), names(lai_max_daily))
  expect_gt(length(yrs), 10)
  expect_equal(as.vector(lai_max_annual[yrs]), as.vector(lai_max_daily[yrs]), tolerance = 0.05)
})

test_that("BiomeEP grass: the canopy absorbs at most the incoming light", {
  skip_on_cran()
  daily <- run_grass()$output_daily_tile
  expect_gt(max(daily$LAI), 3)                # the case to test: a dense canopy
  expect_lte(max(daily$fAPAR), 1)
  expect_gte(min(daily$fAPAR), 0)
})

test_that("BiomeEP grass: transpiration per GPP follows the ci/ca of C3 and C4", {
  skip_on_cran()
  # constant climate, so that the acclimated ci/ca is that of the P-model in this climate
  clim <- data.frame(temp = 20, vpd = 1000, ppfd = 4e-4, patm = 101325, co2 = 400)
  trsp_per_gpp <- function(...) {
    d <- drivers_grass(years = 5, soilm_thetastar = 120, soilm_betao = 0, ...)
    d$forcing[[1]][names(clim)] <- clim
    d$forcing[[1]]$rain <- 10 / 86400         # mm s-1
    daily <- utils::tail(runread_biomee_f(d)$data[[1]]$output_daily_tile, 365)
    expect_gt(min(daily$GPP), 0)
    range(daily$Transp / daily$GPP)           # kg H2O (kg C)-1, the same on all days
  }
  # 1.6 VPD / (ca (1 - chi)), with the optimal chi (C4: the same optimality, with another beta)
  expected <- function(beta) {
    chi <- run_pmodel_onestep_f_bysite(
      lc4 = FALSE, forcing = clim, makecheck = TRUE,
      params_modl = list(kphio = 0.05, kphio_par_a = 0, kphio_par_b = 25, beta_unitcostratio = beta,
                         rd_to_vcmax = 0.014, kc_jmax = 0.41))$chi
    1.6 * clim$vpd / (clim$co2 * 1e-6 * clim$patm * (1 - chi)) * 18 / 12
  }
  c3 <- expected(146)
  c4 <- expected(146 / 9)
  expect_lt(c4 / c3, 0.6)
  expect_equal(trsp_per_gpp(), c(c3, c3), tolerance = 0.01)
  expect_equal(trsp_per_gpp(pt = 1, kphio = 0.125, beta = 146 / 9), c(c4, c4), tolerance = 0.01)
})

test_that("BiomeEP grass: CO2 increases the GPP of C3, not of C4", {
  skip_on_cran()
  gpp <- function(co2, ...) {
    d <- drivers_grass(years = 10, ...)
    d$forcing[[1]]$co2 <- co2
    sum(runread_biomee_f(d)$data[[1]]$output_daily_tile$GPP)
  }
  expect_gt(gpp(800) / gpp(400), 1.1)
  expect_equal(gpp(800, pt = 1, kphio = 0.125, beta = 146 / 9), gpp(400, pt = 1, kphio = 0.125, beta = 146 / 9))
})
