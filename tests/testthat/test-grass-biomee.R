set.seed(10)

# Grasses in BiomeE with P-model photosynthesis. At leaf-on their C is redistributed to plants of seedling size: the
# density is reset, within the year, and the plants grow from seedling size to their full crown within weeks.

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
