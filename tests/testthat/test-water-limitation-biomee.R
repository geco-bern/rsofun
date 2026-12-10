set.seed(10)

# Water limitation of BiomeE with P-model photosynthesis (params_species soilm_thetastar, soilm_betao)

# P-model example drivers with water limitation (thetastar in mm, betao) and a smaller soil water capacity
# ((fldcap - wiltpt) * 2000 mm = 200 mm; thetastar 120 mm = 0.6 of it, as the P-model's 0.6 * 240 mm), optionally
# with a fraction of the rain
drivers_water <- function(thetastar = 120, betao = 0.0, fldcap = 0.15, wiltpt = 0.05, frac_rain = 1.0) {
  d <- rsofun::biomee_p_model_drivers
  d$params_species[[1]]$soilm_thetastar <- thetastar
  d$params_species[[1]]$soilm_betao     <- betao
  d$params_tile[[1]]$FLDCAP <- fldcap
  d$params_tile[[1]]$WILTPT <- wiltpt
  d$forcing[[1]]$rain <- d$forcing[[1]]$rain * frac_rain
  d
}
annual_tile <- function(drivers) {
  runread_biomee_f(drivers)$data[[1]]$output_annual_tile
}
last10 <- function(df) df[df$year > max(df$year) - 10, ]

test_that("BiomeEP water limitation: off by default (NA)", {
  skip_on_cran()
  out_default <- annual_tile(rsofun::biomee_p_model_drivers)
  expect_true(all(out_default$Transp == 0))   # no transpiration without water limitation (as before)

  d_na <- rsofun::biomee_p_model_drivers
  d_na$params_species[[1]]$soilm_thetastar <- NA
  d_na$params_species[[1]]$soilm_betao     <- NA
  expect_identical(annual_tile(d_na), out_default)
})

test_that("BiomeEP water limitation: transpiration, water balance, and lower GPP under drought", {
  skip_on_cran()
  # wet: transpiration, GPP unchanged, and the water balance closes (P = T + E + runoff over 10 years)
  out_nowl <- last10(annual_tile(drivers_water(thetastar = NA, betao = NA)))
  out_wl   <- last10(annual_tile(drivers_water()))
  expect_true(all(out_wl$Transp > 0))
  expect_equal(mean(out_wl$GPP), mean(out_nowl$GPP), tolerance = 0.01)
  expect_equal(mean(out_wl$Prcp), mean(out_wl$Transp + out_wl$Evap + out_wl$Runoff), tolerance = 0.02)

  # dry (a quarter of the rain): GPP and runoff are lower, and the soil holds less water
  out_dry_nowl <- last10(annual_tile(drivers_water(thetastar = NA, betao = NA, frac_rain = 0.25)))
  out_dry_wl   <- last10(annual_tile(drivers_water(frac_rain = 0.25)))
  expect_lt(mean(out_dry_wl$GPP), 0.9 * mean(out_dry_nowl$GPP))
  expect_lt(mean(out_dry_wl$Runoff), mean(out_dry_nowl$Runoff))
  expect_lt(mean(out_dry_wl$SoilWater), mean(out_dry_nowl$SoilWater))
  expect_equal(mean(out_dry_wl$Prcp), mean(out_dry_wl$Transp + out_dry_wl$Evap + out_dry_wl$Runoff), tolerance = 0.02)
})

test_that("BiomeEP water limitation: needs root_zeta", {
  d <- drivers_water()
  d$params_species[[1]]$root_zeta <- NA
  expect_error(runread_biomee_f(d), "need root_zeta")
})
