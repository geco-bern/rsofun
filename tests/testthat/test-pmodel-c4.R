# C4 photosynthesis of the P-model (without BiomeE)

clim <- data.frame(temp = 20, vpd = 1000, ppfd = 300e-6, co2 = 400, patm = 101325)
onestep <- function(lc4, beta, co2 = clim$co2) {
  clim$co2 <- co2
  run_pmodel_onestep_f_bysite(
    lc4 = lc4, forcing = clim, makecheck = TRUE,
    params_modl = list(kphio = 0.05, kphio_par_a = 0, kphio_par_b = 25, beta_unitcostratio = beta,
                       rd_to_vcmax = 0.014, kc_jmax = 0.41))
}

test_that("P-model onestep: C4 has an optimal ci/ca, and no limitation by CO2", {
  skip_on_cran()
  c3 <- onestep(FALSE, 146)
  c4 <- onestep(TRUE, 146 / 9)

  # the same optimality as for C3: lower ci/ca only by the lower beta
  expect_equal(c4$chi, onestep(FALSE, 146 / 9)$chi)
  expect_gt(c4$chi, 0.4)
  expect_lt(c4$chi, 0.5)
  expect_gt(c3$chi, 0.6)

  # mj = mc = 1: light use and the capacities depend on the quantum yield and the Jmax cost only
  lue <- 0.05 * sqrt(1 - 0.41^(2 / 3))                  # mol CO2 (mol photons)-1
  ca  <- clim$co2 * 1e-6 * clim$patm                    # Pa
  expect_equal(c4$vcmax, lue * clim$ppfd, tolerance = 1e-5)
  expect_equal(c4$jmax, 4 * 0.05 * clim$ppfd / sqrt((0.05 / lue)^2 - 1), tolerance = 1e-5)
  expect_equal(c4$gs_accl, lue / (ca * (1 - c4$chi) + 0.1), tolerance = 1e-5)   # 0.1 Pa as for C3
  expect_equal(c4$iwue, ca * (1 - c4$chi) / (1.6 * clim$patm), tolerance = 1e-5)
  expect_equal(onestep(TRUE, 146 / 9, co2 = 800)[c("vcmax", "jmax")], c4[c("vcmax", "jmax")], tolerance = 1e-5)
})

test_that("P-model daily: C4 grass", {
  skip_on_cran()
  daily   <- vapply(pmodel_drivers$params_siml, function(x) !isTRUE(x$onestep), logical(1))
  drivers <- pmodel_drivers[which(daily)[1], ]
  drivers$params_siml[[1]]$lgr3 <- FALSE
  drivers$params_siml[[1]]$lgr4 <- TRUE
  run <- function(beta) {
    runread_pmodel_f(
      drivers,
      par = list(kphio = 0.05, kphio_par_a = 0, kphio_par_b = 25, soilm_thetastar = 0.6 * 240, soilm_betao = 0,
                 beta_unitcostratio = beta, rd_to_vcmax = 0.014, tau_acclim = 30, kc_jmax = 0.41))$data[[1]]
  }
  out <- run(146 / 9)
  on  <- out$gpp > 0
  expect_gt(sum(on), 100)
  expect_false(anyNA(out[c("gpp", "vcmax25", "jmax25", "gs_accl", "chi", "iwue")]))
  expect_gt(min(out$chi[on]), 0.2)
  expect_lt(max(out$chi[on]), 0.9)
  expect_lt(max(out$gs_accl), 1)
  expect_gt(min(out$jmax25[on] / out$vcmax25[on]), 1)
  expect_equal(run(146)$gpp, out$gpp)                    # beta changes ci/ca, not the GPP of C4
})
