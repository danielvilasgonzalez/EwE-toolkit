## Tests of MSEwE/lib_mse.R (closed-loop MSE with Rpath) on the Anchovy Bay
## example model of EwE (fixtures/AnchovyBay.eiixml).
## Created by: Daniel Vilas

skip_if_not_installed("Rpath")
source(file.path(REPO, "MSEwE", "lib_mse.R"))
fx <- testthat::test_path("fixtures", "AnchovyBay.eiixml")
skip_if_not(file.exists(fx), "fixtures/AnchovyBay.eiixml not found")
M <- mse_read_model(fx)
S <- mse_scenario(M, years = 1:80)

test_that("Rpath balances Anchovy Bay as EwE does", {
  expect_true(M$balanced)
  ref <- data.table::fread(testthat::test_path("fixtures", "anchovybay_groups.csv"))
  cmp <- mse_compare_ecopath(M, stats::setNames(ref$B_ewe, ref$name))
  expect_lt(max(abs(cmp$rel_diff), na.rm = TRUE), 1e-4)          # EwE's Ecopath biomass, incl. Benthos estimated from EE
  expect_equal(cmp[group == "benthos", EE_rpath], 0.6, tolerance = 1e-6)
})

test_that("every EwE vulnerability reaches its predator-prey link", {
  expect_equal(attr(S, "vul_set"), nrow(M$vulnerability))
  expect_equal(nrow(M$vulnerability), 29)
})

test_that("the loop with no error, full compliance and no inertia reproduces a plain Rpath run", {
  r <- mse_run(M, S, "cod", list(type = "status_quo"), nyears = 20, burnin = 5, cv = 0, compliance = 1, inertia = 0)
  plain <- Rpath::rsim.run(S, method = "AB", years = 1:25)
  expect_lt(max(abs(attr(r, "biomass") / plain$annual_Biomass[6:25, ] - 1), na.rm = TRUE), 1e-10)
})

test_that("reference points are those of the operating model", {
  rp <- mse_reference_points(M, S, "cod")
  expect_gt(rp$B0, 3)                                             # unfished above the Ecopath biomass (3 t/km2)
  expect_gt(rp$Fmsy, 0)
  expect_equal(rp$F_base, 0.15, tolerance = 1e-6)                 # Ecopath F = 0.45 / 3
  expect_true(rp$m_msy < max(rp$table$m))                         # the maximum is inside the grid
})

test_that("less compliance gives more fishing and less biomass; inertia gives steadier catch", {
  rp <- mse_reference_points(M, S, "cod")
  rule <- list(type = "ftarget", Ftarget = rp$Fmsy, Btrigger = 0.5 * rp$B0)
  b <- vapply(c(1, 0.8, 0.6), function(cc) mean(mse_run(M, S, "cod", rule, nyears = 20, cv = 0, compliance = cc, inertia = 0)$B_true), 1)
  expect_true(all(diff(b) < 0))
  aav <- function(lam) { x <- data.table::rbindlist(lapply(1:15, function(k) mse_run(M, S, "cod", rule, nyears = 20, cv = 0.3, rec_sd = 0.3, inertia = lam, seed = k)[, rep := k]))
    mse_performance(x, rp$B0)$AAV }
  expect_lt(aav(0.8), aav(0))
})

test_that("a closure rule with inertia never closes the fishery (Armitage et al. 2019)", {
  rp <- mse_reference_points(M, S, "cod")
  r <- mse_run(M, S, "cod", list(type = "closure", hmax = 0.25, Bclose = 0.9 * rp$B0), nyears = 15, cv = 0, inertia = 0.5)
  expect_true(all(r$m_allowed > 0))
  r0 <- mse_run(M, S, "cod", list(type = "closure", hmax = 0.25, Bclose = 0.9 * rp$B0), nyears = 15, cv = 0, inertia = 0)
  expect_true(any(r0$m_allowed == 0))
})
