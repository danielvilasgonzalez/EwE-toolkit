## Tests of MSEwE/lib_mse_ewe.R (EwE itself as the MSE engine, through
## EwERunner), on the Anchovy Bay example model (fixtures/AnchovyBay.eiixml).
## The tests marked "Docker" run EwE and are skipped without Docker.
## Created by: Daniel Vilas

skip_if_not_installed("Rpath")
options(msewe.repo = REPO)
source(file.path(REPO, "MSEwE", "lib_mse.R"))
source(file.path(REPO, "MSEwE", "lib_mse_ewe.R"))
fx <- testthat::test_path("fixtures", "AnchovyBay.eiixml")
skip_if_not(file.exists(fx), "fixtures/AnchovyBay.eiixml not found")
M <- mse_read_model(fx)
S <- mse_scenario(M, years = 1:60)

## stand-in for EwE: Rpath run from the first year with the effort path, in
## the shape mse_ewe_run returns (tests the restart loop without Docker)
fake_ewe_run <- function(model, effort, years = nrow(effort), runs_dir, ...) {
  X <- S
  for (fl in colnames(effort)) for (k in seq_len(nrow(effort))) X <- Rpath::adjust.fishing(X, "ForcedEffort", group = fl, sim.year = k, value = effort[k, fl])
  r <- Rpath::rsim.run(X, method = "AB", years = seq_len(years))
  g <- intersect(model$groups$group, colnames(r$annual_Biomass))
  list(B = r$annual_Biomass[, g, drop = FALSE], C = r$annual_Catch[, g, drop = FALSE], id = "fake")
}
with_fake_ewe <- function(code) {
  real <- get("mse_ewe_run", envir = globalenv()); assign("mse_ewe_run", fake_ewe_run, envir = globalenv())
  on.exit(assign("mse_ewe_run", real, envir = globalenv()))
  force(code)
}

test_that("the effort path is written into the model copy, and nothing else changes", {
  d <- tempfile("msewe_model"); e <- cbind(trawlers = c(1, 2, 0.5))
  f <- mse_ewe_write_model(M, e, d)
  a <- readLines(fx, warn = FALSE); b <- readLines(f, warn = FALSE)
  expect_equal(length(a), length(b))
  ch <- which(a != b)
  expect_length(ch, 1)                                                   # only the trawlers' effort row
  z <- as.numeric(strsplit(sub("^\\s*<Row>13,Trawlers,([^<]*)</Row>.*$", "\\1", b[ch]), " ")[[1]])
  expect_equal(z[1:36], rep(c(1, 2, 0.5), each = 12))
  expect_true(all(z[-(1:36)] == 0.5))                                    # later months keep the last value
  expect_equal(length(z), length(strsplit(sub("^\\s*<Row>13,Trawlers,([^<]*)</Row>.*$", "\\1", a[ch]), " ")[[1]]))
  M2 <- mse_read_model(f)                                                # still a valid model, same Ecopath
  expect_equal(M2$rpath$Biomass, M$rpath$Biomass)
})

test_that("mse_run keeps the effort path it chose", {
  r <- mse_run(M, S, "cod", list(type = "ftarget", Ftarget = 0.3, Btrigger = 2), nyears = 10, burnin = 5, cv = 0, seed = 1)
  e <- attr(r, "effort")
  expect_equal(dim(e), c(15, length(mse_stock_fleets(M, "cod"))))
  expect_true(all(e[1:5, ] == 1))
  expect_equal(unname(e[6:15, 1]), r$m_actual)
})

test_that("the restart loop gives the same replicate as the stepwise Rpath loop", {
  rule <- list(type = "ftarget", Ftarget = 0.4, Btrigger = 3)
  a <- mse_run(M, S, "cod", rule, nyears = 8, burnin = 5, cv = 0.3, rho = 0.5, compliance = 0.8, inertia = 0.4, seed = 7)
  b <- with_fake_ewe(mse_run_ewe(M, NULL, "cod", rule, nyears = 8, burnin = 5, cv = 0.3, rho = 0.5, compliance = 0.8, inertia = 0.4,
                                 seed = 7, runs_dir = tempdir()))
  for (v in c("B_true", "B_est", "m_allowed", "m_actual", "catch", "B_end")) expect_equal(b[[v]], a[[v]], tolerance = 1e-8, info = v)
  expect_lt(attr(b, "restart_check"), 1e-8)
  expect_equal(attr(b, "effort"), attr(a, "effort"))
})

test_that("the design runs with the EwE engine", {
  D <- with_fake_ewe(mse_design(M, "cod", list(ft = list(type = "ftarget")), compliance = 0.8, inertia = 0, nrep = 2, nyears = 4, burnin = 3,
                                rec_sd = 0, engine = "ewe", runs_dir = tempdir()))
  expect_equal(nrow(D$perf), 1); expect_equal(D$settings$engine, "ewe")
  rp <- mse_reference_points(M, S, "cod")
  expect_equal(D$refpoints$B0, rp$B0, tolerance = 1e-6)                  # same reference points from the stand-in
  expect_error(mse_design(M, "cod", list(ft = list(type = "ftarget")), om = list(b = list(vul_scale = 0.5)), engine = "ewe", runs_dir = tempdir()),
               "own vulnerabilities")
})

## ---- Docker: EwE itself ---------------------------------------------------------
docker_ok <- isTRUE(mse_ewe_available())
RUNS <- file.path(tempdir(), "msewe_ewe_runs"); dir.create(RUNS, showWarnings = FALSE)

test_that("Docker: EwE uses the effort written into the model", {
  skip_if_not(docker_ok, "Docker or the EwE runner image is not available")
  e <- matrix(0, 5, nrow(M$fleets), dimnames = list(NULL, M$fleets$fleet))
  r <- mse_ewe_run(M, e, 5, RUNS)
  expect_lt(max(r$C[2:5, ]), 1e-6)                                      # no fishing, no catch
})

test_that("Docker: Rpath and EwE agree under the same effort path", {
  skip_if_not(docker_ok, "Docker or the EwE runner image is not available")
  e <- cbind(trawlers = rep(c(1, 2), c(10, 20)), seiners = rep(c(1, 0.5), c(15, 15)))
  cmp <- mse_compare_engines(M, S, e, RUNS)
  print(cmp$summary)
  ## Rpath re-implements Ecosim; small differences are expected (integration
  ## steps), large ones point at a setting Rpath does not read
  expect_lt(max(cmp$summary$max_rel_diff_B), 0.05)
})

test_that("Docker: restarting EwE every year repeats the earlier years", {
  skip_if_not(docker_ok, "Docker or the EwE runner image is not available")
  r <- mse_run_ewe(M, NULL, "cod", list(type = "ftarget", Ftarget = 0.4, Btrigger = 3), nyears = 3, burnin = 3, cv = 0, runs_dir = RUNS)
  expect_lt(attr(r, "restart_check"), 1e-4)
})
