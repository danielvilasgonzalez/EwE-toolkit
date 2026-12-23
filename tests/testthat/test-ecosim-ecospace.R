## DiagnosEwE - Ecosim and Ecospace fit: readers and statistics on small invented data with known answers
source(file.path(REPO, "DiagnosEwE", "lib_ecosim_checks.R"), local = TRUE)
source(file.path(REPO, "DiagnosEwE", "lib_ecospace_checks.R"), local = TRUE)

ewe_out <- function(file, m) {        # an Ecosim output table as EwE writes it
  writeLines(c("\"<HEADER software/>\"", "EwEVersion,\"6.7\"", "\"<HEADER end/>\"", "", "Data,Biomass", "",
               paste0("year\\group,", paste(seq_len(ncol(m)), collapse = ",")),
               apply(cbind(2000:(1999 + nrow(m)), m), 1, paste, collapse = ",")), file)
}

test_that("Ecosim output and EwE time series are read as EwE writes them", {
  d <- file.path(tempdir(), paste0("sim", sample.int(1e6, 1))); dir.create(d)
  b <- cbind(seq(1, 2, length.out = 10), rep(5, 10)); ewe_out(file.path(d, "Biomass_annual.csv"), b)
  ewe_out(file.path(d, "Catch_annual.csv"), cbind(rep(0.1, 10), rep(0, 10)))
  p <- ecosim_read_pred(d)
  expect_equal(nrow(p), 40); expect_equal(p[var == "biomass" & group == 1 & year == 2009, value], 2)
  writeLines(c(",1,2,3", "Name,Index 1,Catch 1,Effort", "Type,Biomass (relative),Catches,Effort (relative)", "Weight,1,2,1",
               "Target,1: A,1: A,", paste0(2000:2009, ",", 3 * b[, 1], ",", 0.1, ",1")), file.path(d, "obs.csv"))
  o <- ecosim_read_obs(file.path(d, "obs.csv"))
  expect_equal(sort(unique(o$kind)), c("biomass", "catch", "effort (driver)"))
  expect_true(all(o[kind == "biomass", relative])); expect_false(any(o[kind == "catch", relative]))
  f <- ecosim_fit(o, p)
  expect_equal(f[name == "Index 1", q], 3)                       # relative index = 3 x biomass: q = 3, perfect fit
  expect_equal(f[name == "Index 1", SS], 0); expect_equal(f[name == "Index 1", MEF], 1)
  expect_equal(f[name == "Catch 1", q], 1); expect_equal(f[name == "Catch 1", wSS], 0)
  expect_equal(f[name == "Effort", note], "driver, not fitted")
  a <- ecosim_aic(f, k = 2); expect_equal(a$n_obs, 20)
})

test_that("SS, bias and the hold-out years follow their definitions", {
  set.seed(4); pr <- data.table(year = 2000:2019, group = 1L, value = exp(seq(0, 1, length.out = 20)), var = "biomass")
  ob <- data.table(series = 1L, name = "abs", type = "Biomass (absolute)", kind = "biomass", relative = FALSE, group = 1L, group_name = "A",
                   weight = 2, year = 2000:2019, value = pr$value * 1.2)
  f <- ecosim_fit(ob, pr, holdout_from = 2015)
  expect_equal(f$bias, log(1.2)); expect_equal(f$SS, 20 * log(1.2)^2); expect_equal(f$wSS, 2 * f$SS)
  expect_equal(f$RI, 1.2); expect_equal(f$n_fit, 15); expect_equal(f$n_holdout, 5); expect_equal(f$bias_holdout, log(1.2))
})

test_that("Ecospace maps: same pattern scores 1, a different one less, whatever the totals", {
  g <- terra::rast(nrows = 6, ncols = 6, xmin = 0, xmax = 6, ymin = 0, ymax = 6); terra::values(g) <- c(1:36)
  h <- g; terra::values(h) <- rev(1:36)
  pred <- list(A = g, B = g); obs <- list(a = g * 10, b = h)
  f <- ecospace_fit(pred, obs)
  expect_equal(f[group == "A", D], 1); expect_equal(f[group == "A", rho], 1); expect_equal(f[group == "A", cog_km], 0)
  expect_lt(f[group == "B", rho], 0); expect_lt(f[group == "B", D], 1); expect_gt(f[group == "B", cog_km], 0)
  r <- ecospace_residual(g, h); expect_equal(sum(terra::values(r), na.rm = TRUE), 0, tolerance = 1e-12)
})

test_that("survey points are averaged by cell of the run's grid", {
  g <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2); terra::values(g) <- 1
  f <- tempfile(fileext = ".csv")
  data.table::fwrite(data.table(lon = c(0.5, 0.6, 1.5), lat = c(1.5, 1.5, 0.5), group = "A", value = c(2, 4, 9)), f)
  o <- ecospace_read_obs(f, g)
  expect_equal(terra::values(o$A, mat = FALSE), c(3, NA, NA, 9))
})
