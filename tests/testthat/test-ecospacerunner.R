## EcospaceRunner: the run-info file the EwE runner reads
source(file.path(REPO, "WMed-EwEbuilder", "lib_ewe_runner.R"), local = TRUE)

test_that("the run info carries the scenario, years and changed effort only", {
  ri <- ewer_runinfo(list(model_file = "m.eiixml", ecosim = "base", timeseries = "", ecospace = "", years = 30,
                          effort = list(Trawlers = 1, Seiners = 0.5), responses = list()))
  expect_equal(ri$Configuration$RunYears, 30L)
  expect_equal(ri$Configuration$EcospaceScenario, 0)
  mods <- ri$EcosimRun$Changes[[1]]$Modifications
  expect_named(mods, "ecosim.effort[Seiners].fill")          # effort 1 = unchanged, not written
  expect_null(ri$EcospaceRun)
})

test_that("an Ecospace run gets its settings and an MPA opened from the start", {
  ri <- ewer_runinfo(list(model_file = "m.eiixml", ecosim = "base", ecospace = "space", years = 10, spinup = 5, ibm = TRUE,
                          save_first = 2000, effort = list(), responses = list(), mpa = list(Reserve = list(mode = "open"))))
  expect_equal(ri$EcospaceRun$RunSpinupYears, 5L)
  expect_true(ri$EcospaceRun$UseIBM)
  expect_equal(ri$EcospaceRun$Changes[[1]]$Modifications[["ecospace.mpa[Reserve].map.fill"]], 0)
})

test_that("arguments with spaces reach docker as one argument", {
  skip_on_os("windows")
  f <- tempfile(fileext = ".sh"); writeLines(c("#!/bin/sh", "for a in \"$@\"; do echo \"[$a]\"; done"), f); Sys.chmod(f, "755")
  ewer_docker <- function() f
  environment(.ewer_sys) <- environment()
  out <- .ewer_sys(c("--mount", "type=bind,source=/a folder/with spaces,target=/in"))
  expect_equal(out, c("[--mount]", "[type=bind,source=/a folder/with spaces,target=/in]"))
})

test_that("05b maps onto a coarser Ecospace grid are area means, onto a finer one bilinear", {
  skip_if_not_installed("terra"); source(file.path(REPO, "WMed-EwEbuilder", "lib_ewe_runner.R"), local = TRUE)
  src <- terra::rast(ncols = 20, nrows = 20, xmin = 0, xmax = 2, ymin = 40, ymax = 42, crs = "EPSG:4326")
  terra::values(src) <- rep(1:20, times = 20)                     # value = column number (west to east)
  f_in <- tempfile(fileext = ".asc"); terra::writeRaster(src, f_in, overwrite = TRUE, NAflag = -9999)
  g <- list(ncols = 2, nrows = 2, xll = 0, yll = 40, cellsize = 1)
  f_out <- tempfile(fileext = ".asc"); .ewer_regrid(f_in, g, f_out)
  m <- ewer_read_asc(f_out)
  expect_equal(sort(unique(round(m$value, 6))), c(5.5, 15.5))     # mean of columns 1-10 and 11-20
})

test_that("an ASCII map is read with its first row at the top", {
  source(file.path(REPO, "WMed-EwEbuilder", "lib_ewe_runner.R"), local = TRUE)
  f <- tempfile(fileext = ".asc")
  writeLines(c("ncols 2", "nrows 2", "xllcorner 0", "yllcorner 40", "cellsize 1", "NODATA_value -9999", "1 2", "3 -9999"), f)
  a <- ewer_read_asc(f)
  expect_equal(a[x == 0.5 & y == 41.5]$value, 1); expect_equal(a[x == 1.5 & y == 41.5]$value, 2)
  expect_equal(a[x == 0.5 & y == 40.5]$value, 3); expect_true(is.na(a[x == 1.5 & y == 40.5]$value))
})
