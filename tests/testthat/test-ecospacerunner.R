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
