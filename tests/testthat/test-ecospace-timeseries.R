## DiagnosEwE: an Ecospace run read as time series (ecospace_read_ts).
## Created by: Daniel Vilas
## A 2 x 2 map at 60 and 0 degrees latitude with known values: the mean of
## a time step is weighted by cell area (cos(latitude)), -9999 cells are
## land, and the 12 months of a year are averaged.
source(file.path(REPO, "DiagnosEwE", "lib_ecosim_checks.R"))
source(file.path(REPO, "DiagnosEwE", "lib_ecospace_checks.R"))

.esp_csv <- function(dir, group, values_by_step) {
  h <- c('"<HEADER software/>"', 'EwEVersion,"6.7.0.0"', '"<HEADER ecosim/>"', "StartYear,2000", '"<HEADER ecospace/>"',
         "MapRows,2", "MapCols,2", "MapCellSize,60", "MapTopLeftLat,90", '"<HEADER end/>"', "Variable,EcospaceMapBiomass", "")
  body <- unlist(lapply(seq_along(values_by_step), function(i) {
    m <- values_by_step[[i]]
    c(paste0("Step,", i), paste0("Year,", round(i / 12, 6)), apply(m, 1, paste, collapse = ","))
  }))
  writeLines(c(h, body), file.path(dir, paste0("EcospaceMapBiomass-", group, ".csv")))
}

test_that("Ecospace maps become area-weighted yearly means", {
  d <- tempfile("esp"); dir.create(d)
  ## rows centred at 60 N (weight 0.5) and 0 (weight 1); one land cell
  m1 <- matrix(c(2, -9999, 4, 4), 2, byrow = TRUE)
  m2 <- matrix(c(6, -9999, 8, 8), 2, byrow = TRUE)
  .esp_csv(d, "Hake", c(rep(list(m1), 12), rep(list(m2), 12)))
  obs <- data.table(series = 1L, name = "Hake B", type = "Biomass", group = 5L, group_name = "Hake", kind = "biomass", relative = FALSE, weight = 1, year = 2000:2001, value = c(3.6, 7.6))
  p <- ecospace_read_ts(d, obs)
  w <- c(0.5, 1, 1); expect_equal(p[year == 2000, value], sum(c(2, 4, 4) * w) / sum(w), tolerance = 1e-9)   # 3.6
  expect_equal(p[year == 2001, value], sum(c(6, 8, 8) * w) / sum(w), tolerance = 1e-9)                    # 7.6
  expect_equal(unique(p$group), 5L)                                     # matched to the series by name
  f <- ecosim_fit(obs, p)
  expect_equal(f$SS, 0, tolerance = 1e-12); expect_equal(f$MEF, 1, tolerance = 1e-12)
})
