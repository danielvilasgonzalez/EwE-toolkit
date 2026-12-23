## DiagnosEwE - Ecopath checks: derived values, flags and the EwE file reader on a tiny invented model
source(file.path(REPO, "DiagnosEwE", "lib_ecopath_checks.R"), local = TRUE)

tiny <- function() {
  g <- data.table(num = 1:3, name = c("Fish A", "Shrimp B", "Detritus"), B = c(1, 0.5, 10),
                  PB = c(0.5, 2, NA), QB = c(4, 10, NA), EE = NA_real_, U = NA_real_)
  dm <- matrix(0, 3, 3, dimnames = list(1:3, 1:3))
  dm[, 1] <- c(0, 0.6, 0.4); dm[, 2] <- c(0, 0, 1)                    # [prey, predator]
  .ecopath_model(g, dm, c(`1` = 0.3, `2` = 0.1, `3` = 0), c(`1` = 0, `2` = 0.05, `3` = 0), "test")
}

test_that("catch, F, predation, EE and trophic level follow the Ecopath equations", {
  ch <- ecopath_input_checks(tiny())
  a <- ch[name == "Fish A"]; b <- ch[name == "Shrimp B"]
  expect_equal(a$catch, 0.3); expect_equal(a$F, 0.3); expect_equal(a$PQ, 0.125)
  ## predation on shrimp: B_fish x QB_fish x DC = 1 x 4 x 0.6 = 2.4; production 0.5 x 2 = 1; catch 0.15
  expect_equal(b$EE, (2.4 + 0.15) / 1); expect_equal(b$EE_pred, 2.4); expect_equal(b$severity, "error")
  expect_match(b$main_predators, "Fish A 100%")
  expect_equal(a$EE, 0.3 / 0.5)
  expect_equal(b$TL, 2); expect_equal(a$TL, 1 + 0.6 * 2 + 0.4 * 1)
  expect_equal(ch[name == "Detritus"]$type, "detritus")
})

test_that("a diet above 1, an odd P/Q and cannibalism are flagged; a diet below 1 is import", {
  x <- tiny(); x$diet[, 1] <- c(0, 0.5, 0.3)
  expect_false(grepl("diet", ecopath_input_checks(x)[name == "Fish A"]$flags))
  x <- tiny(); x$diet[, 1] <- c(0, 0.8, 0.4); x$groups[1, QB := 1]
  f <- ecopath_input_checks(x)[name == "Fish A"]$flags
  expect_match(f, "diet"); expect_match(f, "P/Q")
  x <- tiny(); x$diet[, 1] <- c(0.2, 0.4, 0.4)
  expect_match(ecopath_input_checks(x)[name == "Fish A"]$flags, "cannibal")
})

test_that("mammals keep their low P/Q without a warning", {
  x <- tiny(); x$groups[1, `:=`(name = "Bottlenose dolphins", PB = 0.08, QB = 12)]
  expect_false(grepl("P/Q", ecopath_input_checks(x)[name == "Bottlenose dolphins"]$flags))
})

test_that("the EwE file reader skips the Total column and multiplies by habitat area", {
  d <- file.path(tempdir(), paste0("ewe_", as.integer(Sys.time()))); dir.create(d)
  writeLines(c("Group,Group name,Habitat area (fraction),Biomass in habitat area (t/km2),Production / biomass (/year),Consumption / biomass (/year),Ecotrophic efficiency",
               "1,Fish A,0.5,2,0.5,4,", "2,Shrimp B,1,0.5,2,10,", "3,Detritus,1,10,,,"), file.path(d, "m-Basic_input.csv"))
  writeLines(c("Prey \\ predator,Prey name,1,2", "1,Fish A,0,0", "2,Shrimp B,0.6,0", "3,Detritus,0.4,1", "Import,,0,0", "Sum,,1,1"),
             file.path(d, "m-Diet_composition.csv"))
  writeLines(c("Group,Group name,Trawl,Seine,Total", "1,Fish A,0.2,0.1,0.3", "2,Shrimp B,0.1,0,0.1"), file.path(d, "m-Landings.csv"))
  x <- ecopath_read_ewe_csv(d)
  expect_equal(x$groups[num == 1]$B, 1)                                 # 2 t/km2 in half the area
  expect_equal(unname(x$landings["1"]), 0.3)                            # Total column not added again
  expect_equal(unname(x$diet["2", "1"]), 0.6)
  expect_equal(ecopath_input_checks(x)[name == "Shrimp B"]$EE, (2.4 + 0.1) / 1)
})

test_that("PREBAL gives slopes, the biomass span and no error on a small model", {
  x <- tiny(); p <- ecopath_prebal(x)
  expect_true(all(c("summary", "span", "off_slope", "data") %in% names(p)))
  expect_equal(p$span$orders_of_magnitude, log10(1 / 0.5), tolerance = 1e-6)   # living groups only
})
