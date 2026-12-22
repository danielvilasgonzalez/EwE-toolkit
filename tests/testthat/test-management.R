## Management measures database: the tables are consistent and the helpers do what they say
src <- function() source(file.path(REPO, "WMed-EwEbuilder", "lib_management_measures.R"), local = parent.frame())
mdir <- file.path(REPO, "data", "management_measures")

test_that("the management tables read and pass the checks", {
  src(); skip_if(!dir.exists(mdir), "no management tables")
  m <- mgmt_read(mdir)
  expect_true(mgmt_check(m))
  expect_true(all(c("MM005", "MM011", "MM014") %in% m$measures$measure_id))
  expect_true(all(m$regulations$official_source_url != ""))
})

test_that("dates written as a year or a full date are understood", {
  src()
  expect_equal(.mgmt_date(c("2005", "2007-01-29", "2020-02")), as.Date(c("2005-01-01", "2007-01-29", "2020-02-01")))
  expect_equal(.mgmt_date(c("2021", "2020-02"), end = TRUE), as.Date(c("2021-12-31", "2020-02-29")))
})

test_that("only the measures in force in a year are returned", {
  src(); skip_if(!dir.exists(mdir), "no management tables")
  m <- mgmt_read(mdir)
  y2000 <- mgmt_active(m, 2000)$measure_id
  expect_true("MM001" %in% y2000); expect_false("MM005" %in% y2000); expect_false("MM014" %in% y2000)
  y2010 <- mgmt_active(m, 2010)$measure_id
  expect_true(all(c("MM005", "MM011", "MM012") %in% y2010)); expect_false("MM001" %in% y2010)
  expect_true("MM019" %in% mgmt_active(m, 2024)$measure_id); expect_false("MM019" %in% mgmt_active(m, 2025)$measure_id)
  expect_true("MM001" %in% mgmt_active(m, date = "2007-01-28")$measure_id); expect_false("MM001" %in% mgmt_active(m, date = "2007-01-29")$measure_id)
})

test_that("measures are matched to the EwE fleets of their countries and fleet types", {
  src(); skip_if(!dir.exists(mdir), "no management tables")
  m <- mgmt_read(mdir)
  fleets <- c("SPA bottom trawlers", "FRA bottom trawlers", "ITA bottom trawlers", "MOR bottom trawlers", "SPA artisanal", "TUN purse seiners")
  f <- mgmt_fleets(m, fleets)
  expect_setequal(f[measure_id == "MM005"]$ewe_fleet, c("SPA bottom trawlers", "FRA bottom trawlers", "ITA bottom trawlers"))
  expect_true("MOR bottom trawlers" %in% f[measure_id == "MM011"]$ewe_fleet)       # GFCM: also the African fleets
  expect_false("SPA artisanal" %in% f[measure_id == "MM005"]$ewe_fleet)
})

test_that("a wrong table stops with a plain message", {
  src(); skip_if(!dir.exists(mdir), "no management tables")
  m <- mgmt_read(mdir); m$measures$regulation_id[1] <- "NOT_A_REGULATION"
  expect_error(mgmt_check(m), "unknown regulation_id")
})
