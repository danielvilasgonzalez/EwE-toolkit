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

test_that("management areas as ASCII maps: on the model grid, land 0, one map per gear, cover between 0 and 1", {
  skip_if_not_installed("terra"); skip_if_not_installed("sf"); src()
  sq <- sf::st_sf(spatial_id = c("A1", "A2"), area_name = c("a", "b"), restricted_gear = c("OTB|PS", "OTB"),
                  restriction_type = "full prohibition", start_date = "2000-01-01", end_date = c("", "2010-01-01"), legal_reference = "test",
                  geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 2), c(0, 2), c(0, 0)))),
                                        sf::st_polygon(list(rbind(c(3, 0), c(4, 0), c(4, 1), c(3, 1), c(3, 0)))), crs = 4326))
  dep <- terra::rast(xmin = -1, xmax = 5, ymin = -1, ymax = 3, resolution = 0.5, crs = "EPSG:4326"); terra::values(dep) <- 100
  dep[1] <- 0                                                     # one land cell
  td <- tempfile(); p <- mgmt_ascii(sq, dep, td, "binary", "gear")
  expect_setequal(basename(p), c("closed_OTB.asc", "closed_PS.asc"))
  otb <- terra::rast(file.path(td, "closed_OTB.asc")); ps <- terra::rast(file.path(td, "closed_PS.asc"))
  expect_true(terra::compareGeom(otb, dep, stopOnError = FALSE))
  expect_equal(sum(terra::values(ps)), 16)                        # 2 x 2 degrees = 16 cells of 0.5
  expect_equal(sum(terra::values(otb)), 16 + 4)
  expect_equal(terra::values(otb)[1], 0)                          # land stays 0
  expect_true(file.exists(file.path(td, "README.txt")))
  cv <- terra::rast(mgmt_ascii(sq[2, ], 20, tempfile(), "cover", "all", ext = c(-1, 5, -1, 3)))
  expect_true(all(terra::values(cv) >= 0 & terra::values(cv) <= 1)); expect_gt(max(terra::values(cv)), 0)
  expect_error(mgmt_ascii(sq[0, ], dep, tempfile()), "No areas")
})

test_that("protected areas: marine sites in the model area kept once, land and outside sites left out", {
  skip_if_not_installed("sf"); src()
  sq <- function(x, y, d = 0.5) sf::st_polygon(list(rbind(c(x, y), c(x + d, y), c(x + d, y + d), c(x, y + d), c(x, y))))
  w <- sf::st_sf(SITE_ID = c(1, 2, 3), NAME_ENG = c("Sea MPA", "Land park", "Far MPA"), DESIG_ENG = c("Marine Reserve", "National Park", "Marine Reserve"),
                 DESIG_TYPE = "National", IUCN_CAT = c("II", "II", "IV"), REALM = c("Marine", "Terrestrial", "Marine"), NO_TAKE = c("All", "Not Applicable", "None"),
                 STATUS_YR = c(1990, 1990, 2000), ISO3 = "ESP", GOV_TYPE = "Federal",
                 geometry = sf::st_sfc(sq(3, 42), sq(1, 41), sq(30, 30), crs = 4326))
  d <- tempfile(); dir.create(d); sf::st_write(w, file.path(d, "a.shp"), quiet = TRUE); sf::st_write(w[1, ], file.path(d, "b.gpkg"), quiet = TRUE)
  pa <- mgmt_protected_areas(d, file.path(d, "out.geojson"))
  expect_equal(nrow(pa), 1); expect_equal(pa$name, "Sea MPA"); expect_equal(pa$no_take, "All"); expect_equal(pa$pa_id, "WDPA:1")
  expect_true(file.exists(file.path(d, "out.geojson")))
  expect_gt(pa$area_km2, 1000)
})
