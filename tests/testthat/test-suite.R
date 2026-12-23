## The suite: every tool has its folder, README, colours and logos; the home page parses
test_that("every tool has a folder, a README, colours and its logo and icon", {
  source(file.path(REPO, "shared", "suite_style.R"), local = TRUE)
  for (app in names(SUITE_APPS)) {
    expect_true(app %in% names(SUITE_PALETTE), info = app)
    for (k in c("logo", "icon")) expect_true(file.exists(file.path(REPO, "WMed-EwEbuilder", "images", paste0(app, "_", k, ".png"))), info = paste(app, k))
  }
  for (d in c("WMed-EwEbuilder", "DietMiner", "EcospaceRunner", "DiagnosEwE")) expect_true(file.exists(file.path(REPO, d, "README.md")), info = d)
})

test_that("the R code of the apps and the launcher parses", {
  for (f in c("start.R", "shared/suite_style.R", "shared/home/app.R", "DietMiner/app.R", "DietMiner/lib_dietminer.R",
              "EcospaceRunner/app.R", "WMed-EwEbuilder/lib_ewe_runner.R", "WMed-EwEbuilder/lib_ewe_model_inventory.R"))
    expect_silent(parse(file.path(REPO, f)))
})

test_that("the model inventory knows which points are in the Western Mediterranean", {
  source(file.path(REPO, "WMed-EwEbuilder", "lib_ewe_model_inventory.R"), local = TRUE)
  sq <- rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1))
  expect_true(.inv_in_poly(0.5, 0.5, sq)); expect_false(.inv_in_poly(1.5, 0.5, sq))
  polys <- .inv_gsa_polys(REPO)
  skip_if(!length(polys), "no GSA polygons")
  expect_true(.inv_near_gsa(2.0, 40.5, polys))               # Balearic Sea
  expect_false(.inv_near_gsa(14, 43.7, polys))               # central Adriatic
  expect_equal(nrow(ewe_model_inventory(tempfile(), REPO)[status != "Not in EcoBase"]), 0)   # no EcoBase list yet: only the hand-kept models
})
