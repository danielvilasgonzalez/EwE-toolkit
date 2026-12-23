## Ecopath input checks: derived values and flags on a tiny invented model
source(file.path(REPO, "WMed-EwEbuilder", "lib_ecopath_checks.R"), local = TRUE)

tiny <- function() list(
  B = data.table(FG_num = 1:3, FG_name = c("Fish A", "Shrimp B", "Detritus"), Biomass = c(1, 0.5, 10), EE_input = NA),
  PBQB = data.table(FG_num = 1:3, FG_name = c("Fish A", "Shrimp B", "Detritus"), PB_FG = c(0.5, 2, NA), QB_FG = c(4, 10, NA)),
  L = data.table(FG_num = 1:3, FG_name = c("Fish A", "Shrimp B", "Detritus"), Trawl = c(0.2, 0.1, 0), Seine = c(0.1, 0, 0)),
  Di = data.table(FG_num = 1:3, FG_name = c("Fish A", "Shrimp B", "Detritus"), Trawl = c(0, 0.05, 0), Seine = 0),
  diet = data.table(Prey_FG_num = 1:3, Prey_FG_name = c("Fish A", "Shrimp B", "Detritus"),
                    Predator_1_FishA = c(0, 0.6, 0.4), Predator_2_ShrimpB = c(0, 0, 1)))

test_that("catch, F, predation and EE follow the Ecopath equations", {
  ch <- ecopath_input_checks(tiny())
  a <- ch[FG == "Fish A"]; b <- ch[FG == "Shrimp B"]
  expect_equal(a$catch, 0.3); expect_equal(a$F, 0.3); expect_equal(a$PQ, 0.125)
  ## predation on shrimp: B_fish x QB_fish x DC = 1 x 4 x 0.6 = 2.4; production 0.5 x 2 = 1; catch 0.15
  expect_equal(b$EE, (2.4 + 0.15) / 1); expect_equal(b$EE_pred, 2.4); expect_equal(b$severity, "error")
  expect_match(b$main_predators, "Fish A 100%")
  expect_equal(a$EE, 0.3 / 0.5); expect_equal(a$severity, "ok")
})

test_that("a diet that does not sum to 1 and an odd P/Q are flagged", {
  x <- tiny(); x$diet$Predator_1_FishA <- c(0, 0.5, 0.3); x$PBQB$QB_FG[1] <- 1
  ch <- ecopath_input_checks(x)
  expect_match(ch[FG == "Fish A"]$flags, "diet does not sum to 1"); expect_match(ch[FG == "Fish A"]$flags, "P/Q outside")
})

test_that("mammals keep their low P/Q without a warning", {
  x <- tiny(); x$B$FG_name[1] <- x$PBQB$FG_name[1] <- "Bottlenose dolphins"; x$PBQB$PB_FG[1] <- 0.08; x$PBQB$QB_FG[1] <- 12
  ch <- ecopath_input_checks(x)
  expect_false(grepl("P/Q", ch[FG == "Bottlenose dolphins"]$flags))
})
