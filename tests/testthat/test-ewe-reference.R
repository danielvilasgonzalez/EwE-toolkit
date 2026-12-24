## DiagnosEwE's Ecopath calculations against EwE itself.
## Created by: Daniel Vilas
## Reference: the Anchovy Bay example model of the EwE runner (Official-EwE,
## AnchovyBay.eiixml), run in EwE 6.7.0.0 through EwERunner. The fixtures hold
## only its inputs (groups, diet, catches) and EwE's own biomass of the first
## Ecosim month (= the Ecopath balance): tests/testthat/fixtures/anchovybay_*.csv.
## Benthos has no biomass in the model and EE = 0.6, so EwE estimates its
## biomass. Given that biomass, DiagnosEwE must return EE = 0.6.
source(file.path(REPO, "DiagnosEwE", "lib_ecopath_checks.R"))
.fx <- function(f) fread(testthat::test_path("fixtures", f), sep = ";", dec = ",")

test_that("DiagnosEwE reproduces EwE's ecotrophic efficiency (Anchovy Bay)", {
  g <- .fx("anchovybay_groups.csv"); d <- .fx("anchovybay_diet.csv")
  dm <- matrix(0, nrow(g), nrow(g), dimnames = list(g$num, g$num))
  dm[cbind(as.character(d$prey), as.character(d$predator))] <- d$DC
  G <- g[, .(num, name, B, PB, QB, EE, U, type)]
  G[num == 8, B := g[num == 8, B_ewe]]                      # EwE's estimate of the Benthos biomass
  x <- .ecopath_model(G, dm, setNames(g$landings, g$num), setNames(g$discards, g$num), "Anchovy Bay")
  ch <- ecopath_input_checks(x)
  expect_equal(ch$EE_pred[ch$num == 8], 0.6, tolerance = 1e-4)          # the EE EwE was given
  ## the biomasses read from the model match EwE's own first month
  ok <- is.finite(g$B)
  expect_lt(max(abs(g$B[ok] / g$B_ewe[ok] - 1)), 1e-3)
  ## catches reach the right groups (landings + discards)
  expect_equal(ch$catch[match(c(2, 6), ch$num)], c(0.0045, 1.4), tolerance = 1e-9)
  ## every diet column of a consumer sums to 1 (as EwE requires)
  cs <- colSums(dm)[G$type == 0 & G$num %in% d$predator]
  expect_true(all(abs(cs - 1) < 1e-6))
})
