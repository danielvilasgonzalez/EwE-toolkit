## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: lib_ecopath_checks.R
## =================================================================
## lib_ecopath_checks.R
## Created by: Daniel Vilas
##
## Checks of the Ecopath inputs in the workbook (ecopath_ecosim_inputs.xlsx)
## before they go to EwE: one row per FG with B, P/B, Q/B, catch and the
## values EwE will derive from them, and a flag for anything that looks odd.
## Nothing is changed: the table is for review (Ecopath inputs explorer of
## the page, or ecopath_input_checks() in R).
##
## Derived values (Ecopath master equation, Christensen & Walters 2004):
##   catch C       landings + discards of all fleets (t/km2/year)
##   F             C / B
##   M2            predation on the FG: sum over predators j of B_j x Q/B_j x DC_ji
##   EE            (M2 + C) / (B x P/B)  - above 1 the group cannot balance
##   P/Q           P/B / Q/B (gross efficiency)
## Checks and their limits (change them here):
CHECK_LIMITS <- list(
  pq_min = 0.05, pq_max = 0.35,        # P/Q of consumers outside this range: warn (fish usually 0.1-0.3)
  pq_max_endotherm = 0.05,             # mammals and birds: P/Q is normally about 0.01; warn only above this
  endotherm = "dolphin|whale|cetacean|seal|bird",   # FG names taken as mammals or birds (edit for other models)
  ee_max = 1,                          # EE above 1: error (predation + catch exceed production)
  diet_tol = 0.01,                     # diet column not summing to 1 +/- tol: error
  b_min = 1e-5, b_max = 100,           # biomass (t/km2) outside: warn
  cannibal_max = 0.3                   # share of the FG in its own diet above: warn
)
## Producers and detritus have no Q/B: their P/Q and diet checks are skipped.

suppressPackageStartupMessages(library(data.table))

.num <- function(x) suppressWarnings(as.numeric(x))

## read the sheets the checks need; returns NULL when the workbook is missing
ecopath_read_inputs <- function(wb_path) {
  if (is.na(wb_path) || !file.exists(wb_path)) return(NULL)
  rd <- function(sh) tryCatch(as.data.table(openxlsx::read.xlsx(wb_path, sh, check.names = FALSE, sep.names = " ")), error = function(e) NULL)
  list(B = rd("Ecopath_B"), PBQB = rd("Ecopath_PBQB"), L = rd("Ecopath_L"), Di = rd("Ecopath_Di"), diet = rd("Ecopath_diet"))
}

## x: the list of ecopath_read_inputs() (tables with FG_num, FG_name and the columns of the workbook)
ecopath_input_checks <- function(x, lim = CHECK_LIMITS) {
  stopifnot(!is.null(x$B), !is.null(x$PBQB))
  fg <- x$B[, .(FG_num = as.integer(FG_num), FG = FG_name, B = .num(Biomass), EE_input = .num(EE_input))]
  pq <- x$PBQB[, .(FG_num = as.integer(FG_num), PB = .num(PB_FG), QB = .num(QB_FG))]
  fg <- merge(fg, pq, by = "FG_num", all.x = TRUE, sort = TRUE)
  n <- nrow(fg)
  ## catch: landings + discards over all fleet columns
  csum <- function(t) { if (is.null(t)) return(rep(0, n)); cols <- setdiff(names(t), c("FG_num", "FG_name"))
    v <- t[, .(FG_num = as.integer(FG_num), s = rowSums(as.matrix(t[, lapply(.SD, .num), .SDcols = cols]), na.rm = TRUE))]
    v$s[match(fg$FG_num, v$FG_num)] }
  fg[, `:=`(landings = csum(x$L), discards = csum(x$Di))]
  fg[is.na(landings), landings := 0][is.na(discards), discards := 0]
  fg[, catch := landings + discards]
  ## diet: prey rows x predator columns "Predator_<num>_<name>"
  M2 <- rep(0, n); dsum <- rep(NA_real_, n); cann <- rep(NA_real_, n)
  if (!is.null(x$diet)) {
    pc <- grep("^Predator_[0-9]+_", names(x$diet), value = TRUE)
    prey <- as.integer(x$diet$Prey_FG_num)
    for (cn in pc) {
      j <- as.integer(sub("^Predator_([0-9]+)_.*$", "\\1", cn)); k <- match(j, fg$FG_num); if (is.na(k)) next
      dc <- .num(x$diet[[cn]]); dc[is.na(dc)] <- 0
      dsum[k] <- sum(dc); cann[k] <- sum(dc[prey == j])
      cons <- fg$B[k] * fg$QB[k]; if (!is.finite(cons)) next
      hit <- match(prey, fg$FG_num); ok <- !is.na(hit)
      M2[hit[ok]] <- M2[hit[ok]] + cons * dc[ok]
    }
  }
  fg[, `:=`(M2 = M2, diet_sum = dsum, cannibalism = cann)]
  fg[, `:=`(F = fifelse(B > 0, catch / B, NA_real_), PQ = fifelse(QB > 0, PB / QB, NA_real_))]
  fg[, prod := B * PB]
  fg[, `:=`(EE = fifelse(prod > 0, (M2 + catch) / prod, NA_real_), EE_pred = fifelse(prod > 0, M2 / prod, NA_real_),
            EE_fish = fifelse(prod > 0, catch / prod, NA_real_))]
  consumer <- is.finite(fg$QB) & fg$QB > 0
  ## flags
  fl <- vector("list", n); sev <- integer(n)
  add <- function(i, msg, s) for (k in which(i)) { fl[[k]] <<- c(fl[[k]], msg); sev[k] <<- max(sev[k], s) }
  add(!is.finite(fg$B) & !is.finite(fg$EE_input), "no biomass and no EE: EwE cannot estimate the group", 2L)
  add(!is.finite(fg$PB), "no P/B", 2L)
  endo <- grepl(lim$endotherm, fg$FG, ignore.case = TRUE)
  add(consumer & !endo & is.finite(fg$PQ) & (fg$PQ < lim$pq_min | fg$PQ > lim$pq_max),
      sprintf("P/Q outside %.2f-%.2f", lim$pq_min, lim$pq_max), 1L)
  add(consumer & endo & is.finite(fg$PQ) & fg$PQ > lim$pq_max_endotherm,
      sprintf("P/Q above %.2f for a mammal or bird group", lim$pq_max_endotherm), 1L)
  add(is.finite(fg$EE_fish) & fg$EE_fish > 1, "catch above production (F > P/B): check catch or biomass", 2L)
  add(is.finite(fg$EE) & fg$EE > lim$ee_max & !(is.finite(fg$EE_fish) & fg$EE_fish > 1),
      sprintf("EE above %g: predation and catch exceed production (see main_predators)", lim$ee_max), 2L)
  add(consumer & is.finite(fg$diet_sum) & abs(fg$diet_sum - 1) > lim$diet_tol, "diet does not sum to 1", 2L)
  add(consumer & !is.finite(fg$diet_sum), "consumer without a diet column", 2L)
  add(is.finite(fg$B) & (fg$B < lim$b_min | fg$B > lim$b_max), sprintf("biomass outside %g-%g t/km2", lim$b_min, lim$b_max), 1L)
  add(is.finite(fg$cannibalism) & fg$cannibalism > lim$cannibal_max, sprintf("cannibalism above %.0f%% of the diet", 100 * lim$cannibal_max), 1L)
  fg[, flags := vapply(fl, function(z) if (length(z)) paste(unique(z), collapse = "; ") else "", "")]
  fg[, severity := c("ok", "warn", "error")[sev + 1L]]
  ## main predators of the groups with EE > 1 (who eats them)
  fg[, main_predators := NA_character_]
  if (!is.null(x$diet)) for (k in which(is.finite(fg$EE) & fg$EE > lim$ee_max & fg$EE_pred > 0.5)) {
    i <- fg$FG_num[k]; r <- which(as.integer(x$diet$Prey_FG_num) == i); if (!length(r)) next
    pc <- grep("^Predator_[0-9]+_", names(x$diet), value = TRUE)
    eat <- vapply(pc, function(cn) { j <- match(as.integer(sub("^Predator_([0-9]+)_.*$", "\\1", cn)), fg$FG_num)
      if (is.na(j)) 0 else { v <- fg$B[j] * fg$QB[j] * .num(x$diet[[cn]][r]); if (is.finite(v)) v else 0 } }, 0)
    if (sum(eat) <= 0) next
    s <- sort(eat / sum(eat), decreasing = TRUE)[1:min(3, sum(eat > 0))]
    nm <- fg$FG[match(as.integer(sub("^Predator_([0-9]+)_.*$", "\\1", names(s))), fg$FG_num)]
    set(fg, k, "main_predators", paste(sprintf("%s %.0f%%", nm, 100 * s), collapse = ", "))
  }
  fg[, .(FG_num, FG, B, PB, QB, PQ, EE_input, landings, discards, catch, F, EE, EE_pred, EE_fish, diet_sum, cannibalism,
         main_predators, severity, flags)]
}
