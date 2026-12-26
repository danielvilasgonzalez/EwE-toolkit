## EwE tool suite - DiagnosEwE. This file: DiagnosEwE/lib_ecopath_checks.R
## =================================================================
## lib_ecopath_checks.R
## Created by: Daniel Vilas
##
## Diagnostics of an Ecopath model before and after balancing, from its
## inputs. Nothing is changed: every function returns tables for review.
## Used by DiagnosEwE (app.R) and by the Ecopath inputs explorer of the
## WMed-EwEbuilder page.
##
## Reading a model (both give the same list, see .ecopath_model()):
##   ecopath_read_ewe_csv(dir)    the CSV files EwE exports (and WMed-EwEbuilder
##                                writes to <out_dir>/ewe_import/): *-Basic_input.csv,
##                                *-Diet_composition.csv, *-Landings.csv, *-Discards.csv
##   ecopath_read_inputs(wb_path) the WMed-EwEbuilder workbook (ecopath_ecosim_inputs.xlsx)
## Checks:
##   ecopath_input_checks(x)      one row per group: inputs, what EwE derives
##                                from them (TL, catch, F, M2, EE, P/Q, R, R/A)
##                                and a flag for anything that breaks a rule
##   ecopath_prebal(x, checks)    PREBAL: biomass span and the slopes of log
##                                biomass, P/B and Q/B across trophic levels,
##                                with the groups that lie well off each slope
##
## Equations (Ecopath master equations):
##   catch C = landings + discards; F = C / B
##   M2_i = sum over predators j of B_j x Q/B_j x DC_ji     (predation on i)
##   EE = (M2 + C) / (B x P/B)
##   TL = 1 for producers and detritus; TL_i = 1 + sum_j DC_ij TL_j
##   assimilation A = Q x (1 - U); respiration R = A - P; R/A = 1 - P/A
##
## Rules and limits (CHECK_LIMITS, below; change them there). Source, read in
## full: Heymans et al. 2016, Best practice in Ecopath with Ecosim food-web
## models for ecosystem-based management, Ecological Modelling 331: 173-184,
## https://doi.org/10.1016/j.ecolmodel.2015.12.007 (CC BY), which summarises
## the PREBAL diagnostics of Link 2010 (https://doi.org/10.1016/j.ecolmodel.2010.03.012):
##   EE < 1; P/Q (gross efficiency) mostly 0.1-0.3, above 0.5 rare; R/A < 1;
##   cannibalism under about 5% (else split into stanzas); biomass spanning
##   5-7 orders of magnitude; log biomass declining with trophic level and
##   predator vital rates below those of their prey, groups well off the
##   slope to be checked; unexploited, uneaten predators need a biomass;
##   default unassimilated consumption 0.2, zooplankton about 0.4.
## Our own choices (not in that paper), marked ASSUMPTION below: mammals and
## birds keep their low P/Q without a warning; "well off the slope" = a
## standardised residual beyond 2.

suppressPackageStartupMessages(library(data.table))

CHECK_LIMITS <- list(
  ee_max = 1,                          # EE above 1: error
  pq_min = 0.1, pq_max = 0.3,          # P/Q outside: warn (Heymans et al. 2016)
  pq_error = 0.5,                      # P/Q above: error (GE above 0.5 is rare)
  endotherm = "dolphin|whale|cetacean|seal|bird|turtle",  # ASSUMPTION: groups with low P/Q by nature (no P/Q floor)
  ra_max = 1,                          # R/A of 1 or more (no respiration left): error
  cannibal_max = 0.05,                 # share of the group in its own diet: warn (Heymans et al. 2016)
  diet_tol = 0.01,                     # diet column summing to 1 +/- tol (the rest = import): else error
  span_min = 5, span_max = 7,          # orders of magnitude of biomass across living groups (PREBAL)
  resid_max = 2,                       # ASSUMPTION: |standardised residual| off a PREBAL slope to flag
  u_default = 0.2, u_zoo = 0.4,        # unassimilated consumption when the model gives none
  zoo = "zooplankton|copepod|salp|gelatinous|jelly"
)

.num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)))

## --- Reading -------------------------------------------------------------------
## common form: list(groups = data.table(num, name, B, PB, QB, EE, U, type), diet = matrix
## [prey num x predator num], landings, discards = numeric by group num, source = text)
.ecopath_model <- function(groups, diet, landings, discards, source) {
  groups[, type := fifelse(grepl("detritus|discard", name, ignore.case = TRUE) & (!is.finite(QB) | QB == 0), "detritus",
                   fifelse(!is.finite(QB) | QB == 0, "producer", "consumer"))]
  list(groups = groups, diet = diet, landings = landings, discards = discards, source = source)
}
.read_any <- function(f) {
  l1 <- readLines(f, n = 1, warn = FALSE, encoding = "UTF-8")
  sep <- if (lengths(regmatches(l1, gregexpr(";", l1))) > lengths(regmatches(l1, gregexpr(",", l1)))) ";" else ","
  fread(f, sep = sep, colClasses = "character", encoding = "UTF-8", header = TRUE, fill = TRUE)
}
ecopath_read_ewe_csv <- function(dir) {
  fx <- function(p) { f <- list.files(dir, pattern = p, full.names = TRUE, ignore.case = TRUE); if (length(f)) f[1] else NA_character_ }
  fb <- fx("Basic_input\\.csv$"); fd <- fx("Diet_composition\\.csv$")
  if (is.na(fb) || is.na(fd)) stop("Not found in ", dir, ": the EwE files *-Basic_input.csv and *-Diet_composition.csv.", call. = FALSE)
  b <- .read_any(fb); setnames(b, 1:2, c("num", "name"))
  col <- function(p) { k <- grep(p, names(b), ignore.case = TRUE); if (length(k)) .num(b[[k[1]]]) else rep(NA_real_, nrow(b)) }
  g <- data.table(num = as.integer(b$num), name = b$name, B = col("^Biomass in habitat|^Biomass"), PB = col("^Production / biomass"),
                  QB = col("^Consumption / biomass"), EE = col("^Ecotrophic"), U = col("^Unassim"))
  hab <- col("^Hab(itat)? area"); g[, B := fifelse(is.finite(hab) & hab > 0 & is.finite(B), B * hab, B)]   # biomass over the whole area
  g <- g[is.finite(num)]
  d <- .read_any(fd); setnames(d, 1:2, c("prey", "prey_name"))
  d <- d[is.finite(suppressWarnings(as.integer(prey)))]                  # drop the Import / Sum rows
  pn <- as.integer(names(d)[-(1:2)])
  dm <- matrix(0, nrow(g), nrow(g), dimnames = list(g$num, g$num))
  i <- match(as.integer(d$prey), g$num); ok <- !is.na(i)
  for (k in seq_along(pn)) { j <- match(pn[k], g$num); if (is.na(j)) next
    v <- .num(d[[k + 2]]); v[!is.finite(v)] <- 0; dm[i[ok], j] <- v[ok] }
  fleet <- function(p) { f <- fx(p); if (is.na(f)) return(setNames(rep(0, nrow(g)), g$num))
    x <- .read_any(f); setnames(x, 1:2, c("num", "name")); x <- x[is.finite(suppressWarnings(as.integer(num)))]
    fc <- setdiff(names(x)[-(1:2)], grep("^total$|^sum$", names(x), ignore.case = TRUE, value = TRUE))   # fleets only, not EwE's Total column
    s <- rowSums(as.matrix(x[, lapply(.SD, .num), .SDcols = fc]), na.rm = TRUE)
    out <- setNames(rep(0, nrow(g)), g$num); out[as.character(as.integer(x$num))] <- s; out }
  .ecopath_model(g, dm, fleet("Landings\\.csv$"), fleet("Discards\\.csv$"), paste("EwE files in", dir))
}
ecopath_read_inputs <- function(wb_path) {
  if (is.na(wb_path) || !file.exists(wb_path)) return(NULL)
  rd <- function(sh) tryCatch(as.data.table(openxlsx::read.xlsx(wb_path, sh, check.names = FALSE, sep.names = " ")), error = function(e) NULL)
  B <- rd("Ecopath_B"); P <- rd("Ecopath_PBQB"); L <- rd("Ecopath_L"); Di <- rd("Ecopath_Di"); D <- rd("Ecopath_diet")
  if (is.null(B) || is.null(P)) return(NULL)
  g <- merge(B[, .(num = as.integer(FG_num), name = FG_name, B = .num(Biomass), EE = .num(EE_input))],
             P[, .(num = as.integer(FG_num), PB = .num(PB_FG), QB = .num(QB_FG))], by = "num", all.x = TRUE)
  g[, U := NA_real_]
  dm <- matrix(0, nrow(g), nrow(g), dimnames = list(g$num, g$num))
  if (!is.null(D)) for (cn in grep("^Predator_[0-9]+_", names(D), value = TRUE)) {
    j <- match(as.integer(sub("^Predator_([0-9]+)_.*$", "\\1", cn)), g$num); if (is.na(j)) next
    v <- .num(D[[cn]]); v[!is.finite(v)] <- 0; i <- match(as.integer(D$Prey_FG_num), g$num); ok <- !is.na(i); dm[i[ok], j] <- v[ok] }
  fl <- function(t) { out <- setNames(rep(0, nrow(g)), g$num); if (is.null(t)) return(out)
    s <- rowSums(as.matrix(t[, lapply(.SD, .num), .SDcols = setdiff(names(t), c("FG_num", "FG_name"))]), na.rm = TRUE)
    out[as.character(as.integer(t$FG_num))] <- s; out }
  .ecopath_model(g, dm, fl(L), fl(Di), paste("workbook", basename(wb_path)))
}

## --- Trophic levels: TL = 1 + DC %*% TL for consumers, 1 for producers and detritus
ecopath_trophic_levels <- function(x) {
  g <- x$groups; n <- nrow(g); A <- t(x$diet)                          # A[i, j] = share of prey j in the diet of i
  A[g$type != "consumer", ] <- 0
  tl <- tryCatch(solve(diag(n) - A, rep(1, n)), error = function(e) rep(NA_real_, n))
  setNames(as.numeric(tl), g$num)
}

## --- Group checks ----------------------------------------------------------------
ecopath_input_checks <- function(x, lim = CHECK_LIMITS) {
  g <- copy(x$groups); n <- nrow(g); D <- x$diet
  g[, `:=`(landings = as.numeric(x$landings[as.character(num)]), discards = as.numeric(x$discards[as.character(num)]))]
  g[is.na(landings), landings := 0][is.na(discards), discards := 0][, catch := landings + discards]
  g[, U_used := fifelse(is.finite(U), U, fifelse(grepl(lim$zoo, name, ignore.case = TRUE), lim$u_zoo, lim$u_default))]
  g[, TL := ecopath_trophic_levels(x)]
  cons <- ifelse(g$type == "consumer" & is.finite(g$B) & is.finite(g$QB), g$B * g$QB, 0)
  g[, M2 := as.numeric(D %*% cons)]                                     # predation on each prey
  g[, diet_sum := fifelse(type == "consumer", colSums(D), NA_real_)]
  g[, cannibalism := fifelse(type == "consumer", diag(D), NA_real_)]
  g[, `:=`(F = fifelse(B > 0, catch / B, NA_real_), PQ = fifelse(type == "consumer" & QB > 0, PB / QB, NA_real_))]
  g[, prod := B * PB]
  g[, `:=`(EE_calc = fifelse(prod > 0, (M2 + catch) / prod, NA_real_), EE_pred = fifelse(prod > 0, M2 / prod, NA_real_),
           EE_fish = fifelse(prod > 0, catch / prod, NA_real_))]
  g[, `:=`(RA = fifelse(type == "consumer" & QB > 0, 1 - PB / (QB * (1 - U_used)), NA_real_),
           RB = fifelse(type == "consumer" & QB > 0, QB * (1 - U_used) - PB, NA_real_))]
  eaten <- rowSums(D[, g$type == "consumer", drop = FALSE]) > 0
  ## flags: severity 2 = error (EwE cannot balance it as it is), 1 = warn (unusual)
  fl <- vector("list", n); sev <- integer(n)
  add <- function(i, msg, s) for (k in which(i)) { fl[[k]] <<- c(fl[[k]], msg); sev[k] <<- max(sev[k], s) }
  live <- g$type != "detritus"
  endo <- grepl(lim$endotherm, g$name, ignore.case = TRUE)
  add(live & !is.finite(g$B) & !is.finite(g$EE), "no biomass and no EE: EwE cannot estimate the group", 2L)
  add(live & !eaten & g$catch == 0 & !is.finite(g$B), "not eaten and not fished: needs a biomass (EE cannot estimate it)", 2L)
  add(live & !is.finite(g$PB), "no P/B", 2L)
  add(g$type == "consumer" & !is.finite(g$QB), "no Q/B", 2L)
  add(is.finite(g$EE_fish) & g$EE_fish > 1, "catch above production (F > P/B): check catch or biomass", 2L)
  add(is.finite(g$EE_calc) & g$EE_calc > lim$ee_max & !(is.finite(g$EE_fish) & g$EE_fish > 1),
      "EE above 1: predation and catch exceed production (see main predators)", 2L)
  add(is.finite(g$PQ) & g$PQ > lim$pq_error, sprintf("P/Q above %.1f (rare)", lim$pq_error), 2L)
  add(is.finite(g$PQ) & g$PQ <= lim$pq_error & (g$PQ > lim$pq_max | (g$PQ < lim$pq_min & !endo)),
      sprintf("P/Q outside %.1f-%.1f", lim$pq_min, lim$pq_max), 1L)
  add(is.finite(g$RA) & g$RA >= lim$ra_max, "R/A of 1 or more", 2L)
  add(is.finite(g$RA) & g$RA < 0, "negative respiration (P above assimilated food): lower P/B or raise Q/B", 2L)
  add(g$type == "consumer" & is.finite(g$diet_sum) & (g$diet_sum > 1 + lim$diet_tol | g$diet_sum < 1e-9), "diet empty or summing above 1", 2L)
  add(is.finite(g$cannibalism) & g$cannibalism > lim$cannibal_max, sprintf("cannibalism above %.0f%%: split into stanzas?", 100 * lim$cannibal_max), 1L)
  g[, flags := vapply(fl, function(z) if (length(z)) paste(unique(z), collapse = "; ") else "", "")]
  g[, severity := c("ok", "warn", "error")[sev + 1L]]
  ## who eats the groups with EE above 1 most
  g[, main_predators := NA_character_]
  for (k in which(is.finite(g$EE_calc) & g$EE_calc > lim$ee_max & g$EE_pred > 0.5)) {
    e <- cons * D[k, ]; if (sum(e) <= 0) next
    s <- sort(e[e > 0] / sum(e), decreasing = TRUE)[1:min(3, sum(e > 0))]
    set(g, k, "main_predators", paste(sprintf("%s %.0f%%", g$name[match(as.integer(names(s)), g$num)], 100 * s), collapse = ", "))
  }
  ## why EE is above 1, in words: predation, catch, or both
  ##   predation: predation alone exceeds production (EE_pred > 1)
  ##   catch:     catch alone exceeds production (EE_fish > 1, F > P/B)
  ##   both:      each alone exceeds production, or neither does but together they do
  g[, EE_cause := fcase(!(is.finite(EE_calc) & EE_calc > lim$ee_max), NA_character_,
                        EE_pred > 1 & EE_fish > 1, "both: predation alone and catch alone each exceed production",
                        EE_fish > 1, sprintf("catch: catch alone is %.0f%% of production (F %.2g > P/B %.2g)", 100 * EE_fish, F, PB),
                        EE_pred > 1, sprintf("predation: predation alone is %.0f%% of production", 100 * EE_pred),
                        default = sprintf("both: together above production (predation %.0f%%, catch %.0f%% of it), mostly %s",
                                          100 * EE_pred, 100 * EE_fish, fifelse(EE_pred >= EE_fish, "predation", "catch")))]
  g[, what_to_check := fcase(is.na(EE_cause), NA_character_,
                             grepl("^catch", EE_cause), "biomass too low or catch too high: compare F with P/B and the stock assessment F",
                             grepl("^predation", EE_cause), paste0("biomass too low, or the predators' Q/B or diet share of this group too high",
                                                                   fifelse(is.na(main_predators), "", paste0(" (", main_predators, ")"))),
                             default = paste0("biomass first (it lowers both); then the catch and the predators",
                                              fifelse(is.na(main_predators), "", paste0(" (", main_predators, ")"))))]
  g[, .(num, name, type, TL, B, PB, QB, PQ, EE_input = EE, U = U_used, landings, discards, catch, F, M2, EE = EE_calc, EE_pred, EE_fish,
        EE_cause, what_to_check, RA, RB, diet_sum, cannibalism, main_predators, severity, flags)]
}

## --- PREBAL -------------------------------------------------------------------------
## slope of log10(value) on TL over living groups, and the groups whose standardised
## residual is beyond lim$resid_max (to be checked, not wrong by themselves)
ecopath_prebal <- function(x, ch = ecopath_input_checks(x), lim = CHECK_LIMITS) {
  live <- ch[type != "detritus" & is.finite(TL)]
  fit1 <- function(v, what, rows) {
    d <- rows[is.finite(get(v)) & get(v) > 0, .(num, name, TL, y = log10(get(v)))]
    if (nrow(d) < 5) return(list(summary = data.table(variable = what, n = nrow(d)), off = data.table()))
    m <- stats::lm(y ~ TL, d); ci <- stats::confint(m)["TL", ]; r <- stats::rstandard(m)
    list(summary = data.table(variable = what, n = nrow(d), slope_log10_per_TL = unname(coef(m)["TL"]), slope_lo95 = ci[1], slope_hi95 = ci[2],
                              change_per_TL_pct = 100 * (10^unname(coef(m)["TL"]) - 1), r2 = summary(m)$r.squared,
                              expected = "negative"),
         off = d[abs(r) > lim$resid_max, .(num, name, TL, variable = what, value = 10^y, std_residual = r[abs(r) > lim$resid_max],
                                             direction = ifelse(r[abs(r) > lim$resid_max] > 0, "above the slope", "below the slope"))])
  }
  a <- fit1("B", "Biomass (t/km2)", live); b <- fit1("PB", "P/B (/year)", live); q <- fit1("QB", "Q/B (/year)", live[type == "consumer"])
  bb <- live[is.finite(B) & B > 0]$B
  span <- if (length(bb) > 1) log10(max(bb) / min(bb)) else NA_real_
  list(summary = rbind(a$summary, b$summary, q$summary, fill = TRUE),
       span = data.table(orders_of_magnitude = span, expected = sprintf("%g-%g", lim$span_min, lim$span_max),
                         flag = if (!is.finite(span)) "" else if (span > lim$span_max) "above: many small or age-split groups?" else if (span < lim$span_min) "below: trophic levels missing?" else "ok"),
       off_slope = rbind(a$off, b$off, q$off, fill = TRUE),
       data = live)
}
