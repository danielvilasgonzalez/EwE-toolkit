## EwE tool suite - MSEwE. This file: MSEwE/lib_mse.R
## =================================================================
## lib_mse.R - closed-loop management strategy evaluation (MSE) of EwE
## models, with Rpath (NOAA, github.com/NOAA-EDAB/Rpath) as the engine.
## Created by: Daniel Vilas
##
## Each simulated year:
##   1 the operating model (Rpath Ecosim of the EwE model) holds the true
##     biomass of the managed stock;
##   2 assessment: B_est = B_true x exp(e), e lognormal with CV cv and
##     autocorrelation rho, mean-unbiased (e_t = rho e_t-1 + sqrt(1-rho^2) z,
##     z ~ N(-s^2/2, s), s^2 = log(1 + cv^2));
##   3 harvest rule -> F of the stock relative to its Ecopath F (m_rule):
##       status_quo  m = 1
##       ftarget     F = Ftarget x min(1, B_est / Btrigger)
##       closure     harvest rate h = min(hmax, (B_est - Bclose) / B_est),
##                   0 below Bclose (Armitage et al. 2019, forage fish rule)
##       path        m = a given multiplier per year (e.g. fishing-day cuts)
##   4 inertia: m_allowed = lambda m_allowed[t-1] + (1 - lambda) m_rule
##   5 compliance per fleet c: m_actual = m_allowed / c; when the fishery is
##     closed (m_allowed = 0): m_actual = (1 - c) x the last open m_allowed
##   6 effort of the fleets that catch the stock = base effort x m_actual;
##     Rpath runs the year (rsim.step, Adams-Bashforth).
## m relative to the Ecopath (base) F: F_base = catch / B of the stock in
## Ecopath; m = F / F_base sets the effort of the fleets catching it.
## B0 and Fmsy: the operating model's own, from runs without fishing on the
## stock and an effort scan (mse_reference_points).
##
##   mse_read_model(eiixml)         EwE model -> Rpath params, balanced model,
##                                  EwE tables and names
##   mse_compare_ecopath(model, ewe_b)  Rpath vs EwE Ecopath, per group
##   mse_scenario(model, years)     Rsim scenario with EwE's vulnerabilities
##   mse_reference_points(...)      B0, Fmsy, MSY of a stock in the model
##   mse_run(...)                   one closed-loop replicate
##   mse_grid(...)                  rules x compliance x inertia x replicates
##   mse_performance(res, ...)      performance measures per scenario
##   mse_design(...)                the whole design; engine "rpath" or
##                                  "ewe" (EwE through EwERunner, restarted
##                                  each year: MSEwE/lib_mse_ewe.R)
## =================================================================

mse_require_rpath <- function() {
  if (!requireNamespace("Rpath", quietly = TRUE))
    stop("Rpath is not installed. Install it once with: remotes::install_github(\"NOAA-EDAB/Rpath\")")
  invisible(TRUE)
}

## EwE model (.eiixml) -> Rpath. Names are cleaned as Rpath does
## (janitor::make_clean_names), so EwE IDs map to Rpath names.
mse_read_model <- function(eiixml, ecosim_scenario = 1) {
  mse_require_rpath()
  if (!file.exists(eiixml)) stop("Model file not found: ", eiixml)
  X <- suppressWarnings(Rpath::import.eiixml(eiixml))
  P <- suppressWarnings(Rpath::create.rpath.from.eiixml(eiixml))
  R <- Rpath::rpath(P, eco.name = sub("\\.eiixml$", "", basename(eiixml)))
  g <- data.table::as.data.table(X$ewe_EcopathGroup)[order(Sequence)]
  f <- data.table::as.data.table(X$ewe_EcopathFleet)[order(Sequence)]
  gnames <- janitor::make_clean_names(g$GroupName)
  fnames <- janitor::make_clean_names(f$FleetName); fnames <- ifelse(fnames %in% gnames, paste0(fnames, "_fleet"), fnames)
  ids <- data.table::data.table(GroupID = g$GroupID, Sequence = g$Sequence, group = gnames, ewe_name = g$GroupName)
  fids <- data.table::data.table(FleetID = f$FleetID, fleet = fnames, ewe_name = f$FleetName)
  sc <- data.table::as.data.table(X$ewe_EcosimScenario)
  sid <- if (is.numeric(ecosim_scenario)) sc$ScenarioID[ecosim_scenario] else sc[ScenarioName == ecosim_scenario, ScenarioID]
  ## vulnerabilities: PredID / PreyID are the groups' Sequence numbers (checked on AnchovyBay: all links match)
  vul <- if (!is.null(X$ewe_EcosimScenarioForcingMatrix) && length(sid)) {
    v <- data.table::as.data.table(X$ewe_EcosimScenarioForcingMatrix)[ScenarioID == sid]
    v <- merge(v, ids[, .(PredID = Sequence, pred = group)], by = "PredID")
    merge(v, ids[, .(PreyID = Sequence, prey = group)], by = "PreyID")[, .(pred, prey, vulnerability = as.numeric(vulnerability))]
  } else data.table::data.table(pred = character(), prey = character(), vulnerability = numeric())
  status <- tryCatch(capture.output(print(R))[3], error = function(e) NA_character_)
  structure(list(params = P, rpath = R, tables = X, groups = ids, fleets = fids, vulnerability = vul,
                 ecosim_scenario = if (length(sid)) sc[ScenarioID == sid, ScenarioName] else NA_character_,
                 file = normalizePath(eiixml), balanced = grepl("Balanced", status) && !grepl("Not", status)),
            class = "mse_model")
}

## Rpath balance against EwE, per group: ewe_b = named vector of EwE's
## Ecopath biomass (e.g. the first year of an EwE run, or B_ewe of a
## DiagnosEwE table), names = Rpath or EwE group names.
mse_compare_ecopath <- function(model, ewe_b = NULL) {
  R <- model$rpath
  live <- R$type < 3
  out <- data.table::data.table(group = R$Group[live], type = R$type[live], TL = R$TL[live],
                                B_rpath = R$Biomass[live], PB = R$PB[live], QB = R$QB[live], EE_rpath = R$EE[live])
  if (!is.null(ewe_b)) {
    nm <- names(ewe_b); hit <- match(janitor::make_clean_names(nm), out$group)
    if (anyNA(hit)) hit[is.na(hit)] <- match(nm[is.na(hit)], model$groups$ewe_name)
    out[hit[!is.na(hit)], B_ewe := as.numeric(ewe_b[!is.na(hit)])]
    out[, rel_diff := (B_rpath - B_ewe) / B_ewe]
  }
  out[]
}

## Rsim scenario of the model, with EwE's own vulnerabilities (VV) on every
## predator-prey link where the model file gives one.
## vul_scale: operating-model variant on the vulnerabilities, v' = 1 + (v - 1)
## x vul_scale (< 1 towards bottom-up control, > 1 towards top-down); links
## with no limit (v >= 1e7) are left as they are.
mse_scenario <- function(model, years = 1:50, use_ewe_vulnerability = TRUE, vul_scale = 1) {
  mse_require_rpath()
  S <- Rpath::rsim.scenario(model$rpath, model$params, years = years)
  v <- model$vulnerability
  if (isTRUE(use_ewe_vulnerability) && nrow(v)) {
    p <- S$params; sp <- p$spname
    from <- sp[p$PreyFrom + 1]; to <- sp[p$PreyTo + 1]
    k <- match(paste(v$prey, v$pred), paste(from, to))
    ok <- !is.na(k) & is.finite(v$vulnerability)
    S$params$VV[k[ok]] <- v$vulnerability[ok]
    attr(S, "vul_set") <- sum(ok)
  }
  if (!isTRUE(all.equal(vul_scale, 1))) {
    vv <- S$params$VV; lim <- is.finite(vv) & vv < 1e7
    S$params$VV[lim] <- pmax(1.0001, 1 + (vv[lim] - 1) * vul_scale)
  }
  attr(S, "vul_scale") <- vul_scale
  S
}

## fleets that catch a stock (landings or discards in Ecopath)
mse_stock_fleets <- function(model, stock) {
  m <- data.table::as.data.table(model$params$model)
  gear <- model$fleets$fleet
  rows <- m[Group %in% stock]
  cols <- intersect(c(gear, paste0(gear, ".disc")), names(rows))
  hit <- vapply(cols, function(cl) sum(as.numeric(rows[[cl]]), na.rm = TRUE) > 0, TRUE)
  unique(sub("\\.disc$", "", cols[hit]))
}

## Ecopath F of the stock (catch / B, all fleets)
mse_base_F <- function(model, stock) {
  R <- model$rpath; i <- match(stock, R$Group)
  (sum(R$Landings[i, ], na.rm = TRUE) + sum(R$Discards[i, ], na.rm = TRUE)) / sum(R$Biomass[i], na.rm = TRUE)
}

## effort multiplier m on the fleets of the stock, held for 'years'; returns
## the mean biomass and catch of the stock over the last 'avg' years
.mse_equilibrium <- function(model, scene, stock, fleets, m, years = 60, avg = 10) {
  S <- scene
  yrs <- as.numeric(unique(gsub("\\..*", "", rownames(S$fishing$ForcedEffort))))
  yrs <- yrs[seq_len(min(years, length(yrs)))]
  for (fl in fleets) S <- Rpath::adjust.fishing(S, "ForcedEffort", group = fl, sim.year = yrs, value = m)
  run <- Rpath::rsim.run(S, method = "AB", years = yrs)
  b <- rowSums(run$annual_Biomass[, stock, drop = FALSE]); cth <- rowSums(run$annual_Catch[, stock, drop = FALSE])
  n <- length(b); k <- max(1, n - avg + 1):n
  c(B = mean(b[k]), C = mean(cth[k]))
}

## B0 (no fishing by the stock's fleets) and the effort multiplier giving the
## largest equilibrium catch (MSY), on a grid of multipliers.
## The grid grows (up to 20 x the Ecopath effort) while the largest catch is
## at its upper end, and is refined around the maximum.
mse_reference_points <- function(model, scene, stock, fleets = mse_stock_fleets(model, stock),
                                 m_grid = seq(0, 3, by = 0.25), years = 60) {
  .mse_refpoints_from(function(m) .mse_equilibrium(model, scene, stock, fleets, m, years), m_grid, model, stock, fleets)
}
## grid search of reference points, shared by both engines: eq1(m) returns
## c(B, C) at equilibrium for effort multiplier m on the stock's fleets
.mse_refpoints_from <- function(eq1, m_grid, model, stock, fleets) {
  .eq <- function(ms) data.table::rbindlist(lapply(ms, function(m) as.list(c(m = m, eq1(m)))))
  eq <- .eq(m_grid)
  while (eq[which.max(C), m] >= max(eq$m) && max(eq$m) < 20) eq <- rbind(eq, .eq(max(eq$m) * c(1.5, 2)))
  mb <- eq[which.max(C), m]; step <- min(diff(sort(unique(eq$m))))
  eq <- unique(rbind(eq, .eq(setdiff(round(mb + step * c(-0.5, 0.5), 4), eq$m))), by = "m")[order(m)]
  B0 <- eq[m == 0, B]; Fb <- mse_base_F(model, stock); best <- eq[which.max(C)]
  list(table = eq[, `:=`(F = m * Fb, B_rel = B / B0)][], B0 = B0, MSY = best$C, m_msy = best$m, Fmsy = best$m * Fb,
       Bmsy = best$B, F_base = Fb, fleets = fleets)
}

## one closed-loop replicate. scene must cover burnin + nyears years.
## rule: list(type = "status_quo" | "ftarget" | "closure" | "path", ...)
##   ftarget: Ftarget, Btrigger   closure: hmax, Bclose   path: m (vector, one per year)
## compliance: one value, or a named vector per fleet (1 = full compliance)
mse_run <- function(model, scene, stock, rule, nyears = 25, burnin = 5, fleets = mse_stock_fleets(model, stock),
                    cv = 0.3, rho = 0.5, compliance = 1, inertia = 0, rec_sd = 0, m_max = 4, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  yrs <- as.numeric(unique(gsub("\\..*", "", rownames(scene$fishing$ForcedEffort))))
  if (length(yrs) < burnin + nyears) stop("The scenario has ", length(yrs), " years; needs burnin + nyears = ", burnin + nyears)
  comp <- stats::setNames(rep_len(if (length(compliance) == 1) compliance else NA_real_, length(fleets)), fleets)
  if (length(compliance) > 1) comp[names(compliance)[names(compliance) %in% fleets]] <- compliance[names(compliance) %in% fleets]
  comp[is.na(comp)] <- 1
  Fb <- mse_base_F(model, stock)
  S <- scene
  ## process variability: recruitment of stanza groups, else other mortality
  if (rec_sd > 0) {
    z <- exp(stats::rnorm(length(yrs), -rec_sd^2 / 2, rec_sd))
    ## ForcedRecs lists every group but acts only on multi-stanza groups
    stz <- if (isTRUE(model$params$stanzas$NStanzaGroups > 0)) stats::na.omit(as.character(model$params$stanzas$stindiv$Group)) else character(0)
    tgt <- if (!is.null(S$forcing$ForcedRecs) && any(stock %in% stz)) "ForcedRecs" else "ForcedMort"
    for (sp in intersect(stock, colnames(S$forcing[[tgt]]))) for (i in seq_along(yrs)) {
      r <- which(gsub("\\..*", "", rownames(S$forcing[[tgt]])) == yrs[i]); S$forcing[[tgt]][r, sp] <- if (tgt == "ForcedMort") 1 / z[i] else z[i]
    }
  }
  run <- Rpath::rsim.run(S, method = "AB", years = yrs[seq_len(burnin)])
  st <- .mse_state(cv)
  eff <- matrix(1, burnin + nyears, length(fleets), dimnames = list(NULL, fleets))
  rec <- vector("list", nyears)
  for (t in seq_len(nyears)) {
    y <- yrs[burnin + t]
    B_true <- sum(utils::tail(run$annual_Biomass, 1)[, stock])
    st <- .mse_decide(st, t, B_true, rule, Fb, cv, rho, inertia, comp, m_max)
    eff[burnin + t, ] <- st$m_act
    for (fl in fleets) S <- Rpath::adjust.fishing(S, "ForcedEffort", group = fl, sim.year = y, value = st$m_act[[fl]])
    run <- suppressWarnings(Rpath::rsim.step(S, run, method = "AB", year.end = y))   # Rpath 1.2.0 warns on out_SSB, not used here
    last <- utils::tail(run$annual_Catch, 1)
    rec[[t]] <- cbind(st$row, data.table::data.table(catch = sum(last[, stock]), B_end = sum(utils::tail(run$annual_Biomass, 1)[, stock])))
  }
  out <- data.table::rbindlist(rec)
  attr(out, "biomass") <- run$annual_Biomass[burnin + seq_len(nyears), , drop = FALSE]
  attr(out, "catch") <- run$annual_Catch[burnin + seq_len(nyears), , drop = FALSE]
  attr(out, "effort") <- eff          # effort multiplier by year (burn-in included) of the stock's fleets
  out
}

## the yearly decision, the same for every engine: assessment error,
## rule, inertia, compliance. st carries e (assessment error), m_allow and
## m_open (last open allowed effort) from year to year.
.mse_state <- function(cv) list(s2 = log(1 + cv^2), e = 0, m_allow = 1, m_open = 1)
.mse_decide <- function(st, t, B_true, rule, Fb, cv, rho, inertia, comp, m_max) {
  st$e <- if (cv > 0) rho * st$e + sqrt(1 - rho^2) * stats::rnorm(1, -st$s2 / 2, sqrt(st$s2)) else 0
  B_est <- B_true * exp(st$e)
  F_rule <- switch(rule$type,
    status_quo = Fb,
    ftarget = rule$Ftarget * min(1, B_est / rule$Btrigger),
    closure = { h <- if (B_est <= rule$Bclose) 0 else min(rule$hmax, (B_est - rule$Bclose) / B_est); -log(1 - h) },
    path = Fb * rule$m[min(t, length(rule$m))],
    stop("Unknown rule type: ", rule$type))
  m_rule <- if (Fb > 0) F_rule / Fb else 0
  st$m_allow <- inertia * st$m_allow + (1 - inertia) * m_rule
  if (st$m_allow > 0) st$m_open <- st$m_allow
  st$m_act <- stats::setNames(if (st$m_allow > 0) pmin(m_max, st$m_allow / comp) else (1 - comp) * st$m_open, names(comp))
  st$row <- data.table::data.table(year = t, B_true = B_true, B_est = B_est, F_rule = F_rule, m_rule = m_rule, m_allowed = st$m_allow,
                                   m_actual = mean(st$m_act))
  st
}

## performance of a set of replicates (data.table with columns rep + mse_run's)
mse_performance <- function(res, B0, Blim = 0.2 * B0) {
  res[, .(P_below_Blim = mean(B_true < Blim), P_closed = mean(m_allowed <= 0),
          mean_catch = mean(catch), AAV = mean(abs(diff(catch))) / max(mean(catch), 1e-12),
          mean_B_rel = mean(B_true / B0), final_B_rel = B_true[.N] / B0), by = rep][
    , lapply(.SD, mean), .SDcols = -"rep"]
}

## grid of governance cells: compliance x inertia, nrep replicates each
## compliance_by_fleet: optional named vector of factors per fleet, multiplied
## with the cell's compliance (e.g. c(french_trawl = 1.1) = closer to full
## compliance than the others), capped at 1.
mse_grid <- function(model, scene, stock, rule, compliance = c(1, 0.9, 0.8, 0.7, 0.6), inertia = c(0, 0.2, 0.4, 0.6, 0.8),
                     nrep = 100, B0, Blim = 0.2 * B0, cores = 1, keep_traj = FALSE, seed0 = 0, compliance_by_fleet = NULL,
                     fleets = mse_stock_fleets(model, stock), engine = "rpath", ...) {
  cells <- data.table::CJ(compliance = compliance, inertia = inertia)
  run_one <- if (identical(engine, "ewe")) mse_run_ewe else mse_run
  one <- function(i) {
    cc <- cells[i]
    comp <- stats::setNames(rep(cc$compliance, length(fleets)), fleets)
    if (length(compliance_by_fleet)) { k <- intersect(names(compliance_by_fleet), fleets); comp[k] <- pmin(1, comp[k] * compliance_by_fleet[k]) }
    r <- data.table::rbindlist(lapply(seq_len(nrep), function(k)
      run_one(model, scene, stock, rule, fleets = fleets, compliance = comp, inertia = cc$inertia, seed = seed0 + 1000 * i + k, ...)[, rep := k]))
    list(perf = cbind(cc, mse_performance(r, B0, Blim)), traj = if (keep_traj) cbind(cc, r) else NULL)
  }
  idx <- seq_len(nrow(cells))
  out <- if (cores > 1 && .Platform$OS.type != "windows") parallel::mclapply(idx, one, mc.cores = cores) else lapply(idx, one)
  perf <- data.table::rbindlist(lapply(out, `[[`, "perf"))
  if (keep_traj) list(perf = perf, traj = data.table::rbindlist(lapply(out, `[[`, "traj"))) else perf
}

## Rules given relative to each operating model's own reference points:
##   list(type = "ftarget", F_rel = 1, Btrigger_rel = 0.5)   F = F_rel x Fmsy, trigger at Btrigger_rel x B0
##   list(type = "closure", hmax = 0.25, Bclose_rel = 0.3)
##   list(type = "path", m = c(...))                         effort multipliers by year (e.g. fishing-day cuts)
##   list(type = "status_quo")
.mse_abs_rule <- function(rule, rp) {
  switch(rule$type,
    ftarget = list(type = "ftarget", Ftarget = (rule$F_rel %||% 1) * rp$Fmsy, Btrigger = (rule$Btrigger_rel %||% 0.5) * rp$B0),
    closure = list(type = "closure", hmax = rule$hmax %||% 0.25, Bclose = (rule$Bclose_rel %||% 0.3) * rp$B0),
    rule)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

## The whole design: operating models x rules x governance grid x replicates.
##   om: named list of operating-model settings, e.g.
##       list(base = list(vul_scale = 1), bottom_up = list(vul_scale = 0.5))
##   rules: named list of rules (relative, see above)
##   engine: "rpath" (fast) or "ewe": EwE itself through EwERunner (Docker),
##           restarted each simulated year (MSEwE/lib_mse_ewe.R); one
##           operating model with the model's own vulnerabilities, no
##           recruitment variability; runs_dir = folder for the EwE runs
## Writes progress to progress_file (one line per finished block) and returns
## list(perf, traj, refpoints, settings).
mse_design <- function(model, stock, rules, om = list(base = list(vul_scale = 1)), compliance = c(1, 0.9, 0.8, 0.7, 0.6),
                       inertia = c(0, 0.2, 0.4, 0.6, 0.8), nrep = 100, nyears = 25, burnin = 5, cv = 0.3, rho = 0.5,
                       rec_sd = 0.3, Blim_rel = 0.2, fleets = mse_stock_fleets(model, stock), compliance_by_fleet = NULL,
                       cores = 1, keep_traj = TRUE, progress_file = NULL, engine = c("rpath", "ewe"), runs_dir = NULL) {
  engine <- match.arg(engine)
  say <- function(...) { msg <- paste0(format(Sys.time(), "%H:%M:%S"), " ", ...); message(msg); if (!is.null(progress_file)) cat(msg, "\n", file = progress_file, append = TRUE) }
  if (engine == "ewe") {
    if (!exists("mse_run_ewe", mode = "function")) stop("The EwE engine needs MSEwE/lib_mse_ewe.R (source it after lib_mse.R).")
    if (is.null(runs_dir)) stop("The EwE engine needs runs_dir, a folder for the EwE runs.")
    vs <- vapply(om, function(o) o$vul_scale %||% 1, 1)
    if (any(abs(vs - 1) > 1e-9)) stop("The EwE engine runs the model's own vulnerabilities: use one operating model with vulnerabilities x 1.")
    if (rec_sd > 0) { say("EwE engine: recruitment variability is not added (EwE runs as saved); replicates differ in assessment error only."); rec_sd <- 0 }
  }
  perf <- list(); traj <- list(); refs <- list(); b <- 0
  for (o in names(om)) {
    sc <- mse_scenario(model, years = seq_len(max(burnin + nyears, 60)), vul_scale = om[[o]]$vul_scale %||% 1)
    rp <- if (engine == "ewe") mse_reference_points_ewe(model, stock, fleets = fleets, runs_dir = runs_dir, say = say)
          else mse_reference_points(model, sc, stock, fleets = fleets)
    refs[[o]] <- data.table::data.table(om = o, B0 = rp$B0, Fmsy = rp$Fmsy, m_msy = rp$m_msy, Bmsy = rp$Bmsy, MSY = rp$MSY, F_base = rp$F_base)
    say("operating model ", o, ": B0 ", signif(rp$B0, 3), ", Fmsy ", signif(rp$Fmsy, 3), " (", signif(rp$m_msy, 2), " x the Ecopath F)")
    for (r in names(rules)) {
      b <- b + 1
      g <- do.call(mse_grid, c(list(model, sc, stock, .mse_abs_rule(rules[[r]], rp), compliance = compliance, inertia = inertia, nrep = nrep,
                    B0 = rp$B0, Blim = Blim_rel * rp$B0, cores = cores, keep_traj = keep_traj, seed0 = 1e6 * b,
                    compliance_by_fleet = compliance_by_fleet, fleets = fleets, nyears = nyears, burnin = burnin, cv = cv, rho = rho, rec_sd = rec_sd,
                    engine = engine), if (engine == "ewe") list(runs_dir = runs_dir)))
      if (keep_traj) { perf[[length(perf) + 1]] <- cbind(om = o, rule = r, g$perf); traj[[length(traj) + 1]] <- cbind(om = o, rule = r, g$traj)[, B_rel := B_true / rp$B0] }
      else perf[[length(perf) + 1]] <- cbind(om = o, rule = r, g)
      say("done: ", o, " x ", r, " (", nrow(data.table::CJ(compliance, inertia)), " governance cells x ", nrep, " replicates)")
    }
  }
  list(perf = data.table::rbindlist(perf), traj = if (keep_traj) data.table::rbindlist(traj) else NULL,
       refpoints = data.table::rbindlist(refs),
       settings = list(stock = stock, fleets = fleets, rules = rules, om = om, compliance = compliance, inertia = inertia, nrep = nrep,
                       nyears = nyears, burnin = burnin, cv = cv, rho = rho, rec_sd = rec_sd, Blim_rel = Blim_rel,
                       compliance_by_fleet = compliance_by_fleet, model = model$file, engine = engine, made = Sys.time()))
}

## median effort multiplier per year of one design cell, for Ecospace runs in
## EwERunner (which takes one multiplier per fleet for a whole run)
mse_effort_path <- function(design, om_name, rule_name, compliance_value, inertia_value) {
  tr <- design$traj
  x <- tr[tr$om == om_name & tr$rule == rule_name & abs(tr$compliance - compliance_value) < 1e-9 & abs(tr$inertia - inertia_value) < 1e-9]
  x[, .(m_allowed = stats::median(m_allowed), m_actual = stats::median(m_actual)), by = year]
}
