## EwE tool suite - MSEwE. This file: MSEwE/lib_mse_ewe.R
## =================================================================
## lib_mse_ewe.R - EwE itself as the engine of MSEwE, through EwERunner
## (the official EwE engine in Docker; WMed-EwEbuilder/lib_ewe_runner.R).
## Created by: Daniel Vilas
##
## EwERunner runs Ecosim from its first year to its last in one go, so the
## closed loop restarts EwE every simulated year: the run for year t holds
## the efforts chosen for years 1 .. t-1, its last year gives the biomass
## that is assessed, and the effort chosen for year t is added for the next
## run. Ecosim is deterministic, so each restart repeats the earlier years
## exactly (checked by mse_run_ewe: restart_check). Cost: nyears + 1 EwE runs
## per replicate (about 5-10 s each), so this engine is for a few cases; the
## full design runs in Rpath (lib_mse.R) and these runs check it.
##
## The effort of each run is written into a copy of the model file, as the
## monthly effort of each fleet in the Ecosim scenario (EcosimShapeFishRate):
## the fleets of the stock take the path chosen by the loop, every other
## fleet its Ecopath effort (1), as in Rpath. EwE then runs as saved, with
## the scenario's own vulnerabilities and any forcing functions in it (which
## Rpath does not read: a source of difference between the two engines).
##
##   mse_ewe_available()                 Docker and the runner image ready?
##   mse_ewe_write_model(model, effort, dir)  model copy with an effort path
##   mse_ewe_run(model, effort, years, runs_dir)  one EwE run: biomass, catch
##   mse_compare_engines(model, scene, effort, runs_dir)  Rpath vs EwE, the
##                                       same effort path, every group
##   mse_reference_points_ewe(model, stock, ...)  B0, Fmsy in EwE
##   mse_run_ewe(model, NULL, stock, rule, ...)   one closed-loop replicate
##                                       with EwE (same arguments as mse_run)
## Source after lib_mse.R. The repository folder is found from
## options(msewe.repo = ...) or the working folder.
## =================================================================

## EwERunner's functions (ewer_start, ewer_poll, ewer_read_ecosim, ...)
.mse_ewe_lib <- function() {
  if (exists("ewer_start", mode = "function") && exists("ewer_read_ecosim", mode = "function")) return(invisible(TRUE))
  d <- c(getOption("msewe.repo"), getwd())
  f <- character(0)
  for (s in d[nzchar(d)]) { p <- normalizePath(s, mustWork = FALSE)
    for (i in 1:5) { g <- file.path(p, "WMed-EwEbuilder", "lib_ewe_runner.R"); if (file.exists(g)) { f <- g; break }; p <- dirname(p) }
    if (length(f)) break }
  if (!length(f)) stop("WMed-EwEbuilder/lib_ewe_runner.R not found: set options(msewe.repo = '<repository folder>').")
  source(f, local = globalenv())
  invisible(TRUE)
}

## TRUE when Docker runs and the runner image is there; the reason as attribute
mse_ewe_available <- function() {
  ok <- tryCatch({ .mse_ewe_lib(); s <- ewer_status(pull = FALSE); structure(isTRUE(s$ok), message = s$message %||% "") },
                 error = function(e) structure(FALSE, message = conditionMessage(e)))
  ok
}

## first year of the Ecosim run (EwE labels its output years from it)
mse_ewe_start_year <- function(model) {
  y <- suppressWarnings(as.integer(model$tables$ewe_EcopathModel$FirstYear[1]))
  if (length(y) && is.finite(y)) y else 1L
}

## a copy of the model file in dir with the effort path written into the
## Ecosim scenario. effort: matrix, one row per year (from the first year),
## one column per fleet (MSEwE fleet names, as model$fleets$fleet); fleets
## not in it keep effort 1. Months after the last row repeat its values.
mse_ewe_write_model <- function(model, effort, dir) {
  .mse_ewe_lib()
  effort <- as.matrix(effort)
  bad <- setdiff(colnames(effort), model$fleets$fleet)
  if (length(bad)) stop("Unknown fleets in the effort path: ", paste(bad, collapse = ", "))
  l <- readLines(model$file, warn = FALSE, encoding = "UTF-8")
  sc <- data.table::as.data.table(model$tables$ewe_EcosimScenario)
  sid <- sc$ScenarioID[sc$ScenarioName == model$ecosim_scenario][1]
  sf <- .ewer_table(paste(l, collapse = "\n"), "EcosimScenarioFleet")
  if (!nrow(sf)) stop("The model file has no Ecosim fleets (EcosimScenarioFleet).")
  sf <- sf[as.integer(ScenarioID) == as.integer(sid)]
  shape_of <- stats::setNames(as.integer(sf$FishRateShapeID), as.integer(sf$EcopathFleetID))
  i0 <- grep('<Table Name="EcosimShapeFishRate"', l, fixed = TRUE)[1]
  if (is.na(i0)) stop("The model file has no fleet effort table (EcosimShapeFishRate).")
  i1 <- i0 + grep("</Table>", l[i0:length(l)], fixed = TRUE)[1] - 1
  n_m <- 12L * nrow(effort)
  done <- character(0)
  for (k in seq_len(nrow(model$fleets))) {
    fl <- model$fleets$fleet[k]; sh <- shape_of[as.character(model$fleets$FleetID[k])]
    if (is.na(sh)) next
    v <- if (fl %in% colnames(effort)) as.numeric(effort[, fl]) else rep(1, nrow(effort))
    if (any(!is.finite(v) | v < 0)) stop("Effort of ", fl, " must be finite and >= 0.")
    r <- i0 + grep(paste0("^\\s*<Row>", sh, ","), l[(i0 + 1):(i1 - 1)])
    if (length(r) != 1) stop("Effort shape ", sh, " of fleet ", fl, " not found in the model file.")
    m <- regmatches(l[r], regexec("^(\\s*<Row>\\d+,.*,)([^,]*)(</Row>\\s*)$", l[r]))[[1]]
    old <- suppressWarnings(as.numeric(strsplit(trimws(m[3]), " +")[[1]]))
    mon <- rep(v, each = 12)
    if (length(old) > n_m) mon <- c(mon, rep(v[length(v)], length(old) - n_m))   # keep the series as long as it was
    if (length(old) != length(mon) || any(abs(old - mon) > 1e-12))      # leave a fleet's line as it is when nothing changes
      l[r] <- paste0(m[2], paste(trimws(formatC(mon, format = "g", digits = 7)), collapse = " "), m[4])
    done <- c(done, fl)
  }
  if (!all(colnames(effort) %in% done)) stop("No Ecosim effort found for: ", paste(setdiff(colnames(effort), done), collapse = ", "))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, basename(model$file))
  writeLines(l, f, useBytes = TRUE)
  invisible(f)
}

.mse_ewe_counter <- new.env()
## one EwE (Ecosim) run of 'years' years with the effort path; returns
## list(B, C): matrices, one row per year (1 = first year), one column per
## group (MSEwE names). The run folder is removed unless keep = TRUE.
mse_ewe_run <- function(model, effort, years = nrow(effort), runs_dir, label = "msewe", timeout = 900, keep = FALSE) {
  .mse_ewe_lib()
  if (!nzchar(ewer_docker())) stop("Docker not found: EwE runs need Docker Desktop (see EwERunner).")
  ## a unique folder without using the random numbers of the replicate
  k <- (.mse_ewe_counter$n %||% 0) + 1; .mse_ewe_counter$n <- k
  md <- file.path(runs_dir, "_models", paste0(Sys.getpid(), "_", format(as.numeric(Sys.time()) * 1e3, scientific = FALSE, nsmall = 0), "_", k))
  on.exit(unlink(md, recursive = TRUE), add = TRUE)
  mse_ewe_write_model(model, effort, md)
  ri <- list(Configuration = list(ModelFile = basename(model$file), EcosimScenario = model$ecosim_scenario, EcosimTimeseries = 0,
                                  EcospaceScenario = 0, SaveWithHeader = TRUE, ExtDataConfigFile = "", RunYears = as.integer(years)),
             EcosimRun = list(SaveContentCSV = list("biomass", "catch"), SaveAnnual = TRUE, Changes = list()))
  id <- ewer_start(runs_dir, md, ri, label = label, meta = list(batch = "msewe"))
  if (!isTRUE(keep)) on.exit(unlink(file.path(runs_dir, id), recursive = TRUE), add = TRUE)
  t0 <- Sys.time()
  repeat {
    m <- ewer_poll(runs_dir, id)
    if (!identical(m$status, "running")) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) {
      .ewer_sys(c("rm", "-f", m$container), 60); stop("EwE run did not finish within ", timeout, " s.") }
    Sys.sleep(1)
  }
  if (!identical(m$status, "done")) {
    lg <- file.path(runs_dir, id, "log.txt")
    stop("EwE run failed: ", m$error %||% paste(utils::tail(if (file.exists(lg)) readLines(lg, warn = FALSE) else "", 5), collapse = " | "))
  }
  od <- file.path(runs_dir, id, "out"); g <- data.table::data.table(group = model$groups$ewe_name)
  wide <- function(what) {
    d <- ewer_read_ecosim(od, what, groups = g)
    if (!nrow(d)) stop("No Ecosim ", what, " in the EwE run.")
    d[, k := year - min(year) + 1L][, group := model$groups$group[match(group, model$groups$ewe_name)]]
    w <- data.table::dcast(d[!is.na(group)], k ~ group, value.var = "value")
    x <- as.matrix(w[, -1]); rownames(x) <- w$k; x[, intersect(model$groups$group, colnames(x)), drop = FALSE]
  }
  list(B = wide("Biomass"), C = wide("Catch"), id = id)
}

## Rpath and EwE with the same effort path: biomass and catch of every
## group by year. effort as in mse_ewe_write_model; scene from mse_scenario
## with the model's own vulnerabilities (vul x 1).
mse_compare_engines <- function(model, scene, effort, runs_dir, keep = FALSE) {
  effort <- as.matrix(effort); n <- nrow(effort)
  if (!isTRUE(all.equal(attr(scene, "vul_scale") %||% 1, 1))) warning("The scenario scales the vulnerabilities; EwE runs the model's own.")
  yrs <- as.numeric(unique(gsub("\\..*", "", rownames(scene$fishing$ForcedEffort))))
  if (length(yrs) < n) stop("The scenario has ", length(yrs), " years; the effort path ", n)
  S <- scene
  for (fl in colnames(effort)) for (k in seq_len(n)) S <- Rpath::adjust.fishing(S, "ForcedEffort", group = fl, sim.year = yrs[k], value = effort[k, fl])
  rp <- Rpath::rsim.run(S, method = "AB", years = yrs[seq_len(n)])
  ew <- mse_ewe_run(model, effort, n, runs_dir, label = "msewe-compare", keep = keep)
  gr <- intersect(intersect(colnames(rp$annual_Biomass), colnames(ew$B)), model$groups$group)
  long <- function(x, nm) { d <- data.table::as.data.table(x[seq_len(n), gr, drop = FALSE]); d[, year := seq_len(n)]
    data.table::melt(d, id.vars = "year", variable.name = "group", value.name = nm, variable.factor = FALSE) }
  tab <- Reduce(function(a, b) merge(a, b, by = c("year", "group")),
                list(long(rp$annual_Biomass, "B_rpath"), long(ew$B, "B_ewe"), long(rp$annual_Catch, "C_rpath"), long(ew$C, "C_ewe")))
  tab[, `:=`(rel_diff_B = (B_rpath - B_ewe) / B_ewe, rel_diff_C = data.table::fifelse(C_ewe > 0, (C_rpath - C_ewe) / C_ewe, NA_real_))]
  smry <- tab[, .(max_rel_diff_B = max(abs(rel_diff_B), na.rm = TRUE), final_rel_diff_B = rel_diff_B[year == max(year)],
                  max_rel_diff_C = if (any(is.finite(rel_diff_C))) max(abs(rel_diff_C), na.rm = TRUE) else NA_real_), by = group]
  list(table = tab[order(group, year)], summary = smry[order(-max_rel_diff_B)], effort = effort, ewe_run = if (keep) ew$id)
}

## B0 and Fmsy of the stock in EwE (one 'years'-year run per grid value;
## means of the last 'avg' years)
mse_reference_points_ewe <- function(model, stock, fleets = mse_stock_fleets(model, stock), m_grid = c(0, 0.5, 1, 1.5, 2, 3),
                                     years = 60, avg = 10, runs_dir, say = NULL) {
  eq1 <- function(m) {
    e <- matrix(m, years, length(fleets), dimnames = list(NULL, fleets))
    r <- mse_ewe_run(model, e, years, runs_dir, label = paste0("msewe-eq-", m))
    k <- max(1, years - avg + 1):years
    if (!is.null(say)) say("EwE equilibrium run, effort x ", m)
    c(B = mean(rowSums(r$B[k, stock, drop = FALSE])), C = mean(rowSums(r$C[k, stock, drop = FALSE])))
  }
  .mse_refpoints_from(eq1, m_grid, model, stock, fleets)
}

## one closed-loop replicate with EwE as the operating model; arguments and
## result as mse_run (scene is not used; rec_sd must be 0: EwE runs as saved).
## attr(, "restart_check"): largest relative difference between the biomass
## each restart saw and the final run's, which should be ~0.
mse_run_ewe <- function(model, scene = NULL, stock, rule, nyears = 25, burnin = 5, fleets = mse_stock_fleets(model, stock),
                        cv = 0.3, rho = 0.5, compliance = 1, inertia = 0, rec_sd = 0, m_max = 4, seed = NULL, runs_dir, timeout = 900) {
  if (rec_sd > 0) warning("rec_sd is not used with the EwE engine (EwE runs as saved).")
  if (!is.null(seed)) set.seed(seed)
  comp <- stats::setNames(rep_len(if (length(compliance) == 1) compliance else NA_real_, length(fleets)), fleets)
  if (length(compliance) > 1) comp[names(compliance)[names(compliance) %in% fleets]] <- compliance[names(compliance) %in% fleets]
  comp[is.na(comp)] <- 1
  Fb <- mse_base_F(model, stock)
  eff <- matrix(1, burnin + nyears, length(fleets), dimnames = list(NULL, fleets))
  st <- .mse_state(cv); rec <- vector("list", nyears); seen <- numeric(nyears)
  for (t in seq_len(nyears)) {
    L <- burnin + t - 1
    r <- mse_ewe_run(model, eff[seq_len(L), , drop = FALSE], L, runs_dir, label = "msewe-loop", timeout = timeout)
    seen[t] <- sum(r$B[L, stock])
    st <- .mse_decide(st, t, seen[t], rule, Fb, cv, rho, inertia, comp, m_max)
    eff[burnin + t, ] <- st$m_act
    rec[[t]] <- st$row
  }
  fin <- mse_ewe_run(model, eff, burnin + nyears, runs_dir, label = "msewe-loop", timeout = timeout)
  rows <- burnin + seq_len(nyears)
  out <- cbind(data.table::rbindlist(rec), data.table::data.table(catch = rowSums(fin$C[rows, stock, drop = FALSE]),
                                                                  B_end = rowSums(fin$B[rows, stock, drop = FALSE])))
  data.table::setattr(out, "biomass", fin$B[rows, , drop = FALSE])     # setattr: no copy of the table
  data.table::setattr(out, "catch", fin$C[rows, , drop = FALSE])
  data.table::setattr(out, "effort", eff)
  data.table::setattr(out, "restart_check", max(abs(seen / rowSums(fin$B[rows - 1, stock, drop = FALSE]) - 1)))
  out
}
