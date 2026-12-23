## EwE tool suite - DiagnosEwE. This file: DiagnosEwE/lib_ecosim_checks.R
## =================================================================
## Created by: Daniel Vilas
##
## Fit of an Ecosim run to the time series it should reproduce.
##
##   ecosim_read_obs(path)      the observed series: an EwE time-series csv
##                              (rows Name/Type/... then one row per year,
##                              one column per series) or the
##                              WMed-EwEbuilder workbook (sheet Ecosim_ts)
##   ecosim_read_pred(dir)      the Ecosim output of a run: Biomass_annual.csv
##                              and Catch_annual.csv as EwE writes them
##                              (EcospaceRunner: ewe_runs/<run>/out/ecosim_*/)
##   ecosim_fit(obs, pred, ...) one row per series: n, q, SS, weighted SS,
##                              skill metrics, for all years and, with
##                              holdout_from, for the years before / from it
##   ecosim_aic(fit, k)         AIC and AICc of the run, k = parameters estimated
##
## How the fit is measured (as EwE does for its sum of squares):
##   residual r = log(obs) - log(q * pred) in each year with both > 0;
##   q = exp(mean(log(obs / pred))) for relative series (biomass indices,
##   CPUE), q = 1 for absolute series and catches; SS = sum(r^2),
##   weighted SS = weight * SS (the Weight row of the series).
## Skill metrics (on the q-scaled predictions):
##   r_log  Pearson correlation of log(obs) and log(q*pred)
##   MEF    modelling efficiency 1 - sum((o - p)^2) / sum((o - mean(o))^2)
##          (Nash & Sutcliffe 1970, doi:10.1016/0022-1694(70)90255-6):
##          1 = perfect, 0 = no better than the mean of the observations
##   RMSE   root mean square of r (log scale)
##   AAE    mean |o - p| / mean(o)  (average absolute error, relative)
##   RI     reliability index exp(sqrt(mean(r^2))): the factor by which
##          predictions differ from observations on average
##   bias   mean(r): > 0 = model too low, < 0 = too high (0 for relative
##          series, where q absorbs it)
##   Metrics as reviewed by Stow et al. 2009 (doi:10.1016/j.jmarsys.2008.03.011)
##   and Olsen et al. 2016 (doi:10.1371/journal.pone.0146467).
## AIC = n log(SS / n) + 2k, AICc = AIC + 2k(k + 1) / (n - k - 1)
##   (Hurvich & Tsai 1989, doi:10.1093/biomet/76.2.297), with n the number of
##   observations fitted and SS the weighted SS, as used to compare Ecosim
##   fits in Heymans et al. 2016 (doi:10.1016/j.ecolmodel.2015.12.007).
## =================================================================

suppressPackageStartupMessages(library(data.table))

## kinds of series: what they are compared with, and whether q is fitted
.ts_kind <- function(type, scaling = NA) {
  t <- tolower(paste(type, scaling))
  kind <- fifelse(grepl("discard", t), "discards",
          fifelse(grepl("catch|landing|yield", t), "catch",
          fifelse(grepl("biomass|cpue|index|abundance", t), "biomass",
          fifelse(grepl("effort", t), "effort (driver)",
          fifelse(grepl("fishing mortality|\\bf\\b", t), "F (driver)", "other")))))
  relative <- grepl("relative|cpue|index", t) & !grepl("absolute", t)
  list(kind = kind, relative = relative)
}
.num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)))

## the observed series as a long table: series, name, kind, relative, group, weight, year, value
ecosim_read_obs <- function(path, sheet = "Ecosim_ts") {
  if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) {
    if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Install openxlsx to read ", basename(path))
    m <- as.matrix(openxlsx::read.xlsx(path, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE))
  } else {
    l1 <- readLines(path, n = 1, warn = FALSE); sep <- if (lengths(regmatches(l1, gregexpr(";", l1))) > lengths(regmatches(l1, gregexpr(",", l1)))) ";" else ","
    m <- as.matrix(fread(path, sep = sep, header = FALSE, colClasses = "character", fill = TRUE))
  }
  m[is.na(m)] <- ""
  lab <- trimws(m[, 1]); row <- function(k) { i <- which(tolower(lab) == tolower(k))[1]; if (is.na(i)) rep("", ncol(m)) else m[i, ] }
  yrs <- which(grepl("^[0-9]{4}$", lab)); if (!length(yrs)) stop("no year rows (first column 1950, 1951...) in ", basename(path))
  nm <- row("Name"); if (!any(nzchar(nm[-1]))) nm <- row("Title")
  ty <- row("Type"); sc <- row("Scaling"); wt <- .num(row("Weight")); tg <- row("Target"); if (!any(nzchar(tg[-1]))) tg <- row("Pool code")
  out <- rbindlist(lapply(seq_len(ncol(m))[-1], function(j) {
    if (!nzchar(nm[j]) && !nzchar(ty[j])) return(NULL)
    v <- .num(m[yrs, j]); k <- .ts_kind(ty[j], sc[j])
    data.table(series = j - 1L, name = if (nzchar(nm[j])) nm[j] else paste("series", j - 1), type = ty[j], kind = k$kind, relative = k$relative,
               group = suppressWarnings(as.integer(sub("^\\s*([0-9]+).*$", "\\1", tg[j]))), group_name = trimws(sub("^\\s*[0-9]+\\s*:?\\s*", "", tg[j])),
               weight = if (is.finite(wt[j])) wt[j] else 1, year = as.integer(lab[yrs]), value = v)
  }))
  out[is.finite(value)]
}

## an EwE Ecosim output table (header block, then "year\group,1,2,...") as a long table
.read_ewe_out <- function(f) {
  l <- readLines(f, warn = FALSE); h <- grep("^\"?year\\\\group", l)[1]
  if (is.na(h)) stop("no 'year\\group' header in ", basename(f))
  x <- fread(text = l[h:length(l)], header = TRUE, colClasses = "character")
  names(x)[1] <- "year"
  melt(x[, lapply(.SD, .num)], id.vars = "year", variable.name = "group", value.name = "value")[, group := as.integer(as.character(group))][]
}
## the predictions of a run: biomass and catch by group and year
ecosim_read_pred <- function(dir) {
  f <- list.files(dir, "^(Biomass|Catch)_annual\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (!length(f)) {                                               # monthly only: annual means (biomass) and sums (catch)
    fm <- list.files(dir, "^(Biomass|Catch)_monthly\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if (!length(fm)) stop("no Biomass_annual.csv or Catch_annual.csv in ", dir)
    return(rbindlist(lapply(fm, function(x) { v <- tolower(sub("_monthly\\.csv$", "", basename(x), ignore.case = TRUE)); d <- .read_ewe_out(x)
      d[, yr := floor(year)][, .(value = mean(value)), by = .(group, year = yr)][, var := v][] })))   # EwE monthly values are annual rates
  }
  rbindlist(lapply(f, function(x) .read_ewe_out(x)[, var := tolower(sub("_annual\\.csv$", "", basename(x), ignore.case = TRUE))]))
}

## the header of a run's output (EwE writes it with SaveWithHeader): the
## time-series dataset the run loaded ("-" = none) and its first year
ecosim_run_header <- function(dir) {
  f <- list.files(dir, "^(Biomass|Catch)_(annual|monthly)\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)[1]
  if (is.na(f)) return(list())
  l <- readLines(f, n = 40, warn = FALSE); g <- function(k) { x <- grep(paste0("^\"?", k, "\"?,"), l, value = TRUE)[1]; if (is.na(x)) NA_character_ else gsub('"', "", sub("^[^,]*,", "", x)) }
  list(time_series = g("TimeSeries"), start_year = suppressWarnings(as.integer(g("StartYear"))), scenario = g("EcosimScenario"), ewe = g("EwEVersion"))
}

## the statistics of one series (o, p: matched years, both > 0)
.fit1 <- function(o, p, relative) {
  n <- length(o); if (n < 2) return(list(n = n))
  lq <- if (relative) mean(log(o) - log(p)) else 0; q <- exp(lq); ps <- q * p
  r <- log(o) - log(ps)
  list(n = n, q = q, SS = sum(r^2), r_log = if (n > 2 && sd(log(o)) > 0 && sd(log(ps)) > 0) stats::cor(log(o), log(ps)) else NA_real_,
       MEF = if (sum((o - mean(o))^2) > 0) 1 - sum((o - ps)^2) / sum((o - mean(o))^2) else NA_real_,
       RMSE = sqrt(mean(r^2)), AAE = mean(abs(o - ps)) / mean(o), RI = exp(sqrt(mean(r^2))), bias = if (relative) 0 else mean(r))   # q absorbs the bias of relative series
}

## one row per series: the fit over all years and, with holdout_from, for the
## years used to fit (before) and the years held out (from that year on)
ecosim_fit <- function(obs, pred, holdout_from = NULL) {
  pv <- c(biomass = "biomass", catch = "catch", discards = "catch")
  rows <- lapply(split(obs, by = "series"), function(s) {
    base <- s[1, .(series, name, type, kind, relative, group, group_name, weight)]
    v <- pv[s$kind[1]]
    if (is.na(v) || is.na(s$group[1])) return(cbind(base, data.table(n = 0L, note = if (grepl("driver", s$kind[1])) "driver, not fitted" else "no group or kind to compare")))
    pr <- pred[var == v & group == s$group[1]]
    m <- merge(s[, .(year, o = value)], pr[, .(year, p = value)], by = "year")[o > 0 & p > 0]
    if (nrow(m) < 2) return(cbind(base, data.table(n = nrow(m), note = "fewer than 2 years with both values")))
    a <- .fit1(m$o, m$p, s$relative[1])
    res <- cbind(base, as.data.table(a), data.table(wSS = base$weight * a$SS, years = paste0(min(m$year), "-", max(m$year)), note = ""))
    if (!is.null(holdout_from)) {
      tr <- m[year < holdout_from]; te <- m[year >= holdout_from]
      if (nrow(tr) >= 2 && nrow(te) >= 1) {
        a1 <- .fit1(tr$o, tr$p, s$relative[1])
        ps <- a1$q * te$p; r <- log(te$o) - log(ps)                 # held-out years predicted with the q fitted before them
        res[, `:=`(n_fit = nrow(tr), MEF_fit = a1$MEF, RMSE_fit = a1$RMSE, n_holdout = nrow(te),
                   MEF_holdout = if (nrow(te) > 1 && sum((te$o - mean(te$o))^2) > 0) 1 - sum((te$o - ps)^2) / sum((te$o - mean(te$o))^2) else NA_real_,
                   RMSE_holdout = sqrt(mean(r^2)), bias_holdout = mean(r))]
      }
    }
    res
  })
  out <- rbindlist(rows, fill = TRUE)
  out[, skill := fifelse(is.na(MEF), "", fifelse(MEF >= 0.5, "good", fifelse(MEF >= 0, "fair", "poor")))]
  out[]
}

## AIC and AICc of the whole fit (weighted SS over the series fitted), k = parameters estimated
## (vulnerabilities searched + spline points of a primary-production anomaly)
ecosim_aic <- function(fit, k) {
  f <- fit[n >= 2 & is.finite(SS)]; n <- sum(f$n); ss <- sum(f$wSS)
  aic <- n * log(ss / n) + 2 * k
  data.table(n_obs = n, n_series = nrow(f), k = k, weighted_SS = ss, AIC = aic,
             AICc = if (n - k - 1 > 0) aic + 2 * k * (k + 1) / (n - k - 1) else NA_real_)
}

## observed and predicted on the same scale, for the plots (one row per series and year)
ecosim_fit_table <- function(obs, pred, fit) {
  pv <- c(biomass = "biomass", catch = "catch", discards = "catch")
  f <- fit[n >= 2]
  rbindlist(lapply(seq_len(nrow(f)), function(i) {
    s <- obs[series == f$series[i]]; pr <- pred[var == pv[f$kind[i]] & group == f$group[i]]
    m <- merge(s[, .(year, observed = value)], pr[, .(year, predicted = value * f$q[i])], by = "year", all = TRUE)
    m[, `:=`(series = f$series[i], name = f$name[i], kind = f$kind[i], skill = f$skill[i])][]
  }))
}
