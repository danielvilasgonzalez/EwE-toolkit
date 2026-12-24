## EwE tool suite - DiagnosEwE. This file: DiagnosEwE/lib_ecospace_checks.R
## =================================================================
## Created by: Daniel Vilas
##
## Fit of an Ecospace run to observed spatial distributions.
##
##   ecospace_read_pred(dir, steps)  the biomass maps of a run (EwERunner:
##                                   ewe_runs/<run>/out/<scenario>/asc/
##                                   EcospaceMapBiomass-<group>-<step>.asc),
##                                   averaged over the time steps chosen
##                                   (default: those of the last 12 months)
##   ecospace_read_obs(path, grid)   the observed distributions: a folder of
##                                   .asc maps named by group on the run's
##                                   grid, or a csv of points (lon, lat,
##                                   group, value: e.g. survey densities),
##                                   averaged by cell of the run's grid
##   ecospace_fit(pred, obs)         one row per group: cells compared and
##                                   how alike the two distributions are
##   ecospace_read_ts(dir, obs)      the run as time series: biomass and catch
##                                   of each group per year over the whole
##                                   map, from EcospaceMap(Biomass|Catch)-
##                                   <group>.csv, in the layout of
##                                   ecosim_read_pred(), so ecosim_fit()
##                                   compares it with observed time series
##                                   (biomass, catches) like an Ecosim run
##
## Time series: each time step's map is averaged over the water cells,
## weighted by cell area (cos(latitude) on a lat-lon grid), = t/km2 of the
## mapped area, then the steps of a year are averaged (EwE's monthly
## values are annual rates, as in Ecosim). Observations that refer to the
## whole model area compare directly; a survey of part of the area does not.
##
## What is compared is where the biomass is, not how much: each map is
## turned into shares (cell / sum of the cells compared), so a model that
## puts the right pattern at another total still scores well (the totals
## are Ecopath's and Ecosim's business). Cells: water cells with both values.
##   rho      Spearman rank correlation of the cells (pattern)
##   D        Schoener's overlap 1 - 0.5 * sum|p_obs - p_pred| (0 none, 1 same)
##            (Schoener 1968, doi:10.2307/1935534)
##   MEF      modelling efficiency of the shares (Nash & Sutcliffe 1970,
##            doi:10.1016/0022-1694(70)90255-6)
##   cog_km   distance between the centres of gravity (biomass-weighted mean
##            position) of the two maps, km
##   top_hit  share of the observed hotspot cells (top 10%) that are also in
##            the predicted top 10%
## =================================================================

suppressPackageStartupMessages({ library(data.table); library(terra) })

## the predicted biomass map of each group, mean of the chosen time steps
ecospace_read_pred <- function(dir, steps = NULL, n_last = 12, what = "Biomass") {
  f <- list.files(dir, paste0("^EcospaceMap", what, "-.*-[0-9]+\\.asc$"), recursive = TRUE, full.names = TRUE)
  if (!length(f)) stop("no EcospaceMap", what, "-<group>-<step>.asc maps in ", dir)
  d <- data.table(file = f, group = sub(paste0("^EcospaceMap", what, "-(.*)-[0-9]+\\.asc$"), "\\1", basename(f)),
                  step = as.integer(sub("^.*-([0-9]+)\\.asc$", "\\1", basename(f))))
  if (is.null(steps)) { s <- sort(unique(d$step)); steps <- s[s > max(s) - n_last] }   # the last n_last time steps (months): the last year
  d <- d[step %in% steps]
  out <- lapply(split(d, by = "group"), function(g) { r <- terra::app(terra::rast(g$file), mean, na.rm = TRUE); names(r) <- g$group[1]; r })
  attr(out, "steps") <- steps
  out
}

## the observed distribution of each group on the grid of `grid` (a SpatRaster of the run)
ecospace_read_obs <- function(path, grid, lon = "lon", lat = "lat", group = "group", value = "value") {
  if (dir.exists(path)) {
    f <- list.files(path, "\\.asc$", full.names = TRUE, ignore.case = TRUE)
    out <- lapply(f, function(x) { r <- terra::rast(x); names(r) <- sub("\\.asc$", "", basename(x), ignore.case = TRUE); r })
    names(out) <- vapply(out, names, "")
    bad <- names(out)[!vapply(out, function(r) terra::compareGeom(r, grid, stopOnError = FALSE), logical(1))]
    if (length(bad)) stop("not on the run's grid: ", paste(bad, collapse = ", "), " (same rows, columns, corner and cell size needed)")
    return(out)
  }
  x <- fread(path); req <- c(lon, lat, group, value)
  if (!all(req %in% names(x))) stop("the csv needs the columns ", paste(req, collapse = ", "))
  x <- x[, req, with = FALSE]; setnames(x, c("X", "Y", "G", "V"))           # fixed names: no clash with the arguments
  x <- x[is.finite(X) & is.finite(Y) & is.finite(V)]
  x[, cell := terra::cellFromXY(grid, cbind(X, Y))]; x <- x[!is.na(cell)]
  out <- lapply(split(x, by = "G"), function(g) {
    a <- g[, .(v = mean(V), n = .N), by = cell]
    r <- terra::rast(grid); terra::values(r) <- NA_real_; r[a$cell] <- a$v; names(r) <- as.character(g$G[1]); r
  })
  out
}

## centre of gravity (lon, lat) of a vector of cell values
.cog <- function(xy, w) c(sum(xy[, 1] * w) / sum(w), sum(xy[, 2] * w) / sum(w))
.km <- function(a, b) { rad <- pi / 180; dl <- (b[1] - a[1]) * rad * cos(mean(c(a[2], b[2])) * rad); dp <- (b[2] - a[2]) * rad; 6371 * sqrt(dl^2 + dp^2) }

## one row per group present in both
## (groups matched by name, ignoring case, spaces and punctuation)
ecospace_fit <- function(pred, obs) {
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  pk <- stats::setNames(names(pred), key(names(pred))); ok <- stats::setNames(names(obs), key(names(obs)))
  common <- intersect(names(pk), names(ok))
  rbindlist(lapply(common, function(k) {
    p <- pred[[pk[[k]]]]; o <- obs[[ok[[k]]]]
    if (!terra::compareGeom(p, o, stopOnError = FALSE)) return(data.table(group = pk[[k]], n_cells = 0L, note = "observed map not on the run's grid"))
    vp <- terra::values(p, mat = FALSE); vo <- terra::values(o, mat = FALSE)
    i <- which(is.finite(vp) & is.finite(vo) & vp >= 0 & vo >= 0)
    if (length(i) < 5 || sum(vo[i]) <= 0 || sum(vp[i]) <= 0) return(data.table(group = pk[[k]], n_cells = length(i), note = "fewer than 5 cells with both values"))
    sp <- vp[i] / sum(vp[i]); so <- vo[i] / sum(vo[i]); xy <- terra::xyFromCell(p, i)
    top <- function(v) v >= stats::quantile(v, 0.9)
    data.table(group = pk[[k]], n_cells = length(i),
               rho = suppressWarnings(stats::cor(sp, so, method = "spearman")),
               D = 1 - 0.5 * sum(abs(so - sp)),
               MEF = 1 - sum((so - sp)^2) / sum((so - mean(so))^2),
               cog_km = .km(.cog(xy, so), .cog(xy, sp)),
               top_hit = sum(top(so) & top(sp)) / sum(top(so)), note = "")
  }), fill = TRUE)
}

## residual map of a group: predicted share - observed share, per cell (red = model too high)
ecospace_residual <- function(p, o) {
  vp <- terra::values(p, mat = FALSE); vo <- terra::values(o, mat = FALSE); i <- is.finite(vp) & is.finite(vo)
  r <- terra::rast(p); v <- rep(NA_real_, length(vp)); v[i] <- vp[i] / sum(vp[i]) - vo[i] / sum(vo[i]); terra::values(r) <- v; r
}

## ---- Ecospace as time series --------------------------------------------------
## one EcospaceMap<what>-<group>.csv: area-weighted mean of the water cells per
## time step, then per year (EwE writes StartYear, map size and position in its header)
.esp_csv_ts <- function(f) {
  l <- readLines(f, warn = FALSE)
  hv <- function(k) { x <- grep(paste0("^\"?", k, "\"?,"), l, value = TRUE)[1]; if (is.na(x)) NA_character_ else gsub('"', "", sub("^[^,]*,", "", x)) }
  y0 <- suppressWarnings(as.numeric(hv("StartYear"))); if (!is.finite(y0)) y0 <- 0
  nr <- as.integer(hv("MapRows")); cs <- as.numeric(hv("MapCellSize")); lat0 <- as.numeric(hv("MapTopLeftLat"))
  st <- grep("^Step,", l); if (!length(st)) return(NULL)
  w_row <- if (is.finite(cs) && is.finite(lat0) && abs(lat0) <= 90) cos((lat0 - (seq_len(nr) - 0.5) * cs) * pi / 180) else rep(1, nr)
  d <- rbindlist(lapply(seq_along(st), function(i) {
    yr <- as.numeric(sub("^Year,", "", l[st[i] + 1]))
    rows <- l[(st[i] + 2):min(st[i] + 1 + nr, length(l))]
    m <- do.call(rbind, lapply(strsplit(rows, ",", fixed = TRUE), function(v) suppressWarnings(as.numeric(v))))
    m[!is.finite(m) | m == -9999] <- NA
    w <- matrix(w_row[seq_len(nrow(m))], nrow(m), ncol(m)); ok <- is.finite(m)
    data.table(year = y0 + floor(yr - 1e-6), value = if (any(ok)) sum(m[ok] * w[ok]) / sum(w[ok]) else NA_real_)
  }))
  d[, .(value = mean(value, na.rm = TRUE)), by = year]
}
## all groups of a run; group numbers by name from obs (ecosim_read_obs) and,
## optionally, groups (num, name: e.g. the Ecopath groups of tab 1)
ecospace_read_ts <- function(dir, obs = NULL, groups = NULL) {
  ff <- list.files(dir, "^EcospaceMap(Biomass|Catch)-.*\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(ff) && dir.exists(dirname(dir))) ff <- list.files(dirname(dir), "^EcospaceMap(Biomass|Catch)-.*\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(ff)) stop("no EcospaceMapBiomass-<group>.csv files in ", dir, " or its parent folder (EwE writes them in <scenario>/csv/)")
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  num <- rbind(if (!is.null(obs)) unique(obs[!is.na(group) & nzchar(group_name), .(group, k = key(group_name))]),
               if (!is.null(groups)) data.table(group = as.integer(groups$num), k = key(groups$name)),
               data.table(group = integer(0), k = character(0)))
  num <- unique(num, by = "k")
  out <- rbindlist(lapply(ff, function(f) {
    nm <- sub("^EcospaceMap[A-Za-z]+-(.*)\\.csv$", "\\1", basename(f)); v <- tolower(sub("^EcospaceMap([A-Za-z]+)-.*$", "\\1", basename(f)))
    d <- .esp_csv_ts(f); if (is.null(d)) return(NULL)
    d[, `:=`(name = nm, var = v, group = num$group[match(key(nm), num$k)])][]
  }))
  out[, .(group, year, value, var, name)]
}
