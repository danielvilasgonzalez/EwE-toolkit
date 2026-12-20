## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: lib_common_grids.R
## =================================================================
## lib_common_grids.R
## Created by: Daniel Vilas
##
## Common grids: one longitude/latitude lattice (WGS84) shared by every
## region and resolution, so maps made by different projects (Ecospace
## base maps, driver maps, Ecospace outputs) line up cell for cell.
##
## THE LATTICE
##   Cell corners sit on whole multiples of the cell size counted from
##   0 deg E, 0 deg N (the ISIMIP / CMIP 0.5 and 1 deg convention): a
##   10 arc-min grid has corners at ..., 35, 35 10', 35 20', ... Every
##   region's box is snapped outward to whole degrees, so
##     - two regions at the same resolution share their cells where they
##       overlap (the NW Med grid is a window of the West Med grid);
##     - resolutions nest: one 10' cell = exactly 2 x 2 cells of 5' =
##       4 x 4 of 2.5'; 30' = 2 x 2 of 15' = 3 x 3 of 10' = 6 x 6 of 5'.
##       6' (0.1 deg) nests in 30' and in whole degrees, not in 10' or 15'.
##   A region can use another origin (origin_x, origin_y): the workshop
##   grid has its cell CENTRES on round 0.1 deg values (corners at x.x5),
##   as the target grid of the downscaling exercises (gridmask/
##   target_grid_mask.nc: 0.1 deg, -1 to 7 E, 35 to 44 N).
##
## A GRID (folder <grids_dir>/<id>/, id = <region>_<arc-min>arcmin)
##   depth.asc           Ecospace base map: mean depth (m, > 0) of the part
##                       of the cell below sea level, for the water cells
##                       (rule in wmed_grid_build: balanced threshold, cut-off
##                       lagoons removed) inside the region; land/outside = 0
##   sea_fraction.asc    true sea share of each water cell (Ecospace habitat
##                       map: capacity proportional to the real sea area)
##   coast.asc           0 land, 1 sea, 2 coastal water cell, 3 coastal sea
##                       set to land, 4 isolated water body set to land
##   water_fraction.asc  share of the cell below sea level (0-1), whole box
##   gsa.asc             GSA number of each water cell of the box (0 = land
##                       or outside the GSAs of the West Med file)
##   Depth and water fraction are exact aggregates of the 1' bathymetry
##   cells (no interpolation), so grids of different resolutions agree.
##
## REGRIDDING ONTO A GRID (wmed_to_grid), as in the ESM downscaling
## workshop: fill the coast before interpolating, mask after.
##   - target cells coarser than the source: area mean of the source cells
##     (exact block mean when the source is a nested common grid);
##   - finer: the source's land cells first get the value of their ocean
##     neighbours (3 x 3 passes), then bilinear, then the target land mask;
##   - target water cells still empty (coast, narrow bays): filled from
##     their neighbours, then the map mean (counted in the result).
## =================================================================

suppressPackageStartupMessages({ library(data.table); library(terra) })

## Resolutions made by default (arc-minutes)
WMED_GRID_ARCMIN <- c(30, 15, 10, 6, 5, 2.5)

## --- Regions -----------------------------------------------------------
## gsas: GSA numbers (space separated) that make the region's model area;
## empty = the whole box. Box: xmin, xmax, ymin, ymax (deg); empty = the
## GSAs' box snapped outward to whole degrees. arcmin: resolutions of this
## region (empty = WMED_GRID_ARCMIN).
wmed_grid_regions_default <- function() {
  data.table(
    region = c("wmed", "nwmed", "alboran", "balearic", "tyrrhenian", "sardinia_corsica", "workshop"),
    label  = c("Western Mediterranean (GSA 1-12)", "North-western Mediterranean (GSA 6-7)",
               "Alboran Sea (GSA 1-3)", "Balearic Islands (GSA 5)", "Ligurian and Tyrrhenian Seas (GSA 9-10)",
               "Sardinia and Corsica (GSA 8, 11)", "Downscaling workshop target grid (0.1 deg, 1 W-7 E, 35-44 N)"),
    gsas   = c("1 2 3 4 5 6 7 8 9 10 11 12", "6 7", "1 2 3", "5", "9 10", "8 11", ""),
    xmin = c(NA, NA, NA, NA, NA, NA, -1.05), xmax = c(NA, NA, NA, NA, NA, NA, 7.05),
    ymin = c(NA, NA, NA, NA, NA, NA, 34.95), ymax = c(NA, NA, NA, NA, NA, NA, 44.05),
    origin_x = c(0, 0, 0, 0, 0, 0, 0.05), origin_y = c(0, 0, 0, 0, 0, 0, 0.05),
    arcmin = c("", "", "", "", "", "", "6"))
}

## The regions table: <grids_dir>/grid_regions.csv when it exists (edit it
## to add regions), else the defaults.
wmed_grid_regions <- function(grids_dir = NULL) {
  f <- if (!is.null(grids_dir)) file.path(grids_dir, "grid_regions.csv") else ""
  if (nzchar(f) && file.exists(f)) {
    r <- fread(f, sep = ";", dec = ",", colClasses = list(character = c("region", "label", "gsas", "arcmin")))
    for (k in c("xmin", "xmax", "ymin", "ymax", "origin_x", "origin_y")) {
      if (!k %in% names(r)) r[, (k) := if (startsWith(k, "origin")) 0 else NA_real_]
      r[, (k) := as.numeric(gsub(",", ".", as.character(get(k))))]
    }
    r[is.na(origin_x), origin_x := 0][is.na(origin_y), origin_y := 0]
    for (k in c("gsas", "arcmin", "label")) r[is.na(get(k)), (k) := ""]
    r[]
  } else wmed_grid_regions_default()
}

## "2.5" -> "2p5"; id = <region>_<arc-min>arcmin
.wg_am <- function(a) gsub("\\.", "p", format(signif(as.numeric(a), 4), scientific = FALSE, trim = TRUE))
wmed_grid_id <- function(region, arcmin) paste0(region, "_", .wg_am(arcmin), "arcmin")
.wg_nums <- function(s) { s <- trimws(as.character(s)); if (is.na(s) || !nzchar(s)) numeric(0) else as.numeric(strsplit(gsub(",", ".", s), "[[:space:]|;+]+")[[1]]) }

## Grid specification of a region at a resolution
wmed_grid_spec <- function(region, arcmin, regions = wmed_grid_regions(), gsa_vect = NULL) {
  .want <- region
  rg <- as.data.frame(regions)[as.data.frame(regions)$region == .want, , drop = FALSE]
  if (!nrow(rg)) stop("Unknown region '", region, "' (", paste(regions$region, collapse = ", "), ").", call. = FALSE)
  rg <- rg[1, ]
  cs <- as.numeric(arcmin) / 60
  gs <- .wg_nums(rg$gsas)
  bx <- c(rg$xmin, rg$xmax, rg$ymin, rg$ymax)
  if (any(!is.finite(bx))) {
    if (!length(gs) || is.null(gsa_vect)) stop("Region '", region, "': give a box or GSAs (and the GSA file).", call. = FALSE)
    e <- terra::ext(gsa_vect[gsa_vect$gsa_num %in% gs, ])
    bx <- c(floor(e$xmin), ceiling(e$xmax), floor(e$ymin), ceiling(e$ymax))
  }
  ## snap the box outward to the lattice of this origin and cell size
  ox <- rg$origin_x; oy <- rg$origin_y; eps <- 1e-9
  x0 <- ox + floor((bx[1] - ox) / cs + eps) * cs; x1 <- ox + ceiling((bx[2] - ox) / cs - eps) * cs
  y0 <- oy + floor((bx[3] - oy) / cs + eps) * cs; y1 <- oy + ceiling((bx[4] - oy) / cs - eps) * cs
  list(id = wmed_grid_id(region, arcmin), region = region, label = rg$label, gsas = gs, arcmin = as.numeric(arcmin), cellsize = cs,
       xmin = x0, xmax = x1, ymin = y0, ymax = y1, origin_x = ox, origin_y = oy,
       ncol = as.integer(round((x1 - x0) / cs)), nrow = as.integer(round((y1 - y0) / cs)))
}
wmed_grid_template <- function(spec)
  terra::rast(ncols = spec$ncol, nrows = spec$nrow, xmin = spec$xmin, xmax = spec$xmax, ymin = spec$ymin, ymax = spec$ymax, crs = "EPSG:4326")

## Area of each cell (km2) on the WGS84 sphere approximation
.wg_cell_km2 <- function(tmpl) terra::cellSize(tmpl, unit = "km")

## --- Build -------------------------------------------------------------
## bathy: SpatRaster (negative = below sea level), on a lattice that the
## grid's cells are whole multiples of (EMODnet 1 arc-min, corners on whole
## degrees: every grid here). Returns the summary row and writes the files.
.wg_block <- function(bathy, spec) {
  sres <- terra::res(bathy)[1]
  f <- spec$cellsize / sres
  d <- 1L; while (abs(f * d - round(f * d)) > 1e-6 && d < 20) d <- d + 1L
  ## source lattice must hold the grid's corners
  off <- function(v, o) abs(((v - o) / (sres / d)) - round((v - o) / (sres / d)))
  e0 <- terra::ext(bathy)
  if (off(spec$xmin, e0$xmin) > 1e-6 || off(spec$ymin, e0$ymin) > 1e-6)
    stop("Grid ", spec$id, ": its corners are not on the bathymetry lattice.", call. = FALSE)
  if (spec$xmin < e0$xmin - 1e-9 || spec$xmax > e0$xmax + 1e-9 || spec$ymin < e0$ymin - 1e-9 || spec$ymax > e0$ymax + 1e-9)
    stop("Grid ", spec$id, ": box outside the bathymetry (", paste(round(as.vector(e0), 3), collapse = ", "), ").", call. = FALSE)
  b <- terra::crop(bathy, terra::ext(spec$xmin, spec$xmax, spec$ymin, spec$ymax), snap = "near")
  if (d > 1L) b <- terra::disagg(b, d)
  list(b = b, fact = as.integer(round(f * d)))
}
## Which cells are water, and how the coast is kept true to the seabed:
##   - share of each cell below sea level (sea fraction) and the share of
##     that sea inside the region's GSAs, both from the 1' cells;
##   - water = sea fraction >= threshold and most of the cell's sea in the
##     region. min_water_fraction = "balanced" (default) picks, per grid, the
##     threshold (0.25-0.75) that makes the area of the water cells equal to
##     the true sea area of the region, so coarse grids neither inflate nor
##     shrink the model area; a number fixes it (e.g. 0.5);
##   - water bodies not connected to the open sea at this resolution
##     (coastal lagoons cut off at the cell size, e.g. Lake Bizerte) are set
##     to land: nothing can move in or out of them in Ecospace and the
##     ocean products have no values there;
##   - sea_fraction.asc: the true sea share of each water cell (1 offshore,
##     < 1 on the coast). Load it as an Ecospace habitat map shared by all
##     groups to make each coastal cell's capacity proportional to the sea
##     it really holds (the area is then exact whatever the threshold);
##   - coast.asc: 0 land/outside, 1 sea, 2 coastal water cell (part land),
##     3 coastal sea cell set to land (sea fraction below the threshold),
##     4 isolated water body set to land;
##   - registry: true sea area, area of the water cells and their ratio,
##     and the share of the true 0-50 m and 50-200 m seabed that lies in
##     water cells (how well the coastal strip and the shelf are kept).
wmed_grid_build <- function(spec, bathy, gsa_vect, grids_dir, min_water_fraction = "balanced", overwrite = TRUE) {
  tmpl <- wmed_grid_template(spec)
  bk <- .wg_block(bathy, spec)
  fine <- bk$b; k <- bk$fact
  sea <- fine < 0
  ## region at the fine (1' or finer) cells
  reg_v <- if (length(spec$gsas)) gsa_vect[gsa_vect$gsa_num %in% spec$gsas, ] else NULL
  reg1 <- if (!is.null(reg_v)) !is.na(terra::rasterize(reg_v, fine, field = 1, touches = FALSE)) else (fine * 0 + 1) > 0
  a1 <- terra::cellSize(fine, unit = "km")
  dep1 <- terra::ifel(sea, -fine, NA)
  .agg <- function(r, fun = "sum") terra::resample(terra::aggregate(r, k, fun = fun, na.rm = TRUE), tmpl, method = "near")
  frac <- .agg(sea * 1, "mean")
  nsea <- .agg(sea * 1)
  dmean <- .agg(terra::ifel(sea, -fine, 0)) / nsea
  sea_reg <- .agg(sea & reg1)                              # sea cells of the region inside each cell
  reg_share <- sea_reg / nsea                              # share of the cell's sea in the region
  ## true areas (km2) of the region's sea and of its 0-50 m and 50-200 m seabed
  .km <- function(m) terra::global(terra::mask(a1, m, maskvalues = c(NA, 0)), "sum", na.rm = TRUE)[1, 1]
  true_km2 <- .km(sea & reg1)
  s50 <- sea & reg1 & dep1 <= 50; s200 <- sea & reg1 & dep1 > 50 & dep1 <= 200
  s50c <- .agg(terra::ifel(s50, a1, 0)); s200c <- .agg(terra::ifel(s200, a1, 0))
  true50 <- .km(s50); true200 <- .km(s200)
  ar <- .wg_cell_km2(tmpl)
  inr <- !is.na(reg_share) & reg_share >= 0.5 & nsea > 0
  .mask_t <- function(t) {
    w_box <- !is.na(frac) & frac >= t & nsea > 0
    ## keep only water connected to the largest water body of the box (the sea)
    p <- terra::patches(terra::ifel(w_box, 1, NA), directions = 8)
    tb <- table(terra::values(p, mat = FALSE))
    iso <- if (length(tb) > 1) w_box & !is.na(p) & p != as.integer(names(tb)[which.max(tb)]) else w_box & FALSE
    list(w = w_box & !iso & inr, iso = iso & inr)
  }
  .area <- function(m) terra::global(terra::mask(ar, m, maskvalues = c(NA, 0)), "sum", na.rm = TRUE)[1, 1]
  if (identical(min_water_fraction, "balanced")) {
    ts <- seq(0.25, 0.75, by = 0.05)
    da <- vapply(ts, function(t) .area(.mask_t(t)$w) - true_km2, 0)
    thr <- ts[which.min(abs(da))]
  } else thr <- as.numeric(min_water_fraction)
  mk <- .mask_t(thr); in_region <- mk$w
  ## GSA of each water cell: the polygon under the cell centre; coastal
  ## water cells whose centre falls just outside take their neighbours' GSA
  gsa <- terra::rasterize(gsa_vect, tmpl, field = "gsa_num", touches = FALSE)
  w_any <- !is.na(frac) & frac >= thr & nsea > 0
  gsa <- terra::mask(gsa, w_any, maskvalues = c(NA, 0))
  for (p in 1:3) {
    gap <- w_any & is.na(gsa)
    if (!isTRUE(as.logical(terra::global(gap, "max", na.rm = TRUE)[1, 1]))) break
    md <- terra::focal(gsa, w = 3, fun = "modal", na.rm = TRUE, na.policy = "only")
    gsa <- terra::cover(gsa, terra::mask(md, w_any, maskvalues = c(NA, 0)))
  }
  depth <- terra::ifel(in_region, dmean, 0); depth <- terra::ifel(is.na(depth), 0, depth)
  sfrac <- terra::ifel(in_region, frac, 0)
  coast <- terra::ifel(in_region & frac >= 0.999, 1, terra::ifel(in_region, 2,
           terra::ifel(mk$iso, 4, terra::ifel(inr & frac > 0 & !in_region, 3, 0))))
  gd <- file.path(grids_dir, spec$id); dir.create(gd, recursive = TRUE, showWarnings = FALSE)
  .w <- function(r, f, dec) { terra::writeRaster(r, file.path(gd, f), filetype = "AAIGrid", NAflag = -9999, overwrite = overwrite,
                                                 gdal = paste0("DECIMAL_PRECISION=", dec)); unlink(file.path(gd, sub("\\.asc$", ".prj", f))) }
  .w(depth, "depth.asc", 1)
  .w(sfrac, "sea_fraction.asc", 3)
  .w(terra::ifel(is.na(frac), 0, frac), "water_fraction.asc", 3)
  .w(terra::ifel(is.na(gsa), 0, gsa), "gsa.asc", 0)
  .w(terra::ifel(is.na(coast), 0, coast), "coast.asc", 0)
  .n <- function(m) as.integer(terra::global(m, "sum", na.rm = TRUE)[1, 1])
  .s <- function(r) terra::global(terra::mask(r, in_region, maskvalues = c(NA, 0)), "sum", na.rm = TRUE)[1, 1]
  km2 <- .area(in_region)
  data.table(id = spec$id, region = spec$region, label = spec$label, gsas = paste(spec$gsas, collapse = " "),
             arcmin = spec$arcmin, cellsize_deg = spec$cellsize,
             cell_km_ew = round(spec$cellsize * 111.32 * cos(mean(c(spec$ymin, spec$ymax)) * pi / 180), 2),
             cell_km_ns = round(spec$cellsize * 110.57, 2),
             ncols = spec$ncol, nrows = spec$nrow, xllcorner = spec$xmin, yllcorner = spec$ymin,
             xmax = spec$xmax, ymax = spec$ymax, origin_x = spec$origin_x, origin_y = spec$origin_y,
             water_cells = .n(in_region), coastal_cells = .n(in_region & frac < 0.999),
             coastal_sea_cells_set_to_land = .n(inr & frac > 0 & !in_region & !mk$iso), isolated_cells_removed = .n(mk$iso),
             water_threshold = thr, sea_km2_true = round(true_km2), water_km2 = round(km2),
             water_km2_x_sea_fraction = round(.s(ar * frac)), area_ratio = round(km2 / true_km2, 3),
             shelf_0_50m_kept_pct = round(100 * .s(s50c) / true50, 1), shelf_50_200m_kept_pct = round(100 * .s(s200c) / true200, 1),
             mean_depth_m = round(terra::global(terra::mask(depth, in_region, maskvalues = c(NA, 0)), "mean", na.rm = TRUE)[1, 1], 1),
             max_depth_m = round(terra::global(depth, "max", na.rm = TRUE)[1, 1]))
}

## --- Use ---------------------------------------------------------------
## Folder of the grids: <git_dir>/grids
wmed_grids_dir <- function(git_dir = get0("git_dir", envir = .GlobalEnv, ifnotfound = NULL)) {
  if (is.null(git_dir)) stop("git_dir not set: run wmed_set_paths() or give the repo folder.", call. = FALSE)
  file.path(git_dir, "grids")
}
wmed_grid_registry <- function(grids_dir = wmed_grids_dir()) {
  f <- file.path(grids_dir, "grid_registry.csv")
  if (!file.exists(f)) stop("No grid registry in ", grids_dir, " - run WMed-EwEbuilder/05g_common_grids.R.", call. = FALSE)
  fread(f, sep = ";", dec = ",")
}
## A grid: depth (SpatRaster), water (logical), gsa, its registry row
wmed_grid_load <- function(id, grids_dir = wmed_grids_dir()) {
  f <- file.path(grids_dir, id, "depth.asc")
  if (!file.exists(f)) {
    ids <- tryCatch(wmed_grid_registry(grids_dir)$id, error = function(e) character(0))
    stop("Common grid '", id, "' not found in ", grids_dir, if (length(ids)) paste0(". Grids: ", paste(ids, collapse = ", ")) else "", call. = FALSE)
  }
  depth <- terra::rast(f); terra::crs(depth) <- "EPSG:4326"
  g <- file.path(grids_dir, id, "gsa.asc")
  gsa <- if (file.exists(g)) { r <- terra::rast(g); terra::crs(r) <- "EPSG:4326"; r } else NULL
  info <- tryCatch({ rg <- wmed_grid_registry(grids_dir); rg[rg$id == id, ] }, error = function(e) NULL)
  list(id = id, depth = depth, water = depth > 0, gsa = gsa, info = info, file = f)
}

## Fill empty cells from their neighbours: 3 x 3 mean, passes times;
## where = optional mask of the cells that may be filled
.wg_fill <- function(r, passes = 10, where = NULL) {
  for (p in seq_len(passes)) {
    gap <- is.na(r[[1]]); if (!is.null(where)) gap <- gap & where
    if (!isTRUE(as.logical(terra::global(gap, "max", na.rm = TRUE)[1, 1]))) break
    f <- terra::focal(r, w = 3, fun = "mean", na.rm = TRUE, na.policy = "only")
    if (!is.null(where)) f <- terra::mask(f, where, maskvalues = c(NA, 0))
    r <- terra::cover(r, f)
  }
  r
}
.wg_km <- function(r) { e <- terra::ext(r); if (terra::is.lonlat(r)) mean(terra::res(r)) * 111.32 * cos(mean(c(e$ymin, e$ymax)) * pi / 180) else mean(terra::res(r)) / 1000 }

## Regrid x (SpatRaster, file, or several files) onto a common grid.
## grid: an id, or the list of wmed_grid_load(). method "auto" = area mean
## when the grid is coarser than x, bilinear when finer.
## Returns the regridded SpatRaster (land = NA); attribute "filled" = cells
## filled from neighbours / with the map mean, per layer.
wmed_to_grid <- function(x, grid, method = c("auto", "average", "bilinear", "near"), fill_passes = 10,
                         grids_dir = NULL, crs_x = "EPSG:4326") {
  method <- match.arg(method)
  g <- if (is.character(grid)) wmed_grid_load(grid, if (is.null(grids_dir)) wmed_grids_dir() else grids_dir) else grid
  tmpl <- g$depth; water <- g$water
  if (!inherits(x, "SpatRaster")) x <- terra::rast(x)
  if (is.na(terra::crs(x)) || !nzchar(terra::crs(x))) terra::crs(x) <- crs_x
  if (!terra::is.lonlat(x)) x <- terra::project(x, "EPSG:4326", method = "bilinear")
  if (method == "auto") method <- if (.wg_km(tmpl) >= .wg_km(x) * 0.999) "average" else "bilinear"
  if (method == "average") {
    rx <- terra::res(x)[1]; f <- terra::res(tmpl)[1] / rx
    ex <- terra::ext(x); et <- terra::ext(tmpl)
    aligned <- abs(f - round(f)) < 1e-6 && abs(terra::res(x)[2] - rx) < 1e-9 &&
      all(abs(((c(et$xmin, et$ymin) - c(ex$xmin, ex$ymin)) / rx) - round((c(et$xmin, et$ymin) - c(ex$xmin, ex$ymin)) / rx)) < 1e-6)
    out <- if (aligned && round(f) > 1) {
      ## nested common grids: exact block mean of the water cells
      xc <- terra::extend(terra::crop(x, et, snap = "out"), et)
      terra::resample(terra::aggregate(xc, round(f), fun = "mean", na.rm = TRUE), tmpl, method = "near")
    } else terra::resample(x, tmpl, method = "average")
  } else if (method == "bilinear") {
    ## workshop rule: fill the coast before interpolating, mask after
    xf <- .wg_fill(terra::crop(x, terra::ext(tmpl) + 2 * terra::res(x)[1], snap = "out"), passes = 3)
    out <- terra::resample(xf, tmpl, method = "bilinear")
  } else out <- terra::resample(x, tmpl, method = "near")
  ## water cells left empty: neighbours, then the map mean; land = NA
  before <- vapply(seq_len(terra::nlyr(out)), function(i) as.integer(terra::global(is.na(out[[i]]) & water, "sum", na.rm = TRUE)[1, 1]), 1L)
  out <- .wg_fill(out, fill_passes, where = water)
  left <- vapply(seq_len(terra::nlyr(out)), function(i) as.integer(terra::global(is.na(out[[i]]) & water, "sum", na.rm = TRUE)[1, 1]), 1L)
  if (any(left > 0)) for (i in which(left > 0)) {
    mu <- terra::global(terra::mask(out[[i]], water, maskvalues = c(NA, 0)), "mean", na.rm = TRUE)[1, 1]
    out[[i]] <- terra::ifel(is.na(out[[i]]) & water, mu, out[[i]])
  }
  out <- terra::mask(out, water, maskvalues = c(NA, 0))
  names(out) <- names(x)
  attr(out, "filled") <- data.table(layer = names(x), method = method, from_neighbours = before - left, with_map_mean = left)
  out
}

## Regrid a set of ESRI ASCII maps (e.g. an Ecospace run's asc/ folder, or
## driver maps of any grid) onto a common grid; same file names in out_dir.
wmed_asc_to_grid <- function(files, grid, out_dir, method = "auto", decimals = 4, grids_dir = NULL, crs_x = "EPSG:4326") {
  g <- if (is.character(grid)) wmed_grid_load(grid, if (is.null(grids_dir)) wmed_grids_dir() else grids_dir) else grid
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  log <- vector("list", length(files))
  for (k in seq_along(files)) {
    r <- terra::rast(files[k])
    v <- terra::values(r, mat = FALSE); v[!is.na(v) & v <= -9998] <- NA; terra::values(r) <- v
    a <- wmed_to_grid(r, g, method = method, crs_x = crs_x)
    of <- file.path(out_dir, basename(files[k]))
    terra::writeRaster(a, of, filetype = "AAIGrid", NAflag = -9999, overwrite = TRUE, gdal = paste0("DECIMAL_PRECISION=", decimals))
    unlink(sub("\\.asc$", ".prj", of, ignore.case = TRUE))
    log[[k]] <- cbind(file = basename(files[k]), attr(a, "filled"))
  }
  invisible(rbindlist(log, fill = TRUE))
}

## Do two grids share a lattice (same cells where they overlap, or nested)?
wmed_grids_nested <- function(a, b) {
  ra <- terra::res(a)[1]; rb <- terra::res(b)[1]
  fine <- min(ra, rb); coarse <- max(ra, rb)
  k <- coarse / fine
  off <- function(v) abs(v / fine - round(v / fine)) < 1e-6
  ea <- terra::ext(a); eb <- terra::ext(b)
  ## the coarse grid's corners lie on the fine grid's lattice
  abs(k - round(k)) < 1e-6 && off(ea$xmin - eb$xmin) && off(ea$ymin - eb$ymin)
}
