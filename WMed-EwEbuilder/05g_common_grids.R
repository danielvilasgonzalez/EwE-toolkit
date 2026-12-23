## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: 05g_common_grids.R
## =================================================================
## 05g_common_grids.R
## Created by: Daniel Vilas
##
## Common grids for several regions and resolutions on one lattice
## (lib_common_grids.R), so that Ecospace base maps, driver maps (05b) and
## Ecospace outputs of different projects share the same cells.
## Run once (minutes); the grids are small and live in the repo (grids/),
## so every project uses the same files.
##
## INPUT
##   ECOSPACE_BATHY_FILE   EMODnet bathymetry, 1 arc-min (data/Bathymetry)
##   WMed-EwEbuilder/gsa_boundaries_westmed.geojson   GSA polygons
##   grids/grid_regions.csv   regions (written with the defaults when
##                         missing: wmed GSA 1-12, nwmed GSA 6-7, alboran,
##                         balearic, tyrrhenian, sardinia_corsica, and the
##                         downscaling workshop's 0.1 deg target grid);
##                         add a row for a new region: region; label; gsas
##                         (space separated); box (or empty = the GSAs' box
##                         snapped to whole degrees); origin; arcmin
##
## SETTINGS
##   COMMON_GRID_REGIONS   regions to build (NULL = all of the table)
##   COMMON_GRID_ARCMIN    resolutions in arc-minutes (default 30 15 10 6 5 2.5;
##                         a region's own arcmin column wins)
##   COMMON_GRID_MIN_WATER "balanced" (default): per grid, the share of the cell
##                         below sea level (0.25-0.75) that makes the water
##                         area equal to the true sea area; or a fixed share
##   COMMON_GRID_DIR       where to write (default <repo>/grids)
##
## OUTPUT (COMMON_GRID_DIR)
##   <region>_<arc-min>arcmin/ depth.asc, water_fraction.asc, gsa.asc
##   grid_registry.csv       one row per grid: cell size, rows, columns,
##                           corner, water cells and km2, depth
##   grid_nesting_check.csv  water fraction of each grid against the block
##                           mean of the next finer nested grid (must be 0)
##   common_grids_overview.png  region boxes and depth of each region
##   README.md               what the grids are and how to use them
##
## USE
##   05b: ECOSPACE_GRID <- "wmed_5arcmin" (the page: Ecospace maps >
##        Base map > Common grid) writes the drivers on that grid.
##   Any map: wmed_to_grid(raster, "nwmed_5arcmin"); a folder of .asc
##   (e.g. Ecospace outputs): wmed_asc_to_grid(files, id, out_dir).
## =================================================================

suppressPackageStartupMessages({ library(data.table); library(terra); library(ggplot2) })
terra::setGDALconfig("GDAL_PAM_ENABLED", "FALSE")

.this_dir_cg <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
if (!exists("git_dir", envir = .GlobalEnv, inherits = FALSE) || !exists("pcloud_dir", envir = .GlobalEnv, inherits = FALSE)) {
  source(file.path(.this_dir_cg, "wmed_paths.R"))
  wmed_set_paths(git_dir = dirname(.this_dir_cg))
}
source(file.path(git_dir, "WMed-EwEbuilder", "lib_common_grids.R"))
if (!exists("wm_theme", mode = "function")) source(file.path(git_dir, "shared", "figure_style.R"))   # shared figure style (wm_theme)

.cg_default <- function(name, value) if (!exists(name, envir = .GlobalEnv, inherits = FALSE)) assign(name, value, envir = .GlobalEnv)
.cg_default("COMMON_GRID_DIR", file.path(git_dir, "grids"))
.cg_default("COMMON_GRID_REGIONS", NULL)
.cg_default("COMMON_GRID_ARCMIN", WMED_GRID_ARCMIN)
.cg_default("COMMON_GRID_MIN_WATER", "balanced")                  # "balanced" = water area equals the true sea area; or a share, e.g. 0.5
.cg_default("ECOSPACE_BATHY_FILE", file.path(pcloud_dir, "data", "Bathymetry", "EMODnet_WMed_1arcmin.tif"))

dir.create(COMMON_GRID_DIR, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(ECOSPACE_BATHY_FILE)) stop("[05g] Bathymetry not found: ", ECOSPACE_BATHY_FILE, call. = FALSE)
bathy <- terra::rast(ECOSPACE_BATHY_FILE)
if (is.na(terra::crs(bathy)) || !nzchar(terra::crs(bathy))) terra::crs(bathy) <- "EPSG:4326"
gsa_v <- terra::vect(file.path(git_dir, "WMed-EwEbuilder", "gsa_boundaries_westmed.geojson"))

reg_file <- file.path(COMMON_GRID_DIR, "grid_regions.csv")
if (!file.exists(reg_file)) {
  fwrite(wmed_grid_regions_default(), reg_file, sep = ";", dec = ",", na = "")
  message("[05g] Regions table written with the defaults: ", reg_file)
}
regions <- wmed_grid_regions(COMMON_GRID_DIR)
if (!is.null(COMMON_GRID_REGIONS)) regions <- regions[region %in% COMMON_GRID_REGIONS]

## --- Build --------------------------------------------------------------
rows <- list(); specs <- list()
for (i in seq_len(nrow(regions))) {
  rg <- regions[i]
  ams <- if (nzchar(rg$arcmin)) .wg_nums(rg$arcmin) else COMMON_GRID_ARCMIN
  for (am in ams) {
    sp <- tryCatch(wmed_grid_spec(rg$region, am, regions, gsa_v), error = function(e) { message("[05g] ", conditionMessage(e)); NULL })
    if (is.null(sp)) next
    t0 <- Sys.time()
    row <- tryCatch(wmed_grid_build(sp, bathy, gsa_v, COMMON_GRID_DIR, COMMON_GRID_MIN_WATER),
                    error = function(e) { message("[05g] ", sp$id, " failed: ", conditionMessage(e)); NULL })
    if (is.null(row)) next
    rows[[sp$id]] <- row; specs[[sp$id]] <- sp
    message(sprintf("[05g] %-26s %4d x %4d cells of %s' (~%.1f km), %6d water cells, threshold %.2f, area %.3f x true, 0-50 m kept %.0f%%, isolated %d (%.0f s)",
                    sp$id, sp$ncol, sp$nrow, format(am), row$cell_km_ns, row$water_cells, row$water_threshold, row$area_ratio, row$shelf_0_50m_kept_pct, row$isolated_cells_removed,
                    as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
}
registry <- rbindlist(rows, fill = TRUE)
## keep rows of grids not rebuilt this time
old_f <- file.path(COMMON_GRID_DIR, "grid_registry.csv")
if (file.exists(old_f)) {
  old <- tryCatch(fread(old_f, sep = ";", dec = ","), error = function(e) NULL)
  if (!is.null(old)) registry <- rbind(old[!id %in% registry$id & dir.exists(file.path(COMMON_GRID_DIR, id))], registry, fill = TRUE)
}
setorder(registry, region, -arcmin)
fwrite(registry, old_f, sep = ";", dec = ",")
message("[05g] Registry: ", old_f, " (", nrow(registry), " grids)")

## --- Nesting check: water fraction of a grid = block mean of a finer grid ---
nest <- list()
for (rgn in unique(registry$region)) {
  rr <- registry[region == rgn][order(-arcmin)]
  for (a in seq_len(nrow(rr))) {
    ca <- rr$arcmin[a]
    cand <- rr$arcmin[rr$arcmin < ca & abs(ca / rr$arcmin - round(ca / rr$arcmin)) < 1e-6]
    if (!length(cand)) next
    fb <- max(cand); b <- which(rr$arcmin == fb)[1]                      # the next finer grid that nests
    A <- terra::rast(file.path(COMMON_GRID_DIR, rr$id[a], "water_fraction.asc")); B <- terra::rast(file.path(COMMON_GRID_DIR, rr$id[b], "water_fraction.asc"))
    terra::crs(A) <- terra::crs(B) <- "EPSG:4326"
    agg <- terra::resample(terra::aggregate(B, round(ca / fb), fun = "mean"), A, method = "near")
    d <- abs(agg - A)
    nest[[length(nest) + 1]] <- data.table(region = rgn, coarse = rr$id[a], fine = rr$id[b], block = paste0(round(ca / fb), " x ", round(ca / fb)),
                                           same_lattice = wmed_grids_nested(A, B),
                                           max_abs_diff_water_fraction = signif(terra::global(d, "max", na.rm = TRUE)[1, 1], 3))
  }
}
nest <- rbindlist(nest)
if (nrow(nest)) {
  fwrite(nest, file.path(COMMON_GRID_DIR, "grid_nesting_check.csv"), sep = ";", dec = ",")
  bad <- nest[!same_lattice | max_abs_diff_water_fraction > 0.002]
  message("[05g] Nesting check: ", nrow(nest), " pairs, ", if (nrow(bad)) paste0(nrow(bad), " NOT nested: ", paste(bad$coarse, bad$fine, sep = "/", collapse = ", ")) else "all nested (block means agree to rounding)")
}

## --- Overview figure ----------------------------------------------------
tryCatch({
  land_f <- file.path(git_dir, "WMed-EwEbuilder", "land_westmed.geojson")
  land <- if (file.exists(land_f)) sf::st_read(land_f, quiet = TRUE) else NULL
  gsa_sf <- sf::st_as_sf(gsa_v)
  boxes <- registry[, .SD[which.min(arcmin)], by = region][, .(region, xmin = xllcorner, xmax, ymin = yllcorner, ymax)]
  boxes <- merge(boxes, wmed_grid_regions(COMMON_GRID_DIR)[, .(region, label)], by = "region")
  pal <- setNames(c("#1b4f72", "#c0392b", "#27ae60", "#8e44ad", "#d68910", "#111111", "#7f8c8d", "#2e86c1", "#cb4335")[seq_len(nrow(boxes))], boxes$region)
  p1 <- ggplot() +
    { if (!is.null(land)) geom_sf(data = land, fill = "grey85", colour = "grey60", linewidth = 0.2) } +
    geom_sf(data = gsa_sf, fill = NA, colour = "grey45", linewidth = 0.3, linetype = "dashed") +
    geom_rect(data = boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, colour = region), fill = NA, linewidth = 1) +
    scale_colour_manual(values = pal, labels = setNames(boxes$label, boxes$region), name = NULL) +
    coord_sf(xlim = c(-7, 18), ylim = c(34, 46), expand = FALSE) +
    labs(title = "Common grid regions (boxes snapped to whole degrees)", x = NULL, y = NULL) +
    wm_theme(base_size = 15) + theme(plot.background = element_rect(fill = "white", colour = NA), legend.position = "bottom",
                                     legend.text = element_text(size = 11)) +
    guides(colour = guide_legend(ncol = 2))
  ## depth of each region at 5' (or its finest resolution)
  pick <- registry[, .SD[which.min(abs(arcmin - 5))], by = region]
  dl <- rbindlist(lapply(seq_len(nrow(pick)), function(k) {
    r <- terra::rast(file.path(COMMON_GRID_DIR, pick$id[k], "depth.asc")); d <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
    names(d)[3] <- "depth"; d <- d[d$depth > 0, ]; data.table(d, id = pick$id[k])
  }))
  lim <- range(dl$depth)
  p2 <- lapply(pick$id, function(k) {
    d <- dl[id == k]; e <- registry[id == k]
    ggplot(d, aes(x, y, fill = depth)) + geom_tile(width = e$cellsize_deg * 1.02, height = e$cellsize_deg * 1.02) +
      { if (!is.null(land)) geom_sf(data = land, inherit.aes = FALSE, fill = "grey85", colour = "grey60", linewidth = 0.15) } +
      scale_fill_viridis_c(option = "mako", direction = -1, trans = "sqrt", name = "Depth (m)", limits = lim, breaks = c(50, 200, 1000, 2500)) +
      coord_sf(xlim = c(e$xllcorner, e$xmax), ylim = c(e$yllcorner, e$ymax), expand = FALSE) +
      labs(title = k, x = NULL, y = NULL) +
      wm_theme(base_size = 13) + theme(plot.background = element_rect(fill = "white", colour = NA), axis.text = element_text(size = 8),
                                       plot.title = element_text(size = 13, face = "bold"))
  })
  p2 <- patchwork::wrap_plots(p2, ncol = 4, guides = "collect") & theme(legend.key.height = unit(1.4, "cm"))
  png(file.path(COMMON_GRID_DIR, "common_grids_overview.png"), width = 2600, height = 2900, res = 160, bg = "white")
  print(patchwork::wrap_plots(p1, p2, ncol = 1, heights = c(1, 1.1)))
  dev.off()
  message("[05g] Figure: ", file.path(COMMON_GRID_DIR, "common_grids_overview.png"))
}, error = function(e) { try(dev.off(), silent = TRUE); message("[05g] overview figure not drawn: ", conditionMessage(e)) })

## --- README -------------------------------------------------------------
writeLines(c(
  "# Common grids",
  "",
  "Made by `WMed-EwEbuilder/05g_common_grids.R` (functions in `WMed-EwEbuilder/lib_common_grids.R`). Do not edit the maps by hand: change",
  "`grid_regions.csv` and run 05g again.",
  "",
  "**One lattice for every project.** Longitude/latitude (WGS84) cells whose corners sit on whole multiples of the cell size",
  "counted from 0 E, 0 N, and region boxes snapped to whole degrees. So two regions at the same resolution share their cells",
  "(the NW Med grid is a window of the West Med grid), and resolutions nest: 30' = 2 x 2 of 15' = 3 x 3 of 10' = 6 x 6 of 5';",
  "10' = 4 x 4 of 2.5'. 6' (0.1 deg) nests in 30' and whole degrees only. The `workshop` grid is the ESM downscaling workshop's",
  "target grid (0.1 deg, cell centres on round values, 1 W-7 E, 35-44 N), kept so its downscaled products can be used as they are.",
  "",
  "Each folder `<region>_<arc-min>arcmin/` has:",
  "",
  "- `depth.asc` - the Ecospace base map: mean depth (m) of the part of each water cell below sea level (EMODnet bathymetry,",
  "  1 arc-min, exact block aggregates); 0 = land or outside the region. Water cells: share below sea level at least the grid's",
  "  threshold (chosen per grid so that the area of the water cells equals the true sea area of the region: `water_threshold`,",
  "  `area_ratio` in the registry), most of their sea inside the region's GSAs, and connected to the open sea (lagoons cut off at",
  "  this cell size are set to land).",
  "- `sea_fraction.asc` - the true sea share of each water cell (1 offshore, less on the coast). Load it in Ecospace as a habitat",
  "  map for all groups so each coastal cell's capacity matches the sea it really holds.",
  "- `coast.asc` - 0 land/outside, 1 sea, 2 coastal water cell (part land), 3 coastal sea set to land, 4 isolated water set to land.",
  "- `water_fraction.asc` - share of each cell below sea level (whole box).",
  "- `gsa.asc` - GSA number of each water cell (0 = land or outside the West Med GSAs).",
  "",
  "`grid_registry.csv` lists every grid (cells, corner, water cells, true sea area and the share of the 0-50 m and 50-200 m seabed",
  "kept in water cells: the coastal strip is the part a coarse grid represents worst - use 5 or 2.5 arc-min where it matters); `grid_nesting_check.csv` shows that each grid's water",
  "fraction equals the block mean of the next finer grid; `common_grids_overview.png` shows the regions.",
  "",
  "**Use**",
  "",
  "- Drivers: in 05b set `ECOSPACE_GRID <- \"wmed_5arcmin\"` (page: Ecospace maps > Base map > Common grid); load `depth.asc` (or the",
  "  `depth_used.asc` copy next to the drivers) as the Ecospace depth map.",
  "- Any map onto a grid: `wmed_to_grid(raster, \"nwmed_5arcmin\")` (area mean when the grid is coarser, bilinear after filling the",
  "  coast when finer, then the grid's land mask - the downscaling workshop's rule: fill the coast before interpolating, mask after).",
  "- Ecospace outputs of a model on another grid: `wmed_asc_to_grid(list.files(\"<run>/asc\", full.names = TRUE), \"wmed_10arcmin\", out_dir)`.",
  "",
  "Separator `;`, decimal `,` in the CSV files."), file.path(COMMON_GRID_DIR, "README.md"))
message("[05g] Done: ", COMMON_GRID_DIR)
