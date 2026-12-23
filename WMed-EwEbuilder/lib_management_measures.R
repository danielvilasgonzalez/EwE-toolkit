## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: lib_management_measures.R
## =================================================================
## lib_management_measures.R
## Created by: Daniel Vilas
##
## Historical fisheries management measures (EU, GFCM, national) and
## their spatial footprint, read from the tables in
## data/management_measures/ (edit the tables, not this code):
##
##   regulations.csv        one row per legal act (reference, dates,
##                          binding or not, official URL, when checked)
##   measures.csv           one row per measure and version: what it does,
##                          to whom (country, GSA, fleet, gear, species),
##                          from when to when, which EwE input it can touch
##   spatial_rules.csv      the footprint of each spatial measure: a rule
##                          (coast band, depth band, habitat) applied on a
##                          common grid, or a polygon in spatial_features.geojson
##   spatial_features.geojson  polygons from legal coordinates (CRS84)
##
## Cells holding several values separate them with "|" (e.g. ES|FR|IT).
## Dates are YYYY-MM-DD, or YYYY when only the year is known (the
## *_precision column says which). An empty end_date = still in force.
##
## Functions
##   mgmt_read(dir)                 read and split the tables
##   mgmt_check(m)                  stop with a plain message if a table is wrong
##   mgmt_active(m, year)           measures legally applicable in a year
##   mgmt_fleets(m, fleets)         which EwE fleets each measure applies to
##   mgmt_summary_by_year(m)        measures introduced per year and category
##   mgmt_ascii(fp, grid, ...)      the footprints on a grid, as ESRI ASCII maps for Ecospace
##   mgmt_protected_areas(dir, ...)  marine protected areas (WDPA, MAPAMED) clipped to the model area
## Nothing here changes model inputs: the outputs are for review.

suppressPackageStartupMessages(library(data.table))

MGMT_COUNTRY <- c(ES = "SPA", FR = "FRA", IT = "ITA", MA = "MOR", DZ = "ALG", TN = "TUN")   # ISO code -> EwE fleet prefix
MGMT_CATEGORIES <- c("A effort", "B catch", "C spatial and temporal", "D technical", "E species", "F other")

## split "a|b|c" into a character vector (empty -> character(0))
.mgmt_split <- function(x) { x <- trimws(unlist(strsplit(as.character(x), "|", fixed = TRUE))); x[nzchar(x) & !is.na(x)] }

## a date written as YYYY or YYYY-MM-DD -> Date (YYYY -> 1 January of that year for starts, 31 December for ends)
.mgmt_date <- function(x, end = FALSE) {
  x <- trimws(as.character(x)); out <- as.Date(rep(NA_character_, length(x)))
  full <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x); yr <- grepl("^\\d{4}$", x); ym <- grepl("^\\d{4}-\\d{2}$", x)
  out[full] <- as.Date(x[full])
  out[yr] <- as.Date(paste0(x[yr], if (end) "-12-31" else "-01-01"))
  if (any(ym)) {                                   # YYYY-MM: first day, or last day for ends
    first_of_month <- as.Date(paste0(x[ym], "-01"))
    out[ym] <- if (end) as.Date(sapply(first_of_month, function(d) seq(d, by = "month", length.out = 2)[2] - 1), origin = "1970-01-01") else first_of_month
  }
  out
}

mgmt_read <- function(dir = file.path("data", "management_measures")) {
  if (!dir.exists(dir)) stop("Management tables not found in ", dir, " (run from the repository folder).", call. = FALSE)
  rd <- function(f) fread(file.path(dir, f), sep = ";", dec = ",", encoding = "UTF-8", colClasses = "character", na.strings = "")
  m <- list(regulations = rd("regulations.csv"), measures = rd("measures.csv"), rules = rd("spatial_rules.csv"))
  m$measures[, `:=`(start = .mgmt_date(start_date), end = .mgmt_date(end_date, end = TRUE))]
  for (col in c("distance_nm_max", "depth_m_min", "depth_m_max")) set(m$rules, j = col, value = as.numeric(sub(",", ".", m$rules[[col]], fixed = TRUE)))
  gj <- file.path(dir, "spatial_features.geojson")
  m$polygons <- if (file.exists(gj) && requireNamespace("sf", quietly = TRUE)) sf::st_read(gj, quiet = TRUE) else NULL
  m
}

mgmt_check <- function(m) {
  msr <- m$measures; reg <- m$regulations; rul <- m$rules; problems <- character(0)
  add <- function(ok, msg) if (any(!ok)) problems <<- c(problems, msg)
  add(!duplicated(reg$regulation_id), paste("regulation_id repeated:", paste(reg$regulation_id[duplicated(reg$regulation_id)], collapse = ", ")))
  add(!duplicated(paste(msr$measure_id, msr$version)), "measure_id + version repeated")
  add(msr$regulation_id %in% reg$regulation_id, paste("measure with an unknown regulation_id:", paste(msr$measure_id[!msr$regulation_id %in% reg$regulation_id], collapse = ", ")))
  add(is.na(msr$supersedes) | msr$supersedes %in% msr$measure_id, paste("supersedes points to a missing measure:", paste(msr$measure_id[!(is.na(msr$supersedes) | msr$supersedes %in% msr$measure_id)], collapse = ", ")))
  add(!is.na(msr$start), paste("start_date not YYYY or YYYY-MM-DD:", paste(msr$measure_id[is.na(msr$start)], collapse = ", ")))
  add(is.na(msr$end) | is.na(msr$start) | msr$end >= msr$start, paste("end_date before start_date:", paste(msr$measure_id[!(is.na(msr$end) | msr$end >= msr$start)], collapse = ", ")))
  add(msr$measure_category %in% MGMT_CATEGORIES, paste("unknown measure_category in", paste(msr$measure_id[!msr$measure_category %in% MGMT_CATEGORIES], collapse = ", ")))
  cc <- unique(unlist(lapply(msr$country, .mgmt_split))); add(cc %in% names(MGMT_COUNTRY), paste("unknown country code:", paste(setdiff(cc, names(MGMT_COUNTRY)), collapse = ", ")))
  add(msr$documented_or_assumed %in% c("documented", "assumed"), "documented_or_assumed must be 'documented' or 'assumed'")
  add(reg$legally_binding %in% c("yes", "no", "voluntary"), "legally_binding must be yes, no or voluntary")
  add(rul$measure_id %in% msr$measure_id, paste("spatial rule for a missing measure:", paste(rul$spatial_id[!rul$measure_id %in% msr$measure_id], collapse = ", ")))
  add(rul$rule_type %in% c("coast_band", "depth_band", "habitat", "polygon"), "rule_type must be coast_band, depth_band, habitat or polygon")
  if (!is.null(m$polygons)) add(rul[rule_type == "polygon"]$spatial_id %in% m$polygons$spatial_id, "polygon rule without a feature in spatial_features.geojson")
  if (length(problems)) stop("Management tables:\n- ", paste(problems, collapse = "\n- "), call. = FALSE)
  invisible(TRUE)
}

## measures legally applicable at any time in `year` (or on `date`, if given)
mgmt_active <- function(m, year = NULL, date = NULL) {
  msr <- m$measures
  if (!is.null(date)) { d <- as.Date(date); return(msr[start <= d & (is.na(end) | end >= d)]) }
  y0 <- as.Date(paste0(year, "-01-01")); y1 <- as.Date(paste0(year, "-12-31"))
  msr[start <= y1 & (is.na(end) | end >= y0)]
}

## one row per measure x EwE fleet (e.g. "SPA bottom trawlers"), from the country and fleet columns
mgmt_fleets <- function(m, fleets) {
  out <- m$measures[, {
    cn <- MGMT_COUNTRY[.mgmt_split(country)]; ft <- .mgmt_split(fleet)
    cand <- if (identical(ft, "all")) fleets[substr(fleets, 1, 3) %in% cn] else as.vector(outer(cn, ft, paste))
    .(ewe_fleet = intersect(cand, fleets))
  }, by = .(measure_id, version)]
  out
}

mgmt_summary_by_year <- function(m) {
  x <- m$measures[, .(year = as.integer(format(start, "%Y")), measure_category, measure_id)]
  dcast(x[, .N, by = .(year, measure_category)], year ~ measure_category, value.var = "N", fill = 0)
}

## --- Spatial footprints --------------------------------------------------------
## One polygon layer of the spatial measures (CRS84), for the map of the page,
## the fishing-ground check and the Ecospace closure maps:
##   coast_band  within distance_nm_max of the coast and/or shallower than
##               depth_m_max ('combine': or = either, and = both); the coast is
##               the land polygon (land_westmed.geojson), the depth the EMODnet
##               1 arc-min bathymetry
##   depth_band  deeper than depth_m_min
##   habitat     the seagrass (Posidonia oceanica) polygons of the habitat map
##   polygon     legal coordinates, from spatial_features.geojson
## All cut to the sea of the model GSAs. Computed in ETRS89-LAEA (EPSG:3035):
## buffers in metres, areas in km2; written back in CRS84.
## bathy: SpatRaster, elevation in m (negative below sea level)
mgmt_footprints <- function(m, bathy, land, sea, habitat = NULL, simplify_m = 150, crs = 3035) {
  stopifnot(requireNamespace("sf", quietly = TRUE), requireNamespace("terra", quietly = TRUE))
  ## geometry in an equal-area projection (ETRS89-LAEA, metres): exact buffers in nm, areas in km2
  old <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old), add = TRUE)
  pr <- function(x) sf::st_make_valid(sf::st_transform(sf::st_make_valid(x), crs))
  land <- sf::st_union(pr(land)); sea <- sf::st_difference(sf::st_union(pr(sea)), land)
  depth_poly <- function(cond) {
    r <- terra::ifel(cond, 1, NA); p <- sf::st_as_sf(terra::as.polygons(r, dissolve = TRUE))
    sf::st_intersection(sf::st_union(pr(p)), sea)
  }
  band <- function(nm) sf::st_intersection(sf::st_buffer(land, nm * 1852), sea)
  out <- list()
  for (i in seq_len(nrow(m$rules))) {
    r <- m$rules[i]; g <- NULL
    if (r$rule_type == "coast_band") {
      a <- if (is.finite(r$distance_nm_max)) band(r$distance_nm_max) else NULL
      b <- if (is.finite(r$depth_m_max)) depth_poly(bathy > -r$depth_m_max & bathy < 0) else NULL
      g <- if (is.null(a)) b else if (is.null(b)) a else if (identical(r$combine, "and")) sf::st_intersection(a, b) else sf::st_union(a, b)
    } else if (r$rule_type == "depth_band") {
      g <- depth_poly(bathy < -r$depth_m_min)
    } else if (r$rule_type == "habitat" && !is.null(habitat)) {
      h <- habitat[grepl("posidonia|seagrass|phanerogam", paste(habitat$All2019D, habitat$biomass_cl), ignore.case = TRUE), ]
      if (nrow(h)) g <- sf::st_intersection(sf::st_union(pr(h)), sea)
    } else if (r$rule_type == "polygon" && !is.null(m$polygons)) {
      g <- sf::st_geometry(pr(m$polygons[m$polygons$spatial_id == r$spatial_id, ]))
    }
    if (is.null(g) || !length(g)) next
    g <- sf::st_make_valid(sf::st_simplify(sf::st_union(g), dTolerance = simplify_m))
    out[[length(out) + 1]] <- sf::st_sf(spatial_id = r$spatial_id, geometry = g)
  }
  fp <- do.call(rbind, out)
  fp$area_km2 <- round(as.numeric(sf::st_area(fp)) / 1e6, 1)
  fp <- sf::st_transform(fp, 4326)
  ## attributes of the measure and its regulation, for the map's popup and filters
  msr <- m$measures[, .(measure_id, measure_name, measure_category, measure_subcategory, country, gsa, fleet, fishing_gear,
                        target_species, start_date, end_date, implementation_status, temporal_scope, measure_description,
                        regulation_id, documented_or_assumed, data_confidence)]
  reg <- m$regulations[, .(regulation_id, regulation_reference, management_authority, legally_binding, official_source_url)]
  att <- merge(merge(m$rules[, .(spatial_id, measure_id, area_name, restricted_gear, restriction_type, restriction_description,
                                 legal_reference, geometry_source, geometry_confidence)], msr, by = "measure_id"), reg, by = "regulation_id")
  fp <- merge(fp, as.data.frame(att), by = "spatial_id")
  fp[order(fp$start_date), ]
}


## --- Footprints as ASCII maps for Ecospace ----------------------------------
## fp: footprints (sf, as read from spatial_footprints.geojson), already
## filtered. grid: a terra raster giving the grid (e.g. the model's
## depth_used.asc: then cells with depth 0 = land get 0, as in the EwE base
## map), or a resolution in arc-minutes with ext = c(xmin, xmax, ymin, ymax).
##   value "binary": 1 where the cell centre is inside an area, else 0
##         "cover":  fraction of the cell inside the areas (0-1)
##   by    "gear": one map per restricted gear (closed to that gear)
##         "area": one map per area (spatial_id)
##         "all":  one map, any restriction
## Writes the maps (and a README) to out_dir and returns their paths.
mgmt_ascii <- function(fp, grid, out_dir, value = c("binary", "cover"), by = c("gear", "area", "all"),
                       ext = NULL, decimals = 4) {
  value <- match.arg(value); by <- match.arg(by)
  if (!nrow(fp)) stop("No areas selected: change the filters of the map.")
  s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)), add = TRUE)   # planar union on lon/lat: some coastal polygons are not valid on the sphere
  land <- NULL
  if (inherits(grid, "SpatRaster")) {
    g <- terra::rast(grid); terra::crs(g) <- "EPSG:4326"
    land <- grid[[1]] <= 0                                         # EwE base map: depth 0 = land
  } else {
    res <- as.numeric(grid) / 60
    if (is.null(ext)) ext <- as.vector(sf::st_bbox(fp))[c(1, 3, 2, 4)]
    e <- c(floor(ext[1] / res) * res, ceiling(ext[2] / res) * res, floor(ext[3] / res) * res, ceiling(ext[4] / res) * res)
    g <- terra::rast(xmin = e[1], xmax = e[2], ymin = e[3], ymax = e[4], resolution = res, crs = "EPSG:4326")
  }
  fp <- sf::st_make_valid(sf::st_transform(fp, 4326))
  split_gear <- function(x) unique(trimws(unlist(strsplit(as.character(x), "|", fixed = TRUE))))
  groups <- switch(by,
    all  = list(all_restrictions = seq_len(nrow(fp))),
    area = stats::setNames(as.list(seq_len(nrow(fp))), fp$spatial_id),
    gear = { gs <- sort(setdiff(split_gear(fp$restricted_gear), c("", NA)))
             gg <- stats::setNames(lapply(gs, function(k) which(vapply(fp$restricted_gear, function(x) k %in% split_gear(x), TRUE))), paste0("closed_", gs))
             pa <- which(is.na(fp$restricted_gear) | !nzchar(trimws(fp$restricted_gear)))
             if (length(pa)) gg$protected_areas <- pa     # protected areas: no gear listed, one map of their own
             gg })
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character(0)
  for (nm in names(groups)) {
    u <- suppressMessages(sf::st_union(fp[groups[[nm]], ]))
    if (any(sf::st_geometry_type(u) == "GEOMETRYCOLLECTION")) u <- sf::st_collection_extract(u, "POLYGON")   # keep the polygons of a mixed union
    v <- terra::vect(u)
    r <- if (value == "cover") terra::rasterize(v, g, cover = TRUE, background = 0) else terra::rasterize(v, g, field = 1, background = 0)
    r <- terra::clamp(r, 0, 1)
    if (!is.null(land)) r <- terra::mask(terra::ifel(land, 0, r), grid[[1]])   # land 0, NODATA where the base map has none
    f <- file.path(out_dir, paste0(gsub("[^A-Za-z0-9_.-]+", "_", nm), ".asc"))
    suppressWarnings(terra::writeRaster(r, f, filetype = "AAIGrid", NAflag = -9999, overwrite = TRUE, datatype = "FLT4S",
                                        gdal = paste0("DECIMAL_PRECISION=", if (value == "binary") 0 else decimals)))   # GDAL warns about its in-memory copy only
    unlink(sub("\\.asc$", ".prj", f)); unlink(paste0(f, ".aux.xml"))   # EwE reads the .asc header only
    paths <- c(paths, f)
  }
  info <- c("Fisheries management areas as ESRI ASCII maps (WMed-EwEbuilder, mgmt_ascii)",
            paste0("Grid: ", terra::ncol(g), " columns x ", terra::nrow(g), " rows, cell ", signif(terra::res(g)[1] * 60, 4), " arc-min, ",
                   "lower-left corner ", round(terra::xmin(g), 6), " E ", round(terra::ymin(g), 6), " N; WGS84 longitude/latitude.",
                   if (!is.null(land)) " Same grid as the model's base map; land (depth 0) = 0." else ""),
            paste0("Values: ", if (value == "binary") "1 = cell centre inside the area(s), 0 = outside." else "fraction of the cell inside the area(s), 0-1."),
            paste0("One map per ", switch(by, gear = "restricted gear (closed_<gear>: every selected area that bans or limits that gear)",
                                         area = "area (spatial_id)", all = "selection (any restriction)"), "."),
            "In Ecospace: an MPA map (cells closed to the fleets you tick per MPA) or a habitat/driver map. Seasonal measures and caps are",
            "drawn as areas too: check restriction_type below before using a map as a full closure.", "",
            "Areas included:",
            paste0("  ", fp$spatial_id, "  ", fp$area_name, " | ", fp$restriction_type, " | gears ", fp$restricted_gear,
                   " | ", fp$start_date, " to ", ifelse(is.na(fp$end_date) | fp$end_date == "", "in force", fp$end_date), " | ", fp$legal_reference))
  writeLines(enc2utf8(info), file.path(out_dir, "README.txt"), useBytes = TRUE)
  paths
}


## --- Marine protected areas (WDPA, MAPAMED) ---------------------------------
## dir: folder with the downloads (shapefiles or GeoPackages, any number, e.g.
## one WDPA download per country; WDPA polygons and MAPAMED). Keeps marine and
## coastal sites inside bbox (xmin, ymin, xmax, ymax), one row per site (the
## same site in several files once), simplified to ~tol_m, with plain fields:
## pa_id, name, designation, designation_type, iucn, no_take, status_year,
## country, governance, source. Point records (no boundary) are left out and
## counted. Writes out_file (GeoJSON, WGS84) and returns the sf.
## The licences of WDPA and MAPAMED do not allow redistribution: keep the
## files in pCloud, not in the repository.
mgmt_protected_areas <- function(dir, out_file, bbox = c(-6.5, 34.5, 17.5, 45.5), tol_m = 100) {
  f <- list.files(dir, "\\.(shp|gpkg)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  f <- f[!grepl("points", basename(f), ignore.case = TRUE)]
  if (!length(f)) stop("No shapefile or GeoPackage in ", dir)
  s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)), add = TRUE)
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]), crs = 4326))
  col <- function(x, ...) { k <- intersect(c(...), names(x))[1]; if (is.na(k)) rep(NA_character_, nrow(x)) else as.character(x[[k]]) }
  out <- list(); n_points <- 0
  for (fi in f) {
    lay <- tryCatch(sf::st_layers(fi)$name, error = function(e) character(0))
    for (ly in lay) {
      x <- tryCatch(sf::st_read(fi, layer = ly, quiet = TRUE), error = function(e) NULL)
      if (is.null(x) || !nrow(x)) next
      gt <- as.character(sf::st_geometry_type(x))
      n_points <- n_points + sum(grepl("POINT", gt)); x <- x[grepl("POLYGON", gt), ]
      if (!nrow(x)) next
      x <- sf::st_make_valid(sf::st_transform(x, 4326))
      x <- x[lengths(sf::st_intersects(x, box)) > 0, ]
      if (!nrow(x)) next
      realm <- toupper(paste(col(x, "REALM"), col(x, "MARINE")))
      marine <- grepl("MARINE|COASTAL|\\b1\\b|\\b2\\b", realm) | grepl("NA NA", realm)    # MAPAMED has no realm: all marine
      x <- x[marine, ]
      if (!nrow(x)) next
      src <- if (any(c("SITE_ID", "WDPAID") %in% names(x))) "WDPA" else if (grepl("mapamed", fi, ignore.case = TRUE)) "MAPAMED" else basename(fi)
      out[[length(out) + 1]] <- sf::st_sf(
        pa_id = paste0(src, ":", col(x, "SITE_ID", "WDPAID", "WDPA_PID", "ID", "id", "CODE", "SITECODE")),
        name = col(x, "NAME_ENG", "NAME", "SITE_NAME", "NAME_EN", "Name", "name"),
        designation = col(x, "DESIG_ENG", "DESIG", "DESIGNATION", "DESIG_TYPE_EN", "Designation", "TYPE"),
        designation_type = col(x, "DESIG_TYPE", "DESIG_LEVEL"),
        iucn = col(x, "IUCN_CAT", "IUCN"),
        no_take = col(x, "NO_TAKE", "NOTAKE"),
        status_year = suppressWarnings(as.integer(col(x, "STATUS_YR", "YEAR", "STATUS_YEAR", "DATE_DESIG"))),
        country = col(x, "ISO3", "PARENT_ISO", "COUNTRY", "ISO"),
        governance = col(x, "GOV_TYPE", "MANAG_AUTH"),
        source = src, geometry = sf::st_geometry(x))
    }
  }
  if (!length(out)) stop("No marine protected area inside the model area in ", dir)
  pa <- do.call(rbind, out)
  pa <- pa[!duplicated(pa$pa_id), ]
  pa <- sf::st_transform(sf::st_simplify(sf::st_transform(pa, 3035), preserveTopology = TRUE, dTolerance = tol_m), 4326)
  pa <- pa[!sf::st_is_empty(pa), ]
  pa$area_km2 <- round(as.numeric(sf::st_area(sf::st_transform(pa, 3035))) / 1e6, 1)
  pa$no_take <- ifelse(is.na(pa$no_take) | pa$no_take %in% c("", "Not Reported", "Not Applicable"), "not reported", pa$no_take)
  ## protection, for the map legend: no-take MPA (all of it no-take), partially
  ## protected MPA (a marine protected area, reserve or park with fishing allowed
  ## in part or not reported), or an area of interest / other designation
  ## (Natura 2000, SPAMI, Ramsar, Pelagos, biosphere reserve, OECM...)
  interest <- grepl("natura|community importance|special area of conservation|special protection area|spami|ramsar|biosphere|unesco|world heritage|pelagos|sanctuary|oecm|other effective|important|interest",
                    paste(pa$designation, pa$designation_type), ignore.case = TRUE)
  pa$protection <- ifelse(grepl("^all", pa$no_take, ignore.case = TRUE), "no-take MPA",
                   ifelse(interest & !grepl("marine reserve|reserva marina|marine protected area|marine park|parc marin|area marina protetta|riserva", pa$designation, ignore.case = TRUE),
                          "area of interest / other designation", "partially protected MPA"))
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  unlink(out_file); sf::st_write(pa, out_file, driver = "GeoJSON", quiet = TRUE, layer_options = "COORDINATE_PRECISION=5")
  attr(pa, "n_points") <- n_points
  message("[Protected areas] ", nrow(pa), " marine site(s) in the model area from ", length(f), " file(s); ",
          n_points, " site(s) given as points only (no boundary) left out. Written: ", out_file)
  pa
}
