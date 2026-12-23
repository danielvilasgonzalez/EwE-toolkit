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
