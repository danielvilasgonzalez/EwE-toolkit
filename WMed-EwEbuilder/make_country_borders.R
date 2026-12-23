## EwE-toolkit - WMed-EwEbuilder. This file: make_country_borders.R
## =================================================================
## Created by: Daniel Vilas
##
## Country borders and names for the maps of the page (fisheries management
## measures explorer): Natural Earth 1:10m admin-0 countries (public domain,
## naturalearthdata.com), clipped to the Western Mediterranean (8W-18E,
## 33-46.5N, as land_westmed.geojson) and simplified.
## Writes WMed-EwEbuilder/countries_westmed.geojson with, per country:
## iso2 (ISO 3166-1 alpha-2), name, label_lon and label_lat (where its name
## is drawn), bbox (west, south, east, north of its part in the box: the map
## zooms there when the country is chosen).
## Run from the repository folder:
##   source("WMed-EwEbuilder/make_country_borders.R")
## with the Natural Earth file downloaded first, e.g. from
##   https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_10m_admin_0_countries.geojson
## =================================================================

suppressPackageStartupMessages(library(sf))
NE_FILE <- if (exists("NE_FILE")) NE_FILE else "ne_10m_admin_0_countries.geojson"
stopifnot(file.exists(NE_FILE))
sf_use_s2(FALSE)
ne <- st_read(NE_FILE, quiet = TRUE)
box <- st_as_sfc(st_bbox(c(xmin = -8, ymin = 33, xmax = 18, ymax = 46.5), crs = 4326))
x <- suppressWarnings(st_intersection(st_make_valid(ne[, c("ISO_A2_EH", "NAME_EN", "LABEL_X", "LABEL_Y")]), box))
x <- x[!st_is_empty(x), ]
x <- st_transform(st_simplify(st_transform(x, 3035), preserveTopology = TRUE, dTolerance = 800), 4326)   # about 1 km detail
x <- x[as.numeric(st_area(st_transform(x, 3035))) > 50e6, ]                                                # drop specks (< 50 km2)
inside <- x$LABEL_X >= -8 & x$LABEL_X <= 18 & x$LABEL_Y >= 33 & x$LABEL_Y <= 46.5
pos <- st_coordinates(suppressWarnings(st_point_on_surface(x)))
bb <- t(vapply(st_geometry(x), function(g) as.numeric(st_bbox(g)), numeric(4)))
out <- st_sf(iso2 = x$ISO_A2_EH, name = x$NAME_EN,
             label_lon = round(ifelse(inside, x$LABEL_X, pos[, 1]), 3), label_lat = round(ifelse(inside, x$LABEL_Y, pos[, 2]), 3),
             bbox = apply(round(bb, 3), 1, paste, collapse = ","), geometry = st_geometry(x))
f <- file.path(if (dir.exists("WMed-EwEbuilder")) "WMed-EwEbuilder" else ".", "countries_westmed.geojson")
unlink(f); st_write(out, f, driver = "GeoJSON", quiet = TRUE, layer_options = "COORDINATE_PRECISION=3")
message(nrow(out), " countries written to ", f, " (", round(file.size(f) / 1024), " KB)")
