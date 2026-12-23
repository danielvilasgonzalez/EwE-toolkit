## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: make_management_footprints.R
## =================================================================
## make_management_footprints.R
## Created by: Daniel Vilas
##
## Draws the spatial fisheries management measures (data/management_measures/,
## spatial_rules.csv) as polygons and writes
##   data/management_measures/spatial_footprints.geojson
## read by the builder page (map of the management measures) and by the
## fishing-ground check. Run again after editing the rules or the measures:
##   source("WMed-EwEbuilder/make_management_footprints.R")   (from the repository folder)
## Inputs: EMODnet bathymetry 1 arc-min (pCloud data/Bathymetry), the land and
## GSA polygons of the repo, the habitat map (pCloud Complementary data;
## optional - without it the seagrass rules are left out).
suppressPackageStartupMessages({ library(data.table); library(sf); library(terra) })
source("WMed-EwEbuilder/lib_management_measures.R")
if (!exists("pcloud_dir")) { source("WMed-EwEbuilder/wmed_paths.R"); wmed_set_paths(git_dir = getwd(), quiet = TRUE) }
m <- mgmt_read("data/management_measures"); mgmt_check(m)
bathy <- rast(file.path(pcloud_dir, "data", "Bathymetry", "EMODnet_WMed_1arcmin.tif"))
land <- st_read("WMed-EwEbuilder/land_westmed.geojson", quiet = TRUE)
gsa <- st_read("WMed-EwEbuilder/gsa_boundaries_westmed.geojson", quiet = TRUE); gsa <- gsa[gsa$gsa_num %in% 1:11, ]
hab_f <- file.path(pcloud_dir, "data", "Complementary data", "westmed_posidonia_coralligenous.shp")
hab <- if (file.exists(hab_f)) st_read(hab_f, quiet = TRUE) else { message("Habitat map not found: seagrass rules left out."); NULL }
fp <- mgmt_footprints(m, bathy, land, gsa, hab)
out <- "data/management_measures/spatial_footprints.geojson"
if (file.exists(out)) invisible(file.remove(out))
st_write(fp, out, quiet = TRUE, layer_options = "COORDINATE_PRECISION=4")
message("Written ", out, ": ", nrow(fp), " footprints, ", round(file.size(out) / 1e6, 2), " MB")
print(as.data.table(st_drop_geometry(fp))[, .(spatial_id, area_name, area_km2)])
