## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: lib_ewe_model_inventory.R
## =================================================================
## lib_ewe_model_inventory.R
## Created by: Daniel Vilas
##
## Other EwE models of the Western Mediterranean (GSAs 1-12) and which of
## them have data this pipeline can use:
##   - EcoBase models (the list 03b_ecobase.R saved, ecobase_model_list_full.csv)
##     whose area (centre of the EcoBase bounding box) lies in a GSA or
##     within EWE_INV_BUFFER_DEG of one (coastal lagoons, MPAs)
##   - published models that are not in EcoBase (or not shared there):
##     WMed-EwEbuilder/ewe_models_westmed_not_in_ecobase.csv, kept by hand
## Status of each model:
##   "Data read"             shared in EcoBase and its groups were read (03b)
##   "Shared, not read yet"  shared in EcoBase, not read in the last 03b run
##   "Not shared"            in EcoBase, the authors did not allow download
##   "Not in EcoBase"        published only (the file kept by hand)
## No internet needed: everything comes from files of the last run.
##
##   ewe_model_inventory(out_dir, git_dir)  -> data.table, one row per model
## =================================================================

suppressPackageStartupMessages(library(data.table))

if (!exists("EWE_INV_BUFFER_DEG")) EWE_INV_BUFFER_DEG <- 0.35

## newest copy of a file 03b writes to the intermediate folder of whichever
## script called it (biomass, pbqb-traits, diet)
.inv_newest <- function(out_dir, name) {
  f <- list.files(out_dir, paste0("^", name, "$"), recursive = TRUE, full.names = TRUE)
  if (!length(f)) return(NA_character_)
  f[which.max(file.mtime(f))]
}
.inv_read <- function(f) {
  if (is.na(f) || !file.exists(f)) return(NULL)
  x <- tryCatch(fread(f, encoding = "UTF-8", colClasses = "character"), error = function(e) NULL)
  if (!is.null(x) && ncol(x) == 1 && grepl(";", names(x)[1])) x <- tryCatch(fread(f, sep = ";", encoding = "UTF-8", colClasses = "character"), error = function(e) NULL)
  x
}

## GSA polygons (WMed-EwEbuilder/gsa_boundaries_westmed.geojson) as a list of
## lon/lat matrices
.inv_gsa_polys <- function(git_dir) {
  f <- file.path(git_dir, "WMed-EwEbuilder", "gsa_boundaries_westmed.geojson")
  if (!file.exists(f)) return(list())
  g <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  out <- list()
  for (ft in g$features) {
    gm <- ft$geometry
    rings <- if (identical(gm$type, "Polygon")) list(gm$coordinates[[1]]) else lapply(gm$coordinates, function(p) p[[1]])
    for (r in rings) out[[length(out) + 1]] <- do.call(rbind, lapply(r, function(p) c(as.numeric(p[[1]]), as.numeric(p[[2]]))))
  }
  out
}
.inv_in_poly <- function(x, y, m) {           # ray casting
  n <- nrow(m); j <- n; inside <- FALSE
  for (i in seq_len(n)) {
    if (((m[i, 2] > y) != (m[j, 2] > y)) && (x < (m[j, 1] - m[i, 1]) * (y - m[i, 2]) / (m[j, 2] - m[i, 2]) + m[i, 1])) inside <- !inside
    j <- i
  }
  inside
}
.inv_near_gsa <- function(x, y, polys, buffer = EWE_INV_BUFFER_DEG) {
  if (!length(polys) || !is.finite(x) || !is.finite(y)) return(NA)
  for (m in polys) {
    if (.inv_in_poly(x, y, m)) return(TRUE)
    if (min(sqrt(((m[, 1] - x) * cos(y * pi / 180))^2 + (m[, 2] - y)^2)) <= buffer) return(TRUE)
  }
  FALSE
}

ewe_model_inventory <- function(out_dir, git_dir) {
  polys <- .inv_gsa_polys(git_dir)
  ml <- .inv_read(.inv_newest(out_dir, "ecobase_model_list_full.csv"))
  rows <- list()
  if (!is.null(ml) && nrow(ml) && "geographic_extent" %in% names(ml)) {
    b <- regmatches(ml$geographic_extent, regexec("BOX\\(([-0-9.]+) ([-0-9.]+),([-0-9.]+) ([-0-9.]+)\\)", ml$geographic_extent))
    bb <- t(vapply(b, function(z) if (length(z) == 5) as.numeric(z[2:5]) else rep(NA_real_, 4), numeric(4)))
    ml[, `:=`(lon = (bb[, 1] + bb[, 3]) / 2, lat = (bb[, 2] + bb[, 4]) / 2)]
    ml[, in_westmed := mapply(.inv_near_gsa, lon, lat, MoreArgs = list(polys = polys))]
    eb <- ml[in_westmed %in% TRUE]
    ## groups read from each model (03b), and the models whose P/B and Q/B were used
    inp <- .inv_read(.inv_newest(out_dir, "ecobase_all_inputs_with_meta.csv"))
    nread <- if (!is.null(inp) && "model_id" %in% names(inp)) inp[, .(groups_read = .N,
               with_B = sum(suppressWarnings(as.numeric(biomass)) > 0, na.rm = TRUE),
               with_PB = sum(suppressWarnings(as.numeric(pb)) > 0, na.rm = TRUE),
               with_QB = sum(suppressWarnings(as.numeric(qb)) > 0, na.rm = TRUE),
               with_diet = sum(!is.na(diet_descr) & nzchar(diet_descr))), by = .(model_number = model_id)] else data.table(model_number = character())
    used <- .inv_read(.inv_newest(out_dir, "Ecobase_by_Model.csv"))
    used_n <- if (!is.null(used) && "EwE_model" %in% names(used)) used[, .(FGs_using_its_PB_QB = uniqueN(FG_num)), by = .(model_name = EwE_model)] else data.table(model_name = character())
    eb <- merge(eb, nread, by = "model_number", all.x = TRUE)
    eb <- merge(eb, used_n, by = "model_name", all.x = TRUE)
    eb[, status := fifelse(dissemination_allow %in% c("false", "FALSE"), "Not shared",
                   fifelse(!is.na(groups_read) & groups_read > 0, "Data read", "Shared, not read yet"))]
    np <- suppressWarnings(as.integer(eb$model_period)); y0 <- suppressWarnings(as.integer(eb$model_year))
    eb[, period := fifelse(!is.na(np) & np > 1 & !is.na(y0), paste0(y0, "-", y0 + np - 1), model_year)]
    rows$eb <- eb[, .(status, model = model_name, period,
                      country, authors = author, ecosim = ecosim %in% c("true", "TRUE"), ecospace = ecospace %in% c("true", "TRUE"),
                      groups = num_group, groups_read = fifelse(is.na(groups_read), 0L, groups_read), with_B, with_PB, with_QB, with_diet,
                      FGs_using_its_PB_QB = fifelse(is.na(FGs_using_its_PB_QB), 0L, FGs_using_its_PB_QB),
                      in_ecobase = paste0("yes (model ", model_number, ")"), contact, reference, doi, lon = round(lon, 2), lat = round(lat, 2))]
  }
  kf <- file.path(git_dir, "WMed-EwEbuilder", "ewe_models_westmed_not_in_ecobase.csv")
  if (file.exists(kf)) {
    k <- fread(kf, sep = ";", encoding = "UTF-8", colClasses = "character")
    rows$known <- k[, .(status = "Not in EcoBase", model, period, country, authors, ecosim = ecosim %in% c("yes", "TRUE", "true"),
                        ecospace = ecospace %in% c("yes", "TRUE", "true"), groups, groups_read = 0L, FGs_using_its_PB_QB = 0L,
                        in_ecobase, contact = NA_character_, reference, doi, note)]
  }
  x <- rbindlist(rows, fill = TRUE)
  if (!nrow(x)) return(x)
  x[, status := factor(status, levels = c("Data read", "Shared, not read yet", "Not shared", "Not in EcoBase"))]
  x[order(status, model)]
}
