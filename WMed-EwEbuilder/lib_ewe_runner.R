## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: lib_ewe_runner.R
## =================================================================
## lib_ewe_runner.R
## Created by: Daniel Vilas
##
## Functions to RUN an EwE model (Ecopath -> Ecosim -> Ecospace) with the
## EwE automation runner (Eii.Ecopath.Runner, EUPL-1.2,
## github.com/Official-EwE/Eii.Ecopath.Runner) in its Docker image, and to
## read the results. Used by the EwERunner app (EwERunner/app.R).
##
##   ewer_docker()            path of the docker program (also from RStudio
##                            on a Mac, which does not see the Terminal PATH)
##   ewer_status()            is Docker running, is the image there
##   ewer_example_model()     Anchovy Bay, the runner's example model
##   ewer_model_info()        what an .eiixml model has: scenarios, fleets,
##                            groups, MPAs, driver layers and the datasets
##                            connected to them, environmental response
##                            functions and the groups that use them
##   ewer_runinfo()           the run-info JSON of a scenario
##   ewer_builder_drivers()   a driver file (STDF XML) in which chosen
##                            datasets of the model take the 05b driver maps
##   ewer_builder_responses() 05c AquaMaps response functions as reshape
##                            changes of the model's response functions
##   ewer_start(), ewer_poll() start a run in the background, follow it
##   ewer_read_*()            Ecosim and Ecospace results
##
## Run folders: <runs_dir>/<id>/ with config/ (run-info), extra/ (files made
## for the run: driver file, 05b maps), out/ (the runner's results), meta.json
## and log.txt. The model folder is mounted as /in, extra/ as /in/_run.
##
## On an Apple-silicon Mac, Docker Desktop must use Rosetta (Settings >
## General: Apple Virtualization framework + "Use Rosetta for x86_64/amd64
## emulation"); under QEMU, Ecospace stops with a segmentation fault.
## =================================================================

suppressPackageStartupMessages(library(data.table))

EWER_IMAGE    <- getOption("ewer.image", "ghcr.io/official-ewe/eiiecopathrunnerrunprocess:latest")
EWER_PLATFORM <- getOption("ewer.platform", "linux/amd64")
EWER_EXAMPLE_REF <- "aee6632a6ab3ceabab42f7c571fc61cf3a9768fb"   # runner commit the example model is taken from

## --- Docker ------------------------------------------------------------------
ewer_docker <- function() {
  cand <- c(Sys.which("docker"), "/usr/local/bin/docker", "/opt/homebrew/bin/docker", path.expand("~/.docker/bin/docker"),
            "/Applications/Docker.app/Contents/Resources/bin/docker", "C:/Program Files/Docker/Docker/resources/bin/docker.exe")
  d <- cand[nzchar(cand) & file.exists(cand)][1]
  if (is.na(d)) return("")
  extra <- c(dirname(d), "/Applications/Docker.app/Contents/Resources/bin", path.expand("~/.docker/bin"))
  Sys.setenv(PATH = paste(unique(c(extra[dir.exists(extra)], strsplit(Sys.getenv("PATH"), .Platform$path.sep)[[1]])),
                          collapse = .Platform$path.sep))
  d
}
.ewer_sys <- function(args, timeout = 60) {
  d <- ewer_docker(); if (!nzchar(d)) return(structure("docker not found", status = 127L))
  ## quoted: folders with spaces (e.g. "WMed EwE Model", pCloud Drive) reach docker as one argument
  suppressWarnings(system2(d, shQuote(args, type = if (.Platform$OS.type == "windows") "cmd" else "sh"),
                           stdout = TRUE, stderr = TRUE, timeout = timeout))
}
.ewer_ok <- function(x) is.null(attr(x, "status")) || identical(attr(x, "status"), 0L)

## list(ok, docker, version, image, message)
ewer_status <- function(pull = FALSE) {
  d <- ewer_docker()
  if (!nzchar(d)) return(list(ok = FALSE, message = "Docker not found: install Docker Desktop (docker.com) and start it."))
  v <- .ewer_sys(c("info", "--format", "{{.ServerVersion}}"), 30)
  if (!.ewer_ok(v)) return(list(ok = FALSE, docker = d, message = "Docker is installed but not running: start Docker Desktop."))
  img <- .ewer_sys(c("image", "inspect", "--format", "{{.Id}}", EWER_IMAGE), 30)
  have <- .ewer_ok(img)
  if (!have && pull) {
    p <- .ewer_sys(c("pull", if (nzchar(EWER_PLATFORM)) c("--platform", EWER_PLATFORM), EWER_IMAGE), 1800)
    have <- .ewer_ok(p)
    if (!have) return(list(ok = FALSE, docker = d, version = v[1],
                           message = paste("Could not download the runner image:", paste(utils::tail(p, 2), collapse = " "))))
  }
  list(ok = have, docker = d, version = v[1], image = have,
       message = if (have) paste("Docker", v[1], "- runner image ready") else "Docker is running; the runner image is downloaded at the first run (a few hundred MB).")
}

## --- Example model ------------------------------------------------------------
## Anchovy Bay from the runner repository, in <dest_root>/AnchovyBay_<ref>
ewer_example_model <- function(dest_root) {
  dest <- file.path(dest_root, paste0("AnchovyBay_", substr(EWER_EXAMPLE_REF, 1, 7)))
  if (!file.exists(file.path(dest, "AnchovyBay.eiixml"))) {
    zf <- tempfile(fileext = ".zip")
    utils::download.file(paste0("https://codeload.github.com/Official-EwE/Eii.Ecopath.Runner/zip/", EWER_EXAMPLE_REF), zf, mode = "wb", quiet = TRUE)
    ex <- tempfile(); utils::unzip(zf, exdir = ex)
    src <- list.files(ex, "^AnchovyBay$", recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
    src <- src[grepl("Runner\\.Console[/\\\\]Testdata", src)][1]
    if (is.na(src)) stop("Anchovy Bay not found in the runner repository")
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    file.copy(list.files(src, full.names = TRUE), dest, recursive = TRUE)
  }
  ## the example run-info asks for "mpa_test.asc" (the file is "MPA_test.asc"),
  ## and its driver file has Windows "\" in the folder paths: both fixed for Linux
  if (file.exists(file.path(dest, "MPA_test.asc")) && !file.exists(file.path(dest, "mpa_test.asc")))
    file.copy(file.path(dest, "MPA_test.asc"), file.path(dest, "mpa_test.asc"))
  for (f in list.files(dest, "\\.xml$", full.names = TRUE)) {
    x <- readLines(f, warn = FALSE); i <- grepl("<Source", x, fixed = TRUE) & grepl("\\", x, fixed = TRUE)
    if (any(i)) { x[i] <- gsub("\\", "/", x[i], fixed = TRUE); writeLines(x, f) }
  }
  dest
}

## --- Model contents (.eiixml) --------------------------------------------------
## One table of the EwE XML model as a data.table of text columns
.ewer_table <- function(txt, name) {
  m <- regmatches(txt, regexec(paste0('<Table Name="', name, '" Columns="([^"]*)"[^>]*>(.*?)</Table>'), txt))[[1]]
  if (length(m) < 3) return(data.table())
  cols <- sub(":.*$", "", strsplit(m[2], ",", fixed = TRUE)[[1]])
  rows <- regmatches(m[3], gregexpr("<Row>(.*?)</Row>", m[3]))[[1]]
  if (!length(rows)) return(setnames(data.table(matrix(character(0), 0, length(cols))), cols))
  rows <- gsub("^<Row>|</Row>$", "", rows)
  rows <- gsub("gzip:[A-Za-z0-9+/=]+", "gzip", rows)          # map blobs: not needed here
  d <- fread(text = paste0(paste(rows, collapse = "\n"), "\n"), header = FALSE, sep = ",", quote = "\"", colClasses = "character", fill = TRUE, na.strings = NULL)
  if (ncol(d) > length(cols)) d <- d[, seq_along(cols), with = FALSE]
  setnames(d, seq_len(ncol(d)), cols[seq_len(ncol(d))])
  d
}
## Datasets of a driver file (STDF XML): name, GUID, variable, folder, dates
ewer_driver_datasets <- function(xml_file) {
  if (!file.exists(xml_file)) return(data.table())
  x <- paste(readLines(xml_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ds <- regmatches(x, gregexpr("<Dataset .*?</Dataset>", x))[[1]]
  rbindlist(lapply(ds, function(d) {
    g <- function(re) { m <- regmatches(d, regexec(re, d))[[1]]; if (length(m) > 1) m[2] else NA_character_ }
    dates <- regmatches(d, gregexpr('File Date="([^"]+)"', d))[[1]]
    dates <- sub('File Date="([^"]+)"', "\\1", dates)
    data.table(dataset = g("<Name>([^<]*)</Name>"), guid = g('GUID="([^"]+)"'), variable = g("<Variable>([^<]*)</Variable>"),
               source = g("<Source[^>]*>([^<]*)</Source>"), n_files = length(dates),
               first = if (length(dates)) min(dates) else NA_character_, last = if (length(dates)) max(dates) else NA_character_)
  }))
}
## list(file, groups, fleets, ecosim, ecospace, timeseries, mpas, layers,
##      connections, responses, driver_files)
ewer_model_info <- function(model_dir) {
  f <- list.files(model_dir, "\\.eiixml$", full.names = TRUE)
  if (!length(f)) stop("No .eiixml model in ", model_dir)
  f <- f[1]
  txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tb <- function(n) .ewer_table(txt, n)
  grp <- tb("EcopathGroup"); flt <- tb("EcopathFleet")
  groups <- if (nrow(grp)) grp[, .(GroupID = as.integer(GroupID), Sequence = as.integer(Sequence), group = GroupName)][order(Sequence)] else data.table()
  fleets <- if (nrow(flt)) flt[, .(FleetID = as.integer(FleetID), Sequence = as.integer(Sequence), fleet = FleetName)][order(Sequence)] else data.table()
  sim <- tb("EcosimScenario"); spc <- tb("EcospaceScenario"); tsd <- tb("EcosimTimeSeriesDataset")
  mpa <- tb("EcospaceScenarioMPA"); lay <- tb("EcospaceScenarioDriverLayer"); con <- tb("EcospaceScenarioDataConnection")
  shp <- tb("EcosimShape"); med <- tb("EcosimShapeMediation"); cap <- tb("EcospaceScenarioCapacityDrivers")
  layers <- if (nrow(lay)) unique(lay[, .(LayerID = as.integer(LayerID), layer = LayerName, ScenarioID)]) else data.table()
  ## environmental response functions (shape type 99) and the groups that use them
  resp <- data.table()
  if (nrow(med) && nrow(shp)) {
    ids <- shp[ShapeType == "99", ShapeID]
    resp <- med[ShapeID %in% ids, .(ShapeID = as.integer(ShapeID), func = Title, type = as.integer(FunctionType),
                                    params = FunctionParams, x_min = as.numeric(XAxisMin), x_max = as.numeric(XAxisMax))]
    if (nrow(cap) && nrow(resp)) {
      cp <- cap[, .(ShapeID = as.integer(ShapeID), GroupID = as.integer(GroupID), LayerID = as.integer(VarDBID))]
      cp <- merge(cp, groups[, .(GroupID, group)], by = "GroupID", all.x = TRUE)
      if (nrow(layers)) cp <- merge(cp, unique(layers[, .(LayerID, layer)]), by = "LayerID", all.x = TRUE) else cp[, layer := NA_character_]
      used <- cp[, .(used_by = paste(sort(unique(na.omit(group))), collapse = ", "),
                     driver = paste(sort(unique(na.omit(layer))), collapse = ", ")), by = ShapeID]
      resp <- merge(resp, used, by = "ShapeID", all.x = TRUE)
    }
  }
  ## driver files in the model folder and the datasets connected to the layers
  xmls <- list.files(model_dir, "\\.xml$", full.names = FALSE)
  xmls <- xmls[vapply(file.path(model_dir, xmls), function(p) any(grepl("<Datasets", readLines(p, n = 5, warn = FALSE), fixed = TRUE)), logical(1))]
  conn <- if (nrow(con)) con[, .(guid = DatasetGUID, LayerID = as.integer(LayerID), variable = VarName)] else data.table()
  if (nrow(conn) && nrow(layers)) conn <- merge(conn, unique(layers[, .(LayerID, layer)]), by = "LayerID", all.x = TRUE)
  ## map grid of each Ecospace scenario (top-left corner MinLat/MinLon, rows
  ## going south): ncols, nrows, cellsize, xll, yll as in an ASCII grid
  grids <- if (nrow(spc) && all(c("Incol", "Inrow", "CellSize", "MinLat", "MinLon") %in% names(spc)))
    spc[, .(scenario = ScenarioName, ncols = as.integer(Incol), nrows = as.integer(Inrow), cellsize = as.numeric(CellSize),
            xll = as.numeric(MinLon), yll = as.numeric(MinLat) - as.integer(Inrow) * as.numeric(CellSize))] else data.table()
  list(file = basename(f), dir = normalizePath(model_dir), groups = groups, fleets = fleets, grids = grids,
       ecosim = if (nrow(sim)) sim$ScenarioName else character(0),
       ecospace = if (nrow(spc)) spc$ScenarioName else character(0),
       timeseries = if (nrow(tsd)) tsd$DatasetName else character(0),
       mpas = if (nrow(mpa)) unique(mpa$MPAname) else character(0),
       layers = layers, connections = conn, responses = resp, driver_files = xmls,
       maps = list.files(model_dir, "\\.asc$"))
}

## --- WMed-EwEbuilder inputs -----------------------------------------------------
## 05b: index of the driver maps of one environment scenario folder
## (out_dir/environment/ecospace_drivers/<grid>/<scenario>/ecospace_driver_index.csv)
ewer_builder_scenarios <- function(builder_out) {
  r <- file.path(builder_out, "environment", "ecospace_drivers")
  f <- list.files(r, "^ecospace_driver_index\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(f)) return(data.table())
  data.table(scenario = basename(dirname(f)), grid = basename(dirname(dirname(f))), dir = dirname(f))
}
ewer_builder_index <- function(scen_dir) {
  ix <- fread(file.path(scen_dir, "ecospace_driver_index.csv"), colClasses = list(character = "file"))
  ix[, .(variable, unit, year = as.integer(year), month = as.integer(month), file)]
}
## grid of an ASCII map: ncols, nrows, cellsize, xll, yll (lower-left corner)
.ewer_asc_grid <- function(f) {
  l <- readLines(f, n = 40, warn = FALSE)
  he <- grep("HEADER end", l, fixed = TRUE); if (length(he)) l <- l[(he[1] + 1):length(l)]
  hv <- function(k) suppressWarnings(as.numeric(sub(paste0("^", k, "\\s+"), "", l[grepl(paste0("^", k, "\\b"), l, ignore.case = TRUE)][1])))
  cs <- hv("cellsize"); nr <- hv("nrows")
  xll <- hv("xllcorner"); if (is.na(xll)) xll <- hv("xllcenter") - cs / 2
  yll <- hv("yllcorner"); if (is.na(yll)) yll <- hv("yllcenter") - cs / 2
  list(ncols = hv("ncols"), nrows = nr, cellsize = cs, xll = xll, yll = yll)
}
## resample one ASCII map onto grid g and write it as an ASCII map
.ewer_regrid <- function(f_in, g, f_out) {
  if (!requireNamespace("terra", quietly = TRUE)) stop("Package terra is needed to resample the 05b maps")
  r <- terra::rast(f_in)
  if (is.na(terra::crs(r)) || !nzchar(terra::crs(r))) terra::crs(r) <- "EPSG:4326"
  t <- terra::rast(ncols = g$ncols, nrows = g$nrows, xmin = g$xll, xmax = g$xll + g$ncols * g$cellsize,
                   ymin = g$yll, ymax = g$yll + g$nrows * g$cellsize, crs = "EPSG:4326")
  ov <- terra::intersect(terra::ext(r), terra::ext(t))
  if (is.null(ov)) stop("The 05b maps do not overlap the model's map area (model: lon ", round(g$xll, 2), " to ",
                        round(g$xll + g$ncols * g$cellsize, 2), ", lat ", round(g$yll, 2), " to ", round(g$yll + g$nrows * g$cellsize, 2), ")")
  ## onto a coarser grid: area mean of the source cells; onto a finer or similar grid: bilinear
  ## (the rule of the common grids, grids/README.md); cells still empty take the nearest value
  coarser <- terra::res(r)[1] < 0.75 * g$cellsize
  a <- terra::resample(r, t, method = if (coarser) "average" else "bilinear")
  b <- terra::resample(r, t, method = "near")
  a <- terra::cover(a, b)
  v <- terra::values(a, mat = FALSE); v[!is.finite(v)] <- -9999
  m <- matrix(v, nrow = g$nrows, byrow = TRUE)
  hdr <- c(sprintf("ncols %d", g$ncols), sprintf("nrows %d", g$nrows), sprintf("xllcorner %.10g", g$xll), sprintf("yllcorner %.10g", g$yll),
           sprintf("cellsize %.10g", g$cellsize), "NODATA_value -9999")
  writeLines(c(hdr, apply(m, 1, function(z) paste(formatC(z, format = "g", digits = 7), collapse = " "))), f_out)
}
.ewer_asc_header <- function(f) {
  l <- readLines(f, n = 40, warn = FALSE)
  he <- grep("HEADER end", l, fixed = TRUE); if (length(he)) l <- l[(he[1] + 1):length(l)]
  hv <- function(k) suppressWarnings(as.numeric(sub(paste0("^", k, "\\s+"), "", l[grepl(paste0("^", k, "\\b"), l, ignore.case = TRUE)][1])))
  c(ncols = hv("ncols"), nrows = hv("nrows"), cellsize = hv("cellsize"))
}
## A driver file for the run: a copy of the model's driver file in which
##   - datasets in `map` (named: dataset -> 05b variable) take the 05b maps
##     (copied to out_dir/wmed_<variable>/, one file per month dated on the
##     1st; maps on another grid than the model's are resampled onto it:
##     area mean onto a coarser grid, bilinear onto a finer one, cells still
##     empty take the nearest 05b value, cells outside
##     the 05b area stay NODATA; the maps must overlap the model area)
##   - datasets in `mods` (named: dataset -> list(op = "+" or "x", value))
##     are changed: every map value + value, or x value (their own maps, or
##     the 05b maps when the dataset also takes 05b maps)
## GUIDs are kept, so the model's connections to its layers still hold.
## Paths in the file are absolute container paths (/in = model folder,
## /in/_run = the run's extra folder), so the file works from /in/_run.
ewer_builder_drivers <- function(model_dir, drivers_xml, map = character(0), scen_dir = NULL, out_dir, years = NULL, grid = NULL, mods = list()) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  x <- paste(readLines(file.path(model_dir, drivers_xml), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  map <- map[nzchar(map)]
  mods <- mods[vapply(mods, function(o) !is.null(o) && o$op %in% c("+", "x") && is.finite(as.numeric(o$value)) &&
                        !(o$op == "+" && as.numeric(o$value) == 0) && !(o$op == "x" && as.numeric(o$value) == 1), logical(1))]
  ix <- if (length(map)) ewer_builder_index(scen_dir) else NULL
  notes <- character(0); k <- 0
  for (ds in unique(c(names(map), names(mods)))) {
    k <- k + 1
    blk_re <- paste0("<Dataset [^>]*>\\s*<Configuration>\\s*<Name>", gsub("([][().*+?^${}|\\\\])", "\\\\\\1", ds), "</Name>.*?</Dataset>")
    blk <- regmatches(x, regexpr(blk_re, x))
    if (!length(blk)) stop("Dataset '", ds, "' not in ", drivers_xml)
    src_old <- sub(".*<Source[^>]*>([^<]*)</Source>.*", "\\1", blk)
    dir_old <- if (grepl('IsRelative="True"', blk)) file.path(model_dir, src_old) else src_old
    fl <- regmatches(blk, gregexpr('<File Date="[^"]+">[^<]+</File>', blk))[[1]]
    f_old <- sub('<File Date="[^"]+">([^<]+)</File>', "\\1", fl)
    if (!is.null(map[ds]) && !is.na(map[ds])) {
      v <- map[[ds]]
      iv <- ix[variable == v]; if (!is.null(years)) iv <- iv[year %in% years]
      if (!nrow(iv)) stop("05b has no maps of ", v, if (!is.null(years)) " in the run years")
      ## target grid: the model's own first map of this dataset, else the Ecospace scenario's grid
      p_old <- if (length(f_old)) file.path(dir_old, f_old[1]) else NA_character_
      tg <- if (!is.na(p_old) && file.exists(p_old)) .ewer_asc_grid(p_old) else grid
      if (is.null(tg)) stop("No map grid for '", ds, "': the model's own maps are not in the folder and no Ecospace scenario grid was given")
      h_new <- .ewer_asc_grid(file.path(scen_dir, iv$file[1]))
      same <- isTRUE(all.equal(unlist(h_new[c("ncols", "nrows", "cellsize", "xll", "yll")]), unlist(tg[c("ncols", "nrows", "cellsize", "xll", "yll")]), tolerance = 1e-4))
      sub_dir <- paste0("wmed_", v, "_", k); dir.create(file.path(out_dir, sub_dir), showWarnings = FALSE)
      if (same) file.copy(file.path(scen_dir, iv$file), file.path(out_dir, sub_dir, basename(iv$file)), overwrite = TRUE)
      else {
        for (i in seq_len(nrow(iv))) .ewer_regrid(file.path(scen_dir, iv$file[i]), tg, file.path(out_dir, sub_dir, basename(iv$file[i])))
        notes <- c(notes, sprintf("'%s': 05b maps resampled from %d x %d cells of %.3g deg to the model grid, %d x %d cells of %.3g deg",
                                  ds, h_new$ncols, h_new$nrows, h_new$cellsize, tg$ncols, tg$nrows, tg$cellsize))
      }
      files <- paste0('        <File Date="', sprintf("%04d-%02d-01", iv$year, pmax(1L, iv$month)), '">', basename(iv$file), "</File>", collapse = "\n")
      nb <- sub("<Files>.*</Files>", paste0("<Files>\n", files, "\n      </Files>"), blk)
      nb <- sub("<Description>[^<]*</Description>", paste0("<Description>WMed-EwEbuilder 05b ", v, " (", basename(scen_dir), ")</Description>"), nb)
      notes <- c(notes, sprintf("'%s' <- 05b %s, %d maps %d-%d", ds, v, nrow(iv), min(iv$year), max(iv$year)))
    } else {
      ## changed copies of the model's own maps
      miss <- f_old[!file.exists(file.path(dir_old, f_old))]
      if (length(miss)) stop("'", ds, "': ", length(miss), " of its maps are not in the model folder (", miss[1], ")")
      sub_dir <- paste0("mod_", k); dir.create(file.path(out_dir, sub_dir), showWarnings = FALSE)
      file.copy(file.path(dir_old, f_old), file.path(out_dir, sub_dir, f_old), overwrite = TRUE)
      nb <- blk
    }
    if (!is.null(mods[[ds]])) {
      o <- mods[[ds]]; val <- as.numeric(o$value)
      for (f in list.files(file.path(out_dir, sub_dir), "\\.asc$", full.names = TRUE)) .ewer_apply(f, o$op, val)
      nb <- sub("</Description>", sprintf(" [changed: %s %s]</Description>", if (o$op == "x") "x" else "+", format(val)), nb)
      notes <- c(notes, sprintf("'%s': every map value %s %s", ds, if (o$op == "x") "x" else "+", format(val)))
    }
    nb <- sub("<Source[^>]*>[^<]*</Source>", paste0('<Source IsRelative="False">/in/_run/', sub_dir, "</Source>"), nb)
    x <- sub(blk, nb, x, fixed = TRUE)
  }
  ## the other datasets keep their files, as absolute paths in the container
  x <- gsub('<Source IsRelative="True">([^<]*)</Source>', '<Source IsRelative="False">/in/\\1</Source>', x)
  writeLines(x, file.path(out_dir, "drivers_wmed.xml"))
  attr(notes, "file") <- "drivers_wmed.xml"
  notes
}
## change every value of an ASCII map in place: + val or x val (NODATA kept)
.ewer_apply <- function(f, op, val) {
  l <- readLines(f, warn = FALSE)
  nd <- suppressWarnings(as.numeric(sub("^NODATA_value\\s+", "", l[grepl("^NODATA_value", l, ignore.case = TRUE)][1]))); if (is.na(nd)) nd <- -9999
  num <- grepl("^\\s*[-0-9.]", l) & !grepl("^[A-Za-z]", l)
  l[num] <- vapply(strsplit(trimws(l[num]), "[ ,]+"), function(z) {
    v <- as.numeric(z); ok <- is.finite(v) & abs(v - nd) > 1e-6
    v[ok] <- if (op == "x") v[ok] * val else v[ok] + val
    paste(formatC(v, format = "g", digits = 7), collapse = " ") }, "")
  writeLines(l, f)
}
## 05c: the AquaMaps response function of an FG and driver as
## c(min, pref_min, pref_max, max) (trapezoid; for an FG of several species
## the range of its curve, with the preferred part where the curve is >= 0.5)
ewer_builder_response_table <- function(builder_out) {
  f <- file.path(builder_out, "environment", "ecospace_responses", "ecospace_response_functions.csv")
  if (!file.exists(f)) return(data.table())
  x <- fread(f, select = c("Title", "FG_num", "FG_name", "Driver", "Units", "FunctionType", "XAxisMin", "XAxisMax", "FunctionParams", "zScale"))
  num <- function(v) if (is.numeric(v)) v else as.numeric(sub(",", ".", v, fixed = TRUE))
  x[, `:=`(XAxisMin = num(XAxisMin), XAxisMax = num(XAxisMax))]
  x[, trap := mapply(function(ft, fp, z, a, b) {
    if (ft == 9) { p <- as.numeric(strsplit(trimws(fp), " ")[[1]]); return(paste(p[1:4], collapse = " ")) }
    y <- as.numeric(strsplit(z, " ")[[1]]); xs <- seq(a, b, length.out = length(y))
    on <- which(y > 0.01); pr <- which(y >= 0.5)
    if (!length(on)) return(NA_character_)
    if (!length(pr)) pr <- which.max(y)
    paste(signif(c(xs[min(on)], xs[min(pr)], xs[max(pr)], xs[max(on)]), 5), collapse = " ")
  }, FunctionType, FunctionParams, zScale, XAxisMin, XAxisMax)]
  x[, label := sprintf("%s %s - %s (%s)", FG_num, FG_name, Driver, Units)]
  x[, zScale := NULL]
  x
}

## --- Run-info -----------------------------------------------------------------
## s: list(model_file, ecosim, timeseries, ecospace, years, spinup, save_first,
##   ibm, drivers_file, effort = named numeric (fleet -> multiplier),
##   mpa = list(name -> list(mode = "model"|"open"|"map", map, date)),
##   responses = named character (model function -> "min pmin pmax max"))
ewer_runinfo <- function(s) {
  chg_sim <- list()
  for (fl in names(s$effort)) if (is.finite(s$effort[[fl]]) && abs(s$effort[[fl]] - 1) > 1e-9)
    chg_sim[[paste0("ecosim.effort[", fl, "].fill")]] <- list(s$effort[[fl]])
  for (fn in names(s$responses)) {
    p <- as.numeric(strsplit(s$responses[[fn]], " ")[[1]])
    if (length(p) == 4 && all(is.finite(p))) chg_sim[[paste0("ecosim.envresponsefunction[", fn, "].reshape")]] <- list("Trapezoid", as.list(p))
  }
  ri <- list(Configuration = list(ModelFile = s$model_file, EcosimScenario = s$ecosim,
                                  EcosimTimeseries = if (nzchar(s$timeseries %||% "")) s$timeseries else 0,
                                  EcospaceScenario = if (nzchar(s$ecospace %||% "")) s$ecospace else 0,
                                  SaveWithHeader = TRUE, ExtDataConfigFile = s$drivers_file %||% "", RunYears = as.integer(s$years)),
             EcosimRun = list(SaveContentCSV = list("biomass", "catch"), SaveAnnual = TRUE,
                              Changes = if (length(chg_sim)) list(list(Date = "start", Modifications = chg_sim)) else list()))
  if (nzchar(s$ecospace %||% "")) {
    chg <- list(); start <- list()
    for (m in names(s$mpa)) {
      o <- s$mpa[[m]]
      if (identical(o$mode, "open")) start[[paste0("ecospace.mpa[", m, "].map.fill")]] <- 0
      if (identical(o$mode, "map") && nzchar(o$map %||% "")) {
        start[[paste0("ecospace.mpa[", m, "].map.fill")]] <- 0
        d <- as.Date(o$date)
        chg[[length(chg) + 1]] <- list(Date = sprintf("%d-%d-%s", as.integer(format(d, "%m")), as.integer(format(d, "%d")), format(d, "%Y")),
                                       Modifications = stats::setNames(list(o$map), paste0("ecospace.mpa[", m, "].map.load")))
      }
    }
    if (length(start)) chg <- c(list(list(Date = "start", Modifications = start)), chg)
    ri$EcospaceRun <- list(RunSpinupYears = as.integer(s$spinup), UseIBM = isTRUE(s$ibm), SaveFirstYear = as.integer(s$save_first),
                           SaveAnnual = TRUE, SaveContentAsc = list("biomass", "catch", "effort"), SaveContentCsv = list("xyz"),
                           Changes = chg)
  }
  ri
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

## --- What produced a run (written to meta.json as "provenance") -----------------
## runner image and its digest (the exact build), the toolkit's git commit, and an
## MD5 fingerprint of each model file, so a result can be traced and run again.
.ewer_provenance <- function(model_dir) {
  dig <- tryCatch({ d <- .ewer_sys(c("image", "inspect", "--format", "{{index .RepoDigests 0}}", EWER_IMAGE), 30)
                    if (.ewer_ok(d) && length(d)) trimws(d[1]) else NA_character_ }, error = function(e) NA_character_)
  gd <- get0("git_dir", envir = .GlobalEnv, ifnotfound = NULL)
  commit <- if (!is.null(gd) && exists(".wmed_git_commit", mode = "function")) tryCatch(.wmed_git_commit(gd), error = function(e) NA_character_) else NA_character_
  mf <- list.files(model_dir, pattern = "\\.(eiixml|ewemdb|xml)$", full.names = TRUE, ignore.case = TRUE)
  list(runner_image = EWER_IMAGE, runner_image_digest = dig, toolkit_commit = commit,
       model_files_md5 = as.list(stats::setNames(unname(tools::md5sum(mf)), basename(mf))))
}
## EwE version from the header of the run's first csv ("EwEVersion,...")
.ewer_ewe_version <- function(out_dir) {
  f <- head(list.files(out_dir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE), 1)
  if (!length(f)) return(NA_character_)
  l <- grep("^EwEVersion", readLines(f, n = 10, warn = FALSE), value = TRUE)
  if (length(l)) gsub('^EwEVersion,"?|"$', "", l[1]) else NA_character_
}

## --- Runs -------------------------------------------------------------------------
## Start a run in the background (detached container). Returns the run id.
ewer_start <- function(runs_dir, model_dir, runinfo, label = "", extra_dir = NULL, meta = list()) {
  ## unique id: time to the millisecond (runs of a batch start together) and the label
  id0 <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), sprintf("%03d", as.integer((as.numeric(Sys.time()) %% 1) * 1000)),
                if (nzchar(label)) paste0("_", substr(gsub("^-|-$", "", gsub("[^A-Za-z0-9.]+", "-", label)), 1, 60)))
  id <- id0; k <- 1; while (dir.exists(file.path(runs_dir, id))) { k <- k + 1; id <- paste0(id0, "_", k) }
  rd <- file.path(runs_dir, id)
  for (s in c("config", "extra", "out")) dir.create(file.path(rd, s), recursive = TRUE, showWarnings = FALSE)
  if (!is.null(extra_dir) && dir.exists(extra_dir)) file.copy(list.files(extra_dir, full.names = TRUE), file.path(rd, "extra"), recursive = TRUE)
  jsonlite::write_json(runinfo, file.path(rd, "config", "runinfo.json"), auto_unbox = TRUE, pretty = TRUE)
  cname <- paste0("ewer_", gsub("[^A-Za-z0-9]", "", id))
  nm <- function(p) normalizePath(p, winslash = "/")
  args <- c("run", "-d", "--init", "--name", cname, if (nzchar(EWER_PLATFORM)) c("--platform", EWER_PLATFORM),
            ## --mount, not -v host:container: a Windows drive letter (C:/...) is not read as a separator
            "--mount", paste0("type=bind,source=", nm(model_dir), ",target=/in"),
            "--mount", paste0("type=bind,source=", nm(file.path(rd, "extra")), ",target=/in/_run"),
            "--mount", paste0("type=bind,source=", nm(file.path(rd, "out")), ",target=/out"),
            "--mount", paste0("type=bind,source=", nm(file.path(rd, "config")), ",target=/etc/config,readonly"),
            "-e", "RUN_INFO_PATH=/etc/config/runinfo.json", "-e", "INPUT_DIRECTORY=/in", "-e", "OUTPUT_DIRECTORY=/out", EWER_IMAGE)
  r <- .ewer_sys(args, 1800)
  meta <- c(list(id = id, label = label, model_dir = nm(model_dir), container = cname, started = format(Sys.time()),
                 status = if (.ewer_ok(r)) "running" else "failed"), meta, provenance = list(.ewer_provenance(model_dir)))
  if (!.ewer_ok(r)) { meta$error <- paste(r, collapse = " "); writeLines(r, file.path(rd, "log.txt")) }
  jsonlite::write_json(meta, file.path(rd, "meta.json"), auto_unbox = TRUE, pretty = TRUE)
  id
}
## Follow a run: updates log.txt and meta.json; returns the meta list
ewer_poll <- function(runs_dir, id) {
  rd <- file.path(runs_dir, id); m <- jsonlite::read_json(file.path(rd, "meta.json"))
  if (!identical(m$status, "running")) return(m)
  lg <- .ewer_sys(c("logs", m$container), 60)
  if (length(lg)) writeLines(lg, file.path(rd, "log.txt"))
  st <- .ewer_sys(c("inspect", "-f", "{{.State.Running}}", m$container), 30)
  if (.ewer_ok(st) && identical(trimws(st[1]), "true")) return(m)
  ## finished: success when the log says so and nothing failed
  ok <- any(grepl("Run completed", lg)) && !any(grepl("Run errors encountered|Unhandled exception|^! ", lg))
  m$status <- if (ok) "done" else "failed"; m$finished <- format(Sys.time())
  if (ok) { v <- .ewer_ewe_version(file.path(rd, "out")); if (!is.na(v)) m$provenance$ewe_version <- v }
  if (any(grepl("^qemu: uncaught target signal", lg)))
    m$error <- "Crashed in Docker's QEMU emulation: turn on Rosetta in Docker Desktop (Settings > General) and run again."
  .ewer_sys(c("rm", m$container), 60)
  jsonlite::write_json(m, file.path(rd, "meta.json"), auto_unbox = TRUE, pretty = TRUE)
  m
}
ewer_runs <- function(runs_dir) {
  f <- list.files(runs_dir, "^meta\\.json$", recursive = TRUE, full.names = TRUE)
  if (!length(f)) return(data.table())
  rbindlist(lapply(f, function(p) { m <- tryCatch(jsonlite::read_json(p), error = function(e) NULL); if (is.null(m)) return(NULL)
    data.table(id = m$id %||% basename(dirname(p)), label = m$label %||% "", batch = m$batch %||% "", status = m$status %||% "?", started = m$started %||% "",
               model = basename(m$model_dir %||% ""), ecospace = m$ecospace %||% "", note = m$error %||% "") }), fill = TRUE)[order(-started)]
}

## --- Results ------------------------------------------------------------------------
## EwE result CSVs start with a header block; the table starts at "year\group"
.ewer_header <- function(l) {
  he <- grep("HEADER end", l, fixed = TRUE)[1]; if (is.na(he)) return(character(0))
  kv <- strsplit(l[seq_len(he - 1)], ",", fixed = TRUE)
  stats::setNames(vapply(kv, function(z) if (length(z) > 1) gsub('"', "", z[2]) else NA_character_, ""), vapply(kv, `[`, "", 1))
}
## Ecosim annual biomass or catch: year, group, value
ewer_read_ecosim <- function(out_dir, what = c("Biomass", "Catch"), groups = NULL) {
  what <- match.arg(what)
  f <- list.files(out_dir, paste0("^", what, "_annual\\.csv$"), recursive = TRUE, full.names = TRUE)
  f <- f[grepl("ecosim_", f)][1]; if (is.na(f)) return(data.table())
  l <- readLines(f, warn = FALSE); i <- grep('^"?year', l, ignore.case = TRUE)[1]; if (is.na(i)) return(data.table())
  d <- fread(text = l[i:length(l)]); setnames(d, 1, "year")
  d[, (names(d)[-1]) := lapply(.SD, as.numeric), .SDcols = names(d)[-1]]
  d <- melt(d, id.vars = "year", variable.name = "g", value.name = "value", variable.factor = FALSE)
  d[, g := as.integer(g)]
  if (!is.null(groups) && nrow(groups)) d[, group := groups$group[match(g, seq_len(nrow(groups)))]] else d[, group := as.character(g)]
  d[, .(year, group, value)]
}
## Ecospace: mean over the water cells per saved step, every map CSV
## (EcospaceMap<What>-<name>.csv): what, name, year, value
ewer_read_ecospace_means <- function(out_dir) {
  ff <- list.files(out_dir, "^EcospaceMap(Biomass|Catch|Effort)-.*\\.csv$", recursive = TRUE, full.names = TRUE)
  rbindlist(lapply(ff, function(f) {
    l <- readLines(f, warn = FALSE); h <- .ewer_header(l)
    y0 <- suppressWarnings(as.numeric(h["StartYear"])); if (!is.finite(y0)) y0 <- 0
    st <- grep("^Step,", l); if (!length(st)) return(NULL)
    w <- sub("^EcospaceMap(Biomass|Catch|Effort)-.*$", "\\1", basename(f)); nm <- sub("^EcospaceMap[A-Za-z]+-(.*)\\.csv$", "\\1", basename(f))
    rbindlist(lapply(seq_along(st), function(i) {
      yr <- as.numeric(sub("^Year,", "", l[st[i] + 1])); last <- if (i < length(st)) st[i + 1] - 1 else length(l)
      v <- suppressWarnings(as.numeric(unlist(strsplit(l[(st[i] + 2):last], ",", fixed = TRUE)))); v <- v[is.finite(v) & v != -9999]
      data.table(step = as.integer(sub("^Step,", "", l[st[i]])), year = y0 + yr, value = if (length(v)) mean(v) else NA_real_)
    }))[, `:=`(what = w, name = nm)]
  }))
}
## Ecospace ASC maps available: what, name, step, file
ewer_ecospace_maps <- function(out_dir) {
  ff <- list.files(out_dir, "^EcospaceMap(Biomass|Catch|Effort)-.*-[0-9]+\\.asc$", recursive = TRUE, full.names = TRUE)
  if (!length(ff)) return(data.table())
  b <- basename(ff)
  data.table(what = sub("^EcospaceMap([A-Za-z]+)-.*$", "\\1", b), name = sub("^EcospaceMap[A-Za-z]+-(.*)-[0-9]+\\.asc$", "\\1", b),
             step = as.integer(sub("^.*-([0-9]+)\\.asc$", "\\1", b)), file = ff)
}
## One ASC map as x/y cells (cell centres in map units)
ewer_read_asc <- function(f) {
  l <- readLines(f, warn = FALSE); he <- grep("HEADER end", l, fixed = TRUE)
  if (length(he)) l <- l[(he[1] + 1):length(l)]
  hv <- function(k) as.numeric(sub(paste0("^", k, "\\s+"), "", l[grepl(paste0("^", k, "\\b"), l, ignore.case = TRUE)][1]))
  nc <- hv("ncols"); nr <- hv("nrows"); cs <- hv("cellsize"); x0 <- hv("xllcorner"); y0 <- hv("yllcorner")
  g <- l[!grepl("^[A-Za-z]", l) & nzchar(trimws(l))]
  m <- matrix(as.numeric(unlist(strsplit(trimws(g), "[ ,]+"))), nrow = nr, byrow = TRUE)
  m[!is.finite(m) | m <= -9998] <- NA                  # NODATA (-9999)
  data.table(x = x0 + (rep(seq_len(nc), each = nr) - 0.5) * cs, y = y0 + (nr - rep(seq_len(nr), nc) + 0.5) * cs, value = as.vector(m))
}

## --- The model's Ecosim time series as a CSV (for DiagnosEwE) ---------------
## Writes the reference series stored in the model file (.eiixml tables
## EcosimTimeSeries*) in EwE's own time-series CSV layout (rows Title, Type,
## Weight, Pool code, then one row per year), so DiagnosEwE fits the run
## against the very series EwE used. As in EwE, a value of 0 or below is "no
## data" (written blank). Pool code = the group's number in the model (its
## position, as in the run's output files), not its database ID. Fleet series
## (effort) carry the fleet number in Fleet code. dataset: its name; NULL =
## the first. Returns the file.
EWER_TS_TYPES <- c(`0` = "Relative biomass", `1` = "Absolute biomass", `2` = "Total mortality", `3` = "Fishing effort",
                   `4` = "Fishing mortality", `5` = "Constant total mortality", `6` = "Catches", `7` = "Average weight",
                   `61` = "Catches (forcing)", `-1` = "Not used")
ewer_timeseries_csv <- function(model_dir, file, dataset = NULL) {
  f <- if (grepl("\\.eiixml$", model_dir)) model_dir else list.files(model_dir, "\\.eiixml$", full.names = TRUE)[1]
  if (is.na(f)) stop("No .eiixml model file in ", model_dir)
  txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ts <- .ewer_table(txt, "EcosimTimeSeries"); ds <- .ewer_table(txt, "EcosimTimeSeriesDataset")
  if (!nrow(ts) || !nrow(ds)) stop("The model has no Ecosim time series")
  d <- if (is.null(dataset) || !nzchar(dataset)) ds[1] else ds[DatasetName == dataset]
  if (!nrow(d)) stop("No time-series dataset '", dataset, "' in the model (", paste(ds$DatasetName, collapse = ", "), ")")
  if (!identical(as.integer(d$DataInterval[1]), 0L)) stop("Only annual time series (DataInterval 0) are written; this dataset has interval ", d$DataInterval[1])
  ts <- ts[DatasetID == d$DatasetID[1]][order(as.integer(Sequence))]
  grp <- .ewer_table(txt, "EcopathGroup"); flt <- .ewer_table(txt, "EcopathFleet")
  tg <- .ewer_table(txt, "EcosimTimeSeriesGroup"); tf <- .ewer_table(txt, "EcosimTimeSeriesFleet")
  gseq <- function(id) grp$Sequence[match(id, grp$GroupID)]; gname <- function(id) grp$GroupName[match(id, grp$GroupID)]
  fseq <- function(id) flt$Sequence[match(id, flt$FleetID)]
  yrs <- as.integer(d$FirstYear[1]) + seq_len(as.integer(d$NumPoints[1])) - 1L
  cols <- lapply(seq_len(nrow(ts)), function(i) {
    id <- ts$TimeSeriesID[i]
    g <- c(tg$GroupID[tg$TimeSeriesID == id], tf$GroupID[tf$TimeSeriesID == id & nzchar(tf$GroupID)])[1]
    fl <- tf$FleetID[tf$TimeSeriesID == id][1]
    v <- suppressWarnings(as.numeric(strsplit(trimws(ts$TimeValues[i]), "\\s+")[[1]]))
    v <- c(v, rep(NA, length(yrs)))[seq_along(yrs)]
    v[!is.finite(v) | v <= 0] <- NA
    c(ts$DatName[i], EWER_TS_TYPES[ts$DatType[i]] %||% paste("type", ts$DatType[i]),
      if (nzchar(ts$WtType[i] %||% "")) ts$WtType[i] else "1",
      if (!is.na(g)) paste0(gseq(g), " ", gname(g)) else "", if (!is.na(fl)) fseq(fl) else "",
      ifelse(is.na(v), "", format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)))
  })
  m <- cbind(c("Title", "Type", "Weight", "Pool code", "Fleet code", as.character(yrs)), do.call(cbind, cols))
  num_rows <- c(3, 6:nrow(m)); m[num_rows, -1] <- gsub(".", ",", m[num_rows, -1], fixed = TRUE)   # decimal comma in weights and values only
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(apply(m, 1, function(r) paste(ifelse(grepl("[;\"]", r), paste0("\"", gsub("\"", "\"\"", r), "\""), r), collapse = ";")), file, useBytes = TRUE)
  file
}
