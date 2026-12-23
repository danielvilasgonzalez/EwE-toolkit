## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: 07_ewe_runner_test.R
## =================================================================
## 07_ewe_runner_test.R
## Created by: Daniel Vilas
##
## TEST BLOCK, not part of the 01-06 pipeline: can EwE itself (Ecopath,
## Ecosim and Ecospace) be run from R without the EwE desktop program?
## Uses the EwE automation runner (Eii.Ecopath.Runner, EUPL-1.2,
## github.com/Official-EwE/Eii.Ecopath.Runner): a .NET 10 program that
## loads an EwE model (.eiixml), runs Ecopath -> Ecosim -> Ecospace as a
## JSON "run-info" file says and writes CSV results, ASC maps and a log.
##
## Two ways to call it (EWE_RUNNER_MODE):
##   "docker"  (default; Mac, Linux, Windows) - the runner's Linux image
##             EWE_RUNNER_IMAGE, with the run folder mounted as /in and
##             the output folder as /out. Needs Docker Desktop running.
##             The image is built for x86-64. On an Apple-silicon Mac turn
##             on Rosetta in Docker Desktop (Settings > General: Apple
##             Virtualization framework + "Use Rosetta for x86_64/amd64
##             emulation"): under the default QEMU emulation Ecopath and
##             Ecosim run but Ecospace stops (segmentation fault).
##             Windows: Docker Desktop with WSL 2 (its default), nothing
##             else to set; Intel Mac: nothing else to set.
##   "console" (Windows) - EwERunConsole.exe from the runner's GitHub
##             releases (EWE_RUNNER_EXE = path to it); needs the .NET 10
##             runtime.
##
## Tests (EWE_RUNNER_TESTS), on the runner's own example model, Anchovy
## Bay (copied from the runner repository at EWE_RUNNER_REF):
##   ecopath  - Ecopath only
##   ecosim   - Ecopath + 10 years of Ecosim (biomass, catch)
##   ecospace - Ecopath + Ecosim + Ecospace with spatial-temporal drivers
##              (ASC maps of biomass, catch and effort)
## and, when EWE_RUNNER_MODEL_DIR is set, a folder of our own with an
## .eiixml model and a runinfo.json ("own" test).
##
## OUTPUT (out_dir/ewe_runner_test/<date_time>/)
##   <test>/                    what the runner wrote (CSV, ASC, log)
##   ewe_runner_test_summary.csv one row per test: ok, minutes, number of
##                               CSV and ASC files, last lines of the log
##   ewe_runner_test_biomass.png Ecosim biomass of the ecosim test
##
## Not done here (next steps if the test works): writing our model as
## .eiixml, and the 05b driver maps / 05c response functions as the
## runner's driver file (ExtDataConfigFile, the format of
## AnchovyBay_drivers.xml).
## =================================================================

suppressPackageStartupMessages(library(data.table))

## --- Paths -------------------------------------------------------------
.this_dir_rt <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
if (!exists("out_dir", envir = .GlobalEnv, inherits = FALSE)) {
  source(file.path(.this_dir_rt, "wmed_paths.R"))
  wmed_set_paths(git_dir = dirname(.this_dir_rt))
}
if (!exists("wm_theme", mode = "function")) source(file.path(dirname(.this_dir_rt), "shared", "figure_style.R"))   # shared figure style (wm_theme)

## --- Settings (set before sourcing to change) --------------------------
.rt_default <- function(name, value) if (!exists(name, envir = .GlobalEnv, inherits = FALSE)) assign(name, value, envir = .GlobalEnv)
.rt_default("EWE_RUNNER_MODE", "docker")                                         # "docker" or "console"
.rt_default("EWE_RUNNER_IMAGE", "ghcr.io/official-ewe/eiiecopathrunnerrunprocess:latest")
.rt_default("EWE_RUNNER_PLATFORM", "linux/amd64")                                # docker --platform; "" to leave it to Docker
.rt_default("EWE_RUNNER_EXE", "")                                                # console mode: path to EwERunConsole.exe
.rt_default("EWE_RUNNER_REF", "aee6632a6ab3ceabab42f7c571fc61cf3a9768fb")        # runner commit the test model is taken from
.rt_default("EWE_RUNNER_TESTS", c("ecopath", "ecosim", "ecospace"))  # also: ecospace_no_vuln, ecospace_no_ts, ecospace_no_drv, "check"
.rt_default("EWE_RUNNER_MODEL_DIR", "")                                          # own model: folder with .eiixml + runinfo.json
.rt_default("EWE_RUNNER_TIMEOUT_MIN", 30)

.rt_msg <- function(...) message("[07 runner] ", ...)
rt_dir <- file.path(out_dir, "ewe_runner_test", format(Sys.time(), "%Y%m%d_%H%M"))
dir.create(rt_dir, recursive = TRUE, showWarnings = FALSE)

## --- 1. Is the runner there? -----------------------------------------------
## R started from the Dock (RStudio on a Mac) does not get the Terminal's
## PATH, so docker is looked for where Docker Desktop installs it, and its
## folder is added to PATH (docker also calls its credential helper there)
.rt_docker <- function() {
  cand <- c(Sys.which("docker"), "/usr/local/bin/docker", "/opt/homebrew/bin/docker", path.expand("~/.docker/bin/docker"),
            "/Applications/Docker.app/Contents/Resources/bin/docker", "C:/Program Files/Docker/Docker/resources/bin/docker.exe")
  d <- cand[nzchar(cand) & file.exists(cand)][1]
  if (is.na(d)) return("")
  bin <- dirname(d)
  extra <- c(bin, "/Applications/Docker.app/Contents/Resources/bin", path.expand("~/.docker/bin"))
  Sys.setenv(PATH = paste(unique(c(extra[dir.exists(extra)], strsplit(Sys.getenv("PATH"), .Platform$path.sep)[[1]])), collapse = .Platform$path.sep))
  d
}
DOCKER <- .rt_docker()
.rt_check <- function() {
  if (EWE_RUNNER_MODE == "docker") {
    if (!nzchar(DOCKER)) return("Docker not found: install Docker Desktop (docker.com) and start it.")
    v <- suppressWarnings(system2(DOCKER, c("info", "--format", "{{.ServerVersion}}"), stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(v, "status")) && attr(v, "status") != 0) return("Docker is installed but not running: start Docker Desktop.")
    .rt_msg("Docker ", v[1], ". Pulling ", EWE_RUNNER_IMAGE, " (first time: a few hundred MB) ...")
    p <- suppressWarnings(system2(DOCKER, c("pull", if (nzchar(EWE_RUNNER_PLATFORM)) c("--platform", EWE_RUNNER_PLATFORM), EWE_RUNNER_IMAGE),
                                  stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(p, "status")) && attr(p, "status") != 0)
      return(paste0("Could not pull ", EWE_RUNNER_IMAGE, ": ", paste(utils::tail(p, 2), collapse = " "),
                    ". If the image is private, log in first in the Terminal: docker login ghcr.io (GitHub user name and a token with read:packages)."))
    return(NULL)
  }
  if (!nzchar(EWE_RUNNER_EXE) || !file.exists(EWE_RUNNER_EXE))
    return("Console mode: set EWE_RUNNER_EXE to EwERunConsole.exe (GitHub releases of Official-EwE/Eii.Ecopath.Runner).")
  NULL
}

## --- 2. The test model (Anchovy Bay, from the runner repository) -------------
.rt_get_example <- function() {
  dest <- file.path(out_dir, "ewe_runner_test", paste0("AnchovyBay_", substr(EWE_RUNNER_REF, 1, 7)))
  if (file.exists(file.path(dest, "AnchovyBay.eiixml"))) { .rt_linux_paths(dest); return(dest) }
  zf <- tempfile(fileext = ".zip")
  url <- paste0("https://codeload.github.com/Official-EwE/Eii.Ecopath.Runner/zip/", EWE_RUNNER_REF)
  .rt_msg("Downloading the Anchovy Bay test model from the runner repository ...")
  utils::download.file(url, zf, mode = "wb", quiet = TRUE)
  ex <- tempfile(); utils::unzip(zf, exdir = ex)
  src <- list.files(ex, "^AnchovyBay$", recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
  src <- src[grepl("Runner\\.Console[/\\\\]Testdata", src)][1]
  if (is.na(src)) stop("[07 runner] Anchovy Bay test data not found in the runner repository at ", EWE_RUNNER_REF)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(src, full.names = TRUE), dest, recursive = TRUE)
  ## the example run-info asks for "mpa_test.asc", the file is "MPA_test.asc":
  ## Linux (the Docker image) tells them apart
  if (file.exists(file.path(dest, "MPA_test.asc")) && !file.exists(file.path(dest, "mpa_test.asc")))
    file.copy(file.path(dest, "MPA_test.asc"), file.path(dest, "mpa_test.asc"))
  .rt_linux_paths(dest)
  dest
}
## The driver file lists its map folders with Windows "\" separators
## (ssp126\mean\o2_bottom_annual); Linux (the Docker image) reads "\" as part
## of the name, so they are written with "/"
.rt_linux_paths <- function(dest) {
  f <- file.path(dest, "AnchovyBay_drivers.xml")
  if (!file.exists(f)) return(invisible())
  x <- readLines(f, warn = FALSE)
  i <- grepl("<Source", x, fixed = TRUE) & grepl("\\", x, fixed = TRUE)
  if (any(i)) { x[i] <- gsub("\\", "/", x[i], fixed = TRUE); writeLines(x, f); .rt_msg("Driver file: ", sum(i), " folder path(s) written with '/'.") }
}

## Variants of the full Ecospace example, each without one of the things it
## adds to the plain Ecosim test, to find which one stops the run:
##   ecospace_no_vuln  without the scheduled vulnerability file
##   ecospace_no_ts    also without the Ecosim time series (start year of the
##                     scenario instead of the series)
##   ecospace_no_drv   also without the driver maps (ExtDataConfigFile)
.rt_variants <- function(ex) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) return(character(0))
  base <- jsonlite::read_json(file.path(ex, "AnchovyBay_runinfo.json"), simplifyVector = FALSE)
  drop_vuln <- function(x) {
    x$EcosimRun$Changes <- lapply(x$EcosimRun$Changes, function(ch) { ch$Modifications[["ecosim.vulnerabilities.load"]] <- NULL; ch })
    x
  }
  v <- list(ecospace_no_vuln = drop_vuln(base))
  v$ecospace_no_ts <- v$ecospace_no_vuln; v$ecospace_no_ts$Configuration$EcosimTimeseries <- 0
  v$ecospace_no_drv <- v$ecospace_no_ts; v$ecospace_no_drv$Configuration$ExtDataConfigFile <- ""
  out <- character(0)
  for (nm in names(v)) {
    f <- paste0("AnchovyBay_", nm, "_runinfo.json")
    jsonlite::write_json(v[[nm]], file.path(ex, f), auto_unbox = TRUE, pretty = TRUE)
    out[nm] <- f
  }
  out
}

## Check runs: the same Ecospace model run with one setting changed at a
## time, to show that Ecospace runs and that the configuration reaches it
## (EWE_RUNNER_TESTS = "check"). Built from the full example, without the
## vulnerability file and the Ecosim time series (start 2000, 50 years),
## saving yearly maps of biomass and effort from 2000:
##   check_base     reference: no environmental driver maps, "No shrimpers"
##                  closure open (with the example's drivers, phytoplankton is
##                  forced down and most groups collapse, which hides the
##                  other changes)
##   check_mpa      the closure applied from 1 January 2025
##   check_effort   shrimper effort x 3 from the start
##   check_drivers  the reference with the example's environmental drivers
.rt_check_variants <- function(ex) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) { .rt_msg("Package jsonlite needed for the check runs."); return(character(0)) }
  b <- jsonlite::read_json(file.path(ex, "AnchovyBay_runinfo.json"), simplifyVector = FALSE)
  b$EcosimRun$Changes <- lapply(b$EcosimRun$Changes, function(ch) { ch$Modifications[["ecosim.vulnerabilities.load"]] <- NULL; ch })
  b$Configuration$EcosimTimeseries <- 0
  drv_file <- b$Configuration$ExtDataConfigFile
  b$Configuration$ExtDataConfigFile <- ""
  b$EcospaceRun$SaveFirstYear <- 2000
  b$EcospaceRun$SaveContentAsc <- list("biomass", "effort")
  mpa_change <- b$EcospaceRun$Changes
  b$EcospaceRun$Changes <- mpa_change[1]                                   # closure open (map filled with 0)
  v <- list(check_base = b)
  v$check_mpa <- b; v$check_mpa$EcospaceRun$Changes <- mpa_change          # closure map loaded on 1-1-2025
  v$check_effort <- b
  v$check_effort$EcosimRun$Changes[[1]]$Modifications[["ecosim.effort[Shrimpers].fill"]] <- list(3)
  v$check_drivers <- b; v$check_drivers$Configuration$ExtDataConfigFile <- drv_file
  out <- character(0)
  for (nm in names(v)) {
    f <- paste0("AnchovyBay_", nm, "_runinfo.json")
    jsonlite::write_json(v[[nm]], file.path(ex, f), auto_unbox = TRUE, pretty = TRUE)
    out[nm] <- f
  }
  out
}

## Ecospace result readers. EwE files start with a header block ending in
## "<HEADER end/>"; StartYear (Ecosim) gives the calendar year.
.rt_header <- function(l) {
  he <- grep("HEADER end", l, fixed = TRUE)[1]
  kv <- strsplit(l[seq_len(he - 1)], ",", fixed = TRUE)
  h <- setNames(vapply(kv, function(z) if (length(z) > 1) gsub('"', "", z[2]) else NA_character_, ""), vapply(kv, `[`, "", 1))
  list(end = he, h = h)
}
## EcospaceMap<what>-<name>.csv: blocks "Step,n" / "Year,y" / grid rows;
## returns the mean over the water cells per saved step
.rt_map_csv_mean <- function(f) {
  l <- readLines(f, warn = FALSE); hd <- .rt_header(l)
  y0 <- suppressWarnings(as.numeric(hd$h["StartYear"])); if (!is.finite(y0)) y0 <- 0
  st <- grep("^Step,", l); if (!length(st)) return(NULL)
  rbindlist(lapply(seq_along(st), function(i) {
    yr <- as.numeric(sub("^Year,", "", l[st[i] + 1]))
    last <- if (i < length(st)) st[i + 1] - 1 else length(l)
    v <- suppressWarnings(as.numeric(unlist(strsplit(l[(st[i] + 2):last], ",", fixed = TRUE))))
    v <- v[is.finite(v) & v != -9999]
    data.table(year = y0 + yr, value = if (length(v)) mean(v) else NA_real_)
  }))
}
## one .asc map (EwE header, then the usual ncols/nrows/... grid)
.rt_read_asc <- function(f) {
  l <- readLines(f, warn = FALSE); he <- grep("HEADER end", l, fixed = TRUE)
  l <- l[(if (length(he)) he[1] + 1 else 1):length(l)]
  hv <- function(k) as.numeric(sub(paste0("^", k, "\\s+"), "", l[grepl(paste0("^", k), l, ignore.case = TRUE)][1]))
  nc <- hv("ncols"); nr <- hv("nrows")
  g <- l[!grepl("^[A-Za-z]", l) & nzchar(trimws(l))]
  m <- matrix(as.numeric(unlist(strsplit(trimws(g), "[ ,]+"))), nrow = nr, byrow = TRUE)
  m[m == -9999] <- NA
  data.table(row = rep(seq_len(nr), nc), col = rep(seq_len(nc), each = nr), value = as.vector(m))
}

## Figures of the check runs
.rt_check_figures <- function(rt_dir, res) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(invisible())
  runs <- c(check_base = "Reference", check_mpa = "Closure from 2025", check_effort = "Shrimper effort x3", check_drivers = "With environmental drivers")
  runs <- runs[names(runs) %in% res[ok == TRUE, test]]
  if (length(runs) < 2) { .rt_msg("Check figures need at least two check runs that worked."); return(invisible()) }
  ## (1) biomass per group over time, mean over the water cells
  ts <- rbindlist(lapply(names(runs), function(r) {
    ff <- list.files(file.path(rt_dir, r), "^EcospaceMapBiomass-.*\\.csv$", recursive = TRUE, full.names = TRUE)
    rbindlist(lapply(ff, function(f) { d <- .rt_map_csv_mean(f); if (is.null(d)) return(NULL)
      d[, `:=`(group = sub("^EcospaceMapBiomass-(.*)\\.csv$", "\\1", basename(f)), run = runs[[r]])] }))
  }))
  if (nrow(ts)) {
    ts[, run := factor(run, levels = unname(runs))]
    ## the reference wide and grey underneath, so it shows where a run follows it
    g1 <- ggplot2::ggplot(ts, ggplot2::aes(year, value, colour = run)) +
      ggplot2::geom_line(data = ts[run == "Reference"], linewidth = 2.2, alpha = 0.6) +
      ggplot2::geom_line(data = ts[run != "Reference"], linewidth = 0.7) +
      ggplot2::geom_vline(xintercept = 2025, linetype = "dashed", colour = "grey50") +
      ggplot2::facet_wrap(~group, scales = "free_y") +
      ggplot2::scale_colour_manual(values = c("Reference" = "grey55", "Closure from 2025" = "#1f77b4",
                                              "Shrimper effort x3" = "#d73027", "With environmental drivers" = "#2ca02c")) +
      ggplot2::labs(title = "Ecospace check runs (Anchovy Bay): biomass by group",
                    subtitle = "Mean biomass over the water cells per year (t/km2). Reference: no driver maps, closure open. One setting changed per run; dashed line: closure starts",
                    x = NULL, y = "Biomass (t/km2)", colour = NULL) +
      wm_theme(base_size = 9) + ggplot2::theme(legend.position = "bottom")
    (if (exists("wm_save", mode = "function")) ggsave else ggplot2::ggsave)(file.path(rt_dir, "ewe_runner_check_timeseries.png"), g1, width = 11, height = 7.5, dpi = 150, bg = "white")
    ## how much each run moves away from the reference (last saved year)
    if ("Reference" %in% ts$run) {
      ly <- max(ts$year)
      dif <- merge(ts[year == ly & run != "Reference"], ts[year == ly & run == "Reference", .(group, ref = value)], by = "group")
      dif[, pct_vs_reference := round(100 * (value / ref - 1), 2)]
      fwrite(dif[order(run, group), .(run, group, year, value, reference = ref, pct_vs_reference)],
             file.path(rt_dir, "ewe_runner_check_vs_reference.csv"))
    }
  }
  ## (2) maps, last saved year: reference vs closure, and the difference
  if (all(c("check_base", "check_mpa") %in% names(runs))) {
    last_map <- function(r, pat) { ff <- list.files(file.path(rt_dir, r), pat, recursive = TRUE, full.names = TRUE); if (length(ff)) ff[order(ff)][length(ff)] else NA_character_ }
    mp <- rbindlist(lapply(list(c("Shrimp biomass", "^EcospaceMapBiomass-Shrimp-[0-9]+\\.asc$"),
                                c("Shrimpers effort", "^EcospaceMapEffort-Shrimpers-[0-9]+\\.asc$")), function(w) {
      fb <- last_map("check_base", w[2]); fm <- last_map("check_mpa", w[2])
      if (is.na(fb) || is.na(fm)) return(NULL)
      b <- .rt_read_asc(fb); m <- .rt_read_asc(fm)
      rbind(b[, .(row, col, value, what = w[1], panel = "Reference")],
            m[, .(row, col, value, what = w[1], panel = "Closure from 2025")])
    }))
    if (nrow(mp)) {
      mp[, panel := factor(panel, levels = c("Reference", "Closure from 2025"))]
      ## one row per variable, each with its own colour scale
      rows <- lapply(unique(mp$what), function(w) {
        d1 <- mp[what == w]
        dd <- dcast(d1, row + col ~ panel, value.var = "value")[, diff := `Closure from 2025` - Reference]
        ga <- ggplot2::ggplot(d1, ggplot2::aes(col, -row, fill = value)) + ggplot2::geom_raster() + ggplot2::facet_wrap(~panel) +
          ggplot2::scale_fill_viridis_c(na.value = "grey90") + ggplot2::coord_equal(expand = FALSE) +
          ggplot2::labs(title = w, x = NULL, y = NULL, fill = NULL) + ggplot2::theme_void(base_size = 9)
        gb <- ggplot2::ggplot(dd, ggplot2::aes(col, -row, fill = diff)) + ggplot2::geom_raster() +
          ggplot2::facet_wrap(~"Closure - reference") +
          ggplot2::scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", na.value = "grey90") + ggplot2::coord_equal(expand = FALSE) +
          ggplot2::labs(title = " ", x = NULL, y = NULL, fill = NULL) + ggplot2::theme_void(base_size = 9)
        list(ga, gb)
      })
      fn <- file.path(rt_dir, "ewe_runner_check_maps.png")
      if (requireNamespace("patchwork", quietly = TRUE)) {
        g <- patchwork::wrap_plots(unlist(rows, recursive = FALSE), ncol = 2, widths = c(2, 1)) +
          patchwork::plot_annotation(title = "Ecospace check runs (Anchovy Bay): reference vs closure of the 'No shrimpers' area from 2025",
                                     subtitle = "Last saved year")
        (if (exists("wm_save", mode = "function")) ggsave else ggplot2::ggsave)(fn, g, width = 11, height = 3.4 * length(rows) + 1, dpi = 150, bg = "white")
      } else for (k in seq_along(rows)) {
        (if (exists("wm_save", mode = "function")) ggsave else ggplot2::ggsave)(sub("\\.png$", paste0("_", k, ".png"), fn), rows[[k]][[1]], width = 8, height = 4, dpi = 150, bg = "white")
        (if (exists("wm_save", mode = "function")) ggsave else ggplot2::ggsave)(sub("\\.png$", paste0("_", k, "_difference.png"), fn), rows[[k]][[2]], width = 5, height = 4, dpi = 150, bg = "white")
      }
    }
  }
  .rt_msg("Check figures: ewe_runner_check_timeseries.png, ewe_runner_check_maps.png, ewe_runner_check_vs_reference.csv")
}

## --- 3. One run --------------------------------------------------------------
## in_dir: folder with the model and everything the run-info points to;
## runinfo: file name inside in_dir. Returns one summary row.
.rt_run <- function(test, in_dir, runinfo) {
  od <- file.path(rt_dir, test); dir.create(od, recursive = TRUE, showWarnings = FALSE)
  .rt_msg("Test '", test, "': ", runinfo, " ...")
  t0 <- Sys.time()
  ## the image copies the run-info file into /in and /out, so the file it
  ## reads must sit outside both (a copy in <test>_config, mounted as
  ## /etc/config, as in the runner's own Docker settings); --init closes the
  ## container when the program inside stops on an error
  cfg <- file.path(rt_dir, paste0(test, "_config")); dir.create(cfg, showWarnings = FALSE)
  file.copy(file.path(in_dir, runinfo), file.path(cfg, runinfo), overwrite = TRUE)
  args <- if (EWE_RUNNER_MODE == "docker") {
    c("run", "--rm", "--init", if (nzchar(EWE_RUNNER_PLATFORM)) c("--platform", EWE_RUNNER_PLATFORM),
      ## --mount, not -v host:container: a Windows drive letter (C:/...) is not read as a separator
      "--mount", paste0("type=bind,source=", normalizePath(in_dir, winslash = "/"), ",target=/in"),
      "--mount", paste0("type=bind,source=", normalizePath(od, winslash = "/"), ",target=/out"),
      "--mount", paste0("type=bind,source=", normalizePath(cfg, winslash = "/"), ",target=/etc/config,readonly"),
      "-e", paste0("RUN_INFO_PATH=/etc/config/", runinfo), "-e", "INPUT_DIRECTORY=/in", "-e", "OUTPUT_DIRECTORY=/out",
      EWE_RUNNER_IMAGE)
  } else c("--info", file.path(in_dir, runinfo), "--output", od)
  args <- shQuote(args)   # paths with spaces (pCloud Drive) and Windows paths reach the program as one argument
  cmd <- if (EWE_RUNNER_MODE == "docker") DOCKER else EWE_RUNNER_EXE
  ## the runner's messages go to files as it runs, so a long run can be
  ## followed (open console_output.txt, or docker logs -f in the Terminal)
  f_out <- file.path(od, "console_output.txt"); f_err <- file.path(od, "console_errors.txt")
  .rt_msg("  messages as it runs: ", f_out)
  st <- tryCatch(suppressWarnings(system2(cmd, args, stdout = f_out, stderr = f_err, timeout = 60 * EWE_RUNNER_TIMEOUT_MIN)),
                 error = function(e) { cat("ERROR:", conditionMessage(e), "\n", file = f_err, append = TRUE); NA })
  mins <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2)
  out <- c(if (file.exists(f_out)) readLines(f_out, warn = FALSE), if (file.exists(f_err)) readLines(f_err, warn = FALSE))
  if (identical(st, 124L)) out <- c(out, paste0("! timed out after ", EWE_RUNNER_TIMEOUT_MIN, " min (EWE_RUNNER_TIMEOUT_MIN)"))
  if (any(grepl("^qemu: uncaught target signal", out)))
    .rt_msg("  The run crashed in Docker's QEMU emulation: on an Apple-silicon Mac turn on Rosetta in Docker Desktop ",
            "(Settings > General > Use Rosetta for x86_64/amd64 emulation) and run again.")
  ## the image's exit code is not a success flag (it returns 1 after a good
  ## run too): the run is ok when the log says so and nothing failed
  ok <- any(grepl("Run completed", out)) && !any(grepl("Run errors encountered|^! |Unhandled exception", out))
  f <- list.files(od, recursive = TRUE)
  .rt_msg("  ", if (ok) "ok" else "FAILED", " in ", mins, " min; ", sum(grepl("\\.csv$", f, ignore.case = TRUE)), " CSV, ",
          sum(grepl("\\.asc$", f, ignore.case = TRUE)), " ASC")
  data.table(test = test, runinfo = runinfo, ok = ok, minutes = mins,
             n_csv = sum(grepl("\\.csv$", f, ignore.case = TRUE)), n_asc = sum(grepl("\\.asc$", f, ignore.case = TRUE)),
             log_tail = paste(utils::tail(out[nzchar(trimws(out))], 3), collapse = " | "), out_dir = od)
}

## --- 4. Run the tests ---------------------------------------------------------
problem <- .rt_check()
if (!is.null(problem)) {
  .rt_msg(problem)
  fwrite(data.table(test = "setup", ok = FALSE, log_tail = problem), file.path(rt_dir, "ewe_runner_test_summary.csv"))
} else {
  ex <- .rt_get_example()
  ri <- c(ecopath = "AnchovyBay_EcopathOnly_runinfo.json", ecosim = "AnchovyBay_EcosimOnly_runinfo.json",
          ecospace = "AnchovyBay_runinfo.json", .rt_variants(ex), .rt_check_variants(ex))
  ## "check" = the four check runs
  if ("check" %in% EWE_RUNNER_TESTS) EWE_RUNNER_TESTS <- unique(c(setdiff(EWE_RUNNER_TESTS, "check"), "check_base", "check_mpa", "check_effort", "check_drivers"))
  res <- rbindlist(lapply(intersect(EWE_RUNNER_TESTS, names(ri)), function(t) .rt_run(t, ex, ri[[t]])))
  if (nzchar(EWE_RUNNER_MODEL_DIR)) {
    own <- list.files(EWE_RUNNER_MODEL_DIR, "runinfo.*\\.json$", ignore.case = TRUE)
    if (length(own)) res <- rbind(res, .rt_run("own", EWE_RUNNER_MODEL_DIR, own[1]))
    else .rt_msg("EWE_RUNNER_MODEL_DIR has no runinfo*.json - own test skipped.")
  }
  fwrite(res, file.path(rt_dir, "ewe_runner_test_summary.csv"))
  if (any(grepl("^check_", res$test))) tryCatch(.rt_check_figures(rt_dir, res), error = function(e) .rt_msg("Check figures not made: ", conditionMessage(e)))

  ## Ecosim biomass of the ecosim test, one line per group
  bf <- list.files(file.path(rt_dir, "ecosim"), "biomass.*\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(bf) && requireNamespace("ggplot2", quietly = TRUE)) tryCatch({
    ## EwE result CSVs start with a header block; the table starts at the
    ## line "year\group,1,2,..." (columns = group numbers)
    l <- readLines(bf[1], warn = FALSE)
    he <- grep("^\"?year", l, ignore.case = TRUE)
    b <- fread(text = l[if (length(he)) he[1]:length(l) else seq_along(l)])
    tcol <- names(b)[1]
    bl <- melt(b, id.vars = tcol, variable.name = "group", value.name = "biomass")
    g <- ggplot2::ggplot(bl, ggplot2::aes(.data[[tcol]], biomass)) + ggplot2::geom_line(colour = "#1f77b4") +
      ggplot2::facet_wrap(~group, scales = "free_y") + wm_theme(base_size = 9) +
      ggplot2::labs(x = tcol, y = "Biomass", title = "EwE runner test: Ecosim biomass (Anchovy Bay)")
    (if (exists("wm_save", mode = "function")) ggsave else ggplot2::ggsave)(file.path(rt_dir, "ewe_runner_test_biomass.png"), g, width = 10, height = 7, dpi = 150)
  }, error = function(e) .rt_msg("Biomass plot not made: ", conditionMessage(e)))
  .rt_msg("Done: ", sum(res$ok), " of ", nrow(res), " test(s) ok. Results in ", rt_dir)
}
