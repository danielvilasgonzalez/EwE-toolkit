## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: run_pipeline_demo.R
## =================================================================
## run_pipeline_demo.R
##
## Runs the whole WMed EwE input pipeline in one go:
##   01_biomass.R -> 02_fisheries.R -> 03_pbqb-traits.R -> 04_diets.R
##   -> 05_environment.R -> 05b_ecospace_drivers.R + 05c_habitat_responses.R
##   -> 06_diagnostics.R (05, 05b and 05c only when asked: RUN_STEPS 5 and 6)
## The order matters: 02 needs Ecopath_B and strata_area_by_area.csv from
## 01 (F = C / B), 03 needs F_by_fg.csv from 02 (P/B = M + F), 04 needs
## the species biomass shares from 01, and 06 reads everything.
## 01 sources 01b_biomass_unsurveyed.R; 03 sources 03b_ecobase.R.
##
## Each script only sets a configuration variable when it does not exist
## yet ("SOURCE-ABLE SCRIPT" blocks), so any value set here before
## source() overrides the script default. To make sure a value left over
## from an earlier run in the same R session does not silently override
## a new default, the global environment is cleared at the start
## (CLEAN_START = TRUE).
##
## Every script writes its own log (output/logs/YYYYMMDD_<script>_log.txt,
## overwritten by a rerun on the same day).
##
## Last updated 2026-11-09.
## =================================================================

## ---- 0. Fresh session ----------------------------------------------
## Set CLEAN_START <- FALSE before sourcing this file to keep your
## workspace (e.g. to pass your own overrides from the console).
if (!exists("CLEAN_START", envir = .GlobalEnv, inherits = FALSE) || isTRUE(CLEAN_START)) {
  rm(list = setdiff(ls(envir = .GlobalEnv, all.names = TRUE), c("CLEAN_START", "RUN_STEPS")), envir = .GlobalEnv)
  invisible(gc())
}
options(warn = 1)
## RUN_STEPS: which scripts to run, in this order: 1 = 01_biomass,
## 2 = 02_fisheries, 3 = 03_pbqb-traits, 4 = 04_diets, 5 = 05_environment
## (Copernicus environmental drivers), 6 = 05b_ecospace_drivers (Ecospace
## ASCII maps) + 05c_habitat_responses (response functions), 7 = 06_diagnostics (last, so it can check everything).
## Default c(1:4, 7); e.g. RUN_STEPS <- 7 redraws the validation plots from
## the outputs already on disk (used by WMed-EwEbuilder.qmd).
if (!exists("RUN_STEPS", envir = .GlobalEnv, inherits = FALSE)) RUN_STEPS <- c(1:4, 7)

RUN_MODE <- "westmed_default"   # Western Mediterranean (GSAs 1-12, or a custom region inside them)

## ---- 1. Paths ------------------------------------------------------
## out_dir    = writable output folder (local to each laptop)
## pcloud_dir = the pCloud Drive folder "EwE Western Med 2026"
## git_dir    = the EwE-toolkit repository (folder with WMed-EwEbuilder/)
## Found by wmed_paths.R on any laptop with the repo and pCloud Drive:
## config.local.R (this computer, git-ignored), then config.R, then the
## standard pCloud Drive location; out_dir defaults to ~/WMed_EwE_output.
## If the pCloud folder is not found, RStudio asks for it once and saves
## it to config.local.R.
.this_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
if (!file.exists(file.path(.this_dir, "wmed_paths.R")) && file.exists(file.path(.this_dir, "WMed-EwEbuilder", "wmed_paths.R")))
  .this_dir <- file.path(.this_dir, "WMed-EwEbuilder")
source(file.path(.this_dir, "wmed_paths.R"))
.wp <- wmed_set_paths(git_dir = dirname(.this_dir))
if (!isTRUE(.wp$ok) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  rstudioapi::showDialog("pCloud folder", paste0("Select your pCloud folder '", .wmed_pcloud_name,
                                                 "'. It is saved in config.local.R for this computer only."))
  .picked <- rstudioapi::selectDirectory()
  if (!is.null(.picked) && dir.exists(.picked)) {
    wmed_save_local_config(dirname(.this_dir), pcloud_dir = .picked)
    .wp <- wmed_set_paths(git_dir = dirname(.this_dir))
  }
}
if (!isTRUE(.wp$ok)) stop("[run_pipeline_demo.R] ", .wp$problem, "Nothing was run.", call. = FALSE)
## Local copy of the shared data (wmed_paths.R): made on the first run,
## so the pipeline never reads or writes the pCloud folder itself.
## Update it from the page ("Update local data") or with
## wmed_sync_local_data(.wp$shared_dir, .wp$local_data_dir).
if (!isTRUE(.wp$using_local_copy) && !isTRUE(.wp$use_shared) && !is.na(.wp$shared_dir)) {
  message("[run_pipeline_demo.R] Copying the shared data folder to a local copy (first run only, ~2.5 GB):\n  ",
          .wp$shared_dir, "/data\n  -> ", .wp$local_data_dir, "/data")
  .sync <- wmed_sync_local_data(.wp$shared_dir, .wp$local_data_dir,
                                progress = function(k, n, f) message(sprintf("  %d / %d files", k, n)))
  message("[run_pipeline_demo.R] Local copy ready: ", .sync$new, " files (", .sync$MB_copied, " MB).")
  .wp <- wmed_set_paths(git_dir = dirname(.this_dir))
}
if (isTRUE(.wp$use_shared)) message("[run_pipeline_demo.R] WMED_USE_SHARED_DATA=1: reading the shared folder directly (not recommended).")

.missing <- c(if (!dir.exists(out_dir)) paste0("out_dir = ", out_dir),
              if (!dir.exists(pcloud_dir)) paste0("pcloud_dir = ", pcloud_dir),
              if (!dir.exists(git_dir)) paste0("git_dir = ", git_dir))
if (length(.missing)) stop("[run_pipeline_demo.R] These folders do not exist on this machine:\n  ",
                           paste(.missing, collapse = "\n  "), "\nFix config.local.R (this computer) and run again. Nothing was run.",
                           call. = FALSE)
.scripts <- file.path(git_dir, "WMed-EwEbuilder", c("01_biomass.R", "02_fisheries.R", "03_pbqb-traits.R",
                                            "04_diets.R", "06_diagnostics.R"))
if (any(!file.exists(.scripts))) stop("[run_pipeline_demo.R] Missing in git_dir:\n  ",
                                      paste(.scripts[!file.exists(.scripts)], collapse = "\n  "), call. = FALSE)

## Packages: install_packages.R checks every package the pipeline uses and
## installs what is missing (a new laptop gets everything before step 01
## starts; on a ready laptop this takes about a second).
source(file.path(git_dir, "WMed-EwEbuilder", "install_packages.R"))

## Run record and history (lib_run_record.R): the previous results are
## copied to out_dir/previous_runs/ before this run overwrites them.
source(file.path(git_dir, "WMed-EwEbuilder", "lib_run_record.R"))   # the previous run is archived below, once this run's folder is known

## ---- 2. Run settings -----------------------------------------------
if (RUN_MODE == "westmed_default") {
  ## Western Med model. Model area and years are set here (all scripts
  ## read them); change them to filter the area or the period.
  ##
  ## MODEL_GSAS: GSAs that make up the model area. Default = the whole
  ##   Western Med (GSAs 1-11) plus GSA 12 (Northern Tunisia, part of the
  ##   MSFD Western Mediterranean subregion). Filter with e.g. c(6, 7) (Northern Spain +
  ##   Gulf of Lion). Survey data are used only for these GSAs; a GSA the
  ##   surveys do not cover (3 Southern Alboran, 4 Algeria, 12 Northern Tunisia) takes the survey
  ##   density per km2 of the others (ASSUMPTION). Catch is kept for every
  ##   coastal state of these GSAs (GSA 3 Morocco, 4 Algeria, 1-2 and 5-6
  ##   Spain, 7-8 France, 9-11 Italy, 12 Tunisia).
  ## MODEL_AREA_BASIS: "whole_gsa" = A_model is the whole sea area of
  ##   MODEL_GSAS, coast to bottom (depths outside 10-800 m filled with
  ##   AquaMaps); "medits_10_800" = only the 10-800 m MEDITS strata.
  ## A value already set before this file is sourced wins (e.g. from
  ## WMed-EwEbuilder.qmd's params, with CLEAN_START <- FALSE).
  .set_default <- function(name, value) if (!exists(name, envir = .GlobalEnv, inherits = FALSE)) assign(name, value, envir = .GlobalEnv)
  .set_default("MODEL_GSAS",       1:12)
  .set_default("MODEL_AREA_BASIS", "whole_gsa")
  .set_default("YEAR_ECOPATH",     1994:1996)   # Ecopath baseline (01, 02, 03)
  .set_default("TS_YEARS",         1995:2023)   # Ecosim biomass series (01)
  ## Catch / effort series (02): follow the Ecopath and Ecosim years -
  ## from the first Ecopath or Ecosim year to the last Ecosim year.
  .set_default("START_YEAR",       min(c(YEAR_ECOPATH, TS_YEARS)))
  .set_default("END_YEAR",         max(TS_YEARS))
  ##
  ## Other settings, with their current default values - uncomment a line
  ## to change it for this run only:
  ##
  ## All scripts
  # FG_SPECIES_FILE               <- file.path(pcloud_dir, "data/FG_WMed_2026.csv")   # species -> FG table (FG_number, FG_name, species, taxonomy)
  # APPLY_CATCHABILITY            <- TRUE   # MEDITS catchability correction (q)
  # CATCHABILITY_FILE             <- "my_q.csv"   # own catchability table (ScientificName, q)
  # PLOT_DPI                      <- 300    # PNG resolution of every plot; 150 = smaller files, blurrier when zoomed
  ##
  ## Biomass (01)
  # STOCK_ASSESSMENT_SOURCE       <- "GFCM"   # stock assessments: "GFCM" = newest GFCM SAFs, downloaded from the GFCM website and read automatically (default; check biomass/gfcm_saf_parse_REVIEW.csv); "RAM" = RAM Legacy (combined_medbs_star_ramlegacy.csv)
  # GFCM_SAF_UPDATE               <- TRUE     # FALSE = reuse the last GFCM SAF download (no internet needed)
  # ECOPATH_B_FILL_MODE           <- "window_mean"  # FG with no biomass in YEAR_ECOPATH: mean over ECOPATH_B_FILL_YEARS (else nearest year); "nearest" = nearest year only
  # ECOPATH_B_FILL_YEARS          <- 1995:2000
  # ECOPATH_B_EXPANDING_MIN       <- 0.00001  # Ecopath_B of the "Expanding" FGs (t/km2); NA = leave missing
  # DROP_OUTLIERS                 <- TRUE   # remove flagged outlier hauls (haul-level rule)
  # USE_EXTRA_DATA                <- TRUE   # add the extra survey/STAR files in EXTRA_DATA_DIR (lib_extra_data.R)
  # EXTRA_DATA_DIR                <- file.path(pcloud_dir, "data/extra_data")
  # SURVEY_IMPUTE_UNSAMPLED_CELLS <- TRUE   # unsampled GSA left out of that year; unsampled strata of a sampled GSA filled from the same GSA
  # AQUAMAPS_B_MAX_DEPTH          <- Inf    # AquaMaps pseudo-strata biomass counted down to this depth (whole_gsa: all depths; medits_10_800: 1000)
  # ECOSIM_HAUL_CAP_Q             <- 0.95   # Ecosim trend only: cap haul FG density at this quantile (GSA x stratum); NA = off
  # ECOSIM_MIN_AREA_COVERAGE      <- 0      # Ecosim trend only: blank survey years below this sampled-area share; 0 = off
  # ECOSIM_SPIKE_FILTER           <- TRUE   # Ecosim B series: outlier years, Ecopath haul rule
  # ECOSIM_DROP_OUTLIERS          <- TRUE   # FALSE = report only
  # ECOPATH_B_HAUL_CAP_FGS        <- c("Commercial small demersal fish")  # Ecopath_B baseline also from the haul-capped index
  # GEL_MACRO_SOURCE              <- "datasets"  # Jellyfish, Salps (Luo et al. 2020) and Macro zooplankton (MAREDAT); "none" = old behaviour
  # MACRO_C_FRACTION_WW           <- 0.04   # macrozooplankton C as share of WW (krill: 0.086)
  # ECOPATH_B_FROM_EE             <- c("Suprabenthos", "Other macro-benthos", "Benthic mollusc")  # B left for Ecopath (EE_input); default adds the gelatinous/macro FGs only when their dataset estimate is missing
  # ECOPATH_B_EE_VALUE            <- 0.95
  ##
  ## Fisheries (02)
  # CATCH_FDI_FIRST       <- TRUE    # EU catch = STECF FDI where reported (2014+); GFCM (scaled to FDI) before and for non-EU countries
  # MOLLUSC_NEI_SPLIT     <- TRUE    # "Marine molluscs nei" split by each country's identified mollusc catch
  ##
  ## P/B, Q/B (03)
  # ENABLE_ECOBASE_QUERY  <- TRUE    # FALSE = no EcoBase network call
  # ECOBASE_FORCE_REFRESH <- FALSE   # TRUE = re-query EcoBase instead of the cached CSV
  ##
  ## Validation (06)
  # RUN_VALIDATION <- TRUE
  if (!identical(get0("AREA_MODE", envir = .GlobalEnv, ifnotfound = "westmed"), "custom"))
  message("\n=== Running the Western Med pipeline: GSAs ", paste(MODEL_GSAS, collapse = ", "), " (", MODEL_AREA_BASIS, "), Ecopath ",
          paste(range(YEAR_ECOPATH), collapse = "-"), ", Ecosim ", paste(range(TS_YEARS), collapse = "-"), " ===\n")

} else {
  stop("Unknown RUN_MODE '", RUN_MODE, "' - use 'westmed_default' (catch data cover the Western Mediterranean only).")
}
## ---- Custom region (AREA_MODE = "custom", set on the page) ------------
## All five steps run for the region, with every output in out_dir/<AREA_NAME>:
## 01 the survey biomass inside the region; 02 the catch of the GSA(s) the
## region overlaps (custom_gsa_overlap.csv, per km2); 03-05 then use the
## region's own biomass, species shares and catch, so P/B, Q/B, F and the
## diet weights follow the region.
.custom_run <- identical(get0("AREA_MODE", envir = .GlobalEnv, ifnotfound = "westmed"), "custom")
if (.custom_run) {
  if (!exists("AREA_NAME", envir = .GlobalEnv, inherits = FALSE)) AREA_NAME <- "custom_region"
  AREA_NAME <- gsub("[^A-Za-z0-9_-]", "_", AREA_NAME)
  if (exists("MODEL_GSAS", envir = .GlobalEnv, inherits = FALSE)) rm(MODEL_GSAS, envir = .GlobalEnv)   # 01 uses the region's own polygons
  FILTER_AREAS <- NULL
} else {
  FILTER_AREAS <- MODEL_GSAS   # the survey/catch filters of 01 and 02 follow the model GSAs
}

## ---- Output folder of this run (wmed_paths.R: wmed_run_name) ------------
## Default inputs -> out_dir itself; any other area, years or FG table ->
## out_dir/runs/<area>__EP<years>_TS<years>[__FG-<table>], so runs with
## different inputs never overwrite each other. OUT_BASE_DIR keeps the
## main folder: downloads and caches stay there, shared by every run.
## The scripts see the run folder as out_dir.
OUT_BASE_DIR <- sub("/+$", "", out_dir)   # the main output folder, from wmed_set_paths() above
RUN_NAME <- wmed_run_name(area_mode = if (.custom_run) "custom" else "westmed",
                          gsas = if (.custom_run) integer(0) else MODEL_GSAS, basis = get0("MODEL_AREA_BASIS", ifnotfound = "whole_gsa"),
                          area_name = get0("AREA_NAME", ifnotfound = NULL), year_ecopath = YEAR_ECOPATH, ts_years = TS_YEARS,
                          fg_file = get0("FG_SPECIES_FILE", ifnotfound = NULL),
                          own_survey = any(vapply(c("MEDITS_TA_FILE", "MEDITS_TB_FILE", "MEDITS_TC_FILE", "MEDIAS_DIR", "OTHER_SURVEY_FILE"),
                                                  function(v) nzchar(get0(v, envir = .GlobalEnv, ifnotfound = "")), logical(1))))
RUN_DIR <- wmed_run_dir(OUT_BASE_DIR, RUN_NAME)
out_dir <- RUN_DIR
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
if (nzchar(RUN_NAME)) writeLines(c(paste("Run:", RUN_NAME), paste("Last run:", format(Sys.time(), "%Y-%m-%d %H:%M"))),
                                 file.path(out_dir, "RUN_INFO.txt"))
message("\n=== ", if (nzchar(RUN_NAME)) paste0("Inputs differ from the defaults: own folder runs/", RUN_NAME) else "Default inputs: main output folder",
        ". Run folder: ", out_dir, " ===\n")
tryCatch(wmed_archive_previous_run(out_dir), error = function(e) message("[run record] previous run not archived: ", conditionMessage(e)))
source(file.path(git_dir, "WMed-EwEbuilder", "lib_output_tidy.R")); wmed_restore_intermediate(out_dir)   # every table where the scripts expect it
## Custom region, before 02: the catch GSAs from 01's overlap table
.set_custom_catch_gsas <- function() {
  ov <- file.path(out_dir, "biomass", "custom_gsa_overlap.csv")
  if (!file.exists(ov)) stop("[run_pipeline_demo.R] ", ov, " not found - run step 1 (01_biomass.R) for this region first.", call. = FALSE)
  ov <- fread(ov)
  assign("MODEL_GSAS", sort(ov[used_for_catch == TRUE, GSA]), envir = .GlobalEnv)
  assign("FILTER_AREAS", get("MODEL_GSAS", envir = .GlobalEnv), envir = .GlobalEnv)
  message("[Custom region] Catch from GSA(s) ", paste(get("MODEL_GSAS", envir = .GlobalEnv), collapse = ", "), " (custom_gsa_overlap.csv).")
}

## ---- 3. Run the steps -----------------------------------------
## Each step runs in the global environment (so later steps see the
## objects and settings of earlier ones). A failing step stops the run
## and names the step and its log. 05, 05b and 06 never stop the run.
.t0 <- Sys.time()
.step_minutes <- list()
## Progress file (set WMED_PROGRESS_FILE, as the Run button of
## WMed-EwEbuilder.qmd does): one line when a step starts and
## one when it ends, written with base::cat so the scripts' own logging
## cannot redirect it.
.progress_file <- Sys.getenv("WMED_PROGRESS_FILE", "")
.progress <- function(txt) if (nzchar(.progress_file)) base::cat(txt, "\n", sep = "", file = .progress_file, append = TRUE)
.run_step <- function(i, script, note = "") {
  message(sprintf("\n--- Step %d/7: %s %s---", i, script, note))
  .progress(sprintf("--- Step %d/7: %s", i, script))
  t <- Sys.time()
  ## Each script sets options(error = ...) to write errors to its log; put
  ## the session's own handler back afterwards, or every later error in this
  ## R session (e.g. running a .qmd chunk) prints a stale "ERROR: ..." line.
  .old_error_opt <- getOption("error")
  on.exit(options(error = .old_error_opt), add = TRUE)
  tryCatch(source(file.path(git_dir, "WMed-EwEbuilder", script), local = globalenv()),
           error = function(e) {
             while (sink.number() > 0) sink()   # close the step's log so the error shows in the console
             stop(sprintf("Step %d (%s) failed: %s\nSee %s for the full log.", i, script, conditionMessage(e),
                          file.path(out_dir, "logs", paste0(format(Sys.Date(), "%Y%m%d"), "_", sub("\\.R$", "", script), "_log.txt"))),
                  call. = FALSE)
           })
  while (sink.number() > 0) sink()
  message(sprintf("--- Step %d/7 done in %.1f min ---", i, as.numeric(difftime(Sys.time(), t, units = "mins"))))
  .step_minutes[[sprintf("%02d", i)]] <<- round(as.numeric(difftime(Sys.time(), t, units = "mins")), 1)
  .progress(sprintf("--- Step %d/7 done in %.1f min", i, as.numeric(difftime(Sys.time(), t, units = "mins"))))
}

## PHYTO_SOURCE = "copernicus" (default): 01 and 03 take the phytoplankton B
## and P/B from 05 (Copernicus MedBFM, the source of the Ecosim NPP forcing
## and the Ecospace maps), so 05 runs first - when it is ticked, or when 01
## or 03 run and its outputs are missing. Without a Copernicus login 05 is
## skipped and 01 keeps the ISIMIP phytoplankton (with a message).
if (!exists("PHYTO_SOURCE", envir = .GlobalEnv, inherits = FALSE)) PHYTO_SOURCE <- "copernicus"
.run05 <- function() tryCatch(.run_step(5, "05_environment.R", "[Copernicus: temperature, salinity, NPP, phytoplankton B and P/B; the first run downloads several GB] "),
                              error = function(e) message("05_environment.R failed (the other steps are not affected): ", conditionMessage(e)))
.env_first <- identical(PHYTO_SOURCE, "copernicus") && any(c(1, 3) %in% RUN_STEPS) &&
  (5 %in% RUN_STEPS || !file.exists(file.path(out_dir, "environment", "environment_timeseries_annual.csv")))
if (.env_first) {
  if (!5 %in% RUN_STEPS) message("\nPHYTO_SOURCE = 'copernicus' and no 05 outputs yet: running 05_environment.R first.")
  .run05()
}
if (1 %in% RUN_STEPS) .run_step(1, "01_biomass.R", "[MEDITS/MEDIAS + unsurveyed groups; the first run after a strata change rebuilds the strata areas from NOAA bathymetry - needs internet] ")
if (.custom_run && any(c(2:4, 7) %in% RUN_STEPS)) .set_custom_catch_gsas()
if (2 %in% RUN_STEPS) .run_step(2, "02_fisheries.R", "[catch, landings, discards, effort, F] ")
if (3 %in% RUN_STEPS) .run_step(3, "03_pbqb-traits.R", "[P/B, Q/B, traits; includes the EcoBase query] ")
if (4 %in% RUN_STEPS) .run_step(4, "04_diets.R", "[diet matrix] ")
## 05 never stops the run: a missing Copernicus login or download only skips it
if (5 %in% RUN_STEPS && !.env_first) .run05()
## 6 = Ecospace drivers: the monthly maps of 05 regridded onto
## the Ecospace base map (05b_ecospace_drivers.R; no download, minutes).
if (6 %in% RUN_STEPS)
  tryCatch(.run_step(6, "05b_ecospace_drivers.R", "[Ecospace: monthly ASCII driver maps on the Ecospace base map] "),
           error = function(e) message("05b_ecospace_drivers.R failed (the other steps are not affected): ", conditionMessage(e)))
## Ecospace response functions of the FGs (05c_habitat_responses.R:
## AquaMaps envelopes over the driver values of the maps), with step 6
if (6 %in% RUN_STEPS)
  tryCatch(source(file.path(git_dir, "WMed-EwEbuilder", "05c_habitat_responses.R")),
           error = function(e) message("05c_habitat_responses.R failed (the other steps are not affected): ", conditionMessage(e)))

if (!exists("RUN_VALIDATION", envir = .GlobalEnv, inherits = FALSE)) RUN_VALIDATION <- TRUE
## 7 = diagnostics, always last
if (isTRUE(RUN_VALIDATION) && 7 %in% RUN_STEPS) {
  tryCatch(.run_step(7, "06_diagnostics.R", "[comparison with the 1995 model + all checks] "),
           error = function(e) message("06_diagnostics.R failed (steps 1-4 are complete): ", conditionMessage(e)))
} else {
  if (7 %in% RUN_STEPS) message("--- Step 7/7: skipped (RUN_VALIDATION = FALSE) ---")
}

## Run record: settings, minutes per step, git commit, R and package
## versions, input files (out_dir/run_record_<time>.json + the info sheet)
.rec_names <- c("RUN_STEPS", "NEI_SPLIT_BY_REGION", "USE_EXTRA_DATA", "EXTRA_DATA_DIR", "RESPONSE_SOURCES", "RESPONSE_DRIVERS", "ENV_SCENARIOS", "ENV_SCEN_END", "DIET_ENGINE", "DIETCALC_DB", "DIETCALC_REGION", "MODEL_GSAS", "MODEL_AREA_BASIS", "YEAR_ECOPATH", "TS_YEARS", "START_YEAR", "END_YEAR",
                "AREA_MODE", "AREA_NAME", "CUSTOM_AREA_TYPE", "CUSTOM_BBOX", "STRATA", "DROP_OUTLIERS", "NORMALIZE_TS",
                "ECOPATH_B_FILL_MODE", "ECOPATH_B_FILL_YEARS", "APPLY_CATCHABILITY", "BATHY_SOURCE", "PHYTO_SOURCE",
                "ECOSIM_CATCH_COUNTRIES", "ECOSIM_CATCH_START_YEAR", "ECOSIM_CATCH_SCALING", "MULTISTANZA_B_SOURCE",
                "MEDITS_TA_FILE", "MEDITS_TB_FILE", "MEDITS_TC_FILE", "MEDIAS_DIR", "F_MAX", "F_THRESHOLD_FROM_ASSESSMENT",
                "ECOSPACE_DEPTH_FILE", "ECOSPACE_CELL_SIZE", "ECOSPACE_DRIVER_STEP", "ECOSPACE_DRIVER_SCALING", "OTHER_SURVEY_FILE",
                "EWE_MODEL_NAME", "EWE_EXPORT_FORMAT", "EWE_DECIMAL")
.rec_settings <- Filter(Negate(is.null), lapply(stats::setNames(.rec_names, .rec_names), function(n)
  if (exists(n, envir = .GlobalEnv, inherits = FALSE)) get(n, envir = .GlobalEnv) else NULL))
if (exists("FG_SPECIES_FILE", envir = .GlobalEnv)) .rec_settings$FG_SPECIES_FILE <- basename(FG_SPECIES_FILE)
tryCatch(wmed_write_run_record(out_dir, git_dir, pcloud_dir, .t0, .rec_settings, .step_minutes),
         error = function(e) message("[run record] not written: ", conditionMessage(e)))
tryCatch(wmed_write_output_readme(out_dir), error = function(e) message("[output README] not written: ", conditionMessage(e)))

## EwE import tables (lib_ewe_export.R): the workbook's Ecopath inputs in
## the layout of EwE's own csv export, to out_dir/ewe_import/:
## <EWE_MODEL_NAME>-Basic_input.csv, -Diet_composition, -Landings,
## -Discards, -Definition_of_fleets, -Pedigree, -Traits (EWE_EXPORT_FORMAT
## "csv"), one <EWE_MODEL_NAME>-EwE_input.xlsx ("xlsx"), or both.
## EWE_DECIMAL: decimal separator of the csv files, as EwE writes them on
## the computer that runs it ("," Spanish/French/Italian settings, ".").
if (!exists("EWE_MODEL_NAME")) EWE_MODEL_NAME <- "Western_Mediterranean_Sea"
if (!exists("EWE_EXPORT_FORMAT")) EWE_EXPORT_FORMAT <- "both"
if (!exists("EWE_DECIMAL")) EWE_DECIMAL <- ","
tryCatch({
  source(file.path(git_dir, "WMed-EwEbuilder", "lib_ewe_export.R"))
  .wbp <- file.path(out_dir, "ecopath_ecosim_inputs.xlsx")
  if (file.exists(.wbp)) {
    .fc <- if (exists("pcloud_dir") && !is.na(pcloud_dir)) file.path(pcloud_dir, "data", "fisheries", "fleet_costs_ewe.csv") else NULL
    ## groups whose B Ecopath estimates top-down (EE given): pCloud data/Complementary data/ecopath_topdown_groups.csv, column use
    .td <- if (exists("pcloud_dir") && !is.na(pcloud_dir)) file.path(pcloud_dir, "data", "Complementary data", "ecopath_topdown_groups.csv") else NULL
    .ew <- write_ewe_tables(.wbp, file.path(out_dir, "ewe_import"), EWE_MODEL_NAME, EWE_EXPORT_FORMAT, EWE_DECIMAL, fleet_cost_file = .fc, topdown_file = .td)
    message("[EwE import] ", length(.ew), " file(s) in ", file.path(out_dir, "ewe_import"), ": ", paste(basename(.ew), collapse = ", "))
  }
}, error = function(e) message("[EwE import] tables not written: ", conditionMessage(e)))

## intermediate tables to <block>/intermediate/ (lib_output_tidy.R)
tryCatch(wmed_tidy_intermediate(out_dir), error = function(e) message("[Outputs] intermediate tables not moved: ", conditionMessage(e)))

message(sprintf("\n=== Pipeline finished in %.1f min. Workbook: %s ===",
                as.numeric(difftime(Sys.time(), .t0, units = "mins")),
                file.path(out_dir, "ecopath_ecosim_inputs.xlsx")))
message("Start with: plots/validation/validation_plots_ALL.pdf and validation/validation_summary_ALL.csv\n")
